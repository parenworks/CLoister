;;;; session.lisp - Client connection state for CLoister

(in-package #:cloister)

(defvar *state-lock* (bt:make-lock "cloister-state")
  "Global lock serializing all registry access. One lock is correct first,
and plenty fast for a personal network. Never wait for a client with it.")

(defvar *uid-counter* 0
  "Monotonic counter for session UIDs.")

(defvar *uid-lock* (bt:make-lock "cloister-uid")
  "Lock guarding the UID counter.")

(defstruct session
  "A connected client, identified internally by UID."
  uid                                   ; string, e.g. "CL001"
  stream                                ; octet stream to the client
  tls-fd                                ; file descriptor under TLS, else nil
  socket                                ; the accepted socket itself
  (tls-lock (bt:make-lock))             ; guards the TLS stream
  ;; Outgoing lines, guarded by QUEUE-LOCK
  (queue-lock (bt:make-lock))
  (queue-ready (bt:make-condition-variable))
  (queue '() :type list)                ; newest first
  (queued 0 :type integer)              ; characters not yet sent
  (closing-since nil)                   ; when we began saying goodbye
  ;; Liveness, as universal times
  (drop-reason nil)                     ; why we cut the client off
  (writing-since nil)
  (connected-at (get-universal-time))
  (last-heard (get-universal-time))
  (pinged-for nil)                      ; the LAST-HEARD we last sent PING for
  host                                  ; remote address
  nick                                  ; current nick or nil
  user                                  ; username or nil
  realname
  (caps '() :type list)                 ; enabled IRCv3 caps
  (cap-negotiating-p nil :type boolean) ; between CAP LS and CAP END
  (registered-p nil :type boolean)
  (channels '() :type list)             ; joined channel names
  (flood-timestamps '() :type list)      ; recent command times for flood control
  (away-p nil :type boolean)
  (away-message nil :type (or null string))
  (account nil :type (or null string))    ; account name for account-tag
  (failed-logins 0 :type integer)
  (sasl-buffer nil :type (or null string)) ; SASL payload so far, or nil when idle
  (multiline nil :type list)              ; open draft/multiline batch (plist)
  (monitors '() :type list))              ; MONITOR watch list

(defun next-uid ()
  "Generate the next session UID under the UID lock."
  (bt:with-lock-held (*uid-lock*)
    (incf *uid-counter*)))

(defun make-client-session (socket host &key (stream socket) tls-fd)
  "Create a new session for SOCKET from HOST."
  (make-session :uid (format nil "CL~36,3,'0R" (next-uid))
                :socket socket
                :stream stream
                :tls-fd tls-fd
                :host host))

(defun octets (string)
  (babel:string-to-octets string :encoding :utf-8))

(defparameter *max-line-octets* (+ 8191 512)
  "Longest line accepted: IRCv3 tags plus an IRC message.")

(define-condition line-too-long (error) ()
  (:report "Line too long"))

(defun make-line-buffer ()
  (make-array 512 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))

(defun add-octet (octet line)
  "Add OCTET to LINE. Returns the decoded text when it completes the line."
  (cond
    ((= octet 10)
     (string-right-trim '(#\Return)
                        (babel:octets-to-string line :encoding :utf-8 :errorp nil)))
    ((>= (length line) *max-line-octets*) (error 'line-too-long))
    (t (vector-push-extend octet line) nil)))

(defun read-tls-line (session)
  "Read a line from a TLS SESSION, or NIL at the end.
An OpenSSL connection must not be used by two threads at once, so it is
only touched under the TLS lock, and only while input is ready. The
wait for more input happens outside the lock."
  (let ((stream (session-stream session)) (line (make-line-buffer)))
    (loop
      (bt:with-lock-held ((session-tls-lock session))
        ;; Once closing, reading would mistake our own shutdown for a
        ;; broken connection and spoil the TLS goodbye.
        (when (session-closing-since session)
          (return nil))
        (loop while (listen stream)
              do (let ((text (add-octet (read-byte stream) line)))
                   (when text (return-from read-tls-line text)))))
      (sb-sys:wait-until-fd-usable (session-tls-fd session) :input))))

(defun read-client-line (session)
  "Read the next line from SESSION, or NIL at the end."
  (if (session-tls-fd session)
      (read-tls-line session)
      (loop with line = (make-line-buffer)
            for octet = (read-byte (session-stream session) nil nil)
            while octet
            do (let ((text (add-octet octet line)))
                 (when text (return text))))))

(defun write-client-lines (session lines)
  "Write LINES to SESSION, waiting until they are accepted. Only the
session's writer thread does this."
  (let ((stream (session-stream session)))
    (flet ((write-all ()
             (dolist (line lines)
               (write-sequence (octets (format nil "~a~c~c" line #\Return #\Newline))
                               stream))
             (force-output stream)))
      (if (session-tls-fd session)
          (bt:with-lock-held ((session-tls-lock session)) (write-all))
          (write-all)))))

(defun session-prefix (session)
  "Return the nick!user@host source prefix for SESSION."
  (format nil "~a!~a@~a"
          (or (session-nick session) "*")
          (or (session-user session) "*")
          (or (session-host session) "unknown")))
