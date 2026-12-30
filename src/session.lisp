;;;; session.lisp - Client connection state for CLoister

(in-package #:cloister)

(defvar *uid-counter* 0
  "Monotonic counter for session UIDs.")

(defvar *uid-lock* (bt:make-lock "cloister-uid")
  "Lock guarding the UID counter.")

(defstruct session
  "A connected client, identified internally by UID."
  uid                                   ; string, e.g. "CL001"
  stream                                ; socket stream (octets when TLS)
  tls-fd                                ; file descriptor under TLS, else nil
  (write-lock (bt:make-lock) :type bt:lock)
  host                                  ; remote address string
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
  (sasl-buffer nil :type (or null string)) ; SASL payload so far, or nil when idle
  (multiline nil :type list)              ; open draft/multiline batch (plist)
  (monitors '() :type list))              ; MONITOR watch list

(defun next-uid ()
  "Generate the next session UID under the UID lock."
  (bt:with-lock-held (*uid-lock*)
    (incf *uid-counter*)))

(defun make-client-session (stream host &optional tls-fd)
  "Create a new session for STREAM from HOST."
  (make-session :uid (format nil "CL~36,3,'0R" (next-uid))
                :stream stream
                :tls-fd tls-fd
                :host host))

(defun octets (string)
  (babel:string-to-octets string :encoding :utf-8))

(defun read-tls-line (session)
  "Read a line from a TLS SESSION, or NIL at the end.
An OpenSSL connection must not be used by two threads at once, so it is
only touched under the write lock, and only while input is ready. The
wait for more input happens outside the lock."
  (let ((stream (session-stream session))
        (line (make-array 512 :element-type '(unsigned-byte 8)
                              :adjustable t :fill-pointer 0)))
    (loop
      (bt:with-lock-held ((session-write-lock session))
        (loop while (listen stream)
              do (let ((octet (read-byte stream)))
                   (when (= octet 10)
                     (return-from read-tls-line
                       (string-right-trim
                        '(#\Return)
                        (babel:octets-to-string line :encoding :utf-8 :errorp nil))))
                   (vector-push-extend octet line))))
      (sb-sys:wait-until-fd-usable (session-tls-fd session) :input))))

(defun read-client-line (session)
  "Read the next line from SESSION, or NIL at the end."
  (if (session-tls-fd session)
      (read-tls-line session)
      (read-line (session-stream session) nil nil)))

(defun write-client-line (session line)
  "Write LINE to SESSION. The caller holds the write lock."
  (let ((stream (session-stream session)))
    (if (session-tls-fd session)
        (write-sequence (octets (format nil "~a~c~c" line #\Return #\Newline)) stream)
        (write-line line stream))
    (force-output stream)))

(defun session-prefix (session)
  "Return the nick!user@host source prefix for SESSION."
  (format nil "~a!~a@~a"
          (or (session-nick session) "*")
          (or (session-user session) "*")
          (or (session-host session) "unknown")))
