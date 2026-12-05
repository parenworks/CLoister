;;;; session.lisp - Client connection state for CLoister

(in-package #:cloister)

(defvar *uid-counter* 0
  "Monotonic counter for session UIDs.")

(defvar *uid-lock* (bt:make-lock "cloister-uid")
  "Lock guarding the UID counter.")

(defstruct session
  "A connected client, identified internally by UID."
  uid                                   ; string, e.g. "CL001"
  stream                                ; socket stream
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
  (sasl-state nil :type symbol)           ; nil, :started, :authenticated
  (sasl-buffer "" :type string)          ; partial SASL data
  (monitors '() :type list))              ; MONITOR watch list

(defun next-uid ()
  "Generate the next session UID under the UID lock."
  (bt:with-lock-held (*uid-lock*)
    (incf *uid-counter*)))

(defun make-client-session (stream host)
  "Create a new session for STREAM from HOST."
  (make-session :uid (format nil "CL~36,'0R" (next-uid))
                :stream stream
                :host host))

(defun session-prefix (session)
  "Return the nick!user@host source prefix for SESSION."
  (format nil "~a!~a@~a"
          (or (session-nick session) "*")
          (or (session-user session) "*")
          (or (session-host session) "unknown")))
