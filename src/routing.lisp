;;;; routing.lisp - Message delivery and IRCv3 tag stamping for CLoister

(in-package #:cloister)

(defun send-raw (session line)
  "Write LINE to SESSION's socket, CRLF-terminated, under the session's
write lock. Dead streams are ignored (the reader thread will reap them)."
  (when (and session (session-stream session))
    (bt:with-lock-held ((session-write-lock session))
      (handler-case
          (write-client-line session line)
        (error () nil)))))

(defun server-line (format-string &rest args)
  "Build a line sourced from the server."
  (format nil ":~a ~a" (config-name *config*)
          (apply #'format nil format-string args)))

(defun send-server (session format-string &rest args)
  "Send a line from the server to SESSION."
  (send-raw session (apply #'server-line format-string args)))

(defun format-params (params)
  "Join PARAMS for the wire. The last is always sent as a trailing
parameter, so it may be empty, contain spaces or start with a colon."
  (format nil "~{~a ~}:~a" (butlast params) (car (last params))))

(defun send-numeric (session code &rest params)
  "Send a numeric reply to SESSION. CODE like \"001\"."
  (send-raw session
            (format nil ":~a ~a ~a ~a"
                    (config-name *config*) code
                    (or (session-nick session) "*") (format-params params))))

(defun send-fail (session command code &rest params)
  "Send an IRCv3 standard-replies FAIL."
  (send-raw session (format nil "FAIL ~a ~a ~a" command code (format-params params))))

(defun has-cap-p (session cap)
  (and (member cap (session-caps session) :test #'string=) t))

(defun new-msgid ()
  "Generate a fresh msgid tag value."
  (string-downcase
   (ironclad:byte-array-to-hex-string (ironclad:random-data 16))))

(defun server-time-string ()
  "Current UTC time as an IRCv3 server-time tag value. Fixed width, so
these strings also sort chronologically."
  (local-time:format-timestring
   nil (local-time:now)
   :timezone local-time:+utc-zone+
   :format '(:year "-" (:month 2) "-" (:day 2) "T"
             (:hour 2) ":" (:min 2) ":" (:sec 2) "." (:msec 3) "Z")))

(defun stamp-tags (session &optional extra)
  "Return a tags alist with fresh msgid, time, and account when
the source SESSION has one, plus EXTRA."
  `(("msgid" . ,(new-msgid))
    ("time" . ,(server-time-string))
    ,@(when (and session (session-account session))
        `(("account" . ,(session-account session))))
    ,@extra))

(defun tags-for (session tags)
  "Return the subset of TAGS that SESSION negotiated."
  (remove-if-not
   (lambda (tag)
     (let ((name (car tag)))
       (cond ((string= name "time")
              (or (has-cap-p session "server-time") (has-cap-p session "message-tags")))
             ((string= name "account") (has-cap-p session "account-tag"))
             ((string= name "batch") (has-cap-p session "batch"))
             (t (has-cap-p session "message-tags")))))
   tags))

(defun send-tagged (session line &optional tags)
  "Send LINE to SESSION with those of TAGS it can understand."
  (let ((tags (tags-for session tags)))
    (send-raw session (if tags
                          (format nil "@~a ~a" (format-tags tags) line)
                          line))))

(defun recipients (source target)
  "Sessions that should receive a message from SOURCE to TARGET, a channel
or session. SOURCE is included only when it negotiated echo-message."
  (let ((others (remove source (if (channel-p target)
                                   (channel-members-sessions target)
                                   (list target)))))
    (if (has-cap-p source "echo-message") (cons source others) others)))

(defun peers (session)
  "Every other session sharing a channel with SESSION, each once."
  (let ((found '()))
    (dolist (name (session-channels session) (remove session found))
      (let ((channel (find-channel name)))
        (when channel
          (dolist (member (channel-members-sessions channel))
            (pushnew member found)))))))

(defun broadcast-to-peers (session line &optional cap)
  "Send LINE once to everyone sharing a channel with SESSION, limited to
those who negotiated CAP when given."
  (dolist (peer (peers session))
    (when (or (null cap) (has-cap-p peer cap))
      (send-raw peer line))))
