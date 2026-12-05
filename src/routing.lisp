;;;; routing.lisp - Message delivery and IRCv3 tag stamping for CLoister

(in-package #:cloister)

(defun send-raw (session line)
  "Write LINE to SESSION's socket, CRLF-terminated, under the session's
write lock. Dead streams are ignored (the reader thread will reap them)."
  (when (and session (session-stream session))
    (bt:with-lock-held ((session-write-lock session))
      (handler-case
          (let ((stream (session-stream session)))
            (write-line line stream)
            (force-output stream))
        (error () nil)))))

(defun server-line (format-string &rest args)
  "Build a line sourced from the server."
  (format nil ":~a ~a" (config-name *config*)
          (apply #'format nil format-string args)))

(defun send-server (session format-string &rest args)
  "Send a line from the server to SESSION."
  (send-raw session (apply #'server-line format-string args)))

(defun send-numeric (session code &rest params)
  "Send a numeric reply to SESSION. CODE like \"001\"."
  (send-raw session
            (format nil ":~a ~a ~a~{ ~a~}"
                    (config-name *config*) code
                    (or (session-nick session) "*") params)))

(defun new-msgid ()
  "Generate a fresh msgid tag value."
  (string-downcase
   (ironclad:byte-array-to-hex-string (ironclad:random-data 16))))

(defun server-time-string ()
  "Current time as an IRCv3 server-time tag value."
  (local-time:format-timestring
   nil (local-time:now)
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

(defun tags-prefix (tags)
  "Render TAGS as an @-prefixed string, or empty when NIL."
  (if tags
      (format nil "@~a " (format-tags tags))
      ""))

(defun supports-tags-p (session)
  "Session negotiated message-tags or server-time."
  (intersection '("message-tags" "server-time")
                (session-caps session) :test #'string=))

(defun send-tagged (session line &optional tags)
  "Send LINE to SESSION, prepending TAGS when the session negotiated
message-tags. Tags are only useful to capable clients."
  (send-raw session
            (if (and tags (supports-tags-p session))
                (concatenate 'string (tags-prefix tags) line)
                line)))

(defun send-from (source-session line &optional tags)
  "Send LINE sourced from SOURCE-SESSION's prefix, without tags
handling - the caller composes delivery per recipient."
  (declare (ignore tags))
  line)

(defun deliver-to-channel (channel source line)
  "Fan LINE out to every member of CHANNEL except SOURCE, stamping
fresh msgid/time tags per recipient. SOURCE's own copy is delivered
only when it negotiated echo-message. Messages are recorded to
channel history for CHATHISTORY replay."
  (record-channel-history channel source line)
  (let ((tags (stamp-tags source)))
    (dolist (member (channel-members-sessions channel))
      (when (and member (session-stream member))
        (when (or (not (string= (session-uid member) (session-uid source)))
                  (member "echo-message" (session-caps member)
                          :test #'string=))
          (send-tagged member line tags))))))

(defun deliver-to-session (target line &optional tags)
  "Send LINE to TARGET session with explicit optional TAGS."
  (send-tagged target line tags))

(defun broadcast-to-channels (session line)
  "Send LINE to every member of every channel SESSION is in."
  (dolist (channel-name (session-channels session))
    (let ((channel (gethash (irc-downcase channel-name) *channels*)))
      (when channel
        (dolist (member (channel-members-sessions channel))
          (send-raw member line))))))
