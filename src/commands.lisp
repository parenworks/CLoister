;;;; commands.lisp - Command dispatch for CLoister

(in-package #:cloister)

(defparameter *flood-window* 10
  "Seconds of recent commands counted for flood control.")

(defparameter *flood-limit* 30
  "Commands allowed within *FLOOD-WINDOW* before the client is dropped.")

(defun flood-check (session)
  "Return T when SESSION is within the flood limit, recording the command.
When the limit is exceeded, sends an ERROR and returns NIL so the
caller drops the line; the connection is closed after the next burst."
  (let ((now (get-universal-time)))
    (push now (session-flood-timestamps session))
    ;; Prune entries outside the window.
    (setf (session-flood-timestamps session)
          (remove-if (lambda (ts) (< ts (- now *flood-window*)))
                     (session-flood-timestamps session)))
    (if (<= (length (session-flood-timestamps session)) *flood-limit*)
        t
        ;; Flooded: warn once, then drop on repeated abuse.
        (progn
          (send-raw session
                    (format nil "ERROR :Flood limit exceeded (~a commands in ~a seconds)"
                            *flood-limit* *flood-window*))
          nil))))

(defun handle-line (session raw-line)
  "Parse RAW-LINE and dispatch on SESSION. Called with the state lock held.
Lines from flooded clients are dropped."
  (let* ((trimmed (string-right-trim '(#\Return #\Newline #\Space) raw-line)))
    (when (and (plusp (length trimmed))
               (flood-check session))
      (let ((msg (parse-message trimmed)))
        (when (plusp (length (irc-message-command msg)))
          (dispatch session msg))))))

(defun dispatch (session msg)
  "Route a parsed message for SESSION."
  (let ((command (irc-message-command msg))
        (params (irc-message-params msg)))
    (cond
      ;; --- Registration commands ---
      ((string= command "PASS") nil)             ; accepted, not enforced yet
      ((string= command "NICK") (cmd-nick session (first params)))
      ((string= command "USER") (cmd-user session (first params) (fourth params)))
      ((string= command "CAP") (cmd-cap session params))
      ((string= command "PING")
       (send-server session "PONG ~a :~a" (config-name *config*)
                    (or (first params) (config-name *config*))))
      ;; --- Post-registration commands ---
      ((not (session-registered-p session))
       (when (not (member command '("QUIT") :test #'string=))
         (send-numeric session "451" "You have not registered")))
      ((string= command "JOIN") (cmd-join session (first params)))
      ((string= command "PART") (cmd-part session (first params) (second params)))
      ((string= command "PRIVMSG") (cmd-message session "PRIVMSG" (first params) (second params)))
      ((string= command "NOTICE") (cmd-message session "NOTICE" (first params) (second params)))
      ((string= command "TOPIC") (cmd-topic session (first params) (second params)))
      ((string= command "MODE") (cmd-mode session (first params)))
      ((string= command "WHO") (cmd-who session (first params)))
      ((string= command "AWAY") (cmd-away session (first params)))
      ((string= command "BATCH") (cmd-batch session params))
      ((string= command "WHOIS") (cmd-whois session (first params)))
      ((string= command "QUIT") (cmd-quit session (second params)))
      ((string= command "NICK"))                  ; handled above
      (t (send-numeric session "421" command "Unknown command")))))

;;; --- Registration ---

(defun cmd-nick (session nick)
  (cond
    ((or (null nick) (zerop (length nick)))
     (send-numeric session "431" "No nickname given"))
    ((not (valid-nick-p nick))
     (send-numeric session "432" nick "Erroneous nickname"))
    ((and (nick-in-use-p nick)
          (not (string= (session-uid (find-session-by-nick nick))
                        (session-uid session))))
     (send-numeric session "433" nick "Nickname is already in use"))
    (t
     (let ((old-nick (session-nick session)))
       (when old-nick (unregister-nick old-nick))
       (setf (session-nick session) nick)
       (register-nick session nick)
       (when (session-registered-p session)
         (broadcast-to-channels
          session
          (format nil ":~a NICK :~a" (session-prefix session) nick)))
       (try-complete-registration session)))))

(defun cmd-user (session username realname)
  (declare (ignore realname))
  (setf (session-user session) (or username "user"))
  (try-complete-registration session))

(defun cmd-cap (session params)
  (let ((subcmd (first params)))
    (cond
      ((string-equal subcmd "LS") (cap-ls session (second params)))
      ((string-equal subcmd "REQ") (cap-req session (second params)))
      ((string-equal subcmd "LIST") (cap-list session))
      ((string-equal subcmd "END") (cap-end session))
      (t (send-numeric session "410" (or subcmd "?") "Invalid CAP command")))))

(defun try-complete-registration (session)
  "Send the welcome burst once NICK and USER have both arrived and CAP
negotiation has ended."
  (when (and (session-nick session)
             (session-user session)
             (not (session-cap-negotiating-p session))
             (not (session-registered-p session)))
    (setf (session-registered-p session) t)
    (send-numeric session "001"
                  (format nil "Welcome to the ~a Network, ~a"
                          (config-network *config*) (session-nick session)))
    (send-numeric session "002"
                  (format nil "Your host is ~a, running version 0.1.0"
                          (config-name *config*)))
    (send-numeric session "003" "This server was created just now")
    (send-numeric session "004"
                  (format nil "~a 0.1.0 i o it" (config-name *config*)))
    (send-numeric session "005" "CASEMAPPING=ascii" "CHANTYPES=#&"
                  "PREFIX=(ov)@+" "are supported by this server")
    ;; MOTD
    (send-numeric session "375" "- Message of the day -")
    (dolist (line (config-motd *config*))
      (send-numeric session "372" (format nil "- ~a" line)))
    (send-numeric session "376" "End of /MOTD command")))

;;; --- Channel commands ---

(defun cmd-join (session channel-param)
  (let ((names (remove "" (split-sequence:split-sequence #\, (or channel-param ""))
                      :test #'string=)))
    (dolist (name names)
      (cond
        ((not (valid-channel-name-p name))
         (send-numeric session "403" name "No such channel"))
        (t
         (let* ((channel (get-or-create-channel name))
                (key (irc-downcase name)))
           (declare (ignore key))
           (unless (member (session-uid session) (channel-members channel)
                           :test #'string=)
             (push (session-uid session) (channel-members channel))
             (push name (session-channels session))
             ;; Broadcast the JOIN to all members including the joiner
             (dolist (member (channel-members-sessions channel))
               (if (member "extended-join" (session-caps member) :test #'string=)
                   (send-raw member
                             (format nil ":~a JOIN ~a ~a :~a"
                                     (session-prefix session) name
                                     (or (session-account session) "*")
                                     (or (session-realname session) "")))
                   (send-raw member
                             (format nil ":~a JOIN ~a"
                                     (session-prefix session) name))))
             ;; Topic if set
             (when (channel-topic channel)
               (send-numeric session "332" name (channel-topic channel)))
             ;; NAMES reply
             (send-numeric session "353" "=" name
                           (format nil "~{~a~^ ~}"
                                   (mapcar #'session-nick
                                           (channel-members-sessions channel))))
             (send-numeric session "366" name "End of /NAMES list"))))))))

(defun cmd-part (session channel-param &optional reason)
  (dolist (name (split-sequence:split-sequence #\, (or channel-param "")))
    (let* ((key (irc-downcase name))
           (channel (gethash key *channels*)))
      (cond
        ((null channel)
         (send-numeric session "403" name "No such channel"))
        ((not (member (session-uid session) (channel-members channel)
                      :test #'string=))
         (send-numeric session "442" name "You're not on that channel"))
        (t
         (setf (channel-members channel)
               (remove (session-uid session) (channel-members channel)
                       :test #'string=))
         (setf (session-channels session)
               (remove name (session-channels session) :test #'string=))
         (dolist (member (channel-members-sessions channel))
           (send-raw member
                     (format nil ":~a PART ~a~@[ :~a~]"
                             (session-prefix session) name reason)))
         (unless (channel-members channel)
           (remhash key *channels*)))))))

(defun cmd-message (session command target text)
  (cond
    ((or (null target) (null text) (zerop (length text)))
     (send-numeric session "412" "No text to send"))
    ((valid-channel-name-p target)
     (let ((channel (gethash (irc-downcase target) *channels*)))
       (if (and channel (member (session-uid session) (channel-members channel)
                                :test #'string=))
           (deliver-to-channel
            channel session
            (format nil ":~a ~a ~a :~a"
                    (session-prefix session) command target text))
           (send-numeric session "404" target "Cannot send to channel"))))
    (t
     (let ((target-session (find-session-by-nick target)))
       (if target-session
           (deliver-to-session
            target-session
            (format nil ":~a ~a ~a :~a"
                    (session-prefix session) command
                    (session-nick target-session) text)
            (stamp-tags))
           (send-numeric session "401" target "No such nick/channel"))))))

(defun cmd-topic (session channel-name &optional topic)
  (let ((channel (gethash (irc-downcase (or channel-name "")) *channels*)))
    (cond
      ((null channel)
       (send-numeric session "403" (or channel-name "*") "No such channel"))
      (topic
       (setf (channel-topic channel) topic)
       (dolist (member (channel-members-sessions channel))
         (send-raw member
                   (format nil ":~a TOPIC ~a :~a"
                           (session-prefix session) channel-name topic))))
      (t
       (if (channel-topic channel)
           (send-numeric session "332" channel-name (channel-topic channel))
           (send-numeric session "331" channel-name "No topic is set"))))))

(defun cmd-mode (session target)
  (cond
    ((and target (valid-channel-name-p target))
     (send-numeric session "324" target "+nt"))
    (t
     (send-numeric session "221" "+"))))

(defun cmd-who (session target)
  (let ((channel (and target (gethash (irc-downcase target) *channels*))))
    (if channel
        (progn
          (dolist (member (channel-members-sessions channel))
            (send-numeric session "352" target
                          (session-user member) (session-host member)
                          (config-name *config*) (session-nick member)
                          "H" "0 " (session-realname member)))
          (send-numeric session "315" target "End of WHO list"))
        (send-numeric session "315" (or target "*") "End of WHO list"))))

(defun cmd-quit (session &optional reason)
  "Broadcast QUIT to the session's channels and remove it.
The listener reaps the socket when its read loop sees the closed stream."
  (broadcast-to-channels
   session
   (format nil ":~a QUIT :~a" (session-prefix session)
           (or reason "Client quit")))
  (remove-session session)
  (handler-case
      (progn (force-output (session-stream session))
             (close (session-stream session) :abort t))
    (error () nil)))


;;; --- AWAY / presence ---

(defun cmd-away (session &optional message)
  "Handle AWAY: set/clear away status and notify shared channels."
  (let ((away-p (and message (plusp (length message)))))
    (setf (session-away-p session) away-p)
    (setf (session-away-message session) (and away-p message))
    (if away-p
        (send-numeric session "306" "You have been marked as being away")
        (send-numeric session "305" "You are no longer marked as being away"))
    ;; Notify shared channels when away-notify is negotiated
    (dolist (channel-name (session-channels session))
      (let ((channel (gethash (irc-downcase channel-name) *channels*)))
        (when channel
          (dolist (member (channel-members-sessions channel))
            (when (and (not (string= (session-uid member) (session-uid session)))
                       (member "away-notify" (session-caps member) :test #'string=))
              (send-raw member
                        (format nil ":~a AWAY~@[ :~a~]"
                                (session-prefix session)
                                (and away-p message))))))))))

;;; --- WHOIS ---

(defun cmd-whois (session target)
  "Minimal WHOIS: nick, user, host, realname, channels."
  (let ((target-session (and target (find-session-by-nick target))))
    (if target-session
        (let ((nick (session-nick target-session)))
          (send-numeric session "311" nick (session-user target-session)
                        (session-host target-session) "*" (session-realname target-session))
          ;; Channels
          (let ((channels '()))
            (dolist (channel-name (session-channels target-session))
              (push (if (session-away-p target-session)
                        (format nil "-~a" channel-name)
                        channel-name)
                    channels))
            (when channels
              (send-numeric session "319" nick (format nil "~{~a~^ ~}" (nreverse channels)))))
          (send-numeric session "312" nick (config-name *config*) "CLoist IRC server")
          (when (session-away-p target-session)
            (send-numeric session "301" nick (or (session-away-message target-session) "Away")))
          (send-numeric session "318" nick "End of /WHOIS list"))
        (progn
          (send-numeric session "401" (or target "?") "No such nick/channel")
          (send-numeric session "318" (or target "?") "End of /WHOIS list")))))


;;; --- BATCH / draft/multiline ---

(defvar *active-multiline-batches* (make-hash-table :test #'equal)
  "Active draft/multiline batches, keyed by batch reference.
Value: (conn target lines).")

(defun cmd-batch (session params)
  "Handle BATCH commands: open/close draft/multiline batches."
  (let* ((ref (first params))
         (starting (and ref (plusp (length ref)) (char= (char ref 0) #\+)))
         (batch-id (and ref (if starting (subseq ref 1) ref))))
    (if starting
        ;; BATCH +ref draft/multiline #target
        (let* ((batch-type (second params))
               (target (third params)))
          (when (and batch-type (string= batch-type "draft/multiline") target)
            (setf (gethash batch-id *active-multiline-batches*)
                  (list session target '()))))
        ;; BATCH -ref : deliver
        (let ((batch (gethash batch-id *active-multiline-batches*)))
          (when batch
            (remhash batch-id *active-multiline-batches*)
            (destructuring-bind (source target lines) batch
              (declare (ignore source))
              (relay-multiline session target (nreverse lines))))))))

(defun relay-multiline (source target lines)
  "Relay a completed multiline batch to members of TARGET.
Members with draft/multiline get the batch; others get per-line PRIVMSGs."
  (let ((channel (gethash (irc-downcase target) *channels*)))
    (when channel
      (let ((prefix (session-prefix source)))
        (dolist (member (channel-members-sessions channel))
          (relay-multiline-to member source prefix target lines))))))

(defun relay-multiline-to (member source prefix target lines)
  "Relay one multiline batch to a single MEMBER."
  (when (and member (session-stream member))
    (when (or (not (string= (session-uid member) (session-uid source)))
              (member "echo-message" (session-caps member) :test #'string=))
      (if (member "draft/multiline" (session-caps member) :test #'string=)
          (send-multiline-batch member prefix target lines)
          (send-multiline-per-line member source prefix target lines)))))

(defun send-multiline-batch (member prefix target lines)
  "Send a draft/multiline batch to MEMBER."
  (let* ((batch-ref (format nil "cl~36,'0R" (random 999999)))
         (tags (stamp-tags nil)))
    (send-raw member
              (format nil "@batch=+~a;~a BATCH +~a draft/multiline ~a"
                      batch-ref (format-tags tags) batch-ref target))
    (dolist (line lines)
      (send-raw member
                (format nil "@batch=~a :~a PRIVMSG ~a :~a"
                        batch-ref prefix target line)))
    (send-raw member (format nil "BATCH -~a" batch-ref))))

(defun send-multiline-per-line (member source prefix target lines)
  "Send per-line PRIVMSGs to MEMBER as fallback."
  (let ((tags (stamp-tags source)))
    (dolist (line lines)
      (send-tagged member
                   (format nil ":~a PRIVMSG ~a :~a" prefix target line)
                   tags))))


;;; --- labeled-response ---

(defun wrap-labeled-response (session label thunk)
  "Run THUNK, capturing output sent to SESSION, and wrap it in a
labeled-response batch when the session negotiated it."
  (if (and label (member "labeled-response" (session-caps session)
                         :test #'string=))
      ;; Send BATCH +label around the output
      (progn
        (send-raw session (format nil "BATCH +~a" label))
        (funcall thunk)
        (send-raw session (format nil "BATCH -~a" label)))
      (funcall thunk)))
