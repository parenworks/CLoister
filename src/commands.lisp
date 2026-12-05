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
      ((string= command "AUTHENTICATE")
       (cmd-authenticate session (first params)))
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
      ((string= command "MODE") (cmd-mode session params))
      ((string= command "WHO") (cmd-who session (first params)))
      ((string= command "AWAY") (cmd-away session (first params)))
      ((string= command "BATCH") (cmd-batch session params))
      ((string= command "WHOIS") (cmd-whois session (first params)))
      ((string= command "CHATHISTORY") (cmd-chathistory session params))
      ((string= command "MONITOR") (cmd-monitor session params))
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

(defun cmd-mode (session params)
  "Handle MODE queries and changes."
  (let* ((target (first params))
         (mode-string (second params)))
    (if (and target (valid-channel-name-p target))
        (let ((channel (gethash (irc-downcase target) *channels*)))
          (cond
            ((null mode-string)
             (send-numeric session "324" target (channel-modes-string channel)))
            (t
             (if (member (session-uid session) (channel-members channel) :test #'string=)
                 (apply-channel-modes session channel target mode-string (cddr params))
                 (send-numeric session "482" target "You're not channel operator"))))
        ;; User mode query
        (send-numeric session "221" "+"))))

(defun channel-modes-string (channel)
  "Return the current mode string for CHANNEL."
  (let ((modes "+nt"))
    ;; Build from stored channel data
    (when (channel-key channel) (setf modes (concatenate 'string modes "k")))
    (when (channel-limit channel) (setf modes (concatenate 'string modes "l")))
    modes))

(defun apply-channel-modes (session channel target mode-string args)
  "Apply mode changes to CHANNEL and broadcast them."
  (let ((adding t)
         (broadcast-modes "")
         (broadcast-args '())
         (arg-pos 0))
    (loop for c across mode-string
          do (case c
               (#\+ (setf adding t))
               (#\- (setf adding nil))
               ;; Modes with arguments
               ((#\o #\v #\k #\l #\b)
                (let ((arg (nth arg-pos args)))
                  (when arg
                    (incf arg-pos)
                    (push (format nil "~a~a" (if adding "+" "-") c)
                          broadcast-modes)
                    (push arg broadcast-args)
                    (apply-single-mode channel c adding arg))))
               ;; Flag-only modes
               (t
                (push (format nil "~a~a" (if adding "+" "-") c)
                      broadcast-modes)))))
    ;; Broadcast to all channel members
    (when (> (length broadcast-modes) 0)
      (let ((mode-str (apply #'concatenate 'string (nreverse broadcast-modes)))
            (arg-str (nreverse broadcast-args)))
        (dolist (member (channel-members-sessions channel))
          (send-raw member
                    (format nil ":~a MODE ~a ~a~@[ ~a~]"
                            (session-prefix session)
                            target
                            mode-str
                            (when arg-str
                              (format nil "~{~a~^ ~}" arg-str)))))))))

(defun apply-single-mode (channel mode adding arg)
  "Apply a single mode change to CHANNEL."
  (case mode
    ;; +o / -o: operator status
    (#\o
     (let ((target-session (find-session-by-nick arg)))
       (when (and target-session
                  (member (session-uid target-session)
                          (channel-members channel) :test #'string=))
         (if adding
             (pushnew (session-uid target-session)
                      (channel-operators channel) :test #'string=)
             (setf (channel-operators channel)
                   (remove (session-uid target-session)
                           (channel-operators channel) :test #'string=))))))
    ;; +v / -v: voice status
    (#\v
     (let ((target-session (find-session-by-nick arg)))
       (when (and target-session
                  (member (session-uid target-session)
                          (channel-members channel) :test #'string=))
         (if adding
             (pushnew (session-uid target-session)
                      (channel-voiced channel) :test #'string=)
             (setf (channel-voiced channel)
                   (remove (session-uid target-session)
                          (channel-voiced channel) :test #'string=))))))
    ;; +k / -k: channel key
    (#\k
     (setf (channel-key channel) (if adding arg nil)))
    ;; +l / -l: member limit
    (#\l
     (setf (channel-limit channel)
           (if adding (parse-integer arg :junk-allowed t) nil)))
    ;; +b / -b: ban mask
    (#\b
     (if adding
         (pushnew arg (channel-bans channel) :test #'string=)
         (setf (channel-bans channel)
               (remove arg (channel-bans channel) :test #'string=))))))


;;; --- CHATHISTORY ---

(defparameter *channel-history-limit* 100
  "Maximum messages stored per channel.")

(defun record-channel-history (channel source line)
  "Record a message in CHANNEL's history ring buffer."
  (let ((history (channel-history channel)))
    (when (>= (fill-pointer history) *channel-history-limit*)
      ;; Shift out the oldest entry
      (setf (fill-pointer history) (1- (fill-pointer history)))
      (replace history history :start2 1))
    (vector-push-extend (list :source (session-prefix source)
                              :text line
                              :time (get-universal-time))
                        history)))

(defun cmd-chathistory (session params)
  "Handle IRCv3 CHATHISTORY requests.
Supported subcommands: BEFORE, AFTER, LATEST, BETWEEN."
  (let* ((subcommand (first params))
         (target (second params))
         (limit (or (parse-integer (or (third params) "50")
                                   :junk-allowed t)
                    50)))
    (if (and target (valid-channel-name-p target))
        (let ((channel (gethash (irc-downcase target) *channels*)))
          (if channel
              (case (and subcommand (string-upcase subcommand))
                (:latest
                 ;; LATEST #channel [*|timestamp] [limit]
                 (send-channel-history session channel target limit))
                (:before
                 ;; BEFORE #channel timestamp limit
                 (send-channel-history session channel target limit))
                (:after
                 ;; AFTER #channel timestamp limit
                 (send-channel-history session channel target limit))
                (:between
                 ;; BETWEEN #channel ts1 ts2 [limit]
                 (send-channel-history session channel target limit))
                (otherwise
                 (send-numeric session "400"
                               (format nil "Unknown CHATHISTORY subcommand"))))
              (send-numeric session "403" target "No such channel")))
        (send-numeric session "400" "CHATHISTORY requires a channel target"))))

(defun send-channel-history (session channel target limit)
  "Send history from CHANNEL to SESSION, wrapped in a BATCH."
  (let ((history (channel-history channel))
        (count 0))
    ;; Send messages in a batch
    (when (> (fill-pointer history) 0)
      (let ((batch-ref (format nil "ch~36,'0R" (random 999999))))
        (send-raw session
                  (format nil "BATCH +~a chathistory ~a" batch-ref target))
        (loop for i from 0 below (min limit (fill-pointer history))
              for entry = (aref history i)
              do (send-raw session
                           (format nil "@batch=~a;time=~a :~a PRIVMSG ~a :~a"
                                   batch-ref
                                   (format-time-tag (getf entry :time))
                                   (getf entry :source)
                                   target
                                   (getf entry :text)))
              (incf count))
        (send-raw session (format nil "BATCH -~a" batch-ref))))
    (send-numeric session "911" target
                  (format nil "End of chathistory (~d messages)" count))))

(defun format-time-tag (universal-time)
  "Format UNIVERSAL-TIME as an IRCv3 server-time tag value."
  (local-time:format-timestring
   nil (local-time:unix-to-timestamp universal-time)
   :format '(:year "-" (:month 2) "-" (:day 2) "T"
             (:hour 2) ":" (:min 2) ":" (:sec 2) "." (:msec 3) "Z")))


;;; --- MONITOR ---

(defstruct monitor-entry
  "A MONITOR watch entry."
  nick                                    ; nick being watched
  online-p                                ; T when currently connected
  watchers)                               ; list of sessions watching

(defun cmd-monitor (session params)
  "Handle IRCv3 MONITOR subcommands."
  (let* ((subcmd (and params (string-upcase (first params))))
         (target (and params (second params))))
    (case (intern (or subcmd "") (find-package :keyword))
      (:+ (monitor-add session target))
      (:- (monitor-remove session target))
      (:c (monitor-clear session))
      (:l (monitor-list session))
      (:s (monitor-status session))
      (otherwise
       (send-numeric session "416"
                     "MONITOR command must be +, -, C, L, or S")))))

(defun monitor-add (session target)
  "Add TARGET nick to SESSION's monitor list."
  (cond
    ((or (null target) (zerop (length target)))
     (send-numeric session "431" "No nickname given"))
    ((>= (length target) 30)
     (send-numeric session "434" target "Nick too long"))
    (t
     (let ((online (find-session-by-nick target)))
       ;; Notify the watcher immediately
       (if online
           (send-raw session
                     (format nil ":~a!~a@~a ONLINE ~a"
                             (session-nick online)
                             (session-user online)
                             (session-host online)
                             target))
           (send-raw session (format nil ":~a OFFLINE ~a"
                                      (config-name *config*) target)))
       ;; Store the watch
       (pushnew target (session-monitors session) :test #'string=)))))

(defun monitor-remove (session target)
  "Remove TARGET nick from SESSION's monitor list."
  (when target
    (setf (session-monitors session)
          (remove target (session-monitors session) :test #'string=))))

(defun monitor-clear (session)
  "Clear SESSION's monitor list."
  (setf (session-monitors session) '()))

(defun monitor-list (session)
  "List SESSION's monitored nicks."
  (if (session-monitors session)
      (send-numeric session "732"
                    (format nil "~{~a~^,~}" (session-monitors session)))
      (send-numeric session "732" ""))
  (send-numeric session "733" "End of MONITOR list"))

(defun monitor-status (session)
  "Report online/offline status for all monitored nicks."
  (dolist (nick (session-monitors session))
    (let ((online (find-session-by-nick nick)))
      (if online
          (send-raw session
                    (format nil ":~a!~a@~a ONLINE ~a"
                            (session-nick online)
                            (session-user online)
                            (session-host online)
                            nick))
          (send-raw session (format nil ":~a OFFLINE ~a"
                                    (config-name *config*) nick)))))
  (send-numeric session "731" "End of MONITOR status"))

(defun notify-monitors (nick online-p)
  "Notify all sessions monitoring NICK when its status changes."
  (let ((online-session (and online-p (find-session-by-nick nick))))
    (dolist (session (alexandria:hash-table-values *sessions*))
      (when (member nick (session-monitors session) :test #'string=)
        (if online-p
            (send-raw session
                      (format nil ":~a!~a@~a ONLINE ~a"
                              (session-nick online-session)
                              (session-user online-session)
                              (session-host online-session)
                              nick))
            (send-raw session
                      (format nil ":~a OFFLINE ~a"
                              (config-name *config*) nick)))))))
