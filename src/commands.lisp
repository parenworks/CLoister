;;;; commands.lisp - Command dispatch for CLoister

(in-package #:cloister)

(defparameter *flood-window* 10
  "Seconds of recent commands counted for flood control.")

(defparameter *flood-limit* 30
  "Commands allowed within *FLOOD-WINDOW* before the client is dropped.")

(defun flood-check (session)
  "Return T when SESSION is within the flood limit, recording the command.
When the limit is exceeded, sends an ERROR and returns NIL so the
caller drops the line. Clients that keep going are disconnected."
  (let ((now (get-universal-time)))
    (push now (session-flood-timestamps session))
    ;; Prune entries outside the window.
    (setf (session-flood-timestamps session)
          (remove-if (lambda (ts) (< ts (- now *flood-window*)))
                     (session-flood-timestamps session)))
    (let ((count (length (session-flood-timestamps session))))
      (cond
        ((<= count *flood-limit*) t)
        ((> count (* 4 *flood-limit*)) (expel session "Excess flood") nil)
        (t (send-raw session
                     (format nil "ERROR :Flood limit exceeded (~a commands in ~a seconds)"
                             *flood-limit* *flood-window*))
           nil)))))

(defun handle-line (session raw-line)
  "Parse RAW-LINE and dispatch on SESSION. Called with the state lock held.
Lines from flooded clients are dropped."
  (let* ((trimmed (string-right-trim '(#\Return #\Newline) raw-line)))
    (when (and (plusp (length trimmed))
               (flood-check session))
      (let ((msg (parse-message trimmed)))
        (when (plusp (length (irc-message-command msg)))
          (dispatch session msg))))))

(defun dispatch (session msg)
  "Route a parsed message for SESSION."
  (let ((command (irc-message-command msg))
        (params (irc-message-params msg))
        (tags (irc-message-tags msg)))
    (flet ((command-p (&rest names) (member command names :test #'string=)))
      (cond
        ;; --- Allowed before registration ---
        ((command-p "PASS") (cmd-pass session (first params)))
        ((command-p "NICK") (cmd-nick session (first params)))
        ((command-p "USER") (cmd-user session (first params) (fourth params)))
        ((command-p "CAP") (cmd-cap session params))
        ((command-p "AUTHENTICATE") (cmd-authenticate session (first params)))
        ((command-p "PING")
         (send-server session "PONG ~a :~a" (config-name *config*)
                      (or (first params) (config-name *config*))))
        ((command-p "PONG") nil)
        ((command-p "QUIT") (cmd-quit session (first params)))
        ((not (session-registered-p session))
         (send-numeric session "451" "You have not registered"))
        ;; --- Post-registration commands ---
        ((command-p "JOIN") (cmd-join session (first params) (second params)))
        ((command-p "PART") (cmd-part session (first params) (second params)))
        ((command-p "PRIVMSG" "NOTICE")
         (cmd-message session command (first params) (second params) tags))
        ((command-p "TOPIC") (cmd-topic session (first params) (second params)))
        ((command-p "MODE") (cmd-mode session params))
        ((command-p "KICK")
         (cmd-kick session (first params) (second params) (third params)))
        ((command-p "KILL") (cmd-kill session (first params) (second params)))
        ((command-p "KLINE") (cmd-kline session (first params) (second params)))
        ((command-p "UNKLINE") (cmd-unkline session (first params)))
        ((command-p "NAMES") (cmd-names session (first params)))
        ((command-p "WHO") (cmd-who session (first params)))
        ((command-p "WHOIS") (cmd-whois session (car (last params))))
        ((command-p "AWAY") (cmd-away session (first params)))
        ((command-p "BATCH") (cmd-batch session params))
        ((command-p "CHATHISTORY") (cmd-chathistory session params))
        ((command-p "MONITOR") (cmd-monitor session params))
        (t (send-numeric session "421" command "Unknown command"))))))

;;; --- Registration ---

(defun cmd-nick (session nick)
  (cond
    ((or (null nick) (zerop (length nick)))
     (send-numeric session "431" "No nickname given"))
    ((not (valid-nick-p nick))
     (send-numeric session "432" nick "Erroneous nickname"))
    ((and (nick-in-use-p nick)
          (not (eq (find-session-by-nick nick) session)))
     (send-numeric session "433" nick "Nickname is already in use"))
    (t
     (let ((old-nick (session-nick session))
           (old-prefix (session-prefix session)))
       (when old-nick (unregister-nick old-nick))
       (setf (session-nick session) nick)
       (register-nick session nick)
       (cond
         ((not (session-registered-p session))
          (try-complete-registration session))
         ((string/= old-nick nick)
          (let ((line (format nil ":~a NICK :~a" old-prefix nick)))
            (send-raw session line)
            (broadcast-to-peers session line))
          (unless (nick= old-nick nick)
            (notify-monitors old-nick)
            (notify-monitors nick))))))))

(defun cmd-user (session username realname)
  (cond
    ((session-registered-p session)
     (send-numeric session "462" "You may not reregister"))
    (t
     (setf (session-user session) (or username "user")
           (session-realname session) (or realname username "user"))
     (try-complete-registration session))))

(defun cmd-cap (session params)
  (let ((subcmd (or (first params) "")))
    (cond
      ((string-equal subcmd "LS") (cap-ls session (second params)))
      ((string-equal subcmd "REQ") (cap-req session (second params)))
      ((string-equal subcmd "LIST") (cap-list session))
      ((string-equal subcmd "END") (cap-end session))
      (t (send-numeric session "410" subcmd "Invalid CAP command")))))

(defun try-complete-registration (session)
  "Welcome SESSION once NICK and USER have both arrived and CAP
negotiation has ended, provided it has logged in if it must."
  (when (and (session-nick session)
             (session-user session)
             (not (session-cap-negotiating-p session))
             (not (session-registered-p session)))
    (cond
      ((and *login-required* (not (session-account session)))
       (send-fail session "*" "ACCOUNT_REQUIRED" "You must log in to use this server")
       (expel session "You must log in to use this server"))
      (t (welcome session)))))

(defun welcome (session)
  "Complete SESSION's registration and send the welcome burst."
  (setf (session-registered-p session) t)
  (send-numeric session "001"
                (format nil "Welcome to the ~a Network, ~a"
                        (config-network *config*) (session-nick session)))
  (send-numeric session "002"
                (format nil "Your host is ~a, running version 0.1.0"
                        (config-name *config*)))
  (send-numeric session "003" "This server was created just now")
  (send-numeric session "004" (config-name *config*) "0.1.0" "i" "bklntov")
  (send-numeric session "005" "CASEMAPPING=ascii" "CHANTYPES=#&"
                "PREFIX=(ov)@+" "CHANMODES=b,k,l,nt" "NICKLEN=30" "CHANNELLEN=50"
                (format nil "NETWORK=~a" (config-network *config*))
                (format nil "MONITOR=~d" *monitor-limit*)
                (format nil "CHATHISTORY=~d" *channel-history-limit*)
                "are supported by this server")
  ;; MOTD
  (send-numeric session "375" "- Message of the day -")
  (dolist (line (config-motd *config*))
    (send-numeric session "372" (format nil "- ~a" line)))
  (send-numeric session "376" "End of /MOTD command")
  (notify-monitors (session-nick session)))

(defun disconnect (session reason)
  "Say goodbye for SESSION and forget it. Caller holds the state lock."
  (broadcast-to-peers session (format nil ":~a QUIT :~a" (session-prefix session) reason))
  (remove-session session)
  (when (session-registered-p session)
    (notify-monitors (session-nick session))))

(defun expel (session reason &optional (parting reason))
  "Disconnect SESSION, telling others REASON and it PARTING."
  (disconnect session reason)
  (send-raw session (format nil "ERROR :~a" parting))
  (close-when-sent session))

(defun cmd-quit (session &optional reason)
  "Disconnect at the client's request."
  (expel session (format nil "Quit: ~a" (or reason "Client quit")) "Closing connection"))

;;; --- Server administration ---

(defun check-admin (session)
  (or (admin-p session)
      (progn (send-numeric session "481" "Permission denied: you're not an administrator")
             nil)))

(defun server-notice (session format-string &rest args)
  (send-server session "NOTICE ~a :~a" (session-nick session)
               (apply #'format nil format-string args)))

(defun cmd-kill (session nick &optional reason)
  "Let an administrator disconnect NICK."
  (when (check-admin session)
    (let ((target (and nick (find-session-by-nick nick))))
      (cond
        ((null target) (send-numeric session "401" (or nick "*") "No such nick/channel"))
        (t (log-event "~a killed ~a: ~a" (session-account session)
                      (session-prefix target) (or reason "no reason given"))
           (expel target (format nil "Killed by ~a~@[: ~a~]" (session-nick session) reason)))))))

(defun cmd-kline (session mask &optional reason)
  "Let an administrator ban addresses matching MASK, or list the bans."
  (when (check-admin session)
    (setf mask (address-mask mask))
    (cond
      ((null mask)
       (server-notice session "Banned addresses: ~:[none~;~:*~{~a~^, ~}~]" *server-bans*))
      ((mask-match-p mask (session-host session))
       (server-notice session "~a would ban you too, so it was not added" mask))
      (t (pushnew mask *server-bans* :test #'string=)
         (save-server-bans)
         (log-event "~a banned ~a: ~a" (session-account session) mask
                    (or reason "no reason given"))
         (server-notice session "Banned ~a" mask)
         (dolist (target (alexandria:hash-table-values *sessions*))
           (when (mask-match-p mask (session-host target))
             (expel target (format nil "Banned~@[: ~a~]" reason))))))))

(defun cmd-unkline (session mask)
  (when (check-admin session)
    (setf mask (address-mask mask))
    (cond
      ((member mask *server-bans* :test #'equal)
       (setf *server-bans* (remove mask *server-bans* :test #'string=))
       (save-server-bans)
       (log-event "~a unbanned ~a" (session-account session) mask)
       (server-notice session "Unbanned ~a" mask))
      (t (server-notice session "~a is not banned" (or mask "*"))))))

;;; --- Channel commands ---

(defun mask-match-p (mask text)
  "Match TEXT against an IRC MASK with * and ? wildcards, ignoring case."
  (let ((mask (irc-downcase mask)) (text (irc-downcase text))
        (m 0) (i 0) (star nil) (resume 0))
    (loop while (< i (length text))
          do (cond
               ((and (< m (length mask)) (char= (char mask m) #\*))
                (setf star m resume i)
                (incf m))
               ((and (< m (length mask))
                     (or (char= (char mask m) #\?)
                         (char= (char mask m) (char text i))))
                (incf m) (incf i))
               (star (setf m (1+ star) i (incf resume)))
               (t (return-from mask-match-p nil))))
    (every (lambda (c) (char= c #\*)) (subseq mask m))))

(defparameter *max-channels* 50
  "Channels one client may be in.")

(defun join-refusal (session channel key)
  "Return the numeric and text refusing SESSION entry to CHANNEL, or NIL."
  (cond
    ((>= (length (session-channels session)) *max-channels*)
     '("405" "You have joined too many channels"))
    ((some (lambda (mask) (mask-match-p mask (session-prefix session)))
           (channel-bans channel))
     '("474" "Cannot join channel (+b)"))
    ((and (channel-key channel) (not (equal key (channel-key channel))))
     '("475" "Cannot join channel (+k)"))
    ((and (channel-limit channel)
          (>= (length (channel-members channel)) (channel-limit channel)))
     '("471" "Cannot join channel (+l)"))))

(defun member-sigils (channel member all-p)
  "MEMBER's status prefix in CHANNEL: the highest, or every one when ALL-P."
  (let ((sigils (format nil "~:[~;@~]~:[~;+~]"
                        (channel-operator-p channel member)
                        (channel-voiced-p channel member))))
    (if (or all-p (zerop (length sigils))) sigils (subseq sigils 0 1))))

(defun send-names (session channel)
  "Send NAMES for CHANNEL, split so no line grows too long."
  (let ((names (mapcar (lambda (member)
                         (concatenate 'string
                                      (member-sigils channel member
                                                     (has-cap-p session "multi-prefix"))
                                      (session-nick member)))
                       (channel-members-sessions channel))))
    (loop while names
          do (send-numeric session "353" "=" (channel-name channel)
                           (format nil "~{~a~^ ~}"
                                   (loop repeat 12 while names collect (pop names)))))
    (send-numeric session "366" (channel-name channel) "End of /NAMES list")))

(defun cmd-names (session name)
  (let ((channel (find-channel name)))
    (if channel
        (send-names session channel)
        (send-numeric session "366" (or name "*") "End of /NAMES list"))))

(defun join-channel (session channel)
  "Add SESSION to CHANNEL and announce it. The first member becomes operator."
  (let ((name (channel-name channel)))
    (unless (channel-members channel)
      (push (session-uid session) (channel-operators channel)))
    (push (session-uid session) (channel-members channel))
    (push name (session-channels session))
    (dolist (member (channel-members-sessions channel))
      (send-raw member
                (if (has-cap-p member "extended-join")
                    (format nil ":~a JOIN ~a ~a :~a" (session-prefix session) name
                            (or (session-account session) "*")
                            (session-realname session))
                    (format nil ":~a JOIN ~a" (session-prefix session) name))))
    (when (channel-topic channel)
      (send-numeric session "332" name (channel-topic channel)))
    (send-names session channel)))

(defun cmd-join (session channel-param &optional key-param)
  (let ((names (remove "" (split-sequence:split-sequence #\, (or channel-param ""))
                       :test #'string=))
        (keys (split-sequence:split-sequence #\, (or key-param ""))))
    (unless names
      (send-numeric session "461" "JOIN" "Not enough parameters"))
    (dolist (name names)
      (let ((key (pop keys)))
        (if (not (valid-channel-name-p name))
            (send-numeric session "403" name "No such channel")
            (let* ((channel (or (find-channel name) (make-channel :name name)))
                   (refusal (join-refusal session channel key)))
              (cond
                ((channel-member-p channel session))
                (refusal
                 (send-numeric session (first refusal) name (second refusal)))
                (t (join-channel session (get-or-create-channel name))))))))))

(defun cmd-part (session channel-param &optional reason)
  (dolist (name (split-sequence:split-sequence #\, (or channel-param "")))
    (let ((channel (find-channel name)))
      (cond
        ((null channel)
         (send-numeric session "403" name "No such channel"))
        ((not (channel-member-p channel session))
         (send-numeric session "442" name "You're not on that channel"))
        (t
         (let ((line (format nil ":~a PART ~a~@[ :~a~]"
                             (session-prefix session) (channel-name channel) reason)))
           (dolist (member (channel-members-sessions channel))
             (send-raw member line)))
         (leave-channel session channel))))))

(defun cmd-kick (session name nicks &optional reason)
  "Let a channel operator remove people from a channel."
  (let ((channel (find-channel name)))
    (cond
      ((null channel) (send-numeric session "403" (or name "*") "No such channel"))
      ((not (channel-member-p channel session))
       (send-numeric session "442" name "You're not on that channel"))
      ((not (channel-operator-p channel session))
       (send-numeric session "482" name "You're not channel operator"))
      (t (dolist (nick (split-sequence:split-sequence #\, (or nicks "")))
           (let ((target (find-session-by-nick nick)))
             (if (and target (channel-member-p channel target))
                 (let ((line (format nil ":~a KICK ~a ~a :~a" (session-prefix session)
                                     (channel-name channel) (session-nick target)
                                     (or reason (session-nick session)))))
                   (dolist (member (channel-members-sessions channel))
                     (send-raw member line))
                   (leave-channel target channel))
                 (send-numeric session "441" nick name "They aren't on that channel"))))))))

(defun find-message-target (session name)
  "Return the channel or session SESSION may message as NAME. Otherwise
explain why not and return NIL."
  (if (valid-channel-name-p name)
      (let ((channel (find-channel name)))
        (if (and channel (channel-member-p channel session))
            channel
            (progn (send-numeric session "404" name "Cannot send to channel") nil)))
      (or (online-session name)
          (progn (send-numeric session "401" name "No such nick/channel") nil))))

(defun target-name (target)
  (if (channel-p target) (channel-name target) (session-nick target)))

(defun client-tags (tags)
  "The client-only tags, which are passed on to recipients unchanged."
  (remove-if-not (lambda (tag) (alexandria:starts-with #\+ (car tag))) tags))

(defun cmd-message (session command name text &optional tags)
  "Deliver PRIVMSG or NOTICE."
  (cond
    ((and name (collect-multiline session command tags text)))
    ((or (null name) (null text) (zerop (length text)))
     (send-numeric session "412" "No text to send"))
    (t
     (let ((target (find-message-target session name)))
       (when target
         (let ((line (format nil ":~a ~a ~a :~a" (session-prefix session) command
                             (target-name target) text))
               (tags (stamp-tags session (client-tags tags))))
           (dolist (recipient (recipients session target))
             (send-tagged recipient line tags))
           (cond
             ((channel-p target) (record-channel-history target line tags))
             ((and (session-away-p target) (string= command "PRIVMSG"))
              (send-numeric session "301" (session-nick target)
                            (session-away-message target))))))))))

(defun cmd-topic (session name &optional topic)
  (let ((channel (find-channel name)))
    (cond
      ((null channel)
       (send-numeric session "403" (or name "*") "No such channel"))
      ((null topic)
       (if (channel-topic channel)
           (send-numeric session "332" (channel-name channel)
                         (channel-topic channel))
           (send-numeric session "331" (channel-name channel) "No topic is set")))
      ((not (channel-member-p channel session))
       (send-numeric session "442" name "You're not on that channel"))
      ((not (channel-operator-p channel session))
       (send-numeric session "482" name "You're not channel operator"))
      (t
       (setf (channel-topic channel) (and (plusp (length topic)) topic))
       (dolist (member (channel-members-sessions channel))
         (send-raw member (format nil ":~a TOPIC ~a :~a" (session-prefix session)
                                  (channel-name channel) topic)))))))

;;; --- MODE ---

(defparameter *max-channel-bans* 100)

(defun cmd-mode (session params)
  "Handle MODE queries and changes."
  (destructuring-bind (&optional name modes &rest args) params
    (let ((channel (find-channel name)))
      (cond
        ((not (valid-channel-name-p (or name "")))
         (send-numeric session "221" "+"))
        ((null channel)
         (send-numeric session "403" name "No such channel"))
        ((null modes)
         (apply #'send-numeric session "324" (channel-name channel)
                (channel-modes channel (channel-member-p channel session))))
        ((and (null args) (string= (string-left-trim "+" modes) "b"))
         (dolist (mask (channel-bans channel))
           (send-numeric session "367" (channel-name channel) mask))
         (send-numeric session "368" (channel-name channel) "End of channel ban list"))
        ((not (channel-operator-p channel session))
         (send-numeric session "482" name "You're not channel operator"))
        (t (apply-channel-modes session channel modes args))))))

(defun channel-modes (channel show-key-p)
  "CHANNEL's current modes and their arguments, as a list."
  (let ((key (channel-key channel)) (limit (channel-limit channel)))
    `(,(format nil "+nt~:[~;k~]~:[~;l~]" key limit)
      ,@(when key (list (if show-key-p key "*")))
      ,@(when limit (list limit)))))

(defun apply-channel-modes (session channel mode-string args)
  "Apply mode changes to CHANNEL and broadcast those that took effect."
  (let ((adding t) (sign nil) (changes '()) (change-args '()))
    (loop for mode across mode-string
          do (case mode
               (#\+ (setf adding t))
               (#\- (setf adding nil))
               ((#\n #\t))                    ; always set
               ((#\o #\v #\b #\k #\l)
                (let ((arg (unless (and (char= mode #\l) (not adding)) (pop args))))
                  (when (apply-single-mode session channel mode adding arg)
                    (unless (eql sign (if adding #\+ #\-))
                      (push (setf sign (if adding #\+ #\-)) changes))
                    (push mode changes)
                    (when arg (push arg change-args)))))
               (t (send-numeric session "472" mode "is unknown mode char to me"))))
    (when changes
      (let ((line (format nil ":~a MODE ~a ~a~{ ~a~}"
                          (session-prefix session) (channel-name channel)
                          (coerce (nreverse changes) 'string) (nreverse change-args))))
        (dolist (member (channel-members-sessions channel))
          (send-raw member line))))))

(defun apply-single-mode (session channel mode adding arg)
  "Apply one mode change to CHANNEL. Returns true when it took effect."
  (flet ((toggle (item list) (if adding
                                 (adjoin item list :test #'string=)
                                 (remove item list :test #'string=))))
    (case mode
      ((#\o #\v)
       (let ((target (and arg (online-session arg))))
         (cond
           ((null target)
            (send-numeric session "401" (or arg "*") "No such nick/channel") nil)
           ((not (channel-member-p channel target))
            (send-numeric session "441" arg (channel-name channel)
                          "They aren't on that channel")
            nil)
           ((char= mode #\o)
            (setf (channel-operators channel)
                  (toggle (session-uid target) (channel-operators channel)))
            t)
           (t (setf (channel-voiced channel)
                    (toggle (session-uid target) (channel-voiced channel)))
              t))))
      (#\k (when (or arg (not adding))
             (setf (channel-key channel) (and adding arg))
             t))
      (#\l (let ((limit (and adding (parse-integer (or arg "") :junk-allowed t))))
             (when (or (not adding) (and limit (plusp limit)))
               (setf (channel-limit channel) limit)
               t)))
      (#\b (when arg
             (cond
               ((and adding (>= (length (channel-bans channel)) *max-channel-bans*))
                (send-numeric session "478" (channel-name channel) "b"
                              "Channel ban list is full")
                nil)
               (t (setf (channel-bans channel) (toggle arg (channel-bans channel)))
                  t)))))))

;;; --- WHO / WHOIS ---

(defun send-who-reply (session channel-name member sigils)
  (send-numeric session "352" channel-name
                (session-user member) (session-host member)
                (config-name *config*) (session-nick member)
                (format nil "~:[H~;G~]~a" (session-away-p member) sigils)
                (format nil "0 ~a" (session-realname member))))

(defun cmd-who (session target)
  (let ((channel (find-channel target))
        (user (and target (online-session target))))
    (cond
      (channel
       (dolist (member (channel-members-sessions channel))
         (send-who-reply session (channel-name channel) member
                         (member-sigils channel member (has-cap-p session "multi-prefix")))))
      (user (send-who-reply session "*" user "")))
    (send-numeric session "315" (or target "*") "End of WHO list")))

(defun cmd-whois (session name)
  "WHOIS: nick, user, host, realname, channels, account and away status."
  (let ((target (and name (online-session name))))
    (if (null target)
        (send-numeric session "401" (or name "*") "No such nick/channel")
        (let ((nick (session-nick target)))
          (send-numeric session "311" nick (session-user target) (session-host target)
                        "*" (session-realname target))
          (when (session-channels target)
            (send-numeric session "319" nick
                          (format nil "~{~a~^ ~}"
                                  (mapcar (lambda (channel-name)
                                            (concatenate
                                             'string
                                             (member-sigils (find-channel channel-name)
                                                            target nil)
                                             channel-name))
                                          (session-channels target)))))
          (send-numeric session "312" nick (config-name *config*) "CLoister IRC server")
          (when (admin-p target)
            (send-numeric session "313" nick "is a server administrator"))
          (when (session-account target)
            (send-numeric session "330" nick (session-account target) "is logged in as"))
          (when (session-away-p target)
            (send-numeric session "301" nick
                          (session-away-message target)))))
    (send-numeric session "318" (or name "*") "End of /WHOIS list")))

;;; --- AWAY ---

(defun cmd-away (session &optional message)
  "Set or clear away status and tell channel members who want to know."
  (let ((message (and message (plusp (length message)) message)))
    (setf (session-away-p session) (and message t)
          (session-away-message session) message)
    (if message
        (send-numeric session "306" "You have been marked as being away")
        (send-numeric session "305" "You are no longer marked as being away"))
    (broadcast-to-peers session
                        (format nil ":~a AWAY~@[ :~a~]" (session-prefix session) message)
                        "away-notify")))
