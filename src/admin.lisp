;;;; admin.lisp - Server administration, shared by IRC commands and the web panel
;;;;
;;;; Operations take BY, the name of whoever asked, for the log. They return
;;;; NIL when done, or a sentence saying why not.

(in-package #:cloister)

;;; --- People ---

(defun kill-session (session by &optional reason)
  "Disconnect SESSION. Caller holds the state lock."
  (cond
    ((not (and session (gethash (session-uid session) *sessions*)))
     "That person has already left.")
    (t (log-event "~a disconnected ~a~@[: ~a~]" by (session-prefix session) reason)
       (expel session (format nil "Killed by ~a~@[: ~a~]" by reason))
       nil)))

;;; --- Server bans ---

(defun ban-problem (mask)
  "Why MASK can't be banned, or NIL. Caller holds the state lock."
  (let ((admin (find-if (lambda (session)
                          (and (admin-p session)
                               (mask-match-p mask (session-host session))))
                        (alexandria:hash-table-values *sessions*))))
    (cond
      ((or (zerop (length mask)) (> (length mask) 50)
           (notevery (lambda (c) (find c "0123456789.*?")) mask))
       "Enter an address, using * and ? as wildcards, such as 203.0.113.*")
      (admin (format nil "Banning ~a would also ban ~a, an administrator." mask
                     (session-nick admin)))
      ((some (lambda (address) (mask-match-p mask address)) *trusted-addresses*)
       (format nil "Banning ~a would also ban this server itself." mask)))))

(defun ban-address (mask by &optional reason)
  "Ban addresses matching MASK and disconnect anyone using one.
Caller holds the state lock."
  (or (ban-problem mask)
      (progn
        (update-server-bans (adjoin mask *server-bans* :test #'string=))
        (log-event "~a banned ~a~@[: ~a~]" by mask reason)
        (dolist (session (alexandria:hash-table-values *sessions*))
          (when (mask-match-p mask (session-host session))
            (expel session (format nil "Banned~@[: ~a~]" reason))))
        nil)))

(defun unban-address (mask by)
  "Caller holds the state lock."
  (cond
    ((member mask *server-bans* :test #'equal)
     (update-server-bans (remove mask *server-bans* :test #'string=))
     (log-event "~a unbanned ~a" by mask)
     nil)
    (t (format nil "~a is not banned." (or mask "That")))))

;;; --- Accounts ---

(defparameter *min-password-length* 8)

(defun sign-out-account (name)
  "Disconnect everyone using the account NAME."
  (bt:with-lock-held (*state-lock*)
    (dolist (session (alexandria:hash-table-values *sessions*))
      (when (and (session-account session) (nick= name (session-account session)))
        (expel session "Your account was changed")))))

(defun password-problem (password)
  (unless (<= *min-password-length* (length password) 200)
    (format nil "Use a password of at least ~d characters." *min-password-length*)))

(defun create-account (name password by)
  (cond
    ((not (and name (valid-nick-p name)))
     "Account names use letters, digits and -_[]\\`^{|}, start with a letter, and have at most 30 characters.")
    ((find-account name) (format nil "There is already an account called ~a." name))
    ((password-problem password))
    (t (add-sasl-user name password)
       (log-event "~a added the account ~a" by name)
       nil)))

(defun change-password (name password by)
  "Set NAME's password and disconnect anyone using the account."
  (let ((account (and name (find-account name))))
    (cond
      ((null account) "That account no longer exists.")
      ((password-problem password))
      (t (add-sasl-user (car account) password)
         (sign-out-account name)
         (log-event "~a changed the password for ~a" by (car account))
         nil))))

(defun remove-account (name by)
  (let ((account (and name (find-account name))))
    (cond
      ((null account) "That account no longer exists.")
      ((nick= name by) "You can't remove your own account.")
      (t (update-accounts (lambda (accounts) (remhash (irc-downcase name) accounts)))
         (sign-out-account name)
         (log-event "~a removed the account ~a" by (car account))
         nil))))

;;; --- What the panel shows. Message contents are never included. ---

(defun list-people ()
  "A plist for everyone connected, by nick."
  (bt:with-lock-held (*state-lock*)
    (sort (loop for session being the hash-values of *sessions*
                when (session-registered-p session)
                  collect (list :uid (session-uid session)
                                :nick (session-nick session)
                                :address (session-host session)
                                :account (session-account session)
                                :admin-p (admin-p session)
                                :away-p (session-away-p session)
                                :since (session-connected-at session)
                                :channels (sort (copy-list (session-channels session))
                                                #'string-lessp)))
          #'string-lessp :key (lambda (person) (getf person :nick)))))

(defun list-channels ()
  "A plist for every channel, by name."
  (bt:with-lock-held (*state-lock*)
    (sort (loop for channel being the hash-values of *channels*
                collect (list :name (channel-name channel)
                              :topic (channel-topic channel)
                              :modes (format nil "~{~a~^ ~}" (channel-modes channel nil))
                              :bans (copy-list (channel-bans channel))
                              :members (sort (mapcar (lambda (member)
                                                       (concatenate
                                                        'string
                                                        (member-sigils channel member nil)
                                                        (session-nick member)))
                                                     (channel-members-sessions channel))
                                             #'string-lessp)))
          #'string-lessp :key (lambda (channel) (getf channel :name)))))

(defun list-accounts ()
  "A plist for every account, by name."
  (sort (loop for (name) being the hash-values of *sasl-users*
              collect (list :name name
                            :admin-p (admin-name-p name)))
        #'string-lessp :key (lambda (account) (getf account :name))))
