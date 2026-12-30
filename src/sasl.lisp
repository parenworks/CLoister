;;;; sasl.lisp - SASL PLAIN authentication for CLoister

(in-package #:cloister)

(defvar *sasl-users* (make-hash-table :test #'equal)
  "Case-folded account name -> (display name . PBKDF2 password hash).
Never modified in place, so it can be read without a lock. A changed
account is a new cons.")

(defvar *accounts-file* nil
  "Where accounts are kept, one NAME:HASH per line, or NIL.")

(defvar *accounts-lock* (bt:make-lock "cloister-accounts")
  "Held while replacing *SASL-USERS*.")

(defparameter *sasl-iterations* 20000
  "PBKDF2 iterations for new password hashes.")

(defparameter *sasl-max-length* 2048
  "Longest base64 payload accepted from a client.")

(defun sasl-enabled-p ()
  (plusp (hash-table-count *sasl-users*)))

(defun hash-password (password)
  (ironclad:pbkdf2-hash-password-to-combined-string
   (octets password) :digest 'ironclad:sha256 :iterations *sasl-iterations*))

(defun find-account (name)
  "Return (NAME . HASH) for the account NAME, or NIL."
  (gethash (irc-downcase name) *sasl-users*))

(defun update-accounts (change)
  "Call CHANGE on a copy of the accounts, save it, then put it into effect."
  (bt:with-lock-held (*accounts-lock*)
    (let ((accounts (alexandria:copy-hash-table *sasl-users*)))
      (funcall change accounts)
      (when *accounts-file*
        (replace-file *accounts-file*
                      (sort (loop for (name . hash) being the hash-values of accounts
                                  collect (format nil "~a:~a" name hash))
                            #'string-lessp)))
      (setf *sasl-users* accounts))))

(defun add-sasl-user (name password)
  "Let NAME log in with PASSWORD. Only a hash is kept."
  (let ((hash (hash-password password)))
    (update-accounts (lambda (accounts)
                       (setf (gethash (irc-downcase name) accounts) (cons name hash)))))
  name)

(defun load-sasl-users (path)
  "Load accounts from PATH, one NAME:HASH per line."
  (let ((accounts (make-hash-table :test #'equal)))
    (dolist (line (uiop:read-file-lines path))
      (let* ((colon (or (position #\: line) 0))
             (name (subseq line 0 colon)))
        (cond
          ((valid-nick-p name)
           (setf (gethash (irc-downcase name) accounts)
                 (cons name (subseq line (1+ colon)))))
          ((not (or (string= line "") (char= (char line 0) #\#)))
           (log-event "Ignoring a line in ~a that isn't NAME:HASH" path)))))
    (setf *sasl-users* accounts
          *accounts-file* path)))

(defvar *dummy-hash* nil
  "Checked when an account doesn't exist, so the reply takes as long.")

(defun check-password (name password)
  "Return the account, (NAME . HASH), that NAME and PASSWORD log in to, or NIL.
Deliberately slow, so never call it with the state lock held."
  (let* ((user (find-account name))
         (hash (or (cdr user)
                   *dummy-hash*
                   (setf *dummy-hash* (hash-password "no such account"))))
         (ok (ironclad:pbkdf2-check-password (octets password) hash)))
    (and ok user)))

(defun check-plain (payload)
  "Return the account for a valid base64 PLAIN PAYLOAD, or NIL."
  (let ((parts (split-sequence:split-sequence
                (code-char 0)
                (babel:octets-to-string
                 (cl-base64:base64-string-to-usb8-array payload)
                 :encoding :utf-8))))
    (when (= (length parts) 3)
      (check-password (second parts) (third parts)))))

(defun login-failed (session)
  "Report a failed login, and hang up on clients that keep trying."
  (record-failed-login (session-host session))
  (send-numeric session "904" "SASL authentication failed")
  (when (>= (incf (session-failed-logins session)) 3)
    (log-event "Failed logins from ~a" (session-host session))
    (expel session "Too many failed logins")))

(defun try-login (session check)
  "Log SESSION in to the account returned by CHECK, a function called
after the state lock is released."
  (if (may-try-login-p (session-host session))
      (setf *deferred*
            (lambda ()
              (let ((account (ignore-errors (funcall check))))
                (bt:with-lock-held (*state-lock*)
                  (cond
                    ((not (gethash (session-uid session) *sessions*)))
                    ;; Unless it was changed or removed in the meantime.
                    ((and account (eq account (find-account (car account))))
                     (setf account (car account)
                           (session-account session) account)
                     (log-event "~a logged in from ~a" account (session-host session))
                     (send-numeric session "900" (session-prefix session) account
                                   (format nil "You are now logged in as ~a" account))
                     (send-numeric session "903" "SASL authentication successful"))
                    (t (login-failed session)))))))
      (expel session "Too many failed logins from your address")))

(defun cmd-pass (session password)
  "PASS account:password logs in clients that don't support SASL."
  (let ((colon (position #\: (or password ""))))
    (when (and colon (sasl-enabled-p) (not (session-account session))
               (not (session-registered-p session)))
      (try-login session (lambda ()
                           (check-password (subseq password 0 colon)
                                           (subseq password (1+ colon))))))))

(defun cmd-authenticate (session param)
  "Handle AUTHENTICATE: a mechanism name, then base64 in 400-byte chunks."
  (let ((param (or param ""))
        (buffer (session-sasl-buffer session)))
    (cond
      ((not (and (sasl-enabled-p) (has-cap-p session "sasl")))
       (send-numeric session "904" "SASL authentication failed"))
      ((session-account session)
       (send-numeric session "907" "You have already authenticated using SASL"))
      ((string= param "*")
       (setf (session-sasl-buffer session) nil)
       (send-numeric session "906" "SASL authentication aborted"))
      ((null buffer)
       (cond
         ((string-equal param "PLAIN")
          (setf (session-sasl-buffer session) "")
          (send-raw session "AUTHENTICATE +"))
         (t (send-numeric session "908" "PLAIN" "are available SASL mechanisms")
            (send-numeric session "904" "SASL authentication failed"))))
      ((> (+ (length buffer) (length param)) *sasl-max-length*)
       (setf (session-sasl-buffer session) nil)
       (send-numeric session "905" "SASL message too long"))
      (t
       (unless (string= param "+")
         (setf buffer (concatenate 'string buffer param)
               (session-sasl-buffer session) buffer))
       ;; A full 400-byte chunk means more follows.
       (unless (= (length param) 400)
         (setf (session-sasl-buffer session) nil)
         (try-login session (lambda () (check-plain buffer))))))))
