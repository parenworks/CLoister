;;;; main.lisp - Entry point for CLoister

(in-package #:cloister)

(defun run (&rest start-args)
  "Start the server and wait forever. Exiting for any reason, including
SIGTERM, stops it properly so channel state is saved."
  (push #'stop sb-ext:*exit-hooks*)
  (apply #'start start-args)
  (format *error-output* "~&[cloister] Ready. Ctrl-C to stop.~%")
  (handler-case (loop (sleep 3600))
    (sb-sys:interactive-interrupt ()
      (sb-ext:exit :code 0))))

(defparameter *usage* "Usage: cloister [options]
  --host ADDR        Listen address (127.0.0.1)
  --port PORT        Listen port (6667)
  --tls-cert FILE    PEM certificate chain; needs --tls-key
  --tls-key FILE     PEM private key
  --state FILE       Keep channel topics and modes in FILE
  --users FILE       Accounts, one NAME:HASH per line
  --require-login    Only let people with an account in; needs --users
  --admins NAMES     Accounts, separated by commas, that may KILL and KLINE
  --bans FILE        Keep banned addresses in FILE
  --hash-user NAME   Read a password and print a line for --users
")

(defun parse-options (args)
  "Parse command-line ARGS into an alist, or show usage and exit."
  (let ((options '()))
    (loop while args
          do (let ((arg (pop args)))
               (cond
                 ((string= arg "--require-login") (push (cons arg t) options))
                 ((and args (search (format nil "  ~a " arg) *usage*))
                  (push (cons arg (pop args)) options))
                 (t (write-string *usage* *error-output*)
                    (sb-ext:exit :code (if (string= arg "--help") 0 2))))))
    options))

(defun main ()
  "Executable entry point."
  (let ((options (parse-options (cdr sb-ext:*posix-argv*))))
    (flet ((option (name) (cdr (assoc name options :test #'string=))))
      (when (option "--hash-user")
        (format t "~a:~a~%" (option "--hash-user") (hash-password (read-line)))
        (sb-ext:exit :code 0))
      (handler-case
          (progn
            (when (option "--users") (load-sasl-users (option "--users")))
            (when (option "--bans") (load-server-bans (option "--bans")))
            (setf *persistence-file* (option "--state")
                  *login-required* (option "--require-login")
                  *admins* (split-sequence:split-sequence
                            #\, (or (option "--admins") "") :remove-empty-subseqs t))
            (dolist (name *admins*)
              (unless (gethash (irc-downcase name) *sasl-users*)
                (error "--admins names ~a, who has no account" name)))
            (run :host (option "--host")
                 :port (and (option "--port") (parse-integer (option "--port")))
                 :tls-cert (option "--tls-cert") :tls-key (option "--tls-key")))
        (error (e)
          (log-event "~a" e)
          (sb-ext:exit :code 1))))))
