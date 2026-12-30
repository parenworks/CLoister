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

(defun usage ()
  (format *error-output* "~
Usage: cloister [--host ADDR] [--port PORT] [--tls-cert FILE --tls-key FILE]
                [--state FILE] [--users FILE]
       cloister --hash-user NAME    Read a password from standard input and
                                    print a line for the --users file~%")
  (sb-ext:exit :code 2))

(defun main ()
  "Executable entry point."
  (let ((options '()))
    (loop for (arg value) on (cdr sb-ext:*posix-argv*) by #'cddr
          do (unless (and value
                          (member arg '("--host" "--port" "--tls-cert" "--tls-key"
                                        "--state" "--users" "--hash-user")
                                  :test #'string=))
               (usage))
             (push (cons arg value) options))
    (flet ((option (name) (cdr (assoc name options :test #'string=))))
      (when (option "--hash-user")
        (format t "~a:~a~%" (option "--hash-user") (hash-password (read-line)))
        (sb-ext:exit :code 0))
      (when (option "--users") (load-sasl-users (option "--users")))
      (setf *persistence-file* (option "--state"))
      (handler-case
          (run :host (option "--host")
               :port (and (option "--port") (parse-integer (option "--port")))
               :tls-cert (option "--tls-cert") :tls-key (option "--tls-key"))
        (error (e)
          (format *error-output* "~&[cloister] ~a~%" e)
          (sb-ext:exit :code 1))))))
