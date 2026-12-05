;;;; main.lisp - Entry point for CLoister

(in-package #:cloister)

(defun run (&key (host nil) (port nil))
  "Start the server and wait forever."
  (start :host host :port port)
  (format *error-output* "~&[cloister] Ready. Ctrl-C to stop.~%")
  (handler-case
      (loop (sleep 3600))
    (sb-sys:interactive-interrupt ()
      (format *error-output* "~&[cloister] Shutting down...~%")
      (stop)
      (format *error-output* "~&[cloister] Goodbye.~%")
      (sb-ext:exit :code 0))))

(defun main ()
  "Executable entry point: parse simple --host/--port arguments."
  (let ((host nil) (port nil) (args (cdr sb-ext:*posix-argv*)))
    (loop for (arg value) on args by #'cddr
          do (cond
               ((string= arg "--host") (setf host value))
               ((string= arg "--port") (setf port (parse-integer value)))))
    (run :host host :port port)))
