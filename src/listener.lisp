;;;; listener.lisp - Socket listener and connection threads for CLoister

(in-package #:cloister)

(defvar *server-socket* nil
  "The passive listen socket.")

(defvar *accept-thread* nil
  "The accept loop thread.")

(defvar *connection-threads* '()
  "Active per-connection reader threads.")

(defun connection-loop (session)
  "Read lines from SESSION's stream and dispatch them.
The socket's external format handles CRLF, so read-line yields clean
lines.  EOF, errors and closed streams trigger cleanup."
  (unwind-protect
       (handler-case
           (loop
             (let ((line (read-line (session-stream session) nil nil)))
               (unless line (return))
               (when (plusp (length line))
                 (bt:with-lock-held (*state-lock*)
                   ;; A dead session (QUIT) stops dispatching.
                   (when (gethash (session-uid session) *sessions*)
                     (handle-line session line))))))
         (error () nil))
    ;; Cleanup: QUIT broadcast unless the session already said goodbye.
    (bt:with-lock-held (*state-lock*)
      (when (gethash (session-uid session) *sessions*)
        (broadcast-to-channels
         session
         (format nil ":~a QUIT :Connection closed"
                 (session-prefix session)))
        (remove-session session)))
    (handler-case
        (close (session-stream session) :abort t)
      (error () nil))
    (bt:with-lock-held (*state-lock*)
      (setf *connection-threads*
            (remove (bt:current-thread) *connection-threads*
                    :test #'eq)))))

(defun accept-loop ()
  "Accept connections forever, spawning a reader thread per client.
The accepted socket is itself the stream (gray stream, CRLF aware)."
  (loop
    (handler-case
        (let* ((socket (iolib:accept-connection *server-socket* :wait t))
               (host (handler-case
                         (format nil "~a" (iolib:remote-host socket))
                       (error () "unknown")))
               session)
          (bt:with-lock-held (*state-lock*)
            (setf session (make-client-session socket host))
            (add-session session))
          (let ((thread (bt:make-thread
                         (lambda () (connection-loop session))
                         :name (format nil "cloister-~a" (session-uid session)))))
            (bt:with-lock-held (*state-lock*)
              (push thread *connection-threads*))))
      (error () (return)))))

(defun start (&key (host nil) (port nil))
  "Start the CLoister server. HOST and PORT default to the config."
  (when *server-socket* (error "CLoister is already running"))
  (let ((listen-host (or host (config-host *config*)))
        (listen-port (or port (config-port *config*))))
    (setf *server-socket*
          (iolib:make-socket
           :connect :passive
           :address-family :internet
           :type :stream
           :external-format '(:utf-8 :eol-style :crlf)
           :ipv6 nil))
    (setf (iolib:socket-option *server-socket* :reuse-address) t)
    (iolib:bind-address
     *server-socket*
     (if (string= listen-host "0.0.0.0")
         iolib:+ipv4-unspecified+
         (iolib:lookup-hostname listen-host))
     :port listen-port)
    (iolib:listen-on *server-socket* :backlog 10)
    (setf *accept-thread*
          (bt:make-thread #'accept-loop :name "cloister-accept"))
    (format *error-output* "~&[cloister] Listening on ~a:~a~%"
            listen-host listen-port)
    (force-output *error-output*)))

(defun stop ()
  "Stop the server: close the listener and disconnect every client."
  (when *server-socket*
    (handler-case (close *server-socket*) (error () nil))
    (setf *server-socket* nil))
  (when *accept-thread*
    (ignore-errors (bt:destroy-thread *accept-thread*))
    (setf *accept-thread* nil))
  (bt:with-lock-held (*state-lock*)
    (let ((sessions (alexandria:hash-table-values *sessions*)))
      (dolist (session sessions)
        (handler-case
            (close (session-stream session) :abort t)
          (error () nil)))
      (clear-registry)))
  (dolist (thread (prog1 *connection-threads* (setf *connection-threads* '())))
    (ignore-errors (bt:destroy-thread thread)))
  (format *error-output* "~&[cloister] Stopped~%")
  (force-output *error-output*)
  t)
