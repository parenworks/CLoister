;;;; listener.lisp - Socket listener and connection threads for CLoister

(in-package #:cloister)

(defvar *server-socket* nil
  "The passive listen socket.")

(defvar *accept-thread* nil
  "The accept loop thread.")

(defvar *connection-threads* '()
  "Active per-connection reader threads.")

(defvar *ssl-context* nil
  "TLS context when the server runs with TLS.")

(defun log-error (context error)
  "Report ERROR raised while doing CONTEXT, so failures are never silent."
  (format *error-output* "~&[cloister] Error ~a: ~a~%" context error)
  (force-output *error-output*))

(defun handle-line-safely (session line)
  "Handle LINE, keeping SESSION connected if the command fails."
  (handler-case (handle-line session line)
    (error (e)
      (log-error (format nil "handling ~s from ~a" line (session-prefix session)) e))))

(defun connection-loop (session)
  "Read lines from SESSION's stream and dispatch them.
The socket's external format handles CRLF, so read-line yields clean
lines.  EOF, errors and closed streams trigger cleanup."
  (unwind-protect
       (handler-case
           (loop
             (let ((line (read-client-line session)))
               (unless line (return))
               (when (plusp (length line))
                 (bt:with-lock-held (*state-lock*)
                   ;; A dead session (QUIT) stops dispatching.
                   (when (gethash (session-uid session) *sessions*)
                     (handle-line-safely session line))))))
         (error () nil))
    ;; Unless the session already said goodbye.
    (bt:with-lock-held (*state-lock*)
      (when (gethash (session-uid session) *sessions*)
        (disconnect session "Connection closed")))
    (handler-case
        (close (session-stream session) :abort t)
      (error () nil))))

(defun open-session (socket host)
  "Create the session for SOCKET, performing any TLS handshake.
Without TLS the accepted socket is itself the stream (gray, CRLF aware)."
  (if *ssl-context*
      (let ((fd (iolib:socket-os-fd socket)))
        (make-client-session
         (cl+ssl:with-global-context (*ssl-context*)
           (cl+ssl:make-ssl-server-stream fd))
         host fd))
      (make-client-session socket host)))

(defun serve-connection (socket host)
  "Run one client from handshake to goodbye, in its own thread so a slow
handshake cannot hold up other clients."
  (unwind-protect
       (let ((session nil))
         (handler-case
             (setf session (open-session socket host))
           (error (e) (log-error (format nil "setting up a connection from ~a" host) e)))
         (when session
           (bt:with-lock-held (*state-lock*)
             (add-session session))
           (connection-loop session)))
    (ignore-errors (close socket :abort t))
    (bt:with-lock-held (*state-lock*)
      (setf *connection-threads*
            (remove (bt:current-thread) *connection-threads* :test #'eq)))))

(defun start-connection (socket)
  "Spawn the thread serving the accepted SOCKET."
  (let ((host (handler-case (format nil "~a" (iolib:remote-host socket))
                (error () "unknown"))))
    (bt:with-lock-held (*state-lock*)
      (push (bt:make-thread (lambda () (serve-connection socket host))
                            :name (format nil "cloister-~a" host))
            *connection-threads*))))

(defun accept-loop ()
  "Accept connections until the listen socket closes. A connection that
cannot be set up is dropped without stopping the server."
  (loop
    (let ((socket (handler-case
                      (iolib:accept-connection *server-socket* :wait t)
                    (error (e)
                      (when *server-socket*
                        (log-error "accepting connections" e))
                      (return)))))
      (handler-case (start-connection socket)
        (error (e)
          (log-error "setting up a connection" e)
          (ignore-errors (close socket :abort t)))))))

(defun start (&key (host nil) (port nil) (tls-cert nil) (tls-key nil))
  "Start the CLoister server. HOST and PORT default to the config.
When TLS-CERT and TLS-KEY are provided, wrap the listener in TLS."
  (when *server-socket* (error "CLoister is already running"))
  (let ((listen-host (or host (config-host *config*)))
        (listen-port (or port (config-port *config*))))
    ;; Check the files ourselves: OpenSSL's failure to read them only
    ;; shows up later, as every handshake failing.
    (when (or tls-cert tls-key)
      (dolist (file (list tls-cert tls-key))
        (unless (and file (probe-file file))
          (error "TLS needs a readable certificate and key; missing ~a" (or file "one of them")))))
    (setf *ssl-context*
          (when tls-cert
            (cl+ssl:make-context :verify-mode cl+ssl:+ssl-verify-none+
                                 :certificate-chain-file (namestring tls-cert)
                                 :private-key-file (namestring tls-key))))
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
    (load-channel-state)
    (setf *accept-thread*
          (bt:make-thread #'accept-loop :name "cloister-accept"))
    (format *error-output* "~&[cloister] Listening on ~a:~a~%"
            listen-host listen-port)
    (force-output *error-output*)))

(defun stop ()
  "Stop the server: close the listener and disconnect every client."
  (when *server-socket*
    (let ((socket (shiftf *server-socket* nil)))
      (handler-case (close socket) (error () nil))))
  (when *accept-thread*
    (ignore-errors (bt:destroy-thread *accept-thread*))
    (setf *accept-thread* nil))
  (bt:with-lock-held (*state-lock*)
    (save-channel-state)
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
