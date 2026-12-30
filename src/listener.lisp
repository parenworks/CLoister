;;;; listener.lisp - Socket listener and connection threads for CLoister

(in-package #:cloister)

(defvar *server-socket* nil
  "The passive listen socket.")

(defvar *listening* nil
  "A plist describing the listener while the server runs.")

(defvar *accept-thread* nil
  "The accept loop thread.")

(defvar *connection-threads* '()
  "Active per-connection reader threads.")

(defvar *watchdog-thread* nil
  "The thread that notices unresponsive clients.")

(defparameter *watchdog-interval* 5
  "Seconds between checks for unresponsive clients.")

(defparameter *handshake-timeout* 20
  "Seconds a client has to complete a TLS handshake.")

(defvar *ssl-context* nil
  "TLS context when the server runs with TLS.")

(defun log-error (context error)
  "Report ERROR raised while doing CONTEXT, so failures are never silent."
  (log-event "Error ~a: ~a" context error))

(defun handle-line-safely (session line)
  "Handle LINE, keeping SESSION connected if the command fails."
  (handler-case (handle-line session line)
    (error (e)
      (log-error (format nil "handling ~s from ~a" line (session-prefix session)) e))))

(defun reader-loop (session)
  "Read and dispatch SESSION's lines until its input ends."
  (handler-case
      (loop for line = (read-client-line session)
            while line
            do (setf (session-last-heard session) (get-universal-time))
               (when (plusp (length line))
                 (let ((*deferred* nil))
                   (bt:with-lock-held (*state-lock*)
                     ;; After QUIT the session is gone and the rest is ignored.
                     (when (gethash (session-uid session) *sessions*)
                       (handle-line-safely session line)))
                   (when *deferred* (funcall *deferred*)))))
    (line-too-long () (drop session "Line too long"))
    ;; The client vanished, or we hung up on it.
    (error () nil)))

(defun run-session (session)
  "Serve SESSION: this thread reads, and another writes."
  (bt:with-lock-held (*state-lock*)
    (add-session session)
    (push session *connections*))
  (let ((writer (bt:make-thread (lambda () (writer-loop session))
                                :name (format nil "~a writer" (session-uid session)))))
    (unwind-protect (reader-loop session)
      (bt:with-lock-held (*state-lock*)
        (when (gethash (session-uid session) *sessions*)
          (disconnect session (or (session-drop-reason session) "Connection closed"))))
      ;; The stream is only safe to close once nothing else is using it.
      ;; The watchdog frees the writer if the client won't take its goodbye.
      (close-when-sent session)
      (bt:join-thread writer)
      (bt:with-lock-held (*state-lock*)
        (setf *connections* (remove session *connections*)))
      (unless (session-drop-reason session)
        (ignore-errors (close (session-stream session))))
      (ignore-errors (close (session-stream session) :abort t)))))

(defun open-session (socket host)
  "Create the session for SOCKET, performing any TLS handshake.
Without TLS the accepted socket is itself the stream (gray, CRLF aware)."
  (if *ssl-context*
      (let ((fd (iolib:socket-os-fd socket)))
        (make-client-session
         socket host :tls-fd fd
         :stream (sb-sys:with-deadline (:seconds *handshake-timeout*)
                   (cl+ssl:with-global-context (*ssl-context*)
                     (cl+ssl:make-ssl-server-stream fd)))))
      (make-client-session socket host)))

(defun serve-connection (socket host)
  "Run one client from handshake to goodbye, in its own thread so a slow
handshake cannot hold up other clients."
  (unwind-protect
       (let ((session (handler-case (open-session socket host)
                        ((or error sb-sys:deadline-timeout) (e)
                          (log-error (format nil "setting up a connection from ~a" host) e)
                          nil))))
         (when session (run-session session)))
    (ignore-errors (close socket :abort t))
    (bt:with-lock-held (*state-lock*)
      (depart host)
      (setf *connection-threads*
            (remove (bt:current-thread) *connection-threads* :test #'eq)))))

(defun start-connection (socket)
  "Spawn the thread serving the accepted SOCKET, if its address may connect."
  (let ((host (iolib:address-to-string (iolib:remote-host socket))))
    (bt:with-lock-held (*state-lock*)
      (if (admit host)
          (push (bt:make-thread (lambda () (serve-connection socket host))
                                :name (format nil "cloister-~a" host))
                *connection-threads*)
          (close socket :abort t)))))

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
  (when (and *login-required* (not (sasl-enabled-p)))
    (error "Logins are required, but there are no accounts"))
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
          (bt:make-thread #'accept-loop :name "cloister-accept")
          *watchdog-thread*
          (let ((interval *watchdog-interval*))
            (bt:make-thread (lambda () (watchdog-loop interval))
                            :name "cloister-watchdog")))
    (setf *listening* (list :host listen-host :port listen-port
                            :tls-p (and tls-cert t) :since (get-universal-time)))
    (log-event "Listening on ~a:~a~:[~; with TLS~]" listen-host listen-port tls-cert)
    (unless (or tls-cert (alexandria:starts-with-subseq "127." listen-host)
                (string= listen-host "localhost"))
      (log-event "Warning: without TLS, passwords and messages can be read in transit"))))

(defun wait-for-connections (seconds)
  "Give connection threads up to SECONDS to finish."
  (loop repeat (* 20 seconds)
        while (bt:with-lock-held (*state-lock*) *connection-threads*)
        do (sleep 0.05)))

(defun stop ()
  "Stop the server: close the listener and disconnect every client."
  (setf *listening* nil)
  (let ((socket (shiftf *server-socket* nil)))
    (when socket (ignore-errors (close socket))))
  (dolist (thread (list (shiftf *accept-thread* nil) (shiftf *watchdog-thread* nil)))
    (when thread (ignore-errors (bt:destroy-thread thread))))
  (bt:with-lock-held (*state-lock*)
    (save-channel-state)
    (dolist (session *connections*)
      (drop session "Server shutting down")))
  (wait-for-connections 3)
  (bt:with-lock-held (*state-lock*)
    (dolist (thread (shiftf *connection-threads* '()))
      (ignore-errors (bt:destroy-thread thread)))
    (setf *connections* '())
    (clrhash *visitors*)
    (clear-registry))
  (log-event "Stopped")
  t)
