;;;; test/test-integration.lisp - Live two-client integration tests

(in-package #:cloister-tests)

(def-suite cloister-integration-tests
  :description "End-to-end tests over real sockets."
  :in cloister-tests)

(in-suite cloister-integration-tests)

(defparameter *test-port* 16667
  "Port for integration tests.")

(defvar *client-counter* 0)

(defun connect-client (port)
  "Open a client connection to the test server.
The socket is itself a CRLF-aware stream."
  (iolib:make-socket
   :connect :active
   :address-family :internet
   :type :stream
   :external-format '(:utf-8 :eol-style :crlf)
   :remote-host "127.0.0.1"
   :remote-port port))

(defun client-send (stream line)
  "Send LINE to STREAM."
  (write-line line stream)
  (force-output stream))

(defun client-read-until (stream predicate &optional (timeout 5))
  "Read lines from STREAM until PREDICATE matches one, returning it.
Polls with LISTEN so an absent line cannot block past TIMEOUT."
  (loop with deadline = (+ (get-universal-time) timeout)
        do (cond
             ((listen stream)
              (let* ((raw (read-line stream nil nil))
                     (line (and raw (string-right-trim '(#\Return) raw))))
                (cond
                  ((null line)
                   (fail "EOF while waiting for matching line")
                   (return nil))
                  ((funcall predicate line)
                   (return line)))))
             ((> (get-universal-time) deadline)
              (fail "timeout waiting for matching line")
              (return nil))
             (t (sleep 0.01)))))

(defun register-client (stream nick)
  "Register a client: CAP LS, NICK, USER, CAP END, then read to 001."
  (client-send stream "CAP LS 302")
  (client-send stream (format nil "NICK ~a" nick))
  (client-send stream (format nil "USER ~a 0 * :~a" nick nick))
  (client-send stream "CAP END")
  (client-read-until stream (lambda (line) (search " 001 " line)))
  ;; Drain any remaining registration burst.
  (loop for line = (and (listen stream) (read-line stream nil nil))
        while line)
  stream)

(defun find-free-port ()
  "Grab an ephemeral port by briefly binding a socket."
  (let ((socket (iolib:make-socket :connect :passive
                                   :address-family :internet :type :stream
                                   :ipv6 nil)))
    (iolib:bind-address socket (iolib:lookup-hostname "127.0.0.1") :port 0)
    (prog1 (iolib:local-port socket)
      (close socket))))

(def-fixture server-running ()
  (cloister:start :host "127.0.0.1" :port *test-port*)
  (unwind-protect
       (&body)
    (cloister:stop)))

(test two-clients-chat
  "Two clients register, join a channel and exchange tagged PRIVMSGs."
  (with-fixture server-running ()
    (let ((alice (register-client (connect-client *test-port*) "alice"))
          (bob (register-client (connect-client *test-port*) "bob")))
      (unwind-protect
           (progn
             ;; Alice joins, Bob joins; both see both JOINs.
             (client-send alice "JOIN #test")
             (client-read-until alice (lambda (l) (search "366" l)))
             (client-send bob "JOIN #test")
             (client-read-until alice (lambda (l) (search ":bob!" l)))
             (client-read-until bob (lambda (l) (search "366" l)))
             ;; Alice talks; Bob receives a tagged PRIVMSG.
             (client-send alice "PRIVMSG #test :hello from alice")
             (let ((line (client-read-until
                          bob (lambda (l) (search "PRIVMSG #test" l)))))
               (is (search "msgid=" line))
               (is (search "time=" line))
               (is (search ":alice!" line))
               (is (search ":hello from alice" line)))
             ;; Direct message: Alice DMs Bob.
             (client-send alice "PRIVMSG bob :psst")
             (let ((line (client-read-until
                          bob (lambda (l) (search ":psst" l)))))
               (is (search ":alice!" line)))
             ;; Topic round trip.
             (client-send alice "TOPIC #test :the topic")
             (client-read-until bob (lambda (l) (search "TOPIC #test" l)))
             ;; Nick in use is rejected.
             (client-send bob "NICK alice")
             (client-read-until bob (lambda (l) (search "433" l))))
        (ignore-errors (close alice))
        (ignore-errors (close bob))))))

(test echo-message-cap
  "A client with echo-message sees its own channel messages."
  (with-fixture server-running ()
    (let ((alice (connect-client *test-port*))
          (bob (connect-client *test-port*)))
      (unwind-protect
           (progn
             ;; Alice negotiates echo-message explicitly.
             (client-send alice "CAP LS 302")
             (client-send alice "CAP REQ :echo-message message-tags server-time")
             (client-read-until alice (lambda (l) (search "ACK" l)))
             (client-send alice "NICK alice")
             (client-send alice "USER alice 0 * :alice")
             (client-send alice "CAP END")
             (client-read-until alice (lambda (l) (search " 001 " l)))
             (loop for line = (and (listen alice) (read-line alice nil nil))
                   while line)
             ;; Bob registers without echo-message.
             (client-send bob "NICK bob")
             (client-send bob "USER bob 0 * :bob")
             (client-read-until bob (lambda (l) (search " 001 " l)))
             (client-send bob "JOIN #echo")
             (client-read-until bob (lambda (l) (search "366" l)))
             (client-send alice "JOIN #echo")
             (client-read-until alice (lambda (l) (search "366" l)))
             ;; Alice's message comes back to her own stream.
             (client-send alice "PRIVMSG #echo :echo me")
             (let ((line (client-read-until
                          alice (lambda (l) (and (search "PRIVMSG #echo" l)
                                                 (search ":echo me" l))))))
               (is (search ":alice!" line)))
             ;; Bob receives it once.
             (let ((line (client-read-until
                          bob (lambda (l) (search "PRIVMSG #echo" l)))))
               (is (search ":alice!" line))))
        (ignore-errors (close alice))
        (ignore-errors (close bob))))))
