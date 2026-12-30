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

(defun register-client (stream nick &optional caps)
  "Register a client with CAPS (a space-separated string), then read to 001."
  (client-send stream "CAP LS 302")
  (when caps (client-send stream (format nil "CAP REQ :~a" caps)))
  (client-send stream (format nil "NICK ~a" nick))
  (client-send stream (format nil "USER ~a 0 * :~a" nick nick))
  (client-send stream "CAP END")
  (client-read-until stream (lambda (line) (search " 001 " line)))
  (drain stream)
  stream)

(defun drain (stream)
  "Return the lines sent before the reply to a PING, so none are missed
or left over for the next check."
  (let ((token (format nil "sync~d" (random 1000000))))
    (client-send stream (format nil "PING ~a" token))
    (let ((lines '()))
      (client-read-until stream (lambda (line)
                                  (or (search token line)
                                      (progn (push line lines) nil))))
      (nreverse lines))))

(defun exchange (stream line)
  "Send LINE and return everything the server says in reply."
  (client-send stream line)
  (drain stream))

(defun saw (needle lines)
  "Return the first of LINES containing NEEDLE."
  (find-if (lambda (line) (search needle line)) lines))

(defmacro with-clients (clients &body body)
  "Run a server with CLIENTS, each (VARIABLE NICK [CAPS]), registered."
  `(with-fixture server-running ()
     (let ,(loop for (variable) in clients collect `(,variable (connect-client *test-port*)))
       (unwind-protect
            (progn ,@(loop for (variable nick caps) in clients
                           collect `(register-client ,variable ,nick ,caps))
                   ,@body)
         ,@(loop for (variable) in clients
                 collect `(ignore-errors (close ,variable)))))))

(def-fixture server-running ()
  (let ((limit cloister::*flood-limit*))
    ;; Set globally: connection threads don't see dynamic bindings.
    (setf cloister::*flood-limit* 1000)
    (cloister:start :host "127.0.0.1" :port *test-port*)
    (unwind-protect
         (&body)
      (cloister:stop)
      (setf cloister::*flood-limit* limit))))

(test two-clients-chat
  "Two clients register, join a channel and exchange tagged PRIVMSGs."
  (with-fixture server-running ()
    (let ((alice (register-client (connect-client *test-port*) "alice"))
          (bob (register-client (connect-client *test-port*) "bob"
                                "message-tags server-time")))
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

(test registration
  (with-fixture server-running ()
    (let ((client (connect-client *test-port*)))
      (is (saw " 451 " (exchange client "JOIN #x")))
      (is (null (saw " 001 " (exchange client "NICK alice"))))
      (let ((welcome (exchange client "USER alice 0 * :Alice Smith")))
        (is (saw " 001 alice :Welcome" welcome))
        (is (saw ":are supported by this server" welcome)))
      (is (saw " 462 " (exchange client "USER again 0 * :x")))
      (close client))))

(test failures-do-not-stop-the-server
  "Rude disconnects and invalid bytes leave the server accepting clients."
  (with-fixture server-running ()
    (dotimes (i 3) (close (connect-client *test-port*) :abort t))
    (let ((junk (iolib:make-socket :connect :active :address-family :internet
                                   :type :stream :remote-host "127.0.0.1"
                                   :remote-port *test-port*)))
      (write-sequence (coerce '(255 254 0 200 13 10 58 13 10 64 13 10)
                              '(vector (unsigned-byte 8)))
                      junk)
      (force-output junk)
      (sleep 0.2)
      (close junk :abort t))
    (let ((client (connect-client *test-port*)))
      (register-client client "alice")
      (is (saw " 366 " (exchange client "JOIN #x")))
      (close client))))

(test quit-nick-away
  (with-clients ((alice "alice" "away-notify") (bob "bob"))
    (dolist (name '("#one" "#two"))
      (exchange alice (format nil "JOIN ~a" name))
      (exchange bob (format nil "JOIN ~a" name)))
    (drain alice)
    (is (saw " 306 " (exchange bob "AWAY :gone fishing")))
    (is (= 1 (count-if (lambda (l) (search "AWAY :gone fishing" l)) (drain alice))))
    (is (saw " 301 alice bob :gone fishing" (exchange alice "PRIVMSG bob :hi")))
    (exchange bob "NICK robert")
    (is (equal '(":bob!bob@127.0.0.1 NICK :robert") (drain alice)))
    (client-send bob "QUIT :bye")
    (is (equal ":robert!bob@127.0.0.1 QUIT :Quit: bye"
               (client-read-until alice (lambda (l) (search "QUIT" l)))))
    (is (null (saw "QUIT" (drain alice))))))

(test who-and-whois
  (with-clients ((alice "alice") (bob "bob"))
    (exchange alice "JOIN #x")
    (exchange bob "JOIN #x")
    (is (saw "353 bob = #x :bob @alice" (exchange bob "NAMES #x")))
    (let ((who (exchange bob "WHO #x")))
      (is (saw "alice H@ :0 alice" who))
      (is (saw " 315 bob #x :End" who)))
    (let ((whois (exchange bob "WHOIS alice")))
      (is (saw " 311 bob alice alice 127.0.0.1 * :alice" whois))
      (is (saw " 319 bob alice :@#x" whois))
      (is (saw " 318 " whois)))
    (is (saw " 401 " (exchange bob "WHOIS nobody")))))

(test channel-modes
  (with-clients ((alice "alice") (bob "bob"))
    (exchange alice "JOIN #x")
    (is (saw " 475 " (progn (exchange alice "MODE #x +k secret") (exchange bob "JOIN #x"))))
    (is (saw " 475 " (exchange bob "JOIN #x wrong")))
    (is (saw " 366 " (exchange bob "JOIN #x secret")))
    (is (saw " 482 " (exchange bob "MODE #x +o bob")))
    (is (saw " 482 " (exchange bob "TOPIC #x :mine")))
    (exchange alice "MODE #x +ov-k bob bob secret")
    (is (saw ":alice!alice@127.0.0.1 MODE #x +ov-k bob bob secret" (drain bob)))
    (is (saw "TOPIC #x :ours" (exchange bob "TOPIC #x :ours")))
    (is (saw " 324 bob #x +ntl :2" (progn (exchange bob "MODE #x +l 2")
                                         (exchange bob "MODE #x"))))
    (exchange alice "MODE #x -l+b *!*@127.*")
    (is (saw " 367 alice #x :*!*@127.*" (exchange alice "MODE #x b")))
    (exchange bob "PART #x")
    (is (saw " 474 " (exchange bob "JOIN #x")))))

(test ban-masks
  (is (cloister::mask-match-p "*!*@host" "nick!user@HOST"))
  (is (cloister::mask-match-p "n?ck!*" "nick!user@host"))
  (is (cloister::mask-match-p "*a*b" "xaxxbxb"))
  (is (not (cloister::mask-match-p "nick" "nick!user@host")))
  (is (not (cloister::mask-match-p "*b" "abc"))))

(test chathistory
  (with-clients ((alice "alice") (bob "bob" "batch message-tags server-time draft/chathistory"))
    (exchange alice "JOIN #x")
    (dotimes (i 5)
      (exchange alice (format nil "PRIVMSG #x :message ~d" i))
      (sleep 0.005))
    (is (saw "FAIL CHATHISTORY INVALID_TARGET" (exchange bob "CHATHISTORY LATEST #x * 10")))
    (exchange bob "JOIN #x")
    (flet ((texts (command)
             (loop for line in (exchange bob command)
                   for at = (search ":message " line)
                   when at collect (parse-integer line :start (+ at 9)))))
      (let* ((all (exchange bob "CHATHISTORY LATEST #x * 10"))
             (middle (saw ":message 2" all))
             (tags (irc-message-tags (parse-message middle)))
             (time (format nil "timestamp=~a" (tag-value tags "time")))
             (id (format nil "msgid=~a" (tag-value tags "msgid"))))
        (is (saw "BATCH +" all))
        (is (saw "BATCH -" all))
        (is (tag-value tags "batch"))
        (is (search " :alice!alice@127.0.0.1 PRIVMSG #x :message 2" middle))
        (is (equal '(0 1 2 3 4) (texts "CHATHISTORY LATEST #x * 10")))
        (is (equal '(3 4) (texts "CHATHISTORY LATEST #x * 2")))
        (dolist (selector (list time id))
          (is (equal '(1) (texts (format nil "CHATHISTORY BEFORE #x ~a 1" selector))))
          (is (equal '(3) (texts (format nil "CHATHISTORY AFTER #x ~a 1" selector))))
          (is (equal '(3 4) (texts (format nil "CHATHISTORY LATEST #x ~a 10" selector)))))
        (is (equal '(3 4) (texts (format nil "CHATHISTORY BETWEEN #x ~a timestamp=2999-01-01T00:00:00.000Z 10" id))))
        (is (saw "INVALID_PARAMS" (exchange bob "CHATHISTORY BEFORE #x nonsense 5")))
        (is (saw "CHATHISTORY TARGETS #x " (exchange bob "CHATHISTORY TARGETS timestamp=1 timestamp=2 5")))))))

(test history-drops-the-oldest
  (let ((channel (cloister::make-channel :name "#x"))
        (cloister::*channel-history-limit* 3))
    (dotimes (i 5) (cloister::record-channel-history channel i nil))
    (is (equal '(2 3 4) (map 'list #'car (cloister::channel-history channel))))))

(test monitor
  (with-clients ((alice "alice"))
    (is (saw " 731 alice :bob" (exchange alice "MONITOR + bob")))
    (is (saw " 732 alice :bob" (exchange alice "MONITOR L")))
    (let ((bob (connect-client *test-port*)))
      (register-client bob "Bob")
      (is (saw " 730 alice :Bob!Bob@127.0.0.1" (drain alice)))
      (exchange bob "NICK carol")
      (is (saw " 731 alice :Bob" (drain alice)))
      (exchange bob "NICK bob")
      (drain alice)
      (close bob :abort t))
    (is (client-read-until alice (lambda (l) (search " 731 alice :bob" l))))
    (exchange alice "MONITOR C")
    (is (null (saw " 732 " (exchange alice "MONITOR L"))))))

(test multiline
  (with-clients ((alice "alice" "batch message-tags draft/multiline")
                 (bob "bob" "batch message-tags draft/multiline")
                 (carol "carol"))
    (dolist (client (list alice bob carol)) (exchange client "JOIN #x"))
    (drain bob) (drain carol)
    (client-send alice "BATCH +7 draft/multiline #x")
    (client-send alice "@batch=7 PRIVMSG #x :one ")
    (client-send alice "@batch=7;draft/multiline-concat PRIVMSG #x :more")
    (client-send alice "@batch=7 PRIVMSG #x :")
    (client-send alice "@batch=7 PRIVMSG #x :two")
    (exchange alice "BATCH -7")
    (let ((lines (drain bob)))
      (is (= 6 (length lines)))
      (is (search "draft/multiline #x" (first lines)))
      (is (search "msgid=" (first lines)))
      (is (saw "draft/multiline-concat" lines)))
    (is (equal '(":alice!alice@127.0.0.1 PRIVMSG #x :one more"
                 ":alice!alice@127.0.0.1 PRIVMSG #x :two")
               (drain carol)))))

(test sasl-plain
  (clrhash cloister::*sasl-users*)
  (cloister:add-sasl-user "Alice" "s3cret:pass")
  (unwind-protect
       (with-fixture server-running ()
         (let ((client (connect-client *test-port*)))
           (flet ((login (password)
                    (exchange client "AUTHENTICATE PLAIN")
                    (exchange client
                              (format nil "AUTHENTICATE ~a"
                                      (cl-base64:string-to-base64-string
                                       (format nil "~aalice~a~a" (code-char 0)
                                               (code-char 0) password))))))
             (is (saw "sasl=PLAIN" (exchange client "CAP LS 302")))
             (exchange client "CAP REQ :sasl")
             (exchange client "NICK alice")
             (exchange client "USER alice 0 * :a")
             (is (saw " 904 " (login "wrong")))
             (is (saw " 906 " (progn (exchange client "AUTHENTICATE PLAIN")
                                     (exchange client "AUTHENTICATE *"))))
             (let ((reply (login "s3cret:pass")))
               (is (saw " 900 " reply))
               (is (saw " 903 " reply)))
             (is (saw " 001 " (exchange client "CAP END")))
             (is (saw " 330 alice alice Alice " (exchange client "WHOIS alice"))))
           (close client)))
    (clrhash cloister::*sasl-users*))
  (with-clients ((alice "alice"))
    (is (null (saw "sasl" (exchange alice "CAP LS 302"))))))

(test channels-survive-a-restart
  (uiop:with-temporary-file (:pathname path)
    ;; Set globally: connection threads don't see dynamic bindings.
    (setf cloister:*persistence-file* path)
    (unwind-protect (progn
      (with-clients ((alice "alice"))
        (exchange alice "JOIN #kept")
        (exchange alice "TOPIC #kept :naïve: a topic")
        (exchange alice "MODE #kept +lb 9 bad!*@*")
        (exchange alice "PART #kept"))
      (with-clients ((alice "alice"))
        (is (saw ":naïve: a topic" (exchange alice "JOIN #kept")))
        (is (saw "+ntl :9" (exchange alice "MODE #kept")))
        (is (saw "bad!*@*" (exchange alice "MODE #kept b")))))
      (setf cloister:*persistence-file* nil))))

(test flood-limit
  (with-clients ((alice "alice"))
    (setf cloister::*flood-limit* 10)
    (dotimes (i 12) (client-send alice "PING x"))
    (is (client-read-until alice (lambda (l) (search "Flood limit exceeded" l))))))

(defmacro with-settings (settings &body body)
  "Run BODY with SETTINGS, each (VARIABLE VALUE), set globally so the
server's threads see them."
  (let ((saved (loop for (variable) in settings collect (gensym (string variable)))))
    `(let ,(loop for (variable) in settings for old in saved collect `(,old ,variable))
       (setf ,@(loop for (variable value) in settings append (list variable value)))
       (unwind-protect (progn ,@body)
         (setf ,@(loop for (variable) in settings for old in saved
                       append (list variable old)))))))

(test stalled-client-does-not-block-others
  (with-settings ((cloister::*send-queue-limit* 20000))
    (with-clients ((alice "alice") (stuck "stuck"))
      (dolist (client (list alice stuck)) (exchange client "JOIN #x"))
      (drain alice)
      ;; STUCK stops reading here. ALICE must still get prompt answers.
      (let ((text (make-string 400 :initial-element #\x))
            (slowest 0) (dropped nil))
        (loop repeat 200 until dropped
              do (loop repeat 100 do (client-send alice (format nil "PRIVMSG #x :~a" text)))
                 (setf cloister::*flood-limit* most-positive-fixnum)
                 (let ((start (get-internal-real-time)))
                   (setf dropped (saw "QUIT :Send queue exceeded" (drain alice))
                         slowest (max slowest (- (get-internal-real-time) start)))))
        (is (search ":stuck!" dropped))
        (is (< slowest (* 2 internal-time-units-per-second)))))))

(test silent-clients-are-dropped
  (with-settings ((cloister::*watchdog-interval* 0.2)
                  (cloister::*registration-timeout* 1)
                  (cloister::*ping-interval* 1))
    (with-clients ((alice "alice") (bob "bob"))
      (dolist (client (list alice bob)) (exchange client "JOIN #x"))
      (let ((nobody (connect-client *test-port*)))
        ;; ALICE keeps talking, BOB answers nothing, NOBODY never registers.
        (let ((quit (loop repeat 60
                          for lines = (progn (sleep 0.1) (drain alice))
                          thereis (saw "QUIT" lines))))
          (is (equal ":bob!bob@127.0.0.1 QUIT :Ping timeout" quit)))
        (is (saw "PING :CLoister" (loop for line = (read-line bob nil nil)
                                        while line collect line)))
        (is (null (read-line nobody nil nil)))
        (close nobody)))))

(test stopping-is-prompt
  (let ((clients '()) (start nil))
    (with-fixture server-running ()
      (dotimes (i 5)
        (push (register-client (connect-client *test-port*) (format nil "user~d" i)) clients))
      (setf start (get-internal-real-time)))
    (is (< (- (get-internal-real-time) start) (* 2 internal-time-units-per-second)))
    (is (every (lambda (client) (null (read-line client nil nil))) clients))
    (mapc #'close clients)))
