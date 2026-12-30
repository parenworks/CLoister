;;;; caps.lisp - IRCv3 capability negotiation for CLoister

(in-package #:cloister)

(defparameter *supported-caps*
  '("account-tag" "away-notify" "batch" "draft/chathistory"
    "draft/multiline" "echo-message" "extended-join"
    "message-tags" "multi-prefix" "sasl" "server-time")
  "IRCv3 capabilities CLoister offers to clients.")

(defun offered-caps ()
  "Supported caps, without sasl when there are no accounts to log in to."
  (if (sasl-enabled-p)
      *supported-caps*
      (remove "sasl" *supported-caps* :test #'string=)))

(defun cap-value (name)
  "The value advertised for NAME to CAP LS 302 clients, or NIL."
  (cond ((string= name "sasl") "PLAIN")
        ((string= name "draft/multiline")
         (format nil "max-bytes=~d,max-lines=~d"
                 *multiline-max-bytes* *multiline-max-lines*))))

(defun cap-ls (session &optional version-param)
  "Answer CAP LS, with values when VERSION-PARAM is 302 or later."
  (unless (session-registered-p session)
    (setf (session-cap-negotiating-p session) t))
  (let ((values-p (>= (or (parse-integer (or version-param "0") :junk-allowed t) 0)
                      302)))
    (send-raw session
              (format nil ":~a CAP ~a LS :~{~a~^ ~}"
                      (config-name *config*) (or (session-nick session) "*")
                      (mapcar (lambda (name)
                                (format nil "~a~@[=~a~]" name
                                        (and values-p (cap-value name))))
                              (offered-caps))))))

(defun cap-req (session req-str)
  "Answer CAP REQ: ACK when every requested cap is supported.
A leading - on a capability name removes it from the session."
  (unless (session-registered-p session)
    (setf (session-cap-negotiating-p session) t))
  (let* ((raw (remove "" (split-sequence:split-sequence #\Space (or req-str ""))
                      :test #'string=))
         (removing (mapcar (lambda (c) (and (plusp (length c))
                                            (char= (char c 0) #\-)))
                           raw))
         (names (mapcar (lambda (c) (string-left-trim "-" c)) raw)))
    (if (and raw
             (every (lambda (name)
                      (member name (offered-caps) :test #'string=))
                    names))
        (progn
          (mapc (lambda (name remove-p)
                  (if remove-p
                      (setf (session-caps session)
                            (remove name (session-caps session)
                                    :test #'string=))
                      (pushnew name (session-caps session)
                               :test #'string=)))
                names removing)
          (send-raw session
                    (format nil ":~a CAP * ACK :~a"
                            (config-name *config*) req-str)))
        (send-raw session
                  (format nil ":~a CAP * NAK :~a"
                          (config-name *config*) req-str)))))

(defun cap-list (session)
  "Answer CAP LIST: the client's enabled caps."
  (send-raw session
            (format nil ":~a CAP * LIST :~{~a~^ ~}"
                    (config-name *config*) (session-caps session))))

(defun cap-end (session)
  "Answer CAP END: negotiation closes, which may complete registration."
  (setf (session-cap-negotiating-p session) nil)
  (try-complete-registration session))
