;;;; caps.lisp - IRCv3 capability negotiation for CLoister

(in-package #:cloister)

(defparameter *supported-caps*
  '("account-notify" "account-tag" "away-notify" "batch"
    "echo-message" "extended-join" "labeled-response"
    "message-tags" "monitor" "multi-prefix" "sasl" "server-time")
  "IRCv3 capabilities CLoister offers to clients.")

(defun cap-ls (session &optional version-param)
  "Answer CAP LS. VERSION-PARAM (302) requests the multiline-capable
form; with a small capability list a single line suffices."
  (declare (ignore version-param))
  (setf (session-cap-negotiating-p session) t)
  (send-raw session
            (format nil ":~a CAP * LS :~{~a~^ ~}"
                    (config-name *config*) *supported-caps*)))

(defun cap-req (session req-str)
  "Answer CAP REQ: ACK when every requested cap is supported.
A leading - on a capability name removes it from the session."
  (setf (session-cap-negotiating-p session) t)
  (let* ((raw (remove "" (split-sequence:split-sequence #\Space req-str)
                      :test #'string=))
         (removing (mapcar (lambda (c) (and (plusp (length c))
                                            (char= (char c 0) #\-)))
                           raw))
         (names (mapcar (lambda (c) (string-left-trim "-" c)) raw)))
    (if (and raw
             (every (lambda (name)
                      (member name *supported-caps* :test #'string=))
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
                    (config-name *config*)
                    (or (session-caps session) '("")))))

(defun cap-end (session)
  "Answer CAP END: negotiation closes."
  (setf (session-cap-negotiating-p session) nil))
