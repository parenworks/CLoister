;;;; test/test-panel.lisp - Who the admin panel lets do what

(in-package #:cloister-tests)

(def-suite cloister-panel-tests :in cloister-tests)
(in-suite cloister-panel-tests)

(defun browser ()
  "A panel session with its console component."
  (let ((session (make-instance 'fluxion.server:session :id "test"))
        (console (make-instance 'cloister.web::console)))
    (fluxion.cells:with-graph ((fluxion.server:session-graph session))
      (dolist (class cloister.web::*live-components*)
        (let ((component (make-instance class)))
          (setf (fluxion.server:session-component
                 session (fluxion.components:component-id component))
                component)))
      (setf (fluxion.server:session-component session "console") console))
    session))

(defun act (session action &rest params)
  "Do ACTION as SESSION's browser would. Returns the reply as text."
  (let ((console (fluxion.server:session-component session "console")))
    (setf (fluxion.components:component-session console) session)
    (format nil "~{~a~}"
            (mapcar #'fluxion.events::event-data
                    (fluxion.components:handle-action
                     console action (alexandria:plist-alist params))))))

(defmacro with-panel-accounts (&body body)
  `(with-settings ((cloister::*admins* '("boss"))
                   (cloister::*accounts-file* nil)
                   (cloister::*server-bans-file* nil)
                   (cloister::*server-bans* '())
                   (cloister::*visitors* (make-hash-table :test #'equal)))
     (unwind-protect
          (progn (cloister:add-sasl-user "boss" "password1")
                 (cloister:add-sasl-user "member" "password1")
                 ,@body)
       (forget-accounts))))

(test panel-actions-need-an-administrator
  (with-panel-accounts
    (let ((session (browser)))
      (flet ((refused-p ()
               (and (search "/login" (act session :ban :mask "203.0.113.1"))
                    (search "/login" (act session :add-account :name "x" :password "password1"
                                                               :repeat "password1"))
                    (null cloister::*server-bans*)
                    (null (cloister::find-account "x")))))
        (is (refused-p))
        (is (stringp (cloister.web::sign-in session "boss" "wrong")))
        (is (stringp (cloister.web::sign-in session "member" "password1")))
        (is (stringp (cloister.web::sign-in session nil nil)))
        (is (refused-p))
        (is (null (cloister.web::sign-in session "boss" "password1")))
        (is (search "Banned 203.0.113.1" (act session :ban :mask "203.0.113.1")))
        (is (equal '("203.0.113.1") cloister::*server-bans*))
        (act session :unban :mask "203.0.113.1")
        (is (null cloister::*server-bans*))
        (is (search "no such action" (act session :nonsense)))
        ;; A new password ends sessions signed in with the old one.
        (cloister::change-password "boss" "password2" "someone")
        (is (refused-p))))))

(test panel-sign-in-stops-guessing
  (with-panel-accounts
    (let ((session (browser)))
      (dotimes (i cloister::*max-failed-logins*)
        (cloister.web::sign-in session "boss" "wrong"))
      (is (search "Too many" (cloister.web::sign-in session "boss" "password1")))
      (is (null (cloister.web::administrator session))))))
