;;;; web/panel.lisp - Signing in, actions, routes and live updates

(in-package #:cloister.web)

(defvar *panel* nil
  "The running Fluxion application, or NIL.")

(defparameter *refresh-interval* 2
  "Seconds between checks for changes to show.")

;;; --- Who is signed in ---
;;; A browser session holds the account itself, (NAME . HASH). Changing or
;;; removing the account makes a different one, which ends the session.

(defun administrator (session)
  "Return the name SESSION is signed in as, if still an administrator."
  (let ((account (and session (server:session-user session))))
    (and account
         (eq account (find-account (car account)))
         (admin-name-p (car account))
         (car account))))

(defparameter *failure-key* "admin panel"
  "Failed sign-ins here share one allowance. Behind a tunnel or proxy
every visitor has the same address.")

(defun sign-in (session name password)
  "Sign SESSION in. Returns NIL, or a sentence saying why not."
  (if (>= (bt:with-lock-held (*state-lock*) (length (recent-failures *failure-key*)))
          *max-failed-logins*)
      "Too many failed attempts. Try again in ten minutes."
      (let ((account (check-password (or name "") (or password ""))))
        (cond
          ((and account (admin-name-p (car account)))
           (server:authenticate session account)
           (log-event "~a signed in to the admin panel" (car account))
           nil)
          (t (bt:with-lock-held (*state-lock*) (record-failed-login *failure-key*))
             (log-event "Failed sign-in to the admin panel")
             "Check your administrator account and password.")))))

(defun param (params key)
  (let ((value (cdr (assoc key params))))
    (and (stringp value) value)))

(comp:defaction login-form :login (form params)
  (setf (login-problem form)
        (sign-in (comp:component-session form) (param params :name) (param params :password)))
  (unless (login-problem form)
    (list (events:make-redirect-event "/"))))

;;; --- Actions ---

(comp:defcomponent console
  :id "console"
  :render
  ;; Its changing text tells the browser that updates are arriving.
  (html (:span :hidden t :id (comp:component-id self)
          (princ-to-string (get-internal-real-time)))))

(defun notice (text class)
  (events:make-patch-event "#form-notice" (html (:div :class class text)) :mode "inner"))

(defgeneric perform (action by params)
  (:documentation "Do ACTION for the administrator BY. Return NIL and what
was done, or a sentence saying why it wasn't."))

(defmethod comp:handle-action ((console console) action params)
  "Every action comes through here, so every action needs an administrator."
  (let* ((session (comp:component-session console))
         (by (administrator session)))
    (if (null by)
        (list (events:make-redirect-event "/login"))
        (multiple-value-bind (problem done)
            (handler-case (perform action by params)
              (error (e)
                (log-event "Error in the admin panel: ~a" e)
                "That didn't work. The Events page has the details."))
          (cond
            (problem (list (notice problem "alert field-error")))
            ((null (administrator session)) (list (events:make-redirect-event "/login")))
            (t (refresh session)
               (list (notice done "alert done")
                     (events:make-script-event
                      "document.querySelectorAll('.card form').forEach(f => f.reset())"))))))))

(defmethod perform (action by params)
  (declare (ignore action by params))
  "There is no such action.")

(defmethod perform ((action (eql :disconnect)) by params)
  (bt:with-lock-held (*state-lock*)
    (let ((session (gethash (param params :uid) *sessions*)))
      (values (kill-session session by)
              (and session (format nil "Disconnected ~a." (cloister::session-nick session)))))))

(defmethod perform ((action (eql :ban)) by params)
  (let ((mask (string-trim " " (or (param params :mask) ""))))
    (values (bt:with-lock-held (*state-lock*) (ban-address mask by))
            (format nil "Banned ~a." mask))))

(defmethod perform ((action (eql :unban)) by params)
  (let ((mask (param params :mask)))
    (values (bt:with-lock-held (*state-lock*) (unban-address mask by))
            (format nil "~a can connect again." mask))))

(defun call-with-password (params function)
  (let ((password (param params :password)))
    (if (equal password (param params :repeat))
        (funcall function password)
        "The two passwords are different.")))

(defmethod perform ((action (eql :add-account)) by params)
  (let ((name (param params :name)))
    (values (call-with-password params (lambda (password) (create-account name password by)))
            (format nil "Added ~a." name))))

(defmethod perform ((action (eql :change-password)) by params)
  (let ((name (param params :name)))
    (values (call-with-password params (lambda (password) (change-password name password by)))
            (format nil "Changed the password for ~a." name))))

(defmethod perform ((action (eql :remove-account)) by params)
  (let ((name (param params :name)))
    (values (remove-account name by) (format nil "Removed ~a." name))))

;;; --- Live updates ---

(defvar *refresh-lock* (bt:make-lock "cloister panel refresh")
  "Keeps updates in the order they were rendered.")

(defun component-id (class)
  (string-downcase class))

(defun refresh (session)
  "Send SESSION's browsers whatever has changed."
  (bt:with-lock-held (*refresh-lock*)
    (cells:with-graph ((server:session-graph session))
      (server:push-events
       session
       (cons (events:make-patch-event "#console" (comp:render (server:session-component session "console")))
             (loop for class in *live-components*
                   append (comp:patch-component
                           (server:session-component session (component-id class)))))))))

(defun refresh-loop (panel)
  (loop while (eq panel *panel*)
        do (dolist (session (bt:with-lock-held ((server:app-session-lock panel))
                              (alex:hash-table-values (server:app-sessions panel))))
             (when (and (plusp (server:session-stream-count session)) (administrator session))
               (handler-case (refresh session)
                 (error (e) (log-event "Error updating the admin panel: ~a" e)))))
           (sleep *refresh-interval*)))

;;; --- Assets, kept in memory so the program is a single file ---

(defparameter *assets*
  (flet ((asset (file type)
           (list (format nil "/assets/~a" file) type
                 (alex:read-file-into-byte-vector
                  (asdf:system-relative-pathname "cloister" (format nil "web/static/~a" file))))))
    (list (asset "cloister.css" "text/css; charset=utf-8")
          (asset "console.js" "application/javascript; charset=utf-8")
          (asset "mark.svg" "image/svg+xml")
          (asset "manrope-normal.woff2" "font/woff2")
          (asset "ibm-plex-mono.woff2" "font/woff2")
          (list "/assets/fluxion.js" "application/javascript; charset=utf-8"
                (babel:string-to-octets (fluxion.client:client-js-string) :encoding :utf-8)))))

(defun serve-assets (handler)
  "Middleware answering asset requests, and protecting other responses."
  (lambda (env)
    (let ((asset (assoc (getf env :path-info) *assets* :test #'equal)))
      (if asset
          (destructuring-bind (type bytes) (rest asset)
            (list 200 (list :content-type type :cache-control "no-cache") bytes))
          (let ((response (funcall handler env)))
            (if (listp response)
                (list* (first response)
                       (list* :x-frame-options "DENY" :x-content-type-options "nosniff"
                              :referrer-policy "no-referrer" (second response))
                       (cddr response))
                response))))))

;;; --- Pages ---

(defun respond (session title body)
  (list 200 '(:content-type "text/html; charset=utf-8" :cache-control "no-store")
        (list (render:render-page
               :title (format nil "CLoister / ~a" title)
               :csrf-token (server:session-csrf-token session)
               :script-path "/assets/fluxion.js"
               :head-html (html (:meta :name "fluxion-stream" :content "compact-v1")
                            (:link :rel "icon" :href "/assets/mark.svg")
                            (:link :rel "stylesheet" :href "/assets/cloister.css")
                            (:script :src "/assets/console.js"))
               :body-html body))))

(defun redirect (path)
  (list 303 (list :location path :content-type "text/plain") '("Redirecting")))

(defun add-page (router path page view)
  "Serve VIEW, called with a function rendering live components and any
path parameter, at PATH. Only administrators see it."
  (server:add-route router :get path
    (lambda (app session env &key params)
      (declare (ignore app env))
      (let ((user (administrator session)))
        (if (null user)
            (redirect "/login")
            (let ((content (funcall view
                                    (lambda (id)
                                      (comp:render (server:session-component session id)))
                                    (cdr (first params)))))
              (if content
                  (respond session (string-capitalize page) (frame page user content))
                  '(404 (:content-type "text/plain") ("Not found")))))))))

(defun make-routes ()
  (let ((router (server:make-router)))
    (loop for (path page view) in `(("/" "overview" overview-page)
                                    ("/people" "people" people-page)
                                    ("/channels" "channels" channels-page)
                                    ("/events" "events" events-page)
                                    ("/accounts" "accounts" accounts-page)
                                    ("/bans" "bans" bans-page))
          do (let ((view view))
               (add-page router path page
                         (lambda (live parameter)
                           (declare (ignore parameter))
                           (funcall view live)))))
    (add-page router "/accounts/:name" "accounts"
              (lambda (live name)
                (declare (ignore live))
                (let ((account (find-account (quri:url-decode name))))
                  (and account (account-page (car account))))))
    (server:add-route router :get "/login"
      (lambda (app session env &key params)
        (declare (ignore app env params))
        (if (administrator session)
            (redirect "/")
            (let ((form (server:session-component session "login-form")))
              (setf (login-problem form) nil)
              (respond session "Sign in" (comp:render form))))))
    (server:add-route router :get "/logout"
      (lambda (app session env &key params)
        (declare (ignore app env params))
        (server:logout session)
        (server:push-event session (events:make-redirect-event "/login"))
        (redirect "/login")))
    router))

;;; --- Starting and stopping ---

;; Fluxion names its Hunchentoot handler for recent versions of Clack.
;; Older ones, still common in Quicklisp, look for a dotted name.
(let ((handler (find-package "CLACK/HANDLER/FLUXION-HUNCHENTOOT"))
      (old-name "CLACK.HANDLER.FLUXION-HUNCHENTOOT"))
  (when (and handler (not (find-package old-name)))
    (rename-package handler (package-name handler)
                    (cons old-name (package-nicknames handler)))))

(defun start-panel (port)
  "Serve the panel on PORT of 127.0.0.1 only."
  (let ((panel (server:make-fluxion-app
                :port port :server :hunchentoot :reactive-scope :session
                :static-dir #p"/nonexistent/" :request-log nil
                :session-cookie-name "cloister-panel" :max-streams 32)))
    (server:add-middleware panel #'serve-assets)
    (flet ((register (class recover)
             (server:register-component-factory panel (component-id class)
                                                (lambda () (make-instance class))
                                                :recover recover)))
      (register 'login-form nil)
      (dolist (class (cons 'console *live-components*))
        (register class (lambda (component session)
                          (declare (ignore component))
                          (administrator session)))))
    (server:start panel (server:router-handler (make-routes)) :address "127.0.0.1" :debug nil)
    (setf *panel* panel)
    (bt:make-thread (lambda () (refresh-loop panel)) :name "cloister-panel")
    (log-event "Admin panel on http://127.0.0.1:~d" port)))

(defun stop-panel ()
  (let ((panel (shiftf *panel* nil)))
    (when panel (server:stop panel))))
