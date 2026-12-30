;;;; web/views.lisp - What each page shows
;;;;
;;;; Lists are components, so they can be sent again when they change. The
;;;; forms around them are not, so typing is never interrupted.

(in-package #:cloister.web)

(defun table (columns rows empty)
  "A table of ROWS, each a list of HTML cells, or the sentence EMPTY."
  (html
    (if rows
        (:table :class "data-table"
          (:thead (:tr (dolist (column columns) (:th column))))
          (:tbody (dolist (row rows) (:tr (dolist (cell row) (:raw cell))))))
        (:p :class "empty" empty))))

(defun text-cell (text &optional (class "mono"))
  (html (:td :class class (princ-to-string (or text "-")))))

(defun plural (count noun)
  (format nil "~:d ~a~p" count noun count))

;;; --- Overview ---

(defun metric (page label value)
  (html (:a :class "metric" :href (format nil "/~a" page)
          (:small label) (:b (:raw (icon page)) (format nil "~:d" value)))))

(defun endpoint (page label detail)
  (html (:a :class "endpoint" :href (format nil "/~a" page)
          (:div :class "glyph" (:raw (icon page)))
          (:strong label) (:small detail))))

(defun wire (live-p)
  (html (:div :class (if live-p "wire" "wire idle") (when live-p (:i)))))

(comp:defcomponent summary
  :id "summary"
  :render
  (let ((people (length (list-people)))
        (channels (length (list-channels)))
        (tls-p (getf *listening* :tls-p)))
    (html
      (:section :id (comp:component-id self) :class "scene"
        (:div :class "ocean"
          (:raw *waves*)
          (:div :class "ocean-head"
            (:span :class "kicker"
              (format nil "~a:~a" (getf *listening* :host) (getf *listening* :port)))
            (:span :class (if tls-p "state good" "state warning")
              (format nil "~:[No encryption~;TLS~], ~:[open to anyone~;accounts only~]"
                      tls-p *login-required*)))
          (:div :class "flow"
            (:raw (endpoint "people" "People" (format nil "~d online" people)))
            (:raw (wire (plusp people)))
            (:div :class "endpoint core"
              (:div :class "emblem" (:img :src "/assets/mark.svg" :alt "" :width 44 :height 44))
              (:strong "CLoister") (:small (if *listening* "Accepting" "Stopped")))
            (:raw (wire (plusp channels)))
            (:raw (endpoint "channels" "Channels" (format nil "~d open" channels)))))
        (:div :class "metrics"
          (:raw (metric "people" "People" people))
          (:raw (metric "channels" "Channels" channels))
          (:raw (metric "accounts" "Accounts" (length (list-accounts))))
          (:raw (metric "bans" "Bans" (length *server-bans*))))))))

(comp:defcomponent activity
  :id "activity"
  :render
  (html (:ul :id (comp:component-id self) :class "activity"
          (loop for (time . text) in *recent-events*
                do (:li (:span text) (:time (utc time)))))))

(comp:defcomponent online
  :id "online"
  :render
  (let ((people (list-people)))
    (html
      (:div :id (comp:component-id self)
        (loop for person in people
              repeat 7
              do (:div :class "network-row"
                   (:div :class "network-info"
                     (:span :class (if (getf person :away-p) "status-dot connecting"
                                       "status-dot connected"))
                     (:div (:div :class "network-name" (getf person :nick))
                       (:div :class "network-server" (getf person :address))))
                   (:span :class "mono"
                     (plural (length (getf person :channels)) "channel"))))
        (unless people (:p :class "empty" "Nobody is connected."))))))

(defun card-head (title path)
  (html (:div :class "card-header" (:h3 title)
          (:a :class "more" :href path :aria-label (format nil "View all: ~a" title)
              "View all" (:raw (icon "arrow"))))))

(defun overview-page (live)
  (let ((uptime (- (get-universal-time)
                   (or (getf *listening* :since) (get-universal-time)))))
    (html
      (:div :class "summary-line" (:h1 "Overview")
        (:div :class "uptime" "Uptime " (:span :data-uptime uptime)))
      (:raw (funcall live "summary"))
      (:div :class "split"
        (:section :class "card" (:raw (card-head "Online" "/people"))
          (:raw (funcall live "online")))
        (:section :class "card recent" (:raw (card-head "Recent activity" "/events"))
          (:raw (funcall live "activity")))))))

;;; --- Lists ---

(defun page-head (title subtitle)
  (html (:div :class "page-header" (:h1 title) (:p :class "subtitle" subtitle))))

(defun filter-box (label selector)
  (html (:input :class "filter" :type "search" :placeholder label :aria-label label
                :data-filter selector)))

(comp:defcomponent people
  :id "people"
  :render
  (html
    (:div :id (comp:component-id self) :class "card tight"
      (:raw
       (table '("Nickname" "Address" "Account" "Channels" "Connected (UTC)" "")
              (loop for person in (list-people)
                    for nick = (getf person :nick)
                    for address = (getf person :address)
                    collect
                    (list
                     (html (:td (:span :class "nick" nick)
                             (when (getf person :away-p)
                               (:span :class "badge badge-amber" "Away"))
                             (when (getf person :admin-p)
                               (:span :class "badge badge-green" "Admin"))))
                     (text-cell address)
                     (text-cell (getf person :account))
                     (text-cell (format nil "~{~a~^ ~}" (getf person :channels)) "mono wrap")
                     (text-cell (utc (getf person :since)))
                     (html
                       (:td :class "actions"
                         (:button :class "btn btn-sm" :type "button"
                           :data-confirm (format nil "Disconnect ~a? They can connect again." nick)
                           :data-on-click "/action/console/disconnect"
                           :data-param-uid (getf person :uid) "Disconnect")
                         (:button :class "btn btn-sm btn-danger" :type "button"
                           :data-confirm (format nil "Ban ~a? Everyone at that address is disconnected and can't come back until you lift the ban." address)
                           :data-on-click "/action/console/ban"
                           :data-param-mask address "Ban address")))))
              "Nobody is connected.")))))

(comp:defcomponent channels
  :id "channels"
  :render
  (let ((channels (list-channels)))
    (html
      (:div :id (comp:component-id self) :class "card"
        (dolist (channel channels)
          (:article :class "channel"
            (:header (:h3 (getf channel :name))
              (:span :class "mono" (getf channel :modes))
              (:span :class "mono" (plural (length (getf channel :members)) "member")))
            (:p :class "subtitle" (or (getf channel :topic) "No topic"))
            (:div :class "chips"
              (dolist (member (getf channel :members)) (:span :class "chip" member)))
            (when (getf channel :bans)
              (:div :class "chips" (:span :class "label" "Banned")
                (dolist (mask (getf channel :bans)) (:span :class "chip" mask))))))
        (unless channels (:p :class "empty" "No channels are open."))))))

(defun account-path (name)
  (format nil "/accounts/~a" (quri:url-encode name)))

(comp:defcomponent accounts
  :id "accounts"
  :render
  (let ((people (list-people)))
    (html
      (:div :id (comp:component-id self) :class "card tight"
        (:raw
         (table '("Account" "Role" "Connections" "")
                (loop for account in (list-accounts)
                      for name = (getf account :name)
                      collect
                      (list
                       (html (:td :class "nick" name))
                       (html (:td (:span :class (if (getf account :admin-p)
                                                    "badge badge-green" "badge")
                                    (if (getf account :admin-p) "Administrator" "Member"))))
                       (text-cell (count name people :test #'equal
                                         :key (lambda (person) (getf person :account))))
                       (html
                         (:td :class "actions"
                           (:a :class "btn btn-sm" :href (account-path name) "Change password")
                           (:button :class "btn btn-sm btn-danger" :type "button"
                             :data-confirm (format nil "Remove the account ~a? Anyone using it is disconnected." name)
                             :data-on-click "/action/console/remove-account"
                             :data-param-name name "Remove")))))
                "There are no accounts."))))))

(comp:defcomponent bans
  :id "bans"
  :render
  (html
    (:div :id (comp:component-id self) :class "card tight"
      (:raw
       (table '("Address" "")
              (loop for mask in (sort (copy-list *server-bans*) #'string<)
                    collect
                    (list (text-cell mask)
                          (html (:td :class "actions"
                                  (:button :class "btn btn-sm" :type "button"
                                    :data-confirm (format nil "Let ~a connect again?" mask)
                                    :data-on-click "/action/console/unban"
                                    :data-param-mask mask "Lift ban")))))
              "Nobody is banned.")))))

(defparameter *live-components*
  '(summary online activity people channels accounts bans)
  "Components sent again whenever what they show changes.")

;;; --- Forms ---

(defun field (id label &rest attributes &key (type "text") &allow-other-keys)
  "A labelled input named ID."
  (html
    (:div :class "form-group"
      (:label :class "form-label" :for id label)
      (:input :class "form-input" :type type :id id :name id :required t
              :attrs (alex:remove-from-plist attributes :type)))))

(defun password-fields ()
  (concatenate 'string
               (field "password" "Password" :type "password" :minlength "8" :maxlength "200"
                                            :autocomplete "new-password")
               (field "repeat" "Repeat password" :type "password" :maxlength "200"
                                                 :autocomplete "new-password")))

(defun form-card (id title action fields button hint)
  (html
    (:section :class "card mt-2"
      (:div :class "card-header" (:h3 title))
      (:form :id id :method "post" :data-form-only "true" :data-on-submit action
        (:div :class "form-grid" (:raw fields))
        (:div :class "flex mt-2"
          (:button :type "submit" :class "btn btn-primary" :data-disable-during-request t
                   button))
        (:p :class "hint" (:raw hint))))))

(defun people-page (live)
  (html (:raw (page-head "People" "Everyone connected now."))
    (:raw (filter-box "Filter people" "#people tbody tr"))
    (:raw (funcall live "people"))))

(defun channels-page (live)
  (html (:raw (page-head "Channels" "Who is where. What they say is never shown here."))
    (:raw (filter-box "Filter channels" "#channels .channel"))
    (:raw (funcall live "channels"))))

(defun events-page (live)
  (html (:raw (page-head "Events" "The last 100 things that happened, newest first. Times in UTC."))
    (:raw (filter-box "Filter events" "#activity li"))
    (:section :class "card" (:raw (funcall live "activity")))))

(defun accounts-page (live)
  (html (:raw (page-head "Accounts" "Changes take effect straight away."))
    (:raw (funcall live "accounts"))
    (:raw (form-card "add-account" "Add an account" "/action/console/add-account"
                     (concatenate 'string
                                  (field "name" "Name" :maxlength "30" :autocomplete "off"
                                                       :autocapitalize "none" :spellcheck "false")
                                  (password-fields))
                     "Add account"
                     (html (:span "Administrators are chosen with the " (:code "--admins")
                             " option when CLoister starts."))))))

(defun bans-page (live)
  (html (:raw (page-head "Bans" "Addresses that can't connect."))
    (:raw (funcall live "bans"))
    (:raw (form-card "add-ban" "Ban an address" "/action/console/ban"
                     (field "mask" "Address" :placeholder "203.0.113.*" :maxlength "50"
                                             :autocomplete "off" :spellcheck "false")
                     "Ban address"
                     "Use * and ? as wildcards. Anyone connected from a matching address is disconnected."))))

(defun account-page (name)
  (html (:raw (page-head name "Change this account's password."))
    (:raw (form-card "change-password" "New password" "/action/console/change-password"
                     (concatenate 'string
                                  (html (:input :type "hidden" :name "name" :value name))
                                  (password-fields))
                     "Change password"
                     "Anyone using this account is disconnected, and signs in again with the new password."))))

;;; --- Signing in ---

(comp:defcomponent login-form
  :id "login-form"
  :slots ((problem :initform nil :accessor login-problem))
  :render
  (html
    (:div :id (comp:component-id self) :class "login-page"
      (:div :class "intro ocean"
        (:raw *waves*) (:raw (brand))
        (:h1 "Keep the peace." (:span "Quietly."))
        (:small "Paren.Works / IRC server"))
      (:raw (theme-switch))
      (:div :class "login-box"
        (:div :class "kicker" "Server administration")
        (:h2 "Sign in")
        (:p :class "tagline" "Use a CLoister administrator account.")
        (when (login-problem self)
          (:div :role "alert" :class "login-error" (login-problem self)))
        (:form :method "post" :data-form-only "true" :data-on-submit "/action/login-form/login"
          (:raw (field "name" "Account" :autocomplete "username" :autocapitalize "none"
                                        :spellcheck "false" :autofocus t))
          (:raw (field "password" "Password" :type "password"
                                             :autocomplete "current-password"))
          (:button :type "submit" :class "login-btn" :data-disable-during-request t
                   "Sign in"))))))
