;;;; web/chrome.lisp - The frame around every page. The design is CLoak's.

(in-package #:cloister.web)

(defmacro html (&body body)
  `(spinneret:with-html-string ,@body))

(defparameter *sections*
  '(("Monitor" ("overview" "Overview" "/") ("people" "People" "/people")
     ("channels" "Channels" "/channels") ("events" "Events" "/events"))
    ("Manage" ("accounts" "Accounts" "/accounts") ("bans" "Bans" "/bans")))
  "Navigation: each section has pages of (ID LABEL PATH).")

(defparameter *icons*
  '(("overview" . "M3 3h7v7H3zM14 3h7v7h-7zM3 14h7v7H3zM14 14h7v7h-7z")
    ("people" . "M2 20v-1q0-5 6-5t6 5v1M8 4a4 4 0 1 0 .01 0M16 5q6 3 0 6M17 14q5 1 5 6")
    ("channels" . "M10 3 6 21M18 3l-4 18M4 9h17M3 15h17")
    ("events" . "M8 5h13M8 12h13M8 19h13M3 5h.5M3 12h.5M3 19h.5")
    ("accounts" . "M14 11a5 5 0 1 0-4.5 3L12 17h3v3h3v2h4v-4l-8-7ZM8 9h.01")
    ("bans" . "M12 3a9 9 0 1 0 .01 0M5.6 5.6l12.8 12.8")
    ("theme" . "M12 7a5 5 0 1 0 .01 0M12 2v2m0 16v2M2 12h2m16 0h2M5 5l1 1m12 12 1 1M5 19l1-1M18 6l1-1")
    ("exit" . "M10 4H4v16h6m-1-8h12m-5-5 5 5-5 5")
    ("arrow" . "M4 12h16m-6-6 6 6-6 6")
    ("menu" . "M3 6h18M3 12h18M3 18h18")))

(defun icon (name)
  (format nil "<svg class=\"icon\" aria-hidden=\"true\" viewBox=\"0 0 24 24\"><path d=\"~a\"/></svg>"
          (alex:assoc-value *icons* name :test #'string=)))

(defun waves ()
  (with-output-to-string (s)
    (write-string "<svg class='waves' viewBox='0 0 1000 300' preserveAspectRatio='none' fill='none' aria-hidden='true'>" s)
    (dotimes (i 35)
      (format s "<path d='M-50 ~d C230 ~d 285 ~d 522 ~d S810 ~d 1050 ~d' stroke='~a' stroke-width='.8' opacity='.24'/>"
              (+ 130 (* 5 i)) (+ -50 (* 10 i)) (- 385 (* i 4)) (+ 190 (* i 3))
              (+ 10 (* i 8)) (+ 71 (* i 5)) (if (< i 30) "#64cfed" "#edac85")))
    (write-string "</svg>" s)))

(defparameter *waves* (waves))

(defun utc (time)
  (multiple-value-bind (s m h day month year) (decode-universal-time time 0)
    (format nil "~4,'0d-~2,'0d-~2,'0d ~2,'0d:~2,'0d:~2,'0d" year month day h m s)))

(defun brand ()
  (html (:a :href "/" :class "brand"
          (:img :src "/assets/mark.svg" :alt "" :width 38 :height 38) "CLoister")))

(defun theme-switch ()
  (html (:button :class "theme" :type "button" :title "Switch colour theme"
                 :aria-label "Switch colour theme" (:raw (icon "theme")))))

(defun frame (page user content)
  "Wrap CONTENT in the navigation, with PAGE marked as current."
  (let* ((section (find-if (lambda (s) (assoc page (rest s) :test #'string=)) *sections*))
         (label (second (assoc page (rest section) :test #'string=))))
    (html
      (:div :class "app-shell"
        (:a :href "#content" :class "skip" "Skip navigation")
        (:nav :id "sidebar" :class "sidebar" :aria-label "Panel"
          (:raw (brand))
          (:div :class "sidebar-nav"
            (dolist (section *sections*)
              (:div :class "nav-section" (first section))
              (loop for (id label path) in (rest section)
                    do (:a :href path :class "nav-item"
                           :aria-current (when (string= id page) "page")
                           (:raw (icon id)) label))))
          (:div :class "sidebar-footer"
            (:div :class "avatar" (string-upcase (subseq user 0 (min 2 (length user)))))
            (:div (:strong user) (:small "Administrator"))
            (:a :href "/logout" :title "Sign out" :aria-label "Sign out" (:raw (icon "exit")))))
        (:div :class "workspace"
          (:header :class "bar"
            (:button :type "button" :class "menu" :aria-label "Toggle navigation"
                     :aria-controls "sidebar" :aria-expanded "false" (:raw (icon "menu")))
            (:span :class "crumb" (first section)) (:span :class "slash" "/") (:strong label)
            (:div :class "tools"
              (:span :hidden t :id "console")
              (:span :class "stream" :id "stream" "Connecting")
              (:time :id "utc" :aria-label "UTC time")
              (:raw (theme-switch))))
          (:main :class "main-content" :id "content"
            (:div :id "form-notice" :aria-live "polite")
            (:raw content))
          (:footer (:span "CLoister 0.1.0") (:span "Paren.Works / Fluxion")))))))
