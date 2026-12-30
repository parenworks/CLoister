;;;; monitor.lisp - IRCv3 MONITOR for CLoister

(in-package #:cloister)

(defparameter *monitor-limit* 100
  "Nicks one client may watch.")

(defun nick= (a b)
  (string= (irc-downcase a) (irc-downcase b)))

(defun online-session (nick)
  "Return the registered session using NICK, or NIL."
  (let ((session (find-session-by-nick nick)))
    (and session (session-registered-p session) session)))

(defun send-monitor-status (session nicks)
  "Tell SESSION which of NICKS are online (730) and offline (731)."
  (dolist (nick nicks)
    (let ((online (online-session nick)))
      (if online
          (send-numeric session "730" (session-prefix online))
          (send-numeric session "731" nick)))))

(defun monitor-add (session nicks)
  (let ((added '()))
    (loop for (nick . rest) on nicks
          do (cond
               ((member nick (session-monitors session) :test #'nick=))
               ((>= (length (session-monitors session)) *monitor-limit*)
                (send-numeric session "734" *monitor-limit*
                              (format nil "~{~a~^,~}" (cons nick rest))
                              "Monitor list is full")
                (return))
               (t (push nick (session-monitors session))
                  (push nick added))))
    (send-monitor-status session (nreverse added))))

(defun cmd-monitor (session params)
  "Handle MONITOR + - C L S."
  (let ((subcommand (string-upcase (or (first params) "")))
        (nicks (remove "" (split-sequence:split-sequence #\, (or (second params) ""))
                       :test #'string=)))
    (cond
      ((string= subcommand "+") (monitor-add session nicks))
      ((string= subcommand "-")
       (setf (session-monitors session)
             (set-difference (session-monitors session) nicks :test #'nick=)))
      ((string= subcommand "C") (setf (session-monitors session) '()))
      ((string= subcommand "L")
       (dolist (nick (session-monitors session))
         (send-numeric session "732" nick))
       (send-numeric session "733" "End of MONITOR list"))
      ((string= subcommand "S")
       (send-monitor-status session (session-monitors session)))
      (t (send-numeric session "461" "MONITOR" "Not enough parameters")))))

(defun notify-monitors (nick)
  "Tell everyone watching NICK whether it is now online."
  (dolist (session (alexandria:hash-table-values *sessions*))
    (when (member nick (session-monitors session) :test #'nick=)
      (send-monitor-status session (list nick)))))
