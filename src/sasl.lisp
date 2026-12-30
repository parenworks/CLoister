;;;; sasl.lisp - SASL PLAIN authentication for CLoister

(in-package #:cloister)

(defvar *sasl-users* (make-hash-table :test #'equal)
  "Case-folded account name -> (display name . PBKDF2 password hash).")

(defparameter *sasl-iterations* 20000
  "PBKDF2 iterations for new password hashes.")

(defparameter *sasl-max-length* 2048
  "Longest base64 payload accepted from a client.")

(defun sasl-enabled-p ()
  (plusp (hash-table-count *sasl-users*)))

(defun hash-password (password)
  (ironclad:pbkdf2-hash-password-to-combined-string
   (octets password) :digest 'ironclad:sha256 :iterations *sasl-iterations*))

(defun set-sasl-hash (name hash)
  (setf (gethash (irc-downcase name) *sasl-users*) (cons name hash)))

(defun add-sasl-user (name password)
  "Let NAME log in with PASSWORD. Only a hash is kept."
  (set-sasl-hash name (hash-password password))
  name)

(defun load-sasl-users (path)
  "Load accounts from PATH, one NAME:HASH per line."
  (dolist (line (uiop:read-file-lines path))
    (let ((colon (position #\: line)))
      (when colon
        (set-sasl-hash (subseq line 0 colon) (subseq line (1+ colon)))))))

(defun check-plain (payload)
  "Return the account name for a valid base64 PLAIN PAYLOAD, or NIL."
  (let* ((parts (split-sequence:split-sequence
                 (code-char 0)
                 (babel:octets-to-string
                  (cl-base64:base64-string-to-usb8-array payload)
                  :encoding :utf-8)))
         (user (and (= (length parts) 3)
                    (gethash (irc-downcase (second parts)) *sasl-users*))))
    (when (and user
               (ironclad:pbkdf2-check-password (octets (third parts)) (cdr user)))
      (car user))))

(defun finish-sasl (session payload)
  (setf (session-sasl-buffer session) nil)
  (let ((account (ignore-errors (check-plain payload))))
    (cond
      (account
       (setf (session-account session) account)
       (send-numeric session "900" (session-prefix session) account
                     (format nil "You are now logged in as ~a" account))
       (send-numeric session "903" "SASL authentication successful"))
      (t (send-numeric session "904" "SASL authentication failed")))))

(defun cmd-authenticate (session param)
  "Handle AUTHENTICATE: a mechanism name, then base64 in 400-byte chunks."
  (let ((param (or param ""))
        (buffer (session-sasl-buffer session)))
    (cond
      ((not (and (sasl-enabled-p) (has-cap-p session "sasl")))
       (send-numeric session "904" "SASL authentication failed"))
      ((session-account session)
       (send-numeric session "907" "You have already authenticated using SASL"))
      ((string= param "*")
       (setf (session-sasl-buffer session) nil)
       (send-numeric session "906" "SASL authentication aborted"))
      ((null buffer)
       (cond
         ((string-equal param "PLAIN")
          (setf (session-sasl-buffer session) "")
          (send-raw session "AUTHENTICATE +"))
         (t (send-numeric session "908" "PLAIN" "are available SASL mechanisms")
            (send-numeric session "904" "SASL authentication failed"))))
      ((> (+ (length buffer) (length param)) *sasl-max-length*)
       (setf (session-sasl-buffer session) nil)
       (send-numeric session "905" "SASL message too long"))
      (t
       (unless (string= param "+")
         (setf buffer (concatenate 'string buffer param)
               (session-sasl-buffer session) buffer))
       ;; A full 400-byte chunk means more follows.
       (unless (= (length param) 400)
         (finish-sasl session buffer))))))
