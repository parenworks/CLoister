;;;; access.lisp - Who may connect: limits per address, server bans, admins

(in-package #:cloister)

(defparameter *max-connections* 256
  "Connections accepted in total.")

(defparameter *max-per-address* 8
  "Connections accepted at once from one address.")

(defparameter *max-new-per-minute* 20
  "Connections accepted per minute from one address.")

(defparameter *max-failed-logins* 10
  "Failed logins allowed from one address in *FAILED-LOGIN-WINDOW*.")

(defparameter *failed-login-window* 600
  "Seconds for which a failed login counts against its address.")

(defparameter *trusted-addresses* '("127.0.0.1")
  "Addresses exempt from the per-address limits, such as a local bouncer.")

(defvar *login-required* nil
  "When true, clients must log in to an account to finish connecting.")

(defvar *admins* '()
  "Names of the accounts that may use KILL, KLINE and UNKLINE.")

(defvar *server-bans* '()
  "Address masks that may not connect.")

(defvar *server-bans-file* nil
  "Where *SERVER-BANS* is kept, one mask per line, or NIL.")

(defstruct visitor
  "What we remember about an address."
  (open 0 :type integer)                ; connections now open
  (arrivals '() :type list)             ; times of recent connections
  (failures '() :type list)             ; times of recent failed logins
  refusal)                              ; why we last refused it, once logged

(defvar *visitors* (make-hash-table :test #'equal)
  "Address -> visitor. Guarded by the state lock.")

(defun find-visitor (address)
  (or (gethash address *visitors*)
      (setf (gethash address *visitors*) (make-visitor))))

(defun trusted-p (address)
  (member address *trusted-addresses* :test #'string=))

(defun recent (times seconds)
  (let ((since (- (get-universal-time) seconds)))
    (remove-if (lambda (time) (< time since)) times)))

(defun recent-failures (address)
  (recent (visitor-failures (find-visitor address)) *failed-login-window*))

(defun address-mask (mask)
  "The address part of MASK, so *!*@1.2.3.4 works as well as 1.2.3.4."
  (and mask (subseq mask (1+ (or (position #\@ mask :from-end t) -1)))))

(defun server-banned-p (address)
  (some (lambda (mask) (mask-match-p mask address)) *server-bans*))

(defun refusal (address)
  "Why ADDRESS may not connect now, or NIL if it may."
  (let ((visitor (find-visitor address)))
    (cond
      ((server-banned-p address) "banned")
      ((>= (loop for v being the hash-values of *visitors* sum (visitor-open v))
           *max-connections*)
       "server full")
      ((trusted-p address) nil)
      ((>= (visitor-open visitor) *max-per-address*) "too many connections")
      ((>= (length (recent (visitor-arrivals visitor) 60)) *max-new-per-minute*)
       "connecting too often"))))

(defun admit (address)
  "Count a new connection from ADDRESS. Returns true if it is allowed.
Caller holds the state lock and calls DEPART later if so."
  (let ((visitor (find-visitor address))
        (refusal (refusal address)))
    (cond
      (refusal
       ;; Log the first refusal only, or an attacker could fill the disk.
       (unless (equal refusal (visitor-refusal visitor))
         (log-event "Refusing ~a: ~a" address refusal))
       (setf (visitor-refusal visitor) refusal)
       nil)
      (t (setf (visitor-refusal visitor) nil
               (visitor-arrivals visitor)
               (cons (get-universal-time) (recent (visitor-arrivals visitor) 60)))
         (incf (visitor-open visitor))
         t))))

(defun depart (address)
  "Note that a connection from ADDRESS closed. Caller holds the state lock."
  (let ((visitor (find-visitor address)))
    (setf (visitor-open visitor) (max 0 (1- (visitor-open visitor))))))

(defun forget-old-visitors ()
  "Drop addresses with nothing recent to remember. Caller holds the state lock."
  (loop for address being the hash-keys of *visitors* using (hash-value visitor)
        when (and (zerop (visitor-open visitor))
                  (null (recent (visitor-arrivals visitor) 60))
                  (null (recent (visitor-failures visitor) *failed-login-window*)))
          collect address into old
        finally (dolist (address old) (remhash address *visitors*))))

;;; --- Logins ---

(defun may-try-login-p (address)
  (or (trusted-p address)
      (< (length (recent-failures address)) *max-failed-logins*)))

(defun record-failed-login (address)
  (setf (visitor-failures (find-visitor address))
        (cons (get-universal-time) (recent-failures address))))

(defun admin-name-p (account)
  (and (member account *admins* :test #'nick=) t))

(defun admin-p (session)
  (and (session-account session) (admin-name-p (session-account session))))

;;; --- Server bans ---

(defun load-server-bans (path)
  (setf *server-bans-file* path
        *server-bans* (when (probe-file path)
                        (remove "" (uiop:read-file-lines path) :test #'string=))))

(defun replace-file (path lines)
  "Write LINES to PATH, private to this user, so that a crash or a full
disk leaves the old file whole."
  (let* ((path (namestring (or (probe-file path) path)))
         (new (concatenate 'string path ".new")))
    (with-open-file (out new :direction :output :if-exists :supersede
                             :external-format :utf-8)
      (sb-posix:chmod new #o600)
      (format out "~{~a~%~}" lines))
    (sb-posix:rename new path)))

(defun update-server-bans (masks)
  "Save MASKS, then put them into effect. Caller holds the state lock."
  (when *server-bans-file*
    (replace-file *server-bans-file* masks))
  (setf *server-bans* masks))
