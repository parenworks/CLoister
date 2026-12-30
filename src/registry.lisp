;;;; registry.lisp - Global state: sessions, nicks and channels

(in-package #:cloister)

(defvar *state-lock* (bt:make-lock "cloister-state")
  "Global lock serializing all registry access. Thread-per-connection
with one state lock: correctness first, and plenty fast for a
personal network.")

(defvar *sessions* (make-hash-table :test #'equal)
  "UID -> session map.")

(defvar *nicks* (make-hash-table :test #'equal)
  "Case-folded nick -> UID map.")

(defvar *channels* (make-hash-table :test #'equal)
  "Case-folded channel name -> channel struct map.")

(defstruct channel
  "A channel and its membership."
  name                                 ; display name (as first joined)
  topic
  (members '() :type list)             ; list of UIDs
  (operators '() :type list)           ; list of UIDs with +o
  (voiced '() :type list)              ; list of UIDs with +v
  (key nil :type (or null string))     ; channel key (+k)
  (limit nil :type (or null integer))  ; member limit (+l)
  (bans '() :type list)               ; ban masks (+b)
  (history (make-array 0 :adjustable t :fill-pointer 0)
           :type vector))               ; message history ring buffer

(defun irc-downcase (string)
  "ASCII casemapping fold for nick/channel comparison."
  (map 'string (lambda (c)
                 (if (char<= #\A c #\Z) (code-char (+ 32 (char-code c))) c))
       string))

(defun valid-nick-p (nick)
  "Minimal RFC 1459 nick validation: 1-30 chars, letter/special first."
  (and (<= 1 (length nick) 30)
       (let ((first (char nick 0)))
         (or (char<= #\a first #\z) (char<= #\A first #\Z)
             (find first "[]\\`_^{|}")))
       (every (lambda (c)
                (or (char<= #\a c #\z) (char<= #\A c #\Z)
                    (char<= #\0 c #\9) (find c "-_[]\\`^{|}")))
              nick)))

(defun valid-channel-name-p (name)
  "A channel starts with # or & and has no spaces or commas."
  (and (plusp (length name))
       (member (char name 0) '(#\# #\&))
       (not (find #\Space name))
       (not (find #\, name))
       (<= (length name) 50)))

(defun find-session-by-nick (nick)
  "Look up the session for NICK, or NIL."
  (let ((uid (gethash (irc-downcase nick) *nicks*)))
    (and uid (gethash uid *sessions*))))

(defun nick-in-use-p (nick)
  "Return T when NICK is taken by a connected session."
  (and (gethash (irc-downcase nick) *nicks*) t))

(defun register-nick (session nick)
  "Record SESSION's nick in the nick table. Caller holds the state lock."
  (setf (gethash (irc-downcase nick) *nicks*) (session-uid session)))

(defun unregister-nick (nick)
  "Remove NICK from the nick table. Caller holds the state lock."
  (remhash (irc-downcase nick) *nicks*))

(defun add-session (session)
  "Add SESSION to the registry. Caller holds the state lock."
  (setf (gethash (session-uid session) *sessions*) session))

(defun find-channel (name)
  "Look up the channel NAME, or NIL."
  (and name (gethash (irc-downcase name) *channels*)))

(defun channel-member-p (channel session)
  (and (member (session-uid session) (channel-members channel) :test #'string=) t))

(defun channel-operator-p (channel session)
  (and (member (session-uid session) (channel-operators channel) :test #'string=) t))

(defun channel-voiced-p (channel session)
  (and (member (session-uid session) (channel-voiced channel) :test #'string=) t))

(defun leave-channel (session channel)
  "Remove SESSION from CHANNEL, dropping the channel once it is empty.
Caller holds the state lock."
  (flet ((without (uids) (remove (session-uid session) uids :test #'string=)))
    (setf (channel-members channel) (without (channel-members channel))
          (channel-operators channel) (without (channel-operators channel))
          (channel-voiced channel) (without (channel-voiced channel))))
  (setf (session-channels session)
        (remove (channel-name channel) (session-channels session) :test #'string=))
  (unless (or (channel-members channel) (keep-empty-channel-p channel))
    (remhash (irc-downcase (channel-name channel)) *channels*)))

(defun remove-session (session)
  "Remove SESSION and all its registrations. Caller holds the state lock."
  (remhash (session-uid session) *sessions*)
  ;; Only clear the nick mapping if we still own it (renames).
  (when (and (session-nick session)
             (equal (gethash (irc-downcase (session-nick session)) *nicks*)
                    (session-uid session)))
    (unregister-nick (session-nick session)))
  (dolist (channel-name (session-channels session))
    (let ((channel (find-channel channel-name)))
      (when channel (leave-channel session channel)))))

(defun get-or-create-channel (name)
  "Return the channel for NAME, creating it when new."
  (or (gethash (irc-downcase name) *channels*)
      (let ((channel (make-channel :name name :topic nil :members '())))
        (setf (gethash (irc-downcase name) *channels*) channel)
        channel)))

(defun channel-members-sessions (channel)
  "Return the member session objects for CHANNEL."
  (remove nil (mapcar (lambda (uid) (gethash uid *sessions*))
                      (channel-members channel))))

(defun clear-registry ()
  "Reset all registry state (tests)."
  (clrhash *sessions*)
  (clrhash *nicks*)
  (clrhash *channels*))


;;; --- Channel persistence (via organon) ---

(defparameter *persistence-file* nil
  "Path to persist channel state. When nil, persistence is disabled.")

(defun keep-empty-channel-p (channel)
  "Empty channels are kept when they hold settings worth persisting."
  (and *persistence-file*
       (or (channel-topic channel) (channel-key channel)
           (channel-limit channel) (channel-bans channel))
       t))

(defun save-channel-state ()
  "Write all channel state to *persistence-file* as org format."
  (when *persistence-file*
    (let ((channels '()))
      (maphash (lambda (key channel)
                 (declare (ignore key))
                 (push channel channels))
               *channels*)
      (with-open-file (out *persistence-file*
                           :direction :output
                           :if-exists :supersede
                           :external-format :utf-8)
        (dolist (channel channels)
          (format out "* ~a~%" (channel-name channel))
          (format out ":PROPERTIES:~%")
          (format out ":TOPIC: ~a~%" (or (channel-topic channel) ""))
          (format out ":KEY: ~a~%" (or (channel-key channel) ""))
          (format out ":LIMIT: ~a~%" (or (channel-limit channel) ""))
          (format out ":BANS: ~{~a~^,~}~%" (channel-bans channel))
          (format out ":END:~%~%"))))))

(defun load-channel-state ()
  "Read channel state from *persistence-file*."
  (when (and *persistence-file* (probe-file *persistence-file*))
    (let ((doc (organon:parse-org
                (uiop:read-file-string *persistence-file* :external-format :utf-8))))
      (dolist (hl (organon:find-headlines doc))
        (let* ((name (organon:headline-title hl))
               (drawer (organon:headline-properties hl)))
          (when (and (valid-channel-name-p name) drawer)
            (let ((channel (get-or-create-channel name)))
              (let ((topic (cdr (assoc "TOPIC" (organon:property-drawer-properties drawer)
                                        :test #'string=)))
                    (key (cdr (assoc "KEY" (organon:property-drawer-properties drawer)
                                     :test #'string=)))
                    (limit (cdr (assoc "LIMIT" (organon:property-drawer-properties drawer)
                                       :test #'string=)))
                    (bans (cdr (assoc "BANS" (organon:property-drawer-properties drawer)
                                      :test #'string=))))
                (when (and topic (plusp (length topic)))
                  (setf (channel-topic channel) topic))
                (when (and key (plusp (length key)))
                  (setf (channel-key channel) key))
                (when limit
                  (let ((n (parse-integer limit :junk-allowed t)))
                    (when n (setf (channel-limit channel) n))))
                (when (and bans (plusp (length bans)))
                  (setf (channel-bans channel)
                        (split-sequence:split-sequence #\, bans)))))))))))
