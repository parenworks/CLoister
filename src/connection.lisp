;;;; connection.lisp - Outgoing queues, so one client can't hold up another
;;;;
;;;; Nothing outside a session's own writer thread waits for its client.
;;;; Everyone else only queues lines. A client that lets its queue grow too
;;;; long, or stops reading or answering, is dropped.

(in-package #:cloister)

(defparameter *send-queue-limit* (* 1024 1024)
  "Characters that may wait for one client before it is dropped.")

(defparameter *write-timeout* 30
  "Seconds a client may take to accept a small batch of lines.")

(defparameter *registration-timeout* 60
  "Seconds a client has to finish registering.")

(defparameter *ping-interval* 120
  "Seconds of silence before a client is sent a PING. It is dropped after
twice as long.")

(defparameter *lines-per-write* 32)

(defvar *connections* '()
  "Every session with an open socket, including those saying goodbye.
Guarded by the state lock.")

(defvar *log-lock* (bt:make-lock "cloister-log"))

(defvar *recent-events* '()
  "The last 100 log lines, newest first, each (TIME . TEXT).")

(defun log-event (format-string &rest args)
  "Log one line, whichever thread calls. Clients supply some of the text,
so line breaks are removed and it is kept short."
  (let ((text (substitute-if #\Space (lambda (c) (< (char-code c) 32))
                             (apply #'format nil format-string args))))
    (setf text (subseq text 0 (min 300 (length text))))
    (bt:with-lock-held (*log-lock*)
      (setf *recent-events* (cons (cons (get-universal-time) text)
                                  (subseq *recent-events* 0
                                          (min 99 (length *recent-events*)))))
      (format *error-output* "[cloister] ~a~%" text)
      (force-output *error-output*))))

(defvar *deferred* nil
  "Set by a command to a function to call once the state lock is released.")

(defun hang-up (session &key (write t))
  "Shut SESSION's socket down, waking any thread waiting on it."
  (ignore-errors (iolib:shutdown (session-socket session) :read t :write write)))

(defun drop (session reason)
  "Cut SESSION off without waiting for it. Its own thread cleans up."
  (unless (session-drop-reason session)
    (setf (session-drop-reason session) reason)
    (hang-up session)))

(defun send-raw (session line)
  "Queue LINE for SESSION. Never waits for the client."
  (bt:with-lock-held ((session-queue-lock session))
    (unless (or (session-closing-since session) (session-drop-reason session))
      (incf (session-queued session) (+ 2 (length line)))
      (cond
        ((> (session-queued session) *send-queue-limit*)
         (setf (session-queue session) '())
         (drop session "Send queue exceeded"))
        (t (push line (session-queue session))
           (bt:condition-notify (session-queue-ready session)))))))

(defun close-when-sent (session)
  "Close SESSION once its queued lines are sent. Later lines are ignored."
  (bt:with-lock-held ((session-queue-lock session))
    (unless (session-closing-since session)
      (setf (session-closing-since session) (get-universal-time)))
    (bt:condition-notify (session-queue-ready session))))

(defun next-lines (session)
  "Wait for lines queued for SESSION and take them, oldest first.
Returns NIL when it is time to stop."
  (bt:with-lock-held ((session-queue-lock session))
    (loop until (or (session-queue session) (session-closing-since session)
                    (session-drop-reason session))
          do (bt:condition-wait (session-queue-ready session)
                                (session-queue-lock session)))
    (unless (session-drop-reason session)
      (nreverse (shiftf (session-queue session) '())))))

(defun write-lines (session lines)
  "Write LINES to SESSION a few at a time, noting when each write began."
  (loop while lines
        do (let ((batch (loop repeat *lines-per-write* while lines collect (pop lines))))
             (setf (session-writing-since session) (get-universal-time))
             (write-client-lines session batch)
             (setf (session-writing-since session) nil)
             (bt:with-lock-held ((session-queue-lock session))
               (decf (session-queued session)
                     (reduce #'+ batch :key (lambda (line) (+ 2 (length line)))))))))

(defun writer-loop (session)
  "Send SESSION's queued lines until it closes or its socket fails."
  (handler-case
      (loop for lines = (next-lines session)
            while lines do (write-lines session lines)
            ;; The reader sees the end of input and finishes the connection.
            finally (hang-up session :write nil))
    (error () (drop session "Connection closed"))))

(defun check-connection (session now)
  "Drop SESSION if it has stopped cooperating, or PING it if it is quiet."
  (flet ((past-p (since limit) (and since (> (- now since) limit))))
    (let ((heard (session-last-heard session)))
      (cond
        ((past-p (session-writing-since session) *write-timeout*)
         (drop session "Not reading"))
        ((past-p (session-closing-since session) *write-timeout*)
         (drop session "Connection closed"))
        ((session-closing-since session))
        ((not (session-registered-p session))
         (when (past-p (session-connected-at session) *registration-timeout*)
           (drop session "Registration timeout")))
        ((past-p heard (* 2 *ping-interval*)) (drop session "Ping timeout"))
        ((and (past-p heard *ping-interval*)
              (not (eql heard (session-pinged-for session))))
         (setf (session-pinged-for session) heard)
         (send-raw session (format nil "PING :~a" (config-name *config*))))))))

(defun watchdog-loop (interval)
  "Check every connection each INTERVAL seconds."
  (loop
    (sleep interval)
    (let ((now (get-universal-time)))
      (dolist (session (bt:with-lock-held (*state-lock*)
                         (forget-old-visitors)
                         *connections*))
        (check-connection session now)))))
