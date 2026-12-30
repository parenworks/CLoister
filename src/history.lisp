;;;; history.lisp - Channel history and IRCv3 CHATHISTORY for CLoister

(in-package #:cloister)

(defparameter *channel-history-limit* 100
  "Maximum messages stored per channel.")

(defun record-channel-history (channel line tags)
  "Append LINE and its TAGS to CHANNEL's history, dropping the oldest."
  (let ((history (channel-history channel)))
    (when (>= (fill-pointer history) *channel-history-limit*)
      (replace history history :start2 1)
      (decf (fill-pointer history)))
    (vector-push-extend (cons line tags) history)))

(defun entry-tag (entry name)
  (tag-value (cdr entry) name))

(defun parse-selector (text)
  "Parse timestamp=... or msgid=... into (KIND . VALUE), or NIL."
  (let ((equals (position #\= (or text ""))))
    (when equals
      (let ((kind (subseq text 0 equals)))
        (when (member kind '("timestamp" "msgid") :test #'string=)
          (cons kind (subseq text (1+ equals))))))))

(defun compare-selector (entry selector entries)
  "Return -1, 0 or 1 as ENTRY is before, at or after SELECTOR in ENTRIES.
An unknown msgid compares as NIL."
  (flet ((order (a b test-less) (cond ((funcall test-less a b) -1)
                                      ((funcall test-less b a) 1)
                                      (t 0))))
    (if (string= (car selector) "timestamp")
        (order (entry-tag entry "time") (cdr selector)
               (lambda (a b) (and (string< a b) t)))
        (let ((at (position (cdr selector) entries :test #'equal
                            :key (lambda (e) (entry-tag e "msgid")))))
          (and at (order (position entry entries) at #'<))))))

(defun take-first (n list) (subseq list 0 (min n (length list))))
(defun take-last (n list) (last list n))

(defun select-history (entries subcommand selectors limit)
  "Return the ENTRIES that SUBCOMMAND asks for, oldest first."
  (flet ((side (selector wanted)
           (remove-if-not (lambda (e)
                            (eql wanted (compare-selector e selector entries)))
                          entries)))
    (let ((a (first selectors)) (b (second selectors)))
      (cond
        ((string= subcommand "LATEST")
         (take-last limit (if a (side a 1) entries)))
        ((string= subcommand "BEFORE") (take-last limit (side a -1)))
        ((string= subcommand "AFTER") (take-first limit (side a 1)))
        (t (let ((forward (intersection (side a 1) (side b -1)))
                 (backward (intersection (side a -1) (side b 1))))
             (flet ((ordered (found) (remove-if-not (lambda (e) (member e found)) entries)))
               (if forward
                   (take-first limit (ordered forward))
                   (take-last limit (ordered backward))))))))))

(defun new-batch-ref ()
  (format nil "~(~36r~)" (random (expt 36 8))))

(defun send-history-batch (session target entries)
  "Send ENTRIES to SESSION inside a chathistory batch."
  (let ((ref (new-batch-ref))
        (batch-p (has-cap-p session "batch")))
    (when batch-p
      (send-server session "BATCH +~a chathistory ~a" ref target))
    (dolist (entry entries)
      (send-tagged session (car entry) (acons "batch" ref (cdr entry))))
    (when batch-p
      (send-server session "BATCH -~a" ref))))

(defun send-history-targets (session)
  "Answer CHATHISTORY TARGETS with SESSION's channels that have history."
  (let ((ref (new-batch-ref)))
    (send-server session "BATCH +~a draft/chathistory-targets" ref)
    (dolist (name (session-channels session))
      (let* ((channel (find-channel name))
             (history (and channel (channel-history channel))))
        (when (and history (plusp (length history)))
          (send-tagged session
                       (server-line "CHATHISTORY TARGETS ~a ~a" name
                                    (entry-tag (aref history (1- (length history))) "time"))
                       (list (cons "batch" ref))))))
    (send-server session "BATCH -~a" ref)))

(defun cmd-chathistory (session params)
  "Handle CHATHISTORY LATEST, BEFORE, AFTER, BETWEEN and TARGETS."
  (let* ((subcommand (string-upcase (or (first params) "")))
         (target (second params))
         (channel (find-channel target))
         (bounds (if (string= subcommand "BETWEEN") 2 1))
         (texts (subseq params (min 2 (length params))
                        (min (+ 2 bounds) (length params))))
         (selectors (mapcar #'parse-selector texts))
         (limit (parse-integer (or (nth (+ 2 bounds) params) "") :junk-allowed t)))
    (cond
      ((string= subcommand "TARGETS") (send-history-targets session))
      ((not (member subcommand '("LATEST" "BEFORE" "AFTER" "BETWEEN") :test #'string=))
       (send-fail session "CHATHISTORY" "INVALID_PARAMS" subcommand "Unknown command"))
      ((not (and channel (channel-member-p channel session)))
       (send-fail session "CHATHISTORY" "INVALID_TARGET" subcommand (or target "*")
                  "Messages could not be retrieved"))
      ((or (null limit) (< limit 1) (/= (length texts) bounds)
           (and (member nil selectors)
                (not (and (string= subcommand "LATEST") (equal texts '("*"))))))
       (send-fail session "CHATHISTORY" "INVALID_PARAMS" subcommand "Invalid parameters"))
      (t
       (send-history-batch session (channel-name channel)
                           (select-history (coerce (channel-history channel) 'list)
                                           subcommand selectors
                                           (min limit *channel-history-limit*)))))))
