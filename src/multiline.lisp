;;;; multiline.lisp - IRCv3 draft/multiline for CLoister

(in-package #:cloister)

(defun cmd-batch (session params)
  "Open (+ref) or close (-ref) a client's draft/multiline batch."
  (let* ((ref (or (first params) ""))
         (id (string-left-trim "+-" ref))
         (batch (session-multiline session)))
    (cond
      ((and (alexandria:starts-with #\+ ref)
            (equal (second params) "draft/multiline") (third params))
       (setf (session-multiline session)
             (list :id id :target (third params) :command nil :lines '())))
      ((and (alexandria:starts-with #\- ref) batch (string= id (getf batch :id)))
       (setf (session-multiline session) nil)
       (when (getf batch :lines)
         (deliver-multiline session batch))))))

(defun collect-multiline (session command tags text)
  "Hold TEXT when TAGS place it in SESSION's open batch. Returns true if held."
  (let ((batch (session-multiline session)))
    (when (and batch (equal (tag-value tags "batch") (getf batch :id)))
      (let* ((concat-p (and (assoc "draft/multiline-concat" tags :test #'string=) t))
             (lines (cons (cons (or text "") concat-p) (getf batch :lines)))
             (problem (cond
                        ((> (length lines) *multiline-max-lines*)
                         (list "MULTILINE_MAX_LINES" *multiline-max-lines*))
                        ((> (reduce #'+ lines :key (lambda (l) (length (octets (car l)))))
                            *multiline-max-bytes*)
                         (list "MULTILINE_MAX_BYTES" *multiline-max-bytes*)))))
        (cond
          (problem
           (setf (session-multiline session) nil)
           (send-fail session "BATCH" (first problem) (second problem)
                      "Multiline message is too long"))
          (t (setf (getf batch :lines) lines
                   (getf batch :command) command
                   (session-multiline session) batch))))
      t)))

(defun joined-lines (lines)
  "Merge concat continuations in LINES (oldest first) into whole lines."
  (let ((out '()))
    (loop for (text . concat-p) in lines
          do (if (and concat-p out)
                 (setf (first out) (concatenate 'string (first out) text))
                 (push text out)))
    (nreverse out)))

(defun deliver-multiline (session batch)
  "Send a finished BATCH on: whole to multiline clients, line by line to
the rest. History keeps the line-by-line form."
  (let ((target (find-message-target session (getf batch :target))))
    (when target
      (let* ((lines (reverse (getf batch :lines)))
             (name (target-name target))
             (tags (stamp-tags session))
             (ref (new-batch-ref))
             (source (session-prefix session))
             (message (lambda (text) (format nil ":~a ~a ~a :~a" source
                                             (getf batch :command) name text)))
             (plain (loop for text in (remove "" (joined-lines lines) :test #'string=)
                          for first = t then nil
                          collect (cons (funcall message text)
                                        (if first tags (stamp-tags session))))))
        (dolist (recipient (recipients session target))
          (cond
            ((and (has-cap-p recipient "draft/multiline") (has-cap-p recipient "batch"))
             (send-tagged recipient
                          (format nil ":~a BATCH +~a draft/multiline ~a" source ref name)
                          tags)
             (loop for (text . concat-p) in lines
                   do (send-tagged recipient (funcall message text)
                                   `(("batch" . ,ref)
                                     ,@(when concat-p '(("draft/multiline-concat"))))))
             (send-server recipient "BATCH -~a" ref))
            (t (loop for (line . line-tags) in plain
                     do (send-tagged recipient line line-tags)))))
        (when (channel-p target)
          (loop for (line . line-tags) in plain
                do (record-channel-history target line line-tags)))))))
