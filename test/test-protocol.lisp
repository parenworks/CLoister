;;;; test/test-protocol.lisp - Protocol parsing/formatting tests

(in-package #:cloister-tests)

(def-suite cloister-protocol-tests
  :description "IRC message parsing and formatting."
  :in cloister-tests)

(in-suite cloister-protocol-tests)

(test parse-plain-privmsg
  "A plain PRIVMSG parses into command and params."
  (let ((msg (parse-message "PRIVMSG #chan :hello world")))
    (is (string= "PRIVMSG" (irc-message-command msg)))
    (is (equal '("#chan" "hello world") (irc-message-params msg)))
    (is (null (irc-message-tags msg)))
    (is (null (irc-message-source msg)))))

(test parse-sourced-with-tags
  "Tags, source, command and params all parse."
  (let ((msg (parse-message
              "@msgid=abc;time=2026-12-05T10:00:00.000Z :nick!~u@host PRIVMSG #chan :hi")))
    (is (equal '(("msgid" . "abc")
                 ("time" . "2026-12-05T10:00:00.000Z"))
               (irc-message-tags msg)))
    (is (string= "nick!~u@host" (irc-message-source msg)))
    (is (string= "PRIVMSG" (irc-message-command msg)))
    (is (equal '("#chan" "hi") (irc-message-params msg)))))

(test parse-source-components
  "Source prefixes split into nick, user and host."
  (let ((source (parse-source "nick!~user@example.com")))
    (is (string= "nick" (irc-source-nick source)))
    (is (string= "~user" (irc-source-user source)))
    (is (string= "example.com" (irc-source-host source)))))

(test format-round-trip
  "Format then parse yields the same command and params."
  (let* ((original (make-irc-message
                    :tags '(("msgid" . "x1"))
                    :source "nick!u@h"
                    :command "PRIVMSG"
                    :params '("#chan" "hello there")))
         (formatted (format-message original))
         (reparsed (parse-message formatted)))
    (is (string= "PRIVMSG" (irc-message-command reparsed)))
    (is (equal '("#chan" "hello there") (irc-message-params reparsed)))
    (is (string= "nick!u@h" (irc-message-source reparsed)))
    (is (string= "x1" (tag-value (irc-message-tags reparsed) "msgid")))))

(test tag-escaping
  "Tag values escape semicolons, spaces and backslashes."
  (let ((tags (format-tags '(("k" . "a b;c\\d")))))
    (is (string= "k=a\\sb\\:c\\\\d" tags))
    (is (equal '(("k" . "a b;c\\d")) (parse-tags "k=a\\sb\\:c\\\\d")))))

(test valueless-tag
  "Tags without values parse to a nil value."
  (let ((tags (parse-tags "batch;draft/multiline-concat")))
    (is (null (cdr (assoc "batch" tags :test #'string=))))
    (is (null (cdr (assoc "draft/multiline-concat" tags :test #'string=))))))

(test trailing-colon-param
  "A param containing spaces is emitted with the colon prefix."
  (let ((formatted (format-message
                    (make-irc-message :command "PRIVMSG"
                                       :params '("#chan" "one two")))))
    (is (search "PRIVMSG #chan :one two" formatted))))
