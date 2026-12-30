;;;; package.lisp - Package definitions for CLoister

(defpackage #:cloister.protocol
  (:use #:cl)
  (:export #:irc-message
           #:make-irc-message
           #:irc-message-tags
           #:irc-message-source
           #:irc-message-command
           #:irc-message-params
           #:irc-source
           #:irc-source-nick
           #:irc-source-user
           #:irc-source-host
           #:parse-message
           #:format-message
           #:parse-source
           #:source-nick
           #:parse-tags
           #:format-tags
           #:tag-value))

(defpackage #:cloister
  (:use #:cl #:cloister.protocol)
  (:export #:start
           #:stop
           #:main
           #:*config*
           #:*persistence-file*
           #:add-sasl-user))
