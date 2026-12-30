;;;; cloister.asd - ASDF system definition for CLoister IRC server

(defsystem "cloister"
  :name "cloister"
  :version "0.1.0"
  :author "Glenn Thompson"
  :license "MIT"
  :description "A Common Lisp IRC server (single-server, IRCv3-aware)"
  :long-description "CLoister is an IRC server written in Common Lisp. It
completes the parenworks Common Lisp IRC stack: CLatter/clatter.el (clients),
CLoak (bouncer) and CrafterBin (paste service). Single-server by design -
no server-to-server linking - with IRCv3 capabilities: message tags,
server-time, batch, echo-message, and draft/multiline."
  :depends-on ("iolib"
               "bordeaux-threads"
               "split-sequence"
               "alexandria"
               "babel"
               "ironclad"
               "cl-base64"
               "cl+ssl"
               "organon"
               "local-time")
  :serial t
  :components
  ((:module "src"
    :serial t
    :components ((:file "package")
                 (:file "config")
                 (:file "protocol")
                 (:file "session")
                 (:file "connection")
                 (:file "registry")
                 (:file "caps")
                 (:file "routing")
                 (:file "access")
                 (:file "sasl")
                 (:file "monitor")
                 (:file "history")
                 (:file "multiline")
                 (:file "commands")
                 (:file "listener")
                 (:file "main"))))
  :in-order-to ((test-op (test-op "cloister/test"))))

(defsystem "cloister/test"
  :depends-on ("cloister" "fiveam")
  :components ((:module "test"
                :serial t
                :components ((:file "package")
                             (:file "test-protocol")
                             (:file "test-integration"))))
  :perform (test-op (o s)
             (uiop:symbol-call :cloister-tests :run-cloister-tests)))
