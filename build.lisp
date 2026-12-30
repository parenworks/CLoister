;;;; build.lisp - Build a standalone CLoister executable

(require :asdf)
(load "~/quicklisp/setup.lisp")
(dolist (dir '("./" "../organon/" "../parsector/" "../Fluxion/"))
  (push (merge-pathnames dir (uiop:getcwd)) asdf:*central-registry*))
(ql:quickload (or (uiop:getenv "CLOISTER_SYSTEM") "cloister"))
;; The program must not look for this machine's source files when it runs.
(asdf:clear-source-registry)
(setf asdf:*central-registry* '())
(sb-ext:save-lisp-and-die "cloister"
                          :toplevel #'cloister:main
                          :executable t
                          :compression t)
