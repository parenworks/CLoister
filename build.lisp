;;;; build.lisp - Build a standalone CLoister executable

(require :asdf)
(load "~/quicklisp/setup.lisp")
(dolist (dir '("./" "../organon/" "../parsector/"))
  (push (merge-pathnames dir (uiop:getcwd)) asdf:*central-registry*))
(ql:quickload :cloister)
(sb-ext:save-lisp-and-die "cloister"
                          :toplevel #'cloister:main
                          :executable t
                          :compression t)
