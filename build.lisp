;;;; build.lisp - Build a standalone CLoister executable

(require :asdf)
(load "~/quicklisp/setup.lisp")
(push (uiop:getcwd) asdf:*central-registry*)
(ql:quickload :cloister)
(sb-ext:save-lisp-and-die "cloister"
                          :toplevel #'cloister:main
                          :executable t
                          :compression t)
