;;;; test/package.lisp - Test package for CLoister

(defpackage #:cloister-tests
  (:use #:cl #:fiveam #:cloister #:cloister.protocol)
  (:export #:cloister-tests #:run-cloister-tests))

(in-package #:cloister-tests)

(def-suite cloister-tests
  :description "All CLoister tests.")

(defun run-cloister-tests ()
  "Run the full CLoister test suite."
  (run! 'cloister-tests))
