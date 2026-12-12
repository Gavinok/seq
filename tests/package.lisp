(defpackage #:seq/tests
  (:use #:cl #:fiveam)
  (:local-nicknames (#:it #:seq))
  (:export #:run-all))
(in-package #:seq/tests)

(def-suite seq :description "All seq tests.")

(defun run-all ()
  "Run every suite; return T when all pass."
  (run! 'seq))
