;;;; Run the portable test suites on any implementation with Quicklisp, e.g.
;;;;   ecl --norc --load tests/run-portable.lisp
;;;; (On SBCL, prefer ./test.ros, which also runs the cl: integration tests.)
;;;; Exits non-zero when a test fails.
(unless (find-package :ql)
  (load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))
(asdf:load-asd (merge-pathnames "seq.asd" (uiop:pathname-parent-directory-pathname
                                            (uiop:pathname-directory-pathname *load-truename*))))
;; fiveam's default wraps test bodies in EVAL, which is an interpreter on ECL
;; and so skips the compiler macros that fusion relies on.  Compile them instead.
(ql:quickload '(:fiveam :seq) :silent t)
(setf (symbol-value (find-symbol "*DEFAULT-TEST-COMPILATION-TIME*" :fiveam)) :run-time)
(asdf:load-system :seq/tests :force '(:seq/tests))
(if (uiop:symbol-call :seq/tests :run-all)
    (progn (format t "~&seq-tests: ok~%") (uiop:quit 0))
    (uiop:quit 1))
