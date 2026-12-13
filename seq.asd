(defsystem "seq"
  :description "Lazy, Rust-style iterators that are also Common Lisp sequences."
  :version "0.1.0"
  :license "MIT"
  :depends-on ("trivial-extensible-sequences")
  :serial t
  :pathname "src/"
  :components ((:file "package")
               (:file "iterator")
               (:file "sources")
               (:file "adapters")
               (:file "consumers")
               (:file "fusion")
               (:file "sequence"))
  :in-order-to ((test-op (test-op "seq/tests"))))

(defsystem "seq/tests"
  :depends-on ("seq" "fiveam")
  :serial t
  :pathname "tests/"
  :components ((:file "package")
               (:file "helpers")
               (:file "iterator-tests")
               (:file "sources-tests")
               (:file "adapters-tests")
               (:file "consumers-tests")
               (:file "fusion-tests")
               (:file "compat-tests")
               (:file "sequence-tests"))
  :perform (test-op (o c) (uiop:symbol-call :seq/tests :run-all)))

;;; Optional integration with ../conc (Go-style channels and fibers).
(defsystem "seq/conc"
  :depends-on ("seq" "conc")
  :pathname "src/"
  :components ((:file "conc")))

(defsystem "seq/conc-tests"
  :depends-on ("seq/conc" "seq/tests")
  :pathname "tests/"
  :components ((:file "conc-tests")))
