(defpackage #:seq-bench
  (:use #:cl)
  (:export #:run-all))
(in-package #:seq-bench)
(declaim (sb-ext:muffle-conditions sb-ext:compiler-note))
