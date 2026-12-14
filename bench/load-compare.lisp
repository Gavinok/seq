;;; Loaded by `./bench.ros compare`: lib-bench first (hand loops, fused pipelines), then SERIES and the comparison.
(load (merge-pathnames "load-lib.lisp" *load-truename*))
(ql:quickload "series" :silent t)
(let ((dir (directory-namestring *load-truename*)))
  (load (compile-file (merge-pathnames "comparison-bench.lisp" dir)
                      :output-file (merge-pathnames "fasl/comparison-bench.fasl" dir))))
