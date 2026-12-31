;;; Loaded by `./bench.ros compare`: lib-bench first (hand loops, fused pipelines), then SERIES and the comparison.
;;; clj-coll rows are added when ASDF can find clj-coll (it is not fetched).
(load (merge-pathnames "load-lib.lisp" *load-truename*))
(unless (asdf:find-system "series" nil) (funcall (intern "QUICKLOAD" "QL") "series" :silent t))
(asdf:load-system "series")
(let ((dir (directory-namestring *load-truename*)))
  (load (compile-file (merge-pathnames "comparison-bench.lisp" dir)
                      :output-file (merge-pathnames "fasl/comparison-bench.fasl" dir)))
  (when (asdf:find-system "clj-coll" nil)
    (asdf:load-system "clj-coll")
    (load (compile-file (merge-pathnames "clj-coll-bench.lisp" dir)
                        :output-file (merge-pathnames "fasl/clj-coll-bench.fasl" dir)))))
