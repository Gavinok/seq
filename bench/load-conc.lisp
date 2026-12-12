;;; sbcl --non-interactive --load bench/load-conc.lisp --eval '(seq-bench::run-conc)'
(require :asdf)
(let ((dir (directory-namestring *load-truename*)))
  (push (merge-pathnames "../../conc/" dir) asdf:*central-registry*)
  (asdf:load-system :conc)
  (load (merge-pathnames "load.lisp" dir))
  (load (compile-file (merge-pathnames "conc-bench.lisp" dir)
                      :output-file (merge-pathnames "fasl/conc-bench.fasl" dir))))
