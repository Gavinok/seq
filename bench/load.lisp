;;; sbcl --non-interactive --load bench/load.lisp --eval '(seq-bench:run-all)'
(let ((dir (directory-namestring *load-truename*)))
  (dolist (f '("package" "harness" "pull" "push" "dual" "clojure" "workloads"))
    (load (compile-file (merge-pathnames (concatenate 'string f ".lisp") dir)
                        :output-file (merge-pathnames (concatenate 'string "fasl/" f ".fasl") dir)))))
