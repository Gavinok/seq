;;; Loaded by `./bench.ros lib` after seq.asd is registered.
(asdf:load-system :seq)
(let ((dir (directory-namestring *load-truename*)))
  (flet ((ld (f)
           (load (compile-file (merge-pathnames (concatenate 'string f ".lisp") dir)
                               :output-file (merge-pathnames (concatenate 'string "fasl/" f ".fasl") dir)))))
    (ld "package")
    (ld "harness")
    (ld "lib-bench")))
