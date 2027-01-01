;;;; clj-coll (Clojure collection and seq APIs for CL, github.com/dtenny/clj-coll) versions of
;;;; lib-bench's W1-W5, added to Part 1 of comparison-bench.  Loaded only when ASDF can find
;;;; clj-coll.  Two rows:
;;;;   clj-coll lazy     nested lazy seqs, as Clojure code usually reads
;;;;   clj-coll xduce    transducers: one composed reducing function, no intermediate seqs
;;;; Lambdas carry the same fixnum declarations as the SERIES and seq versions.
(defpackage #:seq-clj-coll-bench
  (:use #:cl)
  (:local-nicknames (#:c #:clj-coll) (#:b #:seq-comparison-bench)))
(in-package #:seq-clj-coll-bench)
(declaim (optimize (speed 3) (safety 0) (debug 0))
         (sb-ext:muffle-conditions sb-ext:compiler-note))

(defmacro fn1 (x &body body) `(lambda (,x) (declare (fixnum ,x)) ,@body))
(defmacro fn2 (a b &body body) `(lambda (,a ,b) (declare (fixnum ,a ,b)) ,@body))
(defun fx+ (&optional (a 0) (b 0)) (declare (fixnum a b)) (the fixnum (+ a b)))  ; rf: 0, 1 and 2 args
(defun last-arg (&optional acc (x nil x-p)) (if x-p x acc))                          ; rf keeping the last item

;;; lazy seqs
(defun lazy-w1 (n) (declare (fixnum n))
  (c:reduce #'fx+ 0 (c:map (fn1 x (the fixnum (* 3 x))) (c:filter (fn1 x (evenp x)) (c:range n)))))
(defun lazy-w2 (v) (declare (simple-vector v))
  (c:reduce #'fx+ 0 (c:filter (fn1 x (zerop (mod x 3))) (c:map (fn1 x (the fixnum (1+ x))) v))))
;;; The outer FILTER rejects ~1.5N items in a row before its first match, and clj-coll's lazy
;;; FILTER recurses once per rejected item, so this exhausts the control stack for N >= ~10,000.
;;; Turned into an ERROR so the harness reports the cell instead of the run dying.
(defun lazy-w3 (n) (declare (fixnum n))
  (let ((lim (the fixnum (* 3 n)))) (declare (fixnum lim))
    (handler-case
     (c:first (c:filter (fn1 x (> x lim))
                       (c:map (fn1 x (the fixnum (* 3 x))) (c:filter (fn1 x (evenp x)) (c:range)))))
      (storage-condition () (error "control stack exhausted (clj-coll lazy FILTER recursion)")))))
(defun lazy-w4 (n) (declare (fixnum n))
  (c:reduce #'fx+ 0 (c:map (fn2 a b (the fixnum (+ a b)))
                           (c:range n)
                           (c:map (fn1 x (the fixnum (* 2 x))) (c:filter (fn1 x (evenp x)) (c:range))))))
(defun lazy-w5 (n) (declare (fixnum n))
  (c:reduce #'fx+ 0 (c:take (floor n 2) (c:map (fn1 x (the fixnum (* 3 x))) (c:filter (fn1 x (oddp x)) (c:range))))))

;;; transducers.  W4's zip becomes map-indexed: element I of the zipped side is paired with I.
(defun xduce-w1 (n) (declare (fixnum n))
  (c:transduce (c:comp (c:filter (fn1 x (evenp x))) (c:map (fn1 x (the fixnum (* 3 x)))))
               #'fx+ 0 (c:range n)))
(defun xduce-w2 (v) (declare (simple-vector v))
  (c:transduce (c:comp (c:map (fn1 x (the fixnum (1+ x)))) (c:filter (fn1 x (zerop (mod x 3)))))
               #'fx+ 0 v))
(defun xduce-w3 (n) (declare (fixnum n))
  (let ((lim (the fixnum (* 3 n)))) (declare (fixnum lim))
    (c:transduce (c:comp (c:filter (fn1 x (evenp x))) (c:map (fn1 x (the fixnum (* 3 x))))
                         (c:filter (fn1 x (> x lim))) (c:take 1))
                 #'last-arg nil (c:range))))
(defun xduce-w4 (n) (declare (fixnum n))
  (c:transduce (c:comp (c:filter (fn1 x (evenp x))) (c:map (fn1 x (the fixnum (* 2 x))))
                       (c:map-indexed (fn2 i x (the fixnum (+ i x)))) (c:take n))
               #'fx+ 0 (c:range)))
(defun xduce-w5 (n) (declare (fixnum n))
  (c:transduce (c:comp (c:filter (fn1 x (oddp x))) (c:map (fn1 x (the fixnum (* 3 x)))) (c:take (floor n 2)))
               #'fx+ 0 (c:range)))

(setf b::*extra-rows*
      (list* (list "clj-coll xduce" #'xduce-w1 #'xduce-w2 #'xduce-w3 #'xduce-w4 #'xduce-w5)
             (list "clj-coll lazy" #'lazy-w1 #'lazy-w2 #'lazy-w3 #'lazy-w4 #'lazy-w5)
             (remove-if (lambda (r) (member (first r) '("clj-coll lazy" "clj-coll xduce") :test #'string=))
                        b::*extra-rows*)))
