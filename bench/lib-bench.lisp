;;;; Benchmarks of the seq library itself against hand-written loops.
;;;;   hand      : plain loop
;;;;   fused     : literal chain, rewritten by the compiler macros
;;;;   dynamic   : same chain with seq functions notinline (closure chain)
;;;;   cl:       : dynamic adapters consumed by cl:reduce / cl:find-if
(defpackage #:seq-lib-bench
  (:use #:cl)
  (:local-nicknames (#:it #:seq) (#:h #:seq-bench))
  (:export #:run-all))
(in-package #:seq-lib-bench)

(declaim (optimize (speed 3) (safety 0) (debug 0))
         (sb-ext:muffle-conditions sb-ext:compiler-note))

(defmacro λ1 (var &body body) `(lambda (,var) (declare (fixnum ,var)) ,@body))
(defmacro λ2 (a b &body body) `(lambda (,a ,b) (declare (fixnum ,a ,b)) ,@body))

(declaim (inline fx+))
(defun fx+ (a b) (declare (fixnum a b)) (the fixnum (+ a b)))

;;; W1 pipeline: range(0,N) | filter even | map 3x | sum
;;; W2 vector  : #(0..N) | map x+1 | filter (mod x 3)=0 | sum
;;; W3 find ∞  : range(0,∞) | filter even | map 3x | find (> x 3N)
;;; W4 zip ∞   : map + (range 0 N) (range(0,∞) | filter even | map 2x) | sum
;;; W5 take ∞  : range(0,∞) | filter odd | map 3x | take N/2 | sum

(defun hand-w1 (n) (declare (fixnum n))
  (let ((acc 0)) (declare (fixnum acc)) (loop for i fixnum below n when (evenp i) do (incf acc (* 3 i))) acc))
(defun hand-w2 (v) (declare (simple-vector v))
  (let ((acc 0)) (declare (fixnum acc))
    (loop for x fixnum across v for y fixnum = (1+ x) when (zerop (mod y 3)) do (incf acc y)) acc))
(defun hand-w3 (n) (declare (fixnum n))
  (let ((lim (the fixnum (* 3 n)))) (declare (fixnum lim))
    (loop for i fixnum from 0 when (and (evenp i) (> (the fixnum (* 3 i)) lim)) return (* 3 i))))
(defun hand-w4 (n) (declare (fixnum n))
  ;; the zipped side is (range | filter even | map 2x): advance J to the next even number
  (let ((acc 0) (j 0)) (declare (fixnum acc j))
    (loop for i fixnum below n
          do (loop until (evenp j) do (incf j))
             (incf acc (+ i (the fixnum (* 2 j))))
             (incf j))
    acc))
(defun hand-w5 (n) (declare (fixnum n))
  (let ((acc 0) (k 0) (lim (floor n 2))) (declare (fixnum acc k lim))
    (loop for i fixnum from 0 while (< k lim) when (oddp i) do (incf acc (* 3 i)) (incf k)) acc))

(defun fused-w1 (n) (it:sum (it:fmap (λ1 x (the fixnum (* 3 x))) (it:filter (λ1 x (evenp x)) (it:range 0 n)))))
(defun fused-w2 (v) (it:sum (it:filter (λ1 x (zerop (mod x 3))) (it:fmap (λ1 x (the fixnum (1+ x))) (it:iter (the simple-vector v))))))
(defun fused-w3 (n) (declare (fixnum n)) (let ((lim (the fixnum (* 3 n)))) (declare (fixnum lim)) (it:find-if (λ1 x (> x lim)) (it:fmap (λ1 x (the fixnum (* 3 x))) (it:filter (λ1 x (evenp x)) (it:range))))))
(defun fused-w4 (n) (it:sum (it:fmap (λ2 a b (the fixnum (+ a b))) (it:range 0 n) (it:fmap (λ1 x (the fixnum (* 2 x))) (it:filter (λ1 x (evenp x)) (it:range))))))
(defun fused-w5 (n) (it:sum (it:take (floor n 2) (it:fmap (λ1 x (the fixnum (* 3 x))) (it:filter (λ1 x (oddp x)) (it:range))))))

(defmacro with-dynamic (&body body)
  `(locally (declare (notinline it:sum it:fmap it:filter it:range it:find-if it:take it:iter it:reduce))
     ,@body))

(defun dyn-w1 (n) (with-dynamic (it:sum (it:fmap (λ1 x (the fixnum (* 3 x))) (it:filter (λ1 x (evenp x)) (it:range 0 n))))))
(defun dyn-w2 (v) (with-dynamic (it:sum (it:filter (λ1 x (zerop (mod x 3))) (it:fmap (λ1 x (the fixnum (1+ x))) (it:iter v))))))
(defun dyn-w3 (n) (declare (fixnum n)) (let ((lim (the fixnum (* 3 n)))) (declare (fixnum lim)) (with-dynamic (it:find-if (λ1 x (> x lim)) (it:fmap (λ1 x (the fixnum (* 3 x))) (it:filter (λ1 x (evenp x)) (it:range)))))))
(defun dyn-w4 (n) (with-dynamic (it:sum (it:fmap (λ2 a b (the fixnum (+ a b))) (it:range 0 n) (it:fmap (λ1 x (the fixnum (* 2 x))) (it:filter (λ1 x (evenp x)) (it:range)))))))
(defun dyn-w5 (n) (with-dynamic (it:sum (it:take (floor n 2) (it:fmap (λ1 x (the fixnum (* 3 x))) (it:filter (λ1 x (oddp x)) (it:range)))))))

(defun cl-w1 (n) (with-dynamic (cl:reduce #'fx+ (it:fmap (λ1 x (the fixnum (* 3 x))) (it:filter (λ1 x (evenp x)) (it:range 0 n))) :initial-value 0)))
(defun cl-w2 (v) (with-dynamic (cl:reduce #'fx+ (it:filter (λ1 x (zerop (mod x 3))) (it:fmap (λ1 x (the fixnum (1+ x))) (it:iter v))) :initial-value 0)))
(defun cl-w3 (n) (declare (fixnum n)) (let ((lim (the fixnum (* 3 n)))) (declare (fixnum lim)) (with-dynamic (cl:find-if (λ1 x (> x lim)) (it:fmap (λ1 x (the fixnum (* 3 x))) (it:filter (λ1 x (evenp x)) (it:range)))))))
(defun cl-w4 (n) (with-dynamic (cl:reduce #'fx+ (it:fmap (λ2 a b (the fixnum (+ a b))) (it:range 0 n) (it:fmap (λ1 x (the fixnum (* 2 x))) (it:filter (λ1 x (evenp x)) (it:range)))) :initial-value 0)))
(defun cl-w5 (n) (with-dynamic (cl:reduce #'fx+ (it:take (floor n 2) (it:fmap (λ1 x (the fixnum (* 3 x))) (it:filter (λ1 x (oddp x)) (it:range)))) :initial-value 0)))

(defun run-all (&key (n 10000000) (reps 5))
  (let* ((h::*reps* reps)
         (v (let ((v (make-array n))) (dotimes (i n v) (setf (svref v i) i))))
         (e1 (hand-w1 n)) (e2 (hand-w2 v)) (e3 (hand-w3 n)) (e4 (hand-w4 n)) (e5 (hand-w5 n)))
    (clrhash h::*results*) (setf h::*approaches* nil h::*workloads* nil)
    (macrolet ((row (name w1 w2 w3 w4 w5)
                 `(progn
                    (h::run-bench "W1 pipeline" ,name (lambda () (,w1 n)) e1)
                    (h::run-bench "W2 vector" ,name (lambda () (,w2 v)) e2)
                    (h::run-bench "W3 find ∞" ,name (lambda () (,w3 n)) e3)
                    (h::run-bench "W4 zip ∞" ,name (lambda () (,w4 n)) e4)
                    (h::run-bench "W5 take ∞" ,name (lambda () (,w5 n)) e5))))
      (row "hand loop" hand-w1 hand-w2 hand-w3 hand-w4 hand-w5)
      (row "seq fused" fused-w1 fused-w2 fused-w3 fused-w4 fused-w5)
      (row "seq dynamic" dyn-w1 dyn-w2 dyn-w3 dyn-w4 dyn-w5)
      (row "cl: on iterators" cl-w1 cl-w2 cl-w3 cl-w4 cl-w5))
    (format t "~&~%N = ~:d~%" n)
    (h::print-matrix)))
