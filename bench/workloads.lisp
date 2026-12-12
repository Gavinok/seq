(in-package #:seq-bench)
(declaim (optimize (speed 3) (safety 0) (debug 0)))

(defparameter *n* 10000000)
(defvar *vec*)

(defmacro λ1 (var &body body) `(lambda (,var) (declare (fixnum ,var)) ,@body))
(defmacro λ2 (a b &body body) `(lambda (,a ,b) (declare (fixnum ,a ,b)) ,@body))

;;; Workloads (all fixnum; sources marked ∞ are infinite, so they also test laziness)
;;;  W1 pipeline : range(0,N) | filter even | map 3x            | sum
;;;  W2 vector   : #(0..N)    | map x+1     | filter (mod x 3)=0 | sum
;;;  W3 find ∞   : range(0,∞) | filter even | map 3x            | find-if (> x 3N)
;;;  W4 zip ∞    : zip-with + (range 0 N) (range(0,∞) | filter even | map 2x) | sum
;;;  W5 take ∞   : range(0,∞) | filter odd  | map 3x | take N/2 | sum

(defun hand-w1 (n) (declare (fixnum n))
  (let ((acc 0)) (declare (fixnum acc)) (loop for i fixnum below n when (evenp i) do (incf acc (* 3 i))) acc))
(defun hand-w2 (v) (declare (simple-vector v))
  (let ((acc 0)) (declare (fixnum acc))
    (loop for x fixnum across v for y fixnum = (1+ x) when (zerop (mod y 3)) do (incf acc y)) acc))
(defun hand-w3 (n) (declare (fixnum n))
  (loop for i fixnum from 0 when (and (evenp i) (> (* 3 i) (* 3 n))) return (* 3 i)))
(defun hand-w4 (n) (declare (fixnum n))
  (let ((acc 0) (j 0)) (declare (fixnum acc j))
    (loop for i fixnum below n do (incf acc (+ i (* 2 j))) (incf j 2)) acc))
(defun hand-w5 (n) (declare (fixnum n))
  (let ((acc 0) (k 0)) (declare (fixnum acc k))
    (loop for i fixnum from 0 while (< k (floor n 2)) when (oddp i) do (incf acc (* 3 i)) (incf k)) acc))

(defmacro defapproach (name prefix &key (range prefix) vector sum find-if map filter take (zip-with nil zip-p))
  "Define the 5 workloads for an approach whose operators share a uniform shape."
  (declare (ignore range))
  (flet ((s (x) (intern (format nil "~a-~a" prefix x))))
    (let ((rng (s "RANGE")) (vec (or vector (s "VECTOR"))) (sum (or sum (s "SUM")))
          (fnd (or find-if (s "FIND-IF"))) (mp (or map (s "MAP"))) (flt (or filter (s "FILTER")))
          (tk (or take (s "TAKE"))) (zw (if zip-p zip-with (s "ZIP-WITH"))))
      `(progn
         (defun ,(s "W1") (n) (,sum (,mp (λ1 x (* 3 x)) (,flt (λ1 x (evenp x)) (,rng 0 n)))))
         (defun ,(s "W2") (v) (,sum (,flt (λ1 x (zerop (mod x 3))) (,mp (λ1 x (1+ x)) (,vec v)))))
         (defun ,(s "W3") (n) (,fnd (λ1 x (> x (* 3 (the fixnum n)))) (,mp (λ1 x (* 3 x)) (,flt (λ1 x (evenp x)) (,rng 0)))))
         ,(when zw `(defun ,(s "W4") (n) (,sum (,zw (λ2 a b (+ a b)) (,rng 0 n) (,mp (λ1 x (* 2 x)) (,flt (λ1 x (evenp x)) (,rng 0)))))))
         (defun ,(s "W5") (n) (,sum (,tk (floor n 2) (,mp (λ1 x (* 3 x)) (,flt (λ1 x (oddp x)) (,rng 0))))))
         ',name))))

(defapproach "pull closures" "PL")
(defapproach "push closures" "PS" :zip-with nil)
(defapproach "fused (compiler macro)" "DU" :sum fz-sum :find-if fz-find-if)
(defapproach "clojure lazy-seq" "CZ")
(defapproach "clojure chunked" "CC")

;;; Same chains as the fused DU-W* above, but calling the plain functions (no compiler macro).
(defun du-dyn-w1 (n) (du-sum (du-map (λ1 x (* 3 x)) (du-filter (λ1 x (evenp x)) (du-range 0 n)))))
(defun du-dyn-w2 (v) (du-sum (du-filter (λ1 x (zerop (mod x 3))) (du-map (λ1 x (1+ x)) (du-vector v)))))
(defun du-dyn-w3 (n) (du-find-if (λ1 x (> x (* 3 (the fixnum n)))) (du-map (λ1 x (* 3 x)) (du-filter (λ1 x (evenp x)) (du-range 0)))))
(defun du-dyn-w4 (n) (du-sum (du-zip-with (λ2 a b (+ a b)) (du-range 0 n) (du-map (λ1 x (* 2 x)) (du-filter (λ1 x (evenp x)) (du-range 0))))))
(defun du-dyn-w5 (n) (du-sum (du-take (floor n 2) (du-map (λ1 x (* 3 x)) (du-filter (λ1 x (oddp x)) (du-range 0))))))

;;; Transducers have a different shape: (transduce xform rf init source)
(defun xd-w1 (n) (xd-sum (xd-comp (xd-filter (λ1 x (evenp x))) (xd-map (λ1 x (* 3 x)))) (xd-range 0 n)))
(defun xd-w2 (v) (xd-sum (xd-comp (xd-map (λ1 x (1+ x))) (xd-filter (λ1 x (zerop (mod x 3))))) (xd-vector v)))
(defun xd-w3 (n) (xd-find-if (λ1 x (> x (* 3 (the fixnum n)))) (xd-comp (xd-filter (λ1 x (evenp x))) (xd-map (λ1 x (* 3 x)))) (xd-range 0)))
(defun xd-w5 (n) (xd-sum (xd-comp (xd-filter (λ1 x (oddp x))) (xd-map (λ1 x (* 3 x))) (xd-take (floor n 2))) (xd-range 0)))

;;; CL sequence functions over the dual iterator wrapped as a SEQUENCE subclass
(declaim (inline fx+))
(defun fx+ (a b) (declare (fixnum a b)) (the fixnum (+ a b)))
(defmacro def-cl-approach (prefix class)
  (flet ((s (x) (intern (format nil "~a-~a" prefix x))))
    `(progn
       (defun ,(s "W1") (n) (reduce #'fx+ (make-instance ',class :it (du-map (λ1 x (* 3 x)) (du-filter (λ1 x (evenp x)) (du-range 0 n)))) :initial-value 0))
       (defun ,(s "W2") (v) (reduce #'fx+ (make-instance ',class :it (du-filter (λ1 x (zerop (mod x 3))) (du-map (λ1 x (1+ x)) (du-vector v)))) :initial-value 0))
       (defun ,(s "W3") (n) (find-if (λ1 x (> x (* 3 (the fixnum n)))) (make-instance ',class :it (du-map (λ1 x (* 3 x)) (du-filter (λ1 x (evenp x)) (du-range 0))))))
       (defun ,(s "W4") (n) (reduce #'fx+ (make-instance ',class :it (du-zip-with (λ2 a b (+ a b)) (du-range 0 n) (du-map (λ1 x (* 2 x)) (du-filter (λ1 x (evenp x)) (du-range 0))))) :initial-value 0))
       (defun ,(s "W5") (n) (reduce #'fx+ (make-instance ',class :it (du-take (floor n 2) (du-map (λ1 x (* 3 x)) (du-filter (λ1 x (oddp x)) (du-range 0))))) :initial-value 0)))))
(def-cl-approach "CLS" seq-simple)
(def-cl-approach "CLC" seq-closures)
(def-cl-approach "CLF" seq-fast)

(defun run-all (&key (n *n*) (reps *reps*) exclude)
  "EXCLUDE: approach names to skip (e.g. the unchunked lazy seq, which retains the whole
realised seq under SBCL's conservative stack scanning and exhausts the heap at large N)."
  (let* ((*n* n) (*reps* reps)
         (*vec* (let ((v (make-array n))) (dotimes (i n v) (setf (svref v i) i))))
         (v *vec*)
         (e1 (hand-w1 n)) (e2 (hand-w2 v)) (e3 (hand-w3 n)) (e4 (hand-w4 n)) (e5 (hand-w5 n)))
    (clrhash *results*) (setf *approaches* nil *workloads* nil)
    (macrolet ((row (name w1 w2 w3 w4 w5)
                 `(unless (member ,name exclude :test #'string=)
                    (run-bench "W1 pipeline" ,name (lambda () (,w1 n)) e1)
                    (run-bench "W2 vector" ,name (lambda () (,w2 v)) e2)
                    (run-bench "W3 find ∞" ,name (lambda () (,w3 n)) e3)
                    ,(if w4 `(run-bench "W4 zip ∞" ,name (lambda () (,w4 n)) e4)
                         `(skip "W4 zip ∞" ,name "push-only iteration cannot zip two sources"))
                    (run-bench "W5 take ∞" ,name (lambda () (,w5 n)) e5))))
      (row "hand loop" hand-w1 hand-w2 hand-w3 hand-w4 hand-w5)
      (row "A pull closures" pl-w1 pl-w2 pl-w3 pl-w4 pl-w5)
      (row "B push closures" ps-w1 ps-w2 ps-w3 nil ps-w5)
      (row "C dual next+fold (dynamic)" du-dyn-w1 du-dyn-w2 du-dyn-w3 du-dyn-w4 du-dyn-w5)
      (row "D dual + fused" du-w1 du-w2 du-w3 du-w4 du-w5)
      (row "F clojure lazy-seq" cz-w1 cz-w2 cz-w3 cz-w4 cz-w5)
      (row "G clojure chunked" cc-w1 cc-w2 cc-w3 cc-w4 cc-w5)
      (row "H clojure transducers" xd-w1 xd-w2 xd-w3 nil xd-w5)
      (row "E1 cl: simple-iter proto" cls-w1 cls-w2 cls-w3 cls-w4 cls-w5)
      (row "E2 cl: closure iterator" clc-w1 clc-w2 clc-w3 clc-w4 clc-w5)
      (row "E3 cl: + fold methods" clf-w1 clf-w2 clf-w3 clf-w4 clf-w5))
    (setf (gethash (list "W4 zip ∞" "H clojure transducers") *results*)
          (list :na "transducers are push-only; no multi-source zip"))
    (print-matrix)))
