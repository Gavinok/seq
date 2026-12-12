;;;; Fusion benchmark: fused vs hand loop vs unfused.
;;;; Run: ros -Q -e '(require :asdf)' -e '(asdf:load-asd (truename "seq.asd"))' \
;;;;        -e '(asdf:load-system :seq)' -l bench/fusion-bench.lisp -q
(defpackage #:fusion-bench (:use #:cl) (:local-nicknames (#:it #:seq)))
(in-package #:fusion-bench)

(declaim (optimize (speed 1) (safety 1) (debug 0)))

(defconstant +n+ 100000000)

(defun w1-fused (n)
  (declare (fixnum n))
  (it:sum (it:map (lambda (x) (declare (fixnum x)) (the fixnum (* x 3)))
                  (it:filter #'evenp (it:range n)))))

(defun w1-unfused (n)
  (declare (fixnum n) (notinline it:sum it:map it:filter it:range))
  (it:sum (it:map (lambda (x) (declare (fixnum x)) (the fixnum (* x 3)))
                  (it:filter #'evenp (it:range n)))))

(defun w1-hand (n)
  (declare (fixnum n))
  (let ((s 0))
    (declare (fixnum s))
    (dotimes (i n s)
      (when (evenp i) (incf s (the fixnum (* i 3)))))))

(defun z-fused (n)
  (declare (fixnum n))
  (it:sum (it:map (lambda (a b) (declare (fixnum a b)) (logand (* a b) 255))
                  (it:range n) (it:range 1 (1+ n)))))

(defun z-unfused (n)
  (declare (fixnum n) (notinline it:sum it:map it:range))
  (it:sum (it:map (lambda (a b) (declare (fixnum a b)) (logand (* a b) 255))
                  (it:range n) (it:range 1 (1+ n)))))

(defun z-hand (n)
  (declare (fixnum n))
  (let ((s 0))
    (declare (fixnum s))
    (dotimes (i n s)
      (incf s (logand (* i (1+ i)) 255)))))

(defmacro best (form)
  `(let ((best most-positive-fixnum))
     (dotimes (k 5)
       (let ((t0 (get-internal-real-time)))
         ,form
         (setf best (min best (- (get-internal-real-time) t0)))))
     (/ best (/ internal-time-units-per-second 1000.0))))

(defun report (name fused unfused hand)
  (format t "~&~A: fused ~,1f ms  hand ~,1f ms  unfused ~,1f ms  fused/hand ~,2fx  unfused/hand ~,2fx~%"
          name fused hand unfused (/ fused hand) (/ unfused hand)))

(let ((n +n+))
  (assert (= (w1-fused 1000) (w1-hand 1000) (w1-unfused 1000)))
  (assert (= (z-fused 1000) (z-hand 1000) (z-unfused 1000)))
  (report "W1 sum/map/filter/range" (best (w1-fused n)) (best (w1-unfused n)) (best (w1-hand n)))
  (report "zip map2 ranges       " (best (z-fused n)) (best (z-unfused n)) (best (z-hand n))))
