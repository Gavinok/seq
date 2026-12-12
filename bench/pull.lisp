;;;; A. Pull iterators: a closure returning (values elt more-p)  [Rust Iterator::next]
(in-package #:seq-bench)
(declaim (optimize (speed 3) (safety 0) (debug 0)))

(defun pl-range (a &optional b)
  (declare (fixnum a))
  (if b
      (let ((b b)) (declare (fixnum b))
        (lambda () (if (< a b) (values (prog1 a (incf a)) t) (values nil nil))))
      (lambda () (values (prog1 a (incf a)) t))))

(defun pl-vector (v)
  (declare (simple-vector v))
  (let ((i 0)) (declare (fixnum i))
    (lambda () (if (< i (length v)) (values (prog1 (svref v i) (incf i)) t) (values nil nil)))))

(defun pl-map (f src)
  (declare (function f src))
  (lambda () (multiple-value-bind (x ok) (funcall src)
               (if ok (values (funcall f x) t) (values nil nil)))))

(defun pl-filter (p src)
  (declare (function p src))
  (lambda () (loop (multiple-value-bind (x ok) (funcall src)
                     (when (or (not ok) (funcall p x)) (return (values x ok)))))))

(defun pl-take (n src)
  (declare (fixnum n) (function src))
  (lambda () (if (<= n 0) (values nil nil) (progn (decf n) (funcall src)))))

(defun pl-zip-with (f a b)
  (declare (function f a b))
  (lambda () (multiple-value-bind (x ok) (funcall a)
               (if ok
                   (multiple-value-bind (y ok2) (funcall b)
                     (if ok2 (values (funcall f x y) t) (values nil nil)))
                   (values nil nil)))))

(defun pl-sum (src)
  (declare (function src))
  (let ((acc 0)) (declare (fixnum acc))
    (loop (multiple-value-bind (x ok) (funcall src)
            (unless ok (return acc))
            (incf acc (the fixnum x))))))

(defun pl-find-if (p src)
  (declare (function p src))
  (loop (multiple-value-bind (x ok) (funcall src)
          (unless ok (return nil))
          (when (funcall p x) (return x)))))
