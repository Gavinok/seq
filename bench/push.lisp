;;;; B. Push iterators: (lambda (sink)) calling sink per element  [internal iteration / fold]
(in-package #:seq-bench)
(declaim (optimize (speed 3) (safety 0) (debug 0)))

(defun ps-range (a &optional b)
  (declare (fixnum a))
  (if b
      (let ((b b)) (declare (fixnum b))
        (lambda (k) (declare (function k)) (loop for i fixnum from a below b do (funcall k i))))
      (lambda (k) (declare (function k)) (loop for i fixnum from a do (funcall k i)))))

(defun ps-vector (v)
  (declare (simple-vector v))
  (lambda (k) (declare (function k)) (loop for x across v do (funcall k x))))

(defun ps-map (f src)
  (declare (function f src))
  (lambda (k) (declare (function k))
    (flet ((s (x) (funcall k (funcall f x)))) (declare (dynamic-extent #'s))
      (funcall src #'s))))

(defun ps-filter (p src)
  (declare (function p src))
  (lambda (k) (declare (function k))
    (flet ((s (x) (when (funcall p x) (funcall k x)))) (declare (dynamic-extent #'s))
      (funcall src #'s))))

(defun ps-take (n src)
  (declare (fixnum n) (function src))
  (lambda (k) (declare (function k))
    (let ((n n)) (declare (fixnum n))
      (when (> n 0)
        (block take
          (flet ((s (x) (funcall k x) (when (<= (decf n) 0) (return-from take))))
            (declare (dynamic-extent #'s))
            (funcall src #'s)))))))

(defun ps-sum (src)
  (declare (function src))
  (let ((acc 0)) (declare (fixnum acc))
    (flet ((s (x) (incf acc (the fixnum x)))) (declare (dynamic-extent #'s))
      (funcall src #'s))
    acc))

(defun ps-find-if (p src)
  (declare (function p src))
  (block find
    (flet ((s (x) (when (funcall p x) (return-from find x)))) (declare (dynamic-extent #'s))
      (funcall src #'s))
    nil))
