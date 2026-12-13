;;;; Shared test helpers.  Every suite uses these; don't redefine them per file.
;;;;
;;;; CHECK-ITERABLE is the contract test for any source or adapter: call it once
;;;; per constructor with a thunk making a fresh instance and the expected
;;;; elements.  It checks both protocol paths, re-traversal (or the single-pass
;;;; error), cursor continuation after an early exit, exhaustion and the size hint.
(in-package #:seq/tests)

(defun hint (x)
  "SIZE-HINT of X as a list (lower upper)."
  (multiple-value-list (it:size-hint x)))

(defun fold-list (x)
  "One traversal of (ITER X) through its FOLD path."
  (let ((acc '())) (it::%do-fold (e (it:iter x)) (push e acc)) (nreverse acc)))

(defun next-list (x)
  "One traversal of (ITER X) through its NEXT path."
  (let ((nx (it:open-next (it:iter x))))
    (loop for (e ok) = (multiple-value-list (funcall nx)) while ok collect e)))

(defun take-list (n x)
  "Up to N elements, pulled with NEXT from (CURSOR X).  Given a cursor, advances it."
  (let ((c (it:cursor x)))
    (loop repeat n
          for (e ok) = (multiple-value-list (it:next c))
          while ok collect e)))

(defun exhausted-p (c)
  "True when the CURSOR C is exhausted and stays so, on both paths."
  (and (equal '(nil nil) (multiple-value-list (it:next c)))
       (equal '(nil nil) (multiple-value-list (it:peek c)))
       (equal '(nil nil) (multiple-value-list (it:next c)))
       (null (fold-list c))
       (equal '(0 0) (hint c))))

(defun hint-consistent-p (h n)
  "True when the hint H = (lo hi) admits N elements."
  (destructuring-bind (lo hi) h
    (and (<= lo n) (or (null hi) (<= n hi)))))

(defun check-iterable (make expected &key single-pass)
  "MAKE is a thunk returning a fresh iterable that yields the finite list EXPECTED.
SINGLE-PASS true means it may be traversed only once."
  (flet ((fresh () (it:iter (funcall make))))
    ;; Both paths, collect, and re-traversal (or its refusal).
    (dolist (path (list #'fold-list #'next-list #'it:collect))
      (let ((x (fresh)))
        (is (equal expected (funcall path x)))
        (if single-pass
            (signals it:single-pass-error (funcall path x))
            (is (equal expected (funcall path x))))))
    ;; The size hint admits the real count, before and during a traversal.
    (let ((x (fresh)))
      (is (hint-consistent-p (hint x) (length expected)))
      (let ((c (it:cursor x)))
        (it:next c)
        (is (hint-consistent-p (hint c) (cl:max 0 (1- (length expected)))))))
    ;; Early exit from a fold over a cursor, then NEXT, PEEK, FOLD: no loss, no repeat.
    (when (>= (length expected) 3)
      (let* ((c (it:cursor (fresh))) (got '()))
        (block stop
          (it::%do-fold (e (it:iter c)) (push e got) (when (= (length got) 2) (return-from stop))))
        (is (equal (subseq expected 0 2) (reverse got)))
        (is (equal (list (third expected) t) (multiple-value-list (it:peek c))))
        (is (equal (list (third expected) t) (multiple-value-list (it:next c))))
        (is (equal (nthcdr 3 expected) (fold-list c)))
        (is (exhausted-p c))))
    ;; An exhausted NEXT thunk stays exhausted.
    (let* ((nx (it:open-next (fresh))))
      (loop while (nth-value 1 (funcall nx)))
      (is (equal '(nil nil) (multiple-value-list (funcall nx))))
      (is (equal '(nil nil) (multiple-value-list (funcall nx)))))))

(defun check-prefix (make expected)
  "For possibly infinite iterables: every traversal of a fresh (FUNCALL MAKE)
starts with the list EXPECTED, on both paths, and traversals are independent."
  (let ((x (it:iter (funcall make))))
    (is (equal expected (take-list (length expected) x)))
    (is (equal expected (take-list (length expected) x)))
    (let ((got '()))
      (block stop
        (when expected
          (it::%do-fold (e x) (push e got) (when (= (length got) (length expected)) (return-from stop)))))
      (is (equal expected (reverse got))))))

(defmacro counting ((var) &body body)
  "Run BODY with VAR bound to a counter; (FUNCALL VAR) increments it.  Returns the count.
Useful to prove laziness: (counting (n) (it:take 2 (it:fmap (lambda (x) (funcall n) x) ...)))"
  (let ((c (gensym "C")))
    `(let ((,c 0))
       (let ((,var (lambda () (incf ,c))))
         (declare (ignorable ,var))
         ,@body)
       ,c)))

(declaim (notinline opaque))
(defun opaque (x) x)

(defmacro signals* (condition form)
  "SIGNALS, with FORM's value used so the compiler cannot flush a pure CL call."
  `(signals ,condition (opaque ,form)))

(defun sp (list)
  "A fresh single-pass iterator over LIST."
  (let ((l list))
    (it:from-fn (lambda () (if l (values (pop l) t) (values nil nil))))))

(defun sp-range (n)
  "A fresh single-pass iterator 0, 1, ... N-1."
  (sp (loop for i below n collect i)))

(defun sp-nat ()
  "A fresh infinite single-pass iterator 0, 1, 2, ..."
  (let ((i -1)) (it:from-fn (lambda () (values (incf i) t)))))
