;;;; Core iterator type and protocol.
;;;;
;;;; An ITERATOR carries two closures over shared, mutable state:
;;;;   NEXT  ()  -> (values element t) or (values nil nil) when exhausted   [pull]
;;;;   FOLD  (k) -> calls K on each remaining element, then returns         [push]
;;;; FOLD is optional; when absent it is derived from NEXT.  Consumers prefer FOLD
;;;; (it is the fast internal-iteration path); adapters that need lock-step access
;;;; (zip, take, peekable) use NEXT.
;;;;
;;;; Invariants every source/adapter must keep:
;;;;  * FOLD advances its state past an element BEFORE calling K with it, so a
;;;;    non-local exit out of K (the only way to stop a fold early) leaves the
;;;;    iterator positioned after the last delivered element; NEXT and FOLD can be
;;;;    interleaved freely.
;;;;  * Once exhausted, NEXT keeps returning (values nil nil) and FOLD returns
;;;;    without calling K.
;;;;  * SIZE-HINT, when present, is a function -> (values lower upper-or-nil)
;;;;    describing the REMAINING elements.  lower = upper means exact.
(in-package #:seq)

(defclass iterator (sequence standard-object)
  ((next :initarg :next :type function :accessor %next)
   (fold :initarg :fold :initform nil :type (or null function) :accessor %fold)
   (size-hint :initarg :size-hint :initform nil :type (or null function)
              :accessor %size-hint))
  (:documentation "A lazy, single-pass iterator.  Also a CL sequence."))

(declaim (inline make-iterator))
(defun make-iterator (next &key fold size-hint)
  (declare (function next))
  (make-instance 'iterator :next next :fold fold :size-hint size-hint))

(declaim (inline iteratorp))
(defun iteratorp (x) (typep x 'iterator))

(define-condition empty-iterator-error (error)
  ((operation :initarg :operation :reader empty-iterator-error-operation))
  (:report (lambda (c s)
             (format s "~S called on an empty iterator."
                     (empty-iterator-error-operation c)))))

(declaim (inline next))
(defun next (it)
  "Pull one element: (values element t), or (values nil nil) when exhausted."
  (funcall (the function (%next it))))

(defun size-hint (it)
  "(values lower upper-or-nil) bounds on the number of remaining elements."
  (let ((f (%size-hint it)))
    (if f (funcall (the function f)) (values 0 nil))))

(declaim (inline fold-fn))
(defun fold-fn (it)
  "The push function of IT: (lambda (k)) calling K on each remaining element."
  (or (%fold it)
      (let ((nx (%next it)))
        (declare (function nx))
        (lambda (k)
          (declare (function k))
          (loop (multiple-value-bind (x ok) (funcall nx)
                  (unless ok (return))
                  (funcall k x)))))))

(defmacro %do-fold ((var it) &body body)
  "Run BODY for each remaining element of IT via its FOLD path.
Use RETURN-FROM an enclosing block to stop early."
  (let ((k (gensym "K")))
    `(flet ((,k (,var) ,@body))
       (declare (dynamic-extent #',k))
       (funcall (fold-fn ,it) #',k))))

(defgeneric iter (object)
  (:documentation "Return an ITERATOR over OBJECT (Rust's IntoIterator).
Methods exist for iterators (identity), lists, vectors, hash tables (yielding
(key . value) conses), functions (treated as NEXT thunks) and any other
extensible sequence.  Libraries add methods for their own collections."))

(defmethod iter ((it iterator)) it)

(declaim (inline ensure-fn))
(defun ensure-fn (f)
  "Coerce a function designator F to a FUNCTION."
  (if (functionp f) f (coerce f 'function)))
