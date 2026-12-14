;;;; Core types and protocol: re-iterable ITERATORs and stateful CURSORs.
;;;;
;;;; An ITERATOR is an immutable, lazy recipe holding no traversal state.  Each
;;;; traversal OPENS it, building fresh state and returning either side of the
;;;; protocol:
;;;;   (open-next it) -> NEXT thunk: () -> (values element t), or (values nil nil)  [pull]
;;;;   (open-fold it) -> FOLD function: (k) -> calls K on each element              [push]
;;;; MAKE-ITERATOR takes openers (called once per traversal) for each side; only
;;;; the side a consumer asks for is built.  Parameters are captured outside the
;;;; openers, per-traversal state inside them.  A CURSOR is one open traversal
;;;; with an identity (see below).  See docs/PLAN.md.
;;;;
;;;; Invariants every source and adapter must keep:
;;;;  * Opening never computes elements.
;;;;  * Traversals are independent and yield the same elements, unless the
;;;;    iterator is SINGLE-PASS (reads a stream, channel or thunk): it may be
;;;;    opened once, then signals SINGLE-PASS-ERROR.  Adapters inherit this from
;;;;    their sources.
;;;;  * An exhausted NEXT thunk keeps returning (values nil nil).
;;;;  * A FOLD function advances its state past an element BEFORE calling K, so a
;;;;    non-local exit out of K consumes exactly the delivered elements.
;;;;  * SIZE-HINT is a function of no arguments returning (values lower
;;;;    upper-or-nil); lower = upper means exact.  It must not open the iterator.
;;;;    A cursor's hint is its iterator's minus the elements already taken.
(in-package #:seq)

(defmacro %generic (&body body)
  "BODY with SBCL's efficiency notes muffled.  Only for code that is generic on
purpose (any real, any vector, size hints that may be bignums) or cold (error
paths), so that the notes left are the ones worth reading."
  `(locally #+sbcl (declare (sb-ext:muffle-conditions sb-ext:compiler-note)) ,@body))

(defmacro %hint (&body body)
  "A :SIZE-HINT function whose arithmetic is generic (see %GENERIC)."
  `(lambda () (%generic ,@body)))

(declaim (inline %count-arg))
(defun %count-arg (n lower nil-ok)
  "Check that N is an integer >= LOWER (or NIL when NIL-OK, meaning no limit) and
clamp it to a fixnum, so that counters can be declared fixnum.  No traversal can
reach a count beyond MOST-POSITIVE-FIXNUM."
  (declare (fixnum lower))
  (cond ((and nil-ok (null n)) most-positive-fixnum)
        ((typep n 'fixnum) (if (>= n lower) n (error 'type-error :datum n :expected-type `(integer ,lower))))
        ((typep n 'unsigned-byte) most-positive-fixnum)
        (t (error 'type-error :datum n :expected-type `(integer ,lower)))))

(defclass iterator (#+sbcl sequence standard-object)
  ((open-next :initarg :next :type function :reader %open-next)
   (open-fold :initarg :fold :initform nil :type (or null function) :reader %open-fold)
   (size-hint :initarg :size-hint :initform nil :type (or null function) :reader %size-hint)
   (pass :initarg :pass :initform :multi :type (member :multi :single :spent)
         :accessor %pass))
  (:documentation "A lazy, re-iterable sequence of elements, computed on demand.
Each traversal starts from the beginning (see OPEN-NEXT); a single-pass iterator
can be traversed once.  Also a CL sequence.  Use CURSOR to step through one."))

(defun make-iterator (&key next fold size-hint single-pass sources)
  "Make an ITERATOR from openers.  NEXT (required) is a function of no
arguments, called once per traversal, that creates the traversal's state and
returns its NEXT thunk: () -> (values element t), or (values nil nil) at the end.
FOLD (optional, a faster push path) is likewise called once per traversal and
returns a function (k) that calls K on each element.  SIZE-HINT is a function
returning (values lower upper-or-nil) for a full traversal.  SINGLE-PASS true
means the iterator reads external state and may be opened only once.  SOURCES
is a list of the iterators an adapter reads; the result is single-pass when any
of them is."
  (check-type next function)
  (check-type fold (or null function))
  (check-type size-hint (or null function))
  (make-instance 'iterator :next next :fold fold :size-hint size-hint
                           :pass (if (or single-pass
                                           (cl:some (lambda (s) (not (eq (%pass s) :multi))) sources))
                                       :single :multi)))

(declaim (inline iteratorp))
(defun iteratorp (x)
  "True when X is an ITERATOR."
  (typep x 'iterator))

(define-condition single-pass-error (error)
  ((iterator :initarg :iterator :reader single-pass-error-iterator))
  (:report (lambda (c s)
             (format s "~S is single-pass (it reads a stream, a channel or a thunk) ~
                        and has already been traversed.  To traverse it more than once, ~
                        collect it first: (seq:collect it 'vector)."
                     (single-pass-error-iterator c))))
  (:documentation "Signalled when a single-pass iterator is opened a second time."))

(defun single-pass-p (it)
  (not (eq (%pass it) :multi)))

(declaim (inline %claim))
(defun %claim (it)
  "Account for opening IT: a single-pass iterator becomes spent."
  (case (%pass it)
    (:multi nil)
    (:single (setf (%pass it) :spent) nil)
    (t (error 'single-pass-error :iterator it))))

(declaim (inline open-next))
(defun open-next (it)
  "Start a traversal of the ITERATOR IT and return its NEXT thunk:
() -> (values element t), or (values nil nil) once exhausted."
  (%claim it)
  (funcall (the function (%open-next it))))

(defun %fold-from-next (nx)
  (declare (function nx))
  (lambda (k)
    (declare (function k))
    (loop (multiple-value-bind (x ok) (funcall nx)
            (unless ok (return))
            (funcall k x)))))

(declaim (inline open-fold))
(defun open-fold (it)
  "Start a traversal of the ITERATOR IT and return its FOLD function: (k) calls
K on each element in order.  Stop early with a non-local exit from K."
  (%claim it)
  (let ((of (%open-fold it)))
    (if of
        (funcall (the function of))
        (%fold-from-next (funcall (the function (%open-next it)))))))

(defmacro %do-fold ((var it) &body body)
  "Traverse the ITERATOR IT through its FOLD path, running BODY for each element.
Use RETURN-FROM an enclosing block to stop early."
  (let ((k (gensym "K")))
    `(flet ((,k (,var) ,@body))
       (declare (dynamic-extent #',k))
       (funcall (the function (open-fold ,it)) #',k))))

;;; Helper for sources whose traversal is one step form.

(defmacro %stepper ((&rest bindings) step &key declare size-hint single-pass)
  "An ITERATOR whose traversal state is BINDINGS (a LET* list, evaluated afresh
at every open, with DECLARE a list of declaration specifiers for them) and whose
NEXT is the form STEP, returning (values x ok).  The FOLD path loops over STEP
inline.  STEP must keep returning (values nil nil) once exhausted."
  (let ((k (gensym "K")) (x (gensym "X")) (ok (gensym "OK")))
    `(make-iterator
      :next (lambda () (let* ,bindings
                         ,@(when declare `((declare ,@declare)))
                         (lambda () ,step)))
      :fold (lambda () (let* ,bindings
                         ,@(when declare `((declare ,@declare)))
                         (lambda (,k)
                           (declare (function ,k))
                           (loop (multiple-value-bind (,x ,ok) ,step
                                   (unless ,ok (return))
                                   (funcall ,k ,x))))))
      :size-hint ,size-hint
      :single-pass ,single-pass)))

;;; Cursors

(defstruct (cursor (:constructor %make-cursor (nx hint))
                   (:predicate cursorp)
                   (:copier nil))
  "One traversal of an iterator: NEXT and PEEK step through it.  Used as an
iterable, it continues from its current position."
  (nx #'values :type function :read-only t)
  (hint nil :type (or null function) :read-only t)
  (taken 0 :type fixnum)
  (buffered nil :type boolean)
  (buf nil)
  (done nil :type boolean))

(defmethod print-object ((c cursor) stream)
  (print-unreadable-object (c stream :type t :identity t)
    (format stream "~:[at ~D~;done~]" (cursor-done c) (cursor-taken c))))

;;; Printing.  A re-iterable iterator shows its first few elements, read by a
;;; fresh traversal of its own (so printing runs that much of the pipeline,
;;; side effects included); a single-pass one is never read by printing.  On
;;; SBCL the preview is time-boxed, since e.g. (filter (constantly nil) (range))
;;; never yields.
(defvar *print-preview* #+sbcl 5 #-sbcl nil
  "How many elements of a re-iterable ITERATOR to show when printing it
(further limited by *PRINT-LENGTH*).  NIL or 0 shows none and never traverses.
Off by default outside SBCL, where the preview has no time limit.")

(defun %preview (it n)
  "Up to N elements of IT and whether there are more; :ERROR if reading signals,
:TIMEOUT if it takes too long."
  (declare (fixnum n))
  (handler-case
      (#+sbcl sb-ext:with-timeout #+sbcl 0.2 #-sbcl progn
        (let ((nx (open-next it)) (out '()))
          (declare (function nx))
          (dotimes (i n (values (nreverse out) (nth-value 1 (funcall nx))))
            (multiple-value-bind (x ok) (funcall nx)
              (unless ok (return (values (nreverse out) nil)))
              (push x out)))))
    #+sbcl (sb-ext:timeout () :timeout)
    (error () :error)))

(defmethod print-object ((it iterator) stream)
  (let ((n (cl:min (or *print-preview* 0) (or *print-length* most-positive-fixnum))))
    (if (or (not (eq (%pass it) :multi)) (<= n 0))
        (print-unreadable-object (it stream :type t :identity t)
          (princ (case (%pass it) (:single "single-pass") (:spent "spent") (t "..."))
                 stream))
        (multiple-value-bind (xs more) (%preview it n)
          (print-unreadable-object (it stream :type t :identity (member xs (quote (:error :timeout))))
            (case xs
              (:error (princ "(error while previewing)" stream))
              (:timeout (princ "(preview timed out)" stream))
              (t (format stream "(~{~S~^ ~}~:[~;~:[ ~;~]...~])" xs more (null xs)))))))))

(defgeneric iter (object)
  (:documentation "Return an ITERATOR over OBJECT (Rust's IntoIterator).
Methods exist for iterators (identity), cursors (continuing from the cursor's
position), lists, vectors, hash tables (yielding (key . value) conses) and
any other extensible sequence.  Wrap a NEXT thunk with FROM-FN.  Libraries add methods for their own collections."))

(defmethod iter ((it iterator)) it)

(defun cursor (iterable)
  "A CURSOR over ITERABLE: a single traversal you step through with NEXT and
PEEK, or hand to any adapter or consumer to continue from where it is.  A cursor
given a cursor returns it unchanged."
  (if (cursorp iterable)
      iterable
      (let ((it (iter iterable)))
        (%make-cursor (open-next it) (%size-hint it)))))

(defun %not-a-cursor (x operation)
  (error 'simple-type-error
         :datum x :expected-type 'cursor
         :format-control "~S needs a SEQ:CURSOR, got ~S.  Iterators are re-iterable ~
                          values; step through one with (~S (seq:cursor it))."
         :format-arguments (list operation x operation)))

(defmacro %with-cursor ((c x operation) &body body)
  `(let ((,c ,x))
     (if (cursorp ,c) (progn ,@body) (%not-a-cursor ,c ',operation))))

(declaim (inline %cursor-next))
(defun %cursor-next (c)
  (declare (cursor c))
  (cond ((cursor-buffered c)
         (setf (cursor-buffered c) nil)
         (incf (cursor-taken c))
         (values (shiftf (cursor-buf c) nil) t))
        ((cursor-done c) (values nil nil))
        (t (multiple-value-bind (x ok) (funcall (cursor-nx c))
             (if ok
                 (progn (incf (cursor-taken c)) (values x t))
                 (progn (setf (cursor-done c) t) (values nil nil)))))))

(declaim (inline next))
(defun next (cursor)
  "Take the next element of CURSOR: (values element t), or (values nil nil) when
exhausted (and from then on)."
  (%with-cursor (c cursor next) (%cursor-next c)))

(defun peek (cursor)
  "The element NEXT would return, without taking it: (values element t), or
(values nil nil) when CURSOR is exhausted."
  (%with-cursor (c cursor peek)
    (cond ((cursor-buffered c) (values (cursor-buf c) t))
          ((cursor-done c) (values nil nil))
          (t (multiple-value-bind (x ok) (funcall (cursor-nx c))
               (if ok
                   (progn (setf (cursor-buf c) x (cursor-buffered c) t) (values x t))
                   (progn (setf (cursor-done c) t) (values nil nil))))))))

(defun %cursor-size-hint (c)
  (declare (cursor c))
  (cond ((cursor-done c) (values 0 0))
        ((cursor-hint c)
         (multiple-value-bind (lo hi) (funcall (the function (cursor-hint c)))
           (let ((n (cursor-taken c)))
             (values (cl:max 0 (- lo n)) (and hi (cl:max 0 (- hi n)))))))
        ((cursor-buffered c) (values 1 nil))
        (t (values 0 nil))))

(defun size-hint (x)
  "(values lower upper-or-nil) bounds on the number of elements: for an
ITERATOR, those of a full traversal; for a CURSOR, those remaining."
  (cond ((iteratorp x)
         (let ((f (%size-hint x)))
           (if f (funcall (the function f)) (values 0 nil))))
        ((cursorp x) (%cursor-size-hint x))
        (t (error 'type-error :datum x :expected-type '(or iterator cursor)))))

(defmethod iter ((c cursor))
  "A single-pass iterator continuing from C's position.  Each call makes a new
one, so (SUM C) after (NEXT C) sums the rest."
  (make-iterator :next (lambda () (lambda () (%cursor-next c)))
                 :size-hint (lambda () (%cursor-size-hint c))
                 :single-pass t))

(declaim (inline ensure-fn))
(defun ensure-fn (f)
  "Coerce a function designator F to a FUNCTION."
  (if (functionp f) f (coerce f 'function)))

(declaim (inline %fn-or-nil))
(defun %fn-or-nil (f)
  (and f (ensure-fn f)))

(defun negate (pred)
  "A function true exactly when the function designator PRED is false."
  (let ((pred (ensure-fn pred)))
    (declare (function pred))
    (lambda (x) (not (funcall pred x)))))
