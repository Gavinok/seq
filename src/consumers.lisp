;;;; Consumers: terminal operations.  Each runs one traversal of its argument's
;;;; iterator through the FOLD path (internal iteration), stopping early with a
;;;; non-local exit where it can.  Given a CURSOR, a consumer continues from the
;;;; cursor's position and leaves it just after the last element consumed.
;;;; See docs/PLAN.md.
(in-package #:seq)
(declaim (optimize (speed 3) (safety 1) (debug 1))
         (sb-ext:muffle-conditions sb-ext:compiler-note))

(defun fold (f init it)
  "Left fold: (F acc x) for each element of IT, starting from INIT.  Returns the final accumulator."
  (let ((f (ensure-fn f)) (acc init) (src (iter it)))
    (declare (function f))
    (%do-fold (x src) (setf acc (funcall f acc x)))
    acc))

(defun reduce (f it &key (initial-value nil iv-p))
  "Like CL:REDUCE.  Without INITIAL-VALUE the first element seeds the
accumulator; an empty IT then returns (F) with no arguments."
  (let ((f (ensure-fn f)) (src (iter it)))
    (declare (function f) (notinline fold))
    (if iv-p
        (fold f initial-value src)
        (let ((acc nil) (found nil))
          (%do-fold (x src)
            (if found
                (setf acc (funcall f acc x))
                (setf acc x found t)))
          (if found acc (funcall f))))))

(defun for-each (f it)
  "Call F on every element of IT for effect.  Returns NIL."
  (let ((f (ensure-fn f)) (src (iter it)))
    (declare (function f))
    (%do-fold (x src) (funcall f x))
    nil))

(defun collect-simple-vector (src)
  "Collect SRC into a fresh simple-vector, preallocating when its size hint is exact."
  (multiple-value-bind (lo hi) (size-hint src)
    (let* ((len (if (and hi (= lo hi)) lo 16))
           (v (make-array len))
           (i 0))
      (declare (simple-vector v) (fixnum len i))
      (%do-fold (x src)
        (when (= i len)
          (setf len (cl:max 16 (* 2 len))
                v (replace (make-array len) v)))
        (setf (svref v i) x)
        (incf i))
      (if (= i (length v)) v (subseq v 0 i)))))

(defun collect (it &optional (type 'list))
  "Collect the elements of IT into a sequence of TYPE: LIST (the default),
VECTOR or SIMPLE-VECTOR (a simple-vector), STRING, HASH-TABLE (elements must be
conses (key . value); the table is EQL, or pass (hash-table :test equal ...) to
give MAKE-HASH-TABLE arguments), or any other sequence type specifier (via
COERCE).  Vectors are preallocated when the size hint is exact."
  (let ((src (iter it)))
    (cond ((eq type 'list)
           (let ((acc '()))
             (%do-fold (x src) (push x acc))
             (nreverse acc)))
          ((or (eq type 'vector) (eq type 'simple-vector))
           (collect-simple-vector src))
          ((or (eq type 'hash-table)
               (and (consp type) (eq (car type) 'hash-table)))
           (let ((h (if (consp type)
                        (apply #'make-hash-table (cdr type))
                        (make-hash-table))))
             (%do-fold (x src)
               (check-type x cons "a (key . value) cons")
               (setf (gethash (car x) h) (cdr x)))
             h))
          (t (coerce (collect-simple-vector src) type)))))

(defun sum (it)
  "Sum of the elements of IT; 0 when empty."
  (let ((acc 0) (src (iter it)))
    (%do-fold (x src) (setf acc (+ acc (the number x))))
    acc))

(defun product (it)
  "Product of the elements of IT; 1 when empty."
  (let ((acc 1) (src (iter it)))
    (%do-fold (x src) (setf acc (* acc (the number x))))
    acc))

(defun count (it)
  "Number of elements of IT."
  (let ((c 0) (src (iter it)))
    (declare (fixnum c))
    (%do-fold (x src) (declare (ignore x)) (incf c))
    c))

(defun find (pred it)
  "First element of IT satisfying PRED: (values x t), or (values nil nil).
Note the argument order differs from CL:FIND."
  (let ((p (ensure-fn pred)) (src (iter it)))
    (declare (function p))
    (block find
      (%do-fold (x src) (when (funcall p x) (return-from find (values x t))))
      (values nil nil))))

(defun position (pred it)
  "Index of the first element of IT satisfying PRED, or NIL."
  (let ((p (ensure-fn pred)) (src (iter it)) (i 0))
    (declare (function p) (fixnum i))
    (block position
      (%do-fold (x src)
        (when (funcall p x) (return-from position i))
        (incf i))
      nil)))

(defun any (pred it)
  "T when some element of IT satisfies PRED (stops at the first), else NIL."
  (let ((p (ensure-fn pred)) (src (iter it)))
    (declare (function p))
    (block any
      (%do-fold (x src) (when (funcall p x) (return-from any t)))
      nil)))

(defun all (pred it)
  "T when every element of IT satisfies PRED (stops at the first failure), else NIL."
  (let ((p (ensure-fn pred)) (src (iter it)))
    (declare (function p))
    (block all
      (%do-fold (x src) (unless (funcall p x) (return-from all nil)))
      t)))

(defun extremum (key it better)
  "The element of IT whose KEY (NIL for the element itself) is best by the
numeric comparison BETTER; the first wins ties.  Returns (values x ok)."
  (declare (function better))
  (let ((key (and key (ensure-fn key))) (src (iter it))
        (best nil) (best-key nil) (found nil))
    (%do-fold (x src)
      (let ((kx (if key (funcall (the function key) x) x)))
        (when (or (not found) (funcall better kx best-key))
          (setf best x best-key kx found t))))
    (if found (values best t) (values nil nil))))

(defun min (it &key key)
  "Element of IT with the smallest KEY (default: itself) under numeric <;
returns (values x ok), ok being NIL for an empty IT."
  (extremum key it #'<))

(defun max (it &key key)
  "Element of IT with the largest KEY (default: itself) under numeric >;
returns (values x ok), ok being NIL for an empty IT."
  (extremum key it #'>))

(defun min-by (f it)
  "Element of IT minimising the key function F under <; (values x ok)."
  (extremum f it #'<))

(defun max-by (f it)
  "Element of IT maximising the key function F under >; (values x ok)."
  (extremum f it #'>))

(defun last (it)
  "The last element of IT: (values x t), or (values nil nil) when empty."
  (let ((src (iter it)) (last nil) (found nil))
    (%do-fold (x src) (setf last x found t))
    (if found (values last t) (values nil nil))))

(defun nth (n it)
  "The element of IT at zero-based index N: (values x t), or (values nil nil)
when IT is shorter.  Takes at most N+1 elements."
  (check-type n (integer 0))
  (let ((src (iter it)) (i n))
    (declare (type (integer 0) i))
    (block nth
      (%do-fold (x src)
        (when (zerop i) (return-from nth (values x t)))
        (decf i))
      (values nil nil))))

(defun partition (pred it)
  "Split IT by PRED: (values matching-list other-list), each in original order."
  (let ((p (ensure-fn pred)) (src (iter it)) (yes '()) (no '()))
    (declare (function p))
    (%do-fold (x src) (if (funcall p x) (push x yes) (push x no)))
    (values (nreverse yes) (nreverse no))))
