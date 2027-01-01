;;;; Consumers: terminal operations.  Each runs one traversal of its argument's
;;;; seq through the FOLD path (internal iteration), stopping early with a
;;;; non-local exit where it can.  Given a CURSOR, a consumer continues from the
;;;; cursor's position and leaves it just after the last element consumed.
;;;; See docs/PLAN.md.
(in-package #:seq)
(declaim (optimize (speed 3) (safety 1) (debug 1)))

(declaim (ftype (function (function-designator t iterable)
                          (values t &optional))
                fold))
(defun fold (f init it)
  "Left fold: (F acc x) for each element of IT, starting from INIT.  Returns the final accumulator."
  (let ((f (ensure-fn f)) (acc init) (src (seq it)))
    (declare (function f))
    (%check-ends src 'fold)
    (%do-fold (x src) (setf acc (funcall f acc x)))
    acc))

(declaim (ftype (function (function-designator iterable)
                          (values null &optional))
                for-each))
(defun for-each (f it)
  "Call F on every element of IT for effect.  Returns NIL."
  (let ((f (ensure-fn f)) (src (seq it)))
    (declare (function f))
    (%do-fold (x src) (funcall f x))
    nil))

(defun collect-simple-vector (src)
  "Collect SRC into a fresh simple-vector, preallocating when its size hint is exact."
  (multiple-value-bind (lo hi) (size-hint src)
    (let* ((len (if (and (typep lo 'fixnum) (eql lo hi)) lo 16))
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

(declaim (ftype (function (iterable &optional type-specifier)
                          (values (or sequence hash-table) &optional))
                collect))
(defun collect (it &optional (type 'list))
  "Collect the elements of IT into a sequence of TYPE: LIST (the default),
VECTOR or SIMPLE-VECTOR (a simple-vector), STRING, HASH-TABLE (elements must be
conses (key . value); the table is EQL, or pass (hash-table :test equal ...) to
give MAKE-HASH-TABLE arguments), or any other sequence type specifier (via
COERCE).  Vectors are preallocated when the size hint is exact."
  (let ((src (seq it)))
    (%check-ends src 'collect)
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


(defun %collect-group (group type)
  "COLLECT for the grouping adapters (see %GROUPER in adapters.lisp).  Declared
NOTINLINE here, where COLLECT is already defined: its compiler macro comes later,
in fusion.lisp, and CCL rejects the declaration where COLLECT is still unknown."
  (declare (notinline collect))
  (collect group type))

(declaim (ftype (function (iterable)
                          (values number &optional))
                sum))
(defun sum (it)
  "Sum of the elements of IT; 0 when empty."
  (let ((acc 0) (src (seq it)))
    (%check-ends src 'sum)
    (%generic (%do-fold (x src) (setf acc (+ acc (the number x)))))
    acc))

(declaim (ftype (function (iterable)
                          (values number &optional))
                product))
(defun product (it)
  "Product of the elements of IT; 1 when empty."
  (let ((acc 1) (src (seq it)))
    (%check-ends src 'product)
    (%generic (%do-fold (x src) (setf acc (* acc (the number x)))))
    acc))

(declaim (ftype (function (iterable)
                          (values index &optional))
                size))
(defun size (it)
  "Number of elements of IT, counted by one traversal (a cursor counts what is
left and is consumed).  Unlike CL:LENGTH, works on any iterable and never uses
the size hint."
  (let ((c 0) (src (seq it)))
    (declare (fixnum c))
    (%check-ends src 'size)
    (%do-fold (x src) (declare (ignore x)) (incf c))
    c))

;;; CL-compatible reduce, find, position, count and map.  On lists, vectors and
;;; strings they behave like the CL functions of the same name (same primary
;;; values, same errors, including :START/:END checks); any other iterable is
;;; accepted too.  See docs/PLAN.md, Phase 5.

(defun %bounds-error (seq start end)
  (declare (optimize (speed 1)))
  (let ((len (if (or (listp seq) (vectorp seq)) (length seq) 0)))
    (error #+sbcl 'sb-kernel:bounding-indices-bad-error #-sbcl 'type-error
           :datum (cons start end)
           :expected-type `(cons (integer 0 ,len) (integer ,(if (integerp start) start 0) ,len))
           :object seq)))

(defun %window-end (seq start end strict)
  "Validate the bounding indices START (already checked) and END (NIL or an
index) for SEQ and return END as a fixnum (most-positive-fixnum when NIL).
Vectors are always checked against their length; lists only when STRICT (when
not, the scan itself signals if the list ends before the indices are reached,
as CL:FIND does); seqs are never checked against a length."
  (declare (fixnum start))
  (let ((e (and end (%count-arg end 0 nil))))
    (when (and e (< e start)) (%bounds-error seq start end))
    (let ((len (cond ((vectorp seq) (length seq))
                     ((and strict (listp seq) (or (> start 0) e)) (length seq)))))
      (when (and len (or (> start len) (and e (> e len))))
        (%bounds-error seq start end)))
    (or e most-positive-fixnum)))

(defun %list-reaches-p (n list)
  "True when LIST has at least N conses."
  (declare (fixnum n))
  (loop repeat n do (if (consp list) (setq list (cdr list)) (return-from %list-reaches-p nil)))
  t)

(defun %window-need (seq start end strict)
  "How many elements a lazily checked list SEQ must yield before it may end
without a bounding-indices error (0 for everything else)."
  (declare (fixnum start))
  (if (and (not strict) (listp seq))
      (cl:max start (if end (%count-arg end 0 nil) 0))
      0))

(declaim (inline %reverse-scan-p))
(defun %reverse-scan-p (seq from-end)
  (and from-end (or (listp seq) (vectorp seq))))

(defun %scan (seq start end from-end strict fn)
  "Call (FN x index) on the elements of SEQ with START <= index < END, in order,
until FN returns true.  With FROM-END, lists and vectors are scanned backwards
and the return value of FN is the same; the caller must handle seqs, which
are always scanned forwards (see %REVERSE-SCAN-P)."
  (declare (function fn))
  (let* ((s (%count-arg start 0 nil))
         (e (%window-end seq s end (or strict from-end)))
         (lazy (and (not strict) (not from-end) (listp seq))))
    (declare (fixnum s e))
    (cond
      ((and from-end (%reverse-scan-p seq from-end))
       (let* ((v (if (vectorp seq) seq (coerce seq 'simple-vector)))
              (e (cl:min e (length v))))
         (%generic                      ; any vector type
           (loop for i of-type fixnum from (1- e) downto s
                 do (when (funcall fn (aref v i) i) (return))))))
      ((>= s e)
       (when (and lazy (> s 0) (not (%list-reaches-p s seq)))
         (%bounds-error seq start end)))
      (t
       (let ((src (seq seq)) (i 0))
         (declare (fixnum i))
         (block scan
           (%do-fold (x src)
             (when (and (>= i s) (funcall fn x i)) (return-from scan))
             (incf i)
             (when (>= i e) (return-from scan)))
           (when (and lazy (< i (cl:max s (if end (%count-arg end 0 nil) 0))))
             (%bounds-error seq start end))))))
    nil))

(defun %both-tests-error ()
  ;; CLHS 17.2.1 leaves this undefined, so it is always an error, even with a NIL test.
  (error "Both :TEST and :TEST-NOT were supplied (undefined in CLHS 17.2.1)."))

(defun %item-matcher (item test test-not &optional both)
  "A function of one (keyed) element: CL's (TEST ITEM element), as for CL:FIND.
BOTH is true when :TEST and :TEST-NOT were both supplied."
  (cond ((or both (and test test-not))
         (%both-tests-error))
        (test (let ((test (ensure-fn test)))
                (declare (function test))
                (lambda (x) (funcall test item x))))
        (test-not (let ((test-not (ensure-fn test-not)))
                    (declare (function test-not))
                    (lambda (x) (not (funcall test-not item x)))))
        (t (lambda (x) (%generic (eql item x))))))

(declaim (ftype (function (function-designator generalized-boolean)
                          (values function &optional))
                %pred-matcher))
(defun %pred-matcher (pred negate)
  (let ((f (ensure-fn pred)))
    (if negate (lambda (x) (not (funcall f x))) f)))

(declaim (ftype (function (function function-designator)
                          (values function &optional))
                %keyed))
(defun %keyed (match key)
  "MATCH applied to (KEY x), or MATCH itself when KEY is NIL."
  (declare (function match))
  (if key
      (let ((key (ensure-fn key)))
        (declare (function key))
        (lambda (x) (funcall match (funcall key x))))
      match))

(defun %find-core (match key seq start end from-end)
  (declare (function match))
  (let ((key (and key (ensure-fn key))) (res nil) (idx nil) (found nil)
        (stop-first (or (not from-end) (%reverse-scan-p seq from-end))))
    (flet ((visit (x i)
             (when (funcall match (if key (funcall (the function key) x) x))
               (setq res x idx i found t)
               stop-first)))
      (declare (dynamic-extent #'visit))
      (if (and (eql start 0) (null end) (null from-end) (null key))
          ;; the common case: no window, no key
          (let ((i 0))
            (declare (fixnum i))
            (block scan
              (%do-fold (x (seq seq))
                (when (funcall match x) (setq res x idx i found t) (return-from scan))
                (incf i))))
          (%scan seq start end from-end nil #'visit)))
    (values res found idx)))

(defun %count-core (match key seq start end)
  (declare (function match))
  (when (and (null end) (seqp seq)) (%check-ends seq 'count))
  (let ((key (and key (ensure-fn key))) (n 0))
    (declare (fixnum n))
    (flet ((visit (x i)
             (declare (ignore i))
             (when (funcall match (if key (funcall (the function key) x) x)) (incf n))
             nil))
      (declare (dynamic-extent #'visit))
      (if (and (eql start 0) (null end) (null key))
          (%do-fold (x (seq seq)) (when (funcall match x) (incf n)))
          (%scan seq start end nil t #'visit)))
    n))

(declaim (ftype (function (t iterable &key (:key function-designator) (:test function-designator)
                           (:test-not function-designator) (:start index) (:end (or null index))
                           (:from-end generalized-boolean))
                          (values t boolean &optional))
                find))
(defun find (item seq &key key (test nil test-p) (test-not nil test-not-p)
            (start 0) end from-end)
  "Like CL:FIND, but SEQ may be any iterable.  Returns (values element found-p),
so a found NIL can be told from a miss.  With :FROM-END on a seq the whole
seq is scanned and the last match kept."
  (multiple-value-bind (x found)
      (%find-core (%item-matcher item test test-not (and test-p test-not-p)) key seq start end from-end)
    (values x found)))

(declaim (ftype (function (function-designator iterable &key (:key function-designator)
                           (:start index) (:end (or null index)) (:from-end generalized-boolean))
                          (values t boolean &optional))
                find-if))
(defun find-if (pred seq &key key (start 0) end from-end)
  "Like CL:FIND-IF, but SEQ may be any iterable.  Returns (values element found-p)."
  (multiple-value-bind (x found) (%find-core (%pred-matcher pred nil) key seq start end from-end)
    (values x found)))

(declaim (ftype (function (function-designator iterable &key (:key function-designator)
                           (:start index) (:end (or null index)) (:from-end generalized-boolean))
                          (values t boolean &optional))
                find-if-not))
(defun find-if-not (pred seq &key key (start 0) end from-end)
  "Like CL:FIND-IF-NOT, but SEQ may be any iterable.  Returns (values element found-p)."
  (multiple-value-bind (x found) (%find-core (%pred-matcher pred t) key seq start end from-end)
    (values x found)))

(declaim (ftype (function (t iterable &key (:key function-designator) (:test function-designator)
                           (:test-not function-designator) (:start index) (:end (or null index))
                           (:from-end generalized-boolean))
                          (values (or null index) &optional))
                position))
(defun position (item seq &key key (test nil test-p) (test-not nil test-not-p)
                (start 0) end from-end)
  "Like CL:POSITION, but SEQ may be any iterable.  The index is relative to the
start of SEQ, not to :START."
  (nth-value 2 (%find-core (%item-matcher item test test-not (and test-p test-not-p)) key seq start end from-end)))

(declaim (ftype (function (function-designator iterable &key (:key function-designator)
                           (:start index) (:end (or null index)) (:from-end generalized-boolean))
                          (values (or null index) &optional))
                position-if))
(defun position-if (pred seq &key key (start 0) end from-end)
  "Like CL:POSITION-IF, but SEQ may be any iterable.  The index is relative to the
start of SEQ, not to :START."
  (nth-value 2 (%find-core (%pred-matcher pred nil) key seq start end from-end)))

(declaim (ftype (function (function-designator iterable &key (:key function-designator)
                           (:start index) (:end (or null index)) (:from-end generalized-boolean))
                          (values (or null index) &optional))
                position-if-not))
(defun position-if-not (pred seq &key key (start 0) end from-end)
  "Like CL:POSITION-IF-NOT, but SEQ may be any iterable.  The index is relative to
the start of SEQ, not to :START."
  (nth-value 2 (%find-core (%pred-matcher pred t) key seq start end from-end)))

(declaim (ftype (function (t iterable &key (:key function-designator) (:test function-designator)
                           (:test-not function-designator) (:start index) (:end (or null index))
                           (:from-end generalized-boolean))
                          (values index &optional))
                count))
(defun count (item seq &key key (test nil test-p) (test-not nil test-not-p)
             (start 0) end from-end)
  "Like CL:COUNT, but SEQ may be any iterable (:FROM-END is accepted and has no effect)."
  (declare (ignorable from-end))
  (%count-core (%item-matcher item test test-not (and test-p test-not-p)) key seq start end))

(declaim (ftype (function (function-designator iterable &key (:key function-designator)
                           (:start index) (:end (or null index)) (:from-end generalized-boolean))
                          (values index &optional))
                count-if))
(defun count-if (pred seq &key key (start 0) end from-end)
  "Like CL:COUNT-IF, but SEQ may be any iterable (:FROM-END is accepted and has no effect)."
  (declare (ignorable from-end))
  (%count-core (%pred-matcher pred nil) key seq start end))

(declaim (ftype (function (function-designator iterable &key (:key function-designator)
                           (:start index) (:end (or null index)) (:from-end generalized-boolean))
                          (values index &optional))
                count-if-not))
(defun count-if-not (pred seq &key key (start 0) end from-end)
  "Like CL:COUNT-IF-NOT, but SEQ may be any iterable (:FROM-END is accepted and has no effect)."
  (declare (ignorable from-end))
  (%count-core (%pred-matcher pred t) key seq start end))

;; Several values: (F) on an empty range may return any number.
(declaim (ftype (function (function-designator iterable &key (:key function-designator)
                           (:from-end generalized-boolean) (:start index) (:end (or null index))
                           (:initial-value t))
                          (values &rest t))
                reduce))
(defun reduce (f seq &key key from-end (start 0) end (initial-value nil iv-p))
  "Like CL:REDUCE, but SEQ may be any iterable.  :KEY is applied to the elements
\(not to :INITIAL-VALUE).  An empty range without :INITIAL-VALUE returns (F).
:FROM-END on a seq (or other non-list, non-vector iterable) first collects
the range into a vector, which takes O(n) memory."
  (let* ((f (ensure-fn f))
         (key (and key (ensure-fn key)))
         (s (%count-arg start 0 nil))
         (e (%window-end seq s end t))
         (src (seq seq)))
    (declare (function f) (fixnum s e))
    (setq src (window src s (and (< e most-positive-fixnum) e)))
    (%check-ends src 'reduce)
    (if from-end
        (let* ((v (collect-simple-vector src)) (i (1- (length v))) (acc nil))
          (declare (simple-vector v) (fixnum i))
          (flet ((kx (x) (if key (funcall (the function key) x) x)))
            (cond (iv-p (setq acc initial-value))
                  ((< i 0) (return-from reduce (funcall f)))
                  (t (setq acc (kx (svref v i))) (decf i)))
            (loop while (>= i 0)
                  do (setq acc (funcall f (kx (svref v i)) acc)) (decf i))
            acc))
        (let ((acc initial-value) (found iv-p))
          (if key
              (%do-fold (x src)
                (let ((kx (funcall (the function key) x)))
                  (if found (setq acc (funcall f acc kx)) (setq acc kx found t))))
              (%do-fold (x src)
                (if found (setq acc (funcall f acc x)) (setq acc x found t))))
          (if found acc (funcall f))))))

(declaim (ftype (function ((or null type-specifier) function-designator iterable &rest iterable)
                          (values (or null sequence seq hash-table) &optional))
                map))
(defun map (result-type f seq &rest seqs)
  "Like CL:MAP, but the sequences may be any iterables.  RESULT-TYPE NIL calls F
for effect and returns NIL; SEQ:SEQ returns a lazy seq (see FMAP);
any other type is built eagerly by COLLECT (LIST, VECTOR, SIMPLE-VECTOR, STRING or
a sequence type specifier).  Stops at the shortest input."
  (declare (notinline for-each collect))
  (cond ((null result-type)
         (for-each #'identity (apply #'fmap f seq seqs))
         nil)
        ((eq result-type 'seq) (apply #'fmap f seq seqs))
        (t (collect (apply #'fmap f seq seqs) result-type))))
;;; SOME/EVERY/NOTANY/NOTEVERY: one iterable is walked directly; several are
;;; zipped by FMAP (stopping at the shortest) and the results tested.
(declaim (ftype (function (function-designator iterable &rest iterable)
                          (values t &optional))
                some))
(defun some (predicate seq &rest seqs)
  "Like CL:SOME, but the sequences may be any iterables: the first non-nil
result of PREDICATE on lock-step elements, or NIL.  Stops at the first hit."
  (if seqs
      (some #'identity (apply #'fmap predicate seq seqs))
      (let ((p (ensure-fn predicate)) (src (seq seq)))
        (declare (function p))
        (block some
          (%do-fold (x src) (let ((v (funcall p x))) (when v (return-from some v))))
          nil))))

(declaim (ftype (function (function-designator iterable &rest iterable)
                          (values boolean &optional))
                every))
(defun every (predicate seq &rest seqs)
  "Like CL:EVERY, but the sequences may be any iterables: T unless PREDICATE
returns NIL on some lock-step elements.  Stops at the first failure."
  (if seqs
      (every #'identity (apply #'fmap predicate seq seqs))
      (let ((p (ensure-fn predicate)) (src (seq seq)))
        (declare (function p))
        (block every
          (%do-fold (x src) (unless (funcall p x) (return-from every nil)))
          t))))

(declaim (ftype (function (function-designator iterable &rest iterable)
                          (values boolean &optional))
                notany))
(defun notany (predicate seq &rest seqs)
  "Like CL:NOTANY, but the sequences may be any iterables."
  (not (apply #'some predicate seq seqs)))

(declaim (ftype (function (function-designator iterable &rest iterable)
                          (values boolean &optional))
                notevery))
(defun notevery (predicate seq &rest seqs)
  "Like CL:NOTEVERY, but the sequences may be any iterables."
  (not (apply #'every predicate seq seqs)))

(declaim (ftype (function (function-designator iterable function)
                          (values t boolean &optional))
                extremum))
(defun extremum (key it better)
  "The element of IT whose KEY (NIL for the element itself) is best by the
numeric comparison BETTER; the first wins ties.  Returns (values x ok)."
  (declare (function better))
  (let ((key (and key (ensure-fn key))) (src (seq it))
        (best nil) (best-key nil) (found nil))
    (%check-ends src (if (eq better #'<) 'minimum 'maximum))
    (%do-fold (x src)
      (let ((kx (if key (funcall (the function key) x) x)))
        (when (or (not found) (funcall better kx best-key))
          (setf best x best-key kx found t))))
    (if found (values best t) (values nil nil))))

(declaim (ftype (function (iterable &key (:key function-designator))
                          (values t boolean &optional))
                minimum))
(defun minimum (it &key key)
  "Element of IT with the smallest KEY (default: itself) under numeric <;
returns (values x ok), ok being NIL for an empty IT."
  (extremum key it #'<))

(declaim (ftype (function (iterable &key (:key function-designator))
                          (values t boolean &optional))
                maximum))
(defun maximum (it &key key)
  "Element of IT with the largest KEY (default: itself) under numeric >;
returns (values x ok), ok being NIL for an empty IT."
  (extremum key it #'>))

(declaim (ftype (function (iterable)
                          (values t boolean &optional))
                last-elt))
(defun last-elt (it)
  "The last element of IT: (values x t), or (values nil nil) when empty.  A
vector is read at its last index, without a traversal."
  (if (vectorp it)
      (let ((len (length it)))
        (if (> len 0) (values (%generic (aref it (1- len))) t) (values nil nil)))
      (let ((src (seq it)) (last nil) (found nil))
        (%check-ends src 'last-elt)
        (%do-fold (x src) (setf last x found t))
        (if found (values last t) (values nil nil)))))

(declaim (ftype (function (unsigned-byte iterable)
                          (values t boolean &optional))
                nth))
(defun nth (n it)
  "The element of IT at zero-based index N: (values x t), or (values nil nil)
when IT is shorter.  Takes at most N+1 elements; a vector is indexed directly."
  (declare #+sbcl (sb-ext:muffle-conditions sb-ext:compiler-note))  ; entry check: see %UNMUFFLED
  (%unmuffled
    (let ((i (%count-arg n 0 nil)))
      (declare (fixnum i))
      (if (vectorp it)
          (if (< i (length it)) (values (%generic (aref it i)) t) (values nil nil))
          (let ((src (seq it)))
            (block nth
              (%do-fold (x src)
                (when (zerop i) (return-from nth (values x t)))
                (decf i))
              (values nil nil)))))))

(declaim (ftype (function (function-designator iterable)
                          (values list list &optional))
                partition))
(defun partition (pred it)
  "Split IT by PRED: (values matching-list other-list), each in original order."
  (let ((p (ensure-fn pred)) (src (seq it)) (yes '()) (no '()))
    (declare (function p))
    (%check-ends src 'partition)
    (%do-fold (x src) (if (funcall p x) (push x yes) (push x no)))
    (values (nreverse yes) (nreverse no))))
