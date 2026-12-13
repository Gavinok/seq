;;;; cl: integration: SEQ:ITERATOR is a CL:SEQUENCE.  Methods on the sb-sequence
;;;; generics (trivial-extensible-sequences, nickname SEQUENCE:) make the standard
;;;; sequence functions work on iterators.  See docs/PLAN.md.
;;;;
;;;; Iterators are re-iterable values, so every operation here runs its own
;;;; traversal(s) and leaves the iterator unchanged; a single-pass iterator
;;;; (see SINGLE-PASS-ERROR) supports one such operation.  LENGTH uses an exact
;;;; size hint, else counts a traversal (an error for single-pass, which would be
;;;; consumed).  Functions that return a sequence return a lazy ITERATOR over the
;;;; source, which is itself re-iterable.  Keywords that need the whole sequence
;;;; (:from-end, searches) collect the elements into a vector first.
(in-package #:seq)
(declaim (optimize (speed 1) (safety 1) (debug 1))
         (sb-ext:muffle-conditions sb-ext:compiler-note))

(define-condition unknown-length-error (sequence:protocol-unimplemented)
  ((hint :initarg :hint :initform nil :reader unknown-length-error-hint))
  (:report (lambda (c s)
             (format s "~S is not supported on ~S: ~A"
                     (sequence:protocol-unimplemented-operation c)
                     (type-error-datum c)
                     (or (unknown-length-error-hint c)
                         "an iterator has no random access; use SEQ:COLLECT first"))))
  (:documentation "Signalled (as SEQUENCE:PROTOCOL-UNIMPLEMENTED) for sequence
operations that an iterator cannot support."))

(defun unsupported (it operation hint)
  (error 'unknown-length-error :datum it :expected-type 'sequence
                               :operation operation :hint hint))

(defun single-pass-p (it)
  (not (eq (%pass it) :multi)))

(defmethod sequence:length ((it iterator))
  "The exact size hint when there is one; otherwise counts a traversal.  An
infinite iterator never returns.  A single-pass iterator without an exact hint
signals UNKNOWN-LENGTH-ERROR rather than consuming itself."
  (multiple-value-bind (lo hi) (size-hint it)
    (cond ((and hi (= lo hi)) lo)
          ((single-pass-p it)
           (unsupported it 'length
                        "it is single-pass and its size hint is not exact; use SEQ:COUNT or SEQ:COLLECT"))
          (t (size it)))))

(defmethod sequence:elt ((it iterator) index)
  "The element at INDEX, found by walking a traversal: O(INDEX).  An index past
the end signals SB-KERNEL:INDEX-TOO-LARGE-ERROR, as for a list.  A single-pass
iterator signals UNKNOWN-LENGTH-ERROR rather than consuming itself."
  (check-type index (integer 0))
  (when (single-pass-p it)
    (unsupported it 'elt "it is single-pass and would be consumed; use SEQ:CURSOR or SEQ:COLLECT"))
  (let ((n 0))
    (declare (fixnum n))
    (%do-fold (x it)
      (when (= n index) (return-from sequence:elt x))
      (incf n))
    (error 'sb-kernel:index-too-large-error
           :datum index :expected-type `(integer 0 (,n)) :sequence it)))

(defmethod (setf sequence:elt) (new (it iterator) index)
  (declare (ignore new index))
  (unsupported it '(setf elt) "iterators are read-only"))

(defmethod sequence:emptyp ((it iterator))
  (multiple-value-bind (lo hi) (size-hint it)
    (cond ((plusp lo) nil)
          ((eql hi 0) t)
          ((single-pass-p it)
           (unsupported it 'emptyp
                        "it is single-pass, and checking would consume an element; use SEQ:CURSOR and SEQ:PEEK"))
          (t (not (nth-value 1 (funcall (the function (open-next it)))))))))

(defmethod sequence:adjust-sequence ((it iterator) length &key initial-element initial-contents)
  (declare (ignore length initial-element initial-contents))
  (unsupported it 'adjust-sequence "iterators have a fixed, unknown length"))

(defmethod sequence:fill ((it iterator) item &key start end)
  (declare (ignore item start end))
  (unsupported it 'fill "iterators are read-only"))

(defmethod sequence:replace ((it iterator) other &key start1 end1 start2 end2)
  (declare (ignore other start1 end1 start2 end2))
  (unsupported it 'replace "iterators are read-only"))

;;; Windows and helpers

(defun window (it start end)
  "IT restricted to the indices [START, END) as a lazy iterator (IT itself when unrestricted)."
  (let ((start (or start 0)) (src it))
    (when (and end (< end start))
      (error "Bounding indices ~S and ~S are invalid." start end))
    (when (plusp start) (setf src (skip start src)))
    (when end (setf src (take (- end start) src)))
    src))

(defun vector-of (it &optional start end)
  (collect-simple-vector (window it start end)))

(defun designator-fn (f)
  (and f (ensure-fn f)))

(defun keyed (pred key)
  "PRED applied to (KEY x)."
  (declare (function pred))
  (if key
      (let ((key (ensure-fn key)))
        (declare (function key))
        (lambda (x) (funcall pred (funcall key x))))
      pred))

(defun item-pred (item test test-not key)
  "The predicate matching elements against ITEM like the TEST / TEST-NOT / KEY keywords."
  (let ((test (cond (test-not (let ((tn (ensure-fn test-not)))
                                (lambda (a b) (not (funcall tn a b)))))
                    (test (ensure-fn test))
                    (t #'eql))))
    (declare (function test))
    (keyed (lambda (x) (funcall test item x)) key)))

(defun negate (pred)
  (let ((pred (ensure-fn pred)))
    (declare (function pred))
    (lambda (x) (not (funcall pred x)))))

;;; The sb-sequence iteration protocol.  Its state is (cursor start end): a
;;; seq:CURSOR over the window (pulled lazily, so a consumer that stops early never
;;; over-pulls) and the window's bounds, so indices are absolute and a copy can
;;; open a second traversal (O(position); not for single-pass iterators).

(declaim (inline pstate-cursor))
(defun pstate-cursor (state) (the cursor (car state)))
(defun pstate-endp (state) (not (nth-value 1 (peek (pstate-cursor state)))))
(defun pstate-element (state) (values (peek (pstate-cursor state))))
(defun pstate-step (state) (next (pstate-cursor state)) state)
(defun pstate-index (state)
  (+ (the fixnum (second state)) (cursor-taken (pstate-cursor state))))
(defun make-pstate (it start end)
  (list (cursor (window it start end)) (or start 0) end))
(defun pstate-copy (it state)
  "A new traversal of IT's window, advanced to STATE's position."
  (when (single-pass-p it)
    (unsupported it 'iterator-copy "it is single-pass, so a second traversal is impossible"))
  (destructuring-bind (c start end) state
    (let ((new (make-pstate it start end)))
      (loop repeat (cursor-taken c) do (next (pstate-cursor new)))
      new)))

(defmethod sequence:make-simple-sequence-iterator ((it iterator) &key from-end start end)
  (if from-end
      (sequence:make-simple-sequence-iterator (vector-of it start end) :from-end t)
      (values (make-pstate it start end) nil nil)))

(defmethod sequence:iterator-step ((it iterator) state from-end)
  (declare (ignore from-end))
  (pstate-step state))
(defmethod sequence:iterator-endp ((it iterator) state limit from-end)
  (declare (ignore limit from-end))
  (pstate-endp state))
(defmethod sequence:iterator-element ((it iterator) state)
  (pstate-element state))
(defmethod sequence:iterator-index ((it iterator) state)
  (pstate-index state))
(defmethod sequence:iterator-copy ((it iterator) state)
  (pstate-copy it state))

(defmethod sequence:make-sequence-iterator ((it iterator) &key from-end start end)
  (if from-end
      (sequence:make-sequence-iterator (vector-of it start end) :from-end t)
      (values (make-pstate it start end) nil nil
              (lambda (seq st fe) (declare (ignore seq fe)) (pstate-step st))
              (lambda (seq st lim fe) (declare (ignore seq lim fe)) (pstate-endp st))
              (lambda (seq st) (declare (ignore seq)) (pstate-element st))
              (lambda (new seq st) (declare (ignore new st))
                (unsupported seq '(setf elt) "iterators are read-only"))
              (lambda (seq st) (declare (ignore seq)) (pstate-index st))
              #'pstate-copy)))

;;; Fold-based consumers

(defmethod sequence:reduce (function (it iterator) &key from-end start end
                                                      (initial-value nil iv-p) key)
  (if from-end
      (let ((v (vector-of it start end)))
        (if iv-p
            (cl:reduce function v :from-end t :initial-value initial-value :key key)
            (cl:reduce function v :from-end t :key key)))
      (let ((src (window it start end))
            (f (ensure-fn function))
            (key (designator-fn key)))
        (declare (function f))
        (flet ((run (acc)
                 (if key
                     (let ((key key))
                       (declare (function key))
                       (%do-fold (x src) (setf acc (funcall f acc (funcall key x)))))
                     (%do-fold (x src) (setf acc (funcall f acc x))))
                 acc))
          (if iv-p
              (run initial-value)
              (let ((acc nil) (found nil))
                (%do-fold (x src)
                  (let ((y (if key (funcall (the function key) x) x)))
                    (if found
                        (setf acc (funcall f acc y))
                        (setf acc y found t))))
                (if found acc (funcall f))))))))

(defun find-core (it pred start end from-end)
  "(values element index found-p) of the first (last when FROM-END) match of PRED."
  (declare (function pred))
  (if from-end
      (let* ((v (vector-of it start end))
             (i (cl:position-if pred v :from-end t)))
        (if i
            (values (svref v i) (+ i (or start 0)) t)
            (values nil nil nil)))
      (let ((src (window it start end)) (i (or start 0)))
        (declare (fixnum i))
        (block found
          (%do-fold (x src)
            (when (funcall pred x) (return-from found (values x i t)))
            (incf i))
          (values nil nil nil)))))

(defun count-core (it pred start end)
  (declare (function pred))
  (let ((src (window it start end)) (n 0))
    (declare (fixnum n))
    (%do-fold (x src) (when (funcall pred x) (incf n)))
    n))

(macrolet ((def (name lead pred-form result &key item)
             `(defmethod ,(intern (string name) '#:org.shirakumo.trivial-extensible-sequences)
                  (,@lead (it iterator) &key from-end start end ,@(if item '(test test-not key) '(key)))
                (declare (ignorable from-end))
                (let ((pred ,pred-form))
                  (declare (function pred))
                  ,result))))
  (def find (item) (item-pred item test test-not key)
    (values (find-core it pred start end from-end)) :item t)
  (def find-if (p) (keyed (ensure-fn p) key)
    (values (find-core it pred start end from-end)))
  (def find-if-not (p) (keyed (negate p) key)
    (values (find-core it pred start end from-end)))
  (def position (item) (item-pred item test test-not key)
    (nth-value 1 (find-core it pred start end from-end)) :item t)
  (def position-if (p) (keyed (ensure-fn p) key)
    (nth-value 1 (find-core it pred start end from-end)))
  (def position-if-not (p) (keyed (negate p) key)
    (nth-value 1 (find-core it pred start end from-end)))
  (def count (item) (item-pred item test test-not key)
    (count-core it pred start end) :item t)
  (def count-if (p) (keyed (ensure-fn p) key)
    (count-core it pred start end))
  (def count-if-not (p) (keyed (negate p) key)
    (count-core it pred start end)))

;;; Lazy edits: remove, delete, substitute

(defun edit-iterator (it pred start end count new removep)
  "Lazy iterator over IT where elements at indices [START, END) matching PRED are
dropped (REMOVEP) or replaced by NEW, at most COUNT of them."
  (declare (function pred))
  (let ((start (or start 0))
        (count (and count (cl:max count 0))))
    (declare (fixnum start))
    (flet ((make-hit ()
             ;; Per-traversal state: the index and the number of edits left.
             (let ((i 0) (left count))
               (declare (fixnum i))
               (lambda (x)
                 (let ((idx i))
                   (incf i)
                   (and (>= idx start)
                        (or (null end) (< idx (the fixnum end)))
                        (or (null left) (plusp (the fixnum left)))
                        (funcall pred x)
                        (progn (when left (decf (the fixnum left))) t)))))))
      (make-iterator
       :sources (list it)
       :next (lambda ()
               (let ((nx (open-next it)) (hit (make-hit)))
                 (declare (function nx hit))
                 (if removep
                     (lambda ()
                       (loop (multiple-value-bind (x ok) (funcall nx)
                               (unless ok (return (values nil nil)))
                               (unless (funcall hit x) (return (values x t))))))
                     (lambda ()
                       (multiple-value-bind (x ok) (funcall nx)
                         (cond ((not ok) (values nil nil))
                               ((funcall hit x) (values new t))
                               (t (values x t))))))))
       :fold (lambda ()
               (let ((fd (open-fold it)) (hit (make-hit)))
                 (declare (function hit))
                 (if removep
                     (lambda (k) (declare (function k))
                       (%with-fold (x fd) (unless (funcall hit x) (funcall k x))))
                     (lambda (k) (declare (function k))
                       (%with-fold (x fd) (funcall k (if (funcall hit x) new x)))))))
       :size-hint (if removep (upper-hint it) (pass-hint it))))))

(defun edit (it pred from-end count new removep start end fallback)
  "Lazy unless FROM-END and COUNT are both given; then FALLBACK is called with a
vector of all remaining elements and its result is wrapped in an iterator."
  (if (and from-end count)
      (iter (funcall (the function fallback) (vector-of it)))
      (edit-iterator it pred start end count new removep)))

(defun test-keys (test test-not key)
  (nconc (and test (list :test test)) (and test-not (list :test-not test-not))
         (and key (list :key key))))

(defmacro define-edit-methods (&rest specs)
  "Each spec is (name lead item-p removep).  LEAD is the leading lambda list; the
tested value is the last of it and, for substitutions, NEW is the first."
  `(progn
     ,@(loop for (name lead item removep) in specs
             collect
             (let* ((sym (intern (string name) '#:org.shirakumo.trivial-extensible-sequences))
                    (clname (intern (string name) :cl))
                    (tested (car (cl:last lead)))
                    (new (and (not removep) (first lead)))
                    (kind (cond (item :item) ((search "NOT" (string name)) :ifnot) (t :if))))
               `(defmethod ,sym (,@lead (it iterator)
                                 &key from-end start end count
                                   ,@(if item '(test test-not key) '(key)))
                  (edit it
                        ,(ecase kind
                           (:item `(item-pred ,tested test test-not key))
                           (:if `(keyed (ensure-fn ,tested) key))
                           (:ifnot `(keyed (negate ,tested) key)))
                        from-end count ,new ,removep start end
                        (lambda (v)
                          (apply #',clname ,@lead v :start (or start 0) :end end :count count :from-end t
                                 (test-keys ,@(if item '(test test-not key) '(nil nil key)))))))))))

(define-edit-methods
  (remove (item) t t)
  (remove-if (predicate) nil t)
  (remove-if-not (predicate) nil t)
  (delete (item) t t)
  (delete-if (predicate) nil t)
  (delete-if-not (predicate) nil t)
  (substitute (new old) t nil)
  (substitute-if (new predicate) nil nil)
  (substitute-if-not (new predicate) nil nil)
  (nsubstitute (new old) t nil)
  (nsubstitute-if (new predicate) nil nil)
  (nsubstitute-if-not (new predicate) nil nil))

(defmethod sequence:subseq ((it iterator) start &optional end)
  (window it start end))

;;; Collecting operations

(defmethod sequence:sort ((it iterator) predicate &key key)
  (iter (cl:sort (vector-of it) predicate :key key)))
(defmethod sequence:stable-sort ((it iterator) predicate &key key)
  (iter (cl:stable-sort (vector-of it) predicate :key key)))
(defmethod sequence:reverse ((it iterator))
  (iter (cl:nreverse (vector-of it))))
(defmethod sequence:nreverse ((it iterator))
  (iter (cl:nreverse (vector-of it))))

(defmethod sequence:copy-seq ((it iterator))
  "A re-iterable snapshot: the elements are computed once, into a vector."
  (iter (vector-of it)))

(defmethod sequence:make-sequence-like ((it iterator) length &key (initial-element nil)
                                                                  (initial-contents nil icp))
  (iter (if icp
            (cl:coerce initial-contents 'simple-vector)
            (make-array length :initial-element initial-element))))

;;; Lazy constructors: cl:map, cl:concatenate and cl:merge with result type ITERATOR

(defmethod sequence:map ((proto iterator) function sequence &rest sequences)
  (apply #'mapping function sequence sequences))

(defmethod sequence:concatenate ((proto iterator) &rest sequences)
  (apply #'chain sequences))

(defmethod sequence:merge ((proto iterator) sequence1 sequence2 predicate &key key)
  (let ((a (iter sequence1)) (b (iter sequence2))
        (p (ensure-fn predicate))
        (key (designator-fn key)))
    (declare (function p))
    (flet ((k (x) (if key (funcall (the function key) x) x)))
      (make-iterator
       :sources (list a b)
       :next (lambda ()
               (let ((a (cursor a)) (b (cursor b)))
                 (lambda ()
                   (multiple-value-bind (ax aok) (peek a)
                     (multiple-value-bind (bx bok) (peek b)
                       (cond ((and (not aok) (not bok)) (values nil nil))
                             ;; stable: B wins only when strictly less than A
                             ((and bok (or (not aok) (funcall p (k bx) (k ax))))
                              (next b))
                             (t (next a))))))))
       :size-hint (lambda ()
                    (multiple-value-bind (alo ahi) (size-hint a)
                      (multiple-value-bind (blo bhi) (size-hint b)
                        (values (+ alo blo) (and ahi bhi (+ ahi bhi))))))))))

;;; Two-sequence operations: search buffers iterator arguments; mismatch is
;;; lazy and lock-step unless :from-end needs the end.

(defun buffered (x)
  (if (iteratorp x) (vector-of x) x))

(defun mismatch-core (s1 s2 from-end test test-not key start1 end1 start2 end2)
  (let ((start1 (or start1 0))
        (tests (test-keys test test-not key)))
    (if from-end
        (let ((i (apply #'cl:mismatch (vector-of (iter s1) start1 end1)
                        (vector-of (iter s2) start2 end2) :from-end t tests)))
          (and i (+ i start1)))
        (let ((a (open-next (window (iter s1) start1 end1)))
              (b (open-next (window (iter s2) start2 end2)))
              (test (item-test test test-not))
              (key (designator-fn key))
              (i 0))
          (declare (function a b test) (fixnum i))
          (loop
            (multiple-value-bind (x xok) (funcall a)
              (multiple-value-bind (y yok) (funcall b)
                (cond ((and (not xok) (not yok)) (return nil))
                      ((or (not xok) (not yok)) (return (+ start1 i)))
                      ((not (funcall test (if key (funcall (the function key) x) x)
                                     (if key (funcall (the function key) y) y)))
                       (return (+ start1 i))))
                (incf i))))))))

(defun item-test (test test-not)
  (cond (test-not (let ((tn (ensure-fn test-not)))
                    (lambda (a b) (not (funcall tn a b)))))
        (test (ensure-fn test))
        (t #'eql)))

(macrolet ((def (&rest specializers)
             `(progn
                (defmethod sequence:search (,@specializers &rest keys &key &allow-other-keys)
                  (apply #'cl:search (buffered sequence1) (buffered sequence2) keys))
                (defmethod sequence:mismatch (,@specializers &key from-end start1 end1 start2 end2
                                                               test test-not key)
                  (mismatch-core sequence1 sequence2 from-end test test-not key
                                 start1 end1 start2 end2)))))
  (def (sequence1 iterator) (sequence2 sequence))
  (def (sequence1 sequence) (sequence2 iterator))
  (def (sequence1 iterator) (sequence2 iterator)))

(defmethod sequence:remove-duplicates ((it iterator) &rest keys &key &allow-other-keys)
  (iter (apply #'cl:remove-duplicates (vector-of it) keys)))
(defmethod sequence:delete-duplicates ((it iterator) &rest keys &key &allow-other-keys)
  (iter (apply #'cl:remove-duplicates (vector-of it) keys)))
