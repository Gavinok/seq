;;;; Adapters: lazy transformations of iterators.  See docs/PLAN.md.
;;;;
;;;; Every adapter takes its iterable last, calls ITER on it once (at
;;;; construction), and returns a new re-iterable ITERATOR.  The pattern (see the
;;;; header of iterator.lisp for the protocol and its invariants):
;;;;
;;;;   (defun map (f it)
;;;;     (let ((f (ensure-fn f)) (src (iter it)))   ; parameters: captured once
;;;;       (make-iterator
;;;;        :sources (list src)                       ; single-pass if SRC is
;;;;        :next (lambda ()                         ; opener: one per traversal
;;;;                (let ((nx (open-next src)))      ; open the source here
;;;;                  (lambda () ...)))              ; per-traversal state lives here
;;;;        :fold (lambda ()
;;;;                (let ((fd (open-fold src)))
;;;;                  (lambda (k) (%with-fold (x fd) (funcall k (funcall f x))))))
;;;;        :size-hint (pass-hint src))))
;;;;
;;;; Rules:
;;;;  * An opener opens each source exactly once, and only one side of it (never
;;;;    both OPEN-NEXT and OPEN-FOLD of the same source: that would be two
;;;;    traversals).  Pass the sources as :SOURCES so the adapter is marked
;;;;    single-pass when any of them is: LENGTH, EMPTYP and CYCLE consult the
;;;;    mark before opening.
;;;;  * All mutable state (counters, flags, buffers) is created inside the opener.
;;;;  * The :fold side advances its state before calling K, and stops early by a
;;;;    non-local exit out of the source's fold (RETURN-FROM a BLOCK in the fold
;;;;    function).  It may be omitted when it would only re-derive :next.
;;;;  * :size-hint describes a full traversal and is stateless: derive it from
;;;;    the sources' SIZE-HINTs and the adapter's parameters only.
(in-package #:seq)
(declaim (optimize (speed 3) (safety 1) (debug 1))
         (sb-ext:muffle-conditions sb-ext:compiler-note))

(defmacro %with-fold ((x fd) &body body)
  "Call the fold function FD with a stack-allocated function of X running BODY."
  (let ((s (gensym "S")))
    `(flet ((,s (,x) ,@body))
       (declare (dynamic-extent #',s))
       (funcall (the function ,fd) #',s))))

(defmacro %with-next ((nx src) &body body)
  "Bind NX to (OPEN-NEXT SRC), declared a function."
  `(let ((,nx (open-next ,src)))
     (declare (function ,nx))
     ,@body))

(defun pass-hint (src)
  (lambda () (size-hint src)))

(defun upper-hint (src)
  "Hint for adapters that may drop any number of elements."
  (lambda () (multiple-value-bind (lo hi) (size-hint src)
               (declare (ignore lo))
               (values 0 hi))))

(defun min-hint (srcs)
  "Hint for lock-step adapters over SRCS: bounds of the shortest."
  (lambda ()
    (let ((lo most-positive-fixnum) (hi nil))
      (dolist (s srcs)
        (multiple-value-bind (l h) (size-hint s)
          (setf lo (cl:min lo l))
          (when h (setf hi (if hi (cl:min hi h) h)))))
      (values lo hi))))

(defun mapping (f it &rest its)
  "Lazily apply F to each element of IT; with several iterables, to the
lock-step elements of all of them, stopping at the shortest.  Returns an
iterator; (MAP 'SEQ:ITERATOR F IT ...) is the same thing."
  (let ((f (ensure-fn f)))
    (declare (function f))
    (if (null its)
        (let ((src (iter it)))
          (make-iterator
           :sources (list src)
           :next (lambda ()
                   (%with-next (nx src)
                     (lambda () (multiple-value-bind (x ok) (funcall nx)
                                  (if ok (values (funcall f x) t) (values nil nil))))))
           :fold (lambda ()
                   (let ((fd (open-fold src)))
                     (lambda (k) (declare (function k))
                       (%with-fold (x fd) (funcall k (funcall f x))))))
           :size-hint (pass-hint src)))
        (let ((srcs (cons (iter it) (cl:map 'list #'iter its))))
          (make-iterator
           :sources srcs
           :next (lambda ()
                   (let ((nxs (cl:map 'list #'open-next srcs)))
                     ;; Two and three iterables are the common cases; they avoid consing an argument list.
                     (case (length nxs)
                       (2 (let ((n1 (first nxs)) (n2 (second nxs)))
                            (declare (function n1 n2))
                            (lambda ()
                              (multiple-value-bind (x1 ok1) (funcall n1)
                                (if ok1
                                    (multiple-value-bind (x2 ok2) (funcall n2)
                                      (if ok2 (values (funcall f x1 x2) t) (values nil nil)))
                                    (values nil nil))))))
                       (3 (let ((n1 (first nxs)) (n2 (second nxs)) (n3 (third nxs)))
                            (declare (function n1 n2 n3))
                            (lambda ()
                              (multiple-value-bind (x1 ok1) (funcall n1)
                                (if ok1
                                    (multiple-value-bind (x2 ok2) (funcall n2)
                                      (if ok2
                                          (multiple-value-bind (x3 ok3) (funcall n3)
                                            (if ok3 (values (funcall f x1 x2 x3) t) (values nil nil)))
                                          (values nil nil)))
                                    (values nil nil))))))
                       (t (lambda ()
                            (let ((args '()))
                              (dolist (nx nxs (values (apply f (nreverse args)) t))
                                (multiple-value-bind (x ok) (funcall (the function nx))
                                  (unless ok (return (values nil nil)))
                                  (push x args)))))))))
           :size-hint (min-hint srcs))))))

(defun filter (pred it)
  "Lazily keep the elements of IT satisfying PRED."
  (let ((p (ensure-fn pred)) (src (iter it)))
    (declare (function p))
    (make-iterator
     :sources (list src)
     :next (lambda ()
             (%with-next (nx src)
               (lambda () (loop (multiple-value-bind (x ok) (funcall nx)
                                  (when (or (not ok) (funcall p x)) (return (values x ok))))))))
     :fold (lambda ()
             (let ((fd (open-fold src)))
               (lambda (k) (declare (function k))
                 (%with-fold (x fd) (when (funcall p x) (funcall k x))))))
     :size-hint (upper-hint src))))

(defun filter-map (f it)
  "Lazily apply F to each element, keeping the non-nil results."
  (let ((f (ensure-fn f)) (src (iter it)))
    (declare (function f))
    (make-iterator
     :sources (list src)
     :next (lambda ()
             (%with-next (nx src)
               (lambda () (loop (multiple-value-bind (x ok) (funcall nx)
                                  (unless ok (return (values nil nil)))
                                  (let ((y (funcall f x)))
                                    (when y (return (values y t)))))))))
     :fold (lambda ()
             (let ((fd (open-fold src)))
               (lambda (k) (declare (function k))
                 (%with-fold (x fd) (let ((y (funcall f x))) (when y (funcall k y)))))))
     :size-hint (upper-hint src))))

(defun take (n it)
  "The first N elements of IT.  Never pulls more than N elements from IT; the
size hint is exact when that of IT is, or when IT is infinite."
  (check-type n (integer 0))
  (let ((src (iter it)))
    (make-iterator
     :sources (list src)
     :next (lambda ()
             (%with-next (nx src)
               (let ((left n))
                 (declare (type (integer 0) left))
                 (lambda () (if (<= left 0) (values nil nil) (progn (decf left) (funcall nx)))))))
     :fold (lambda ()
             (let ((fd (open-fold src)) (left n))
               (declare (type (integer 0) left))
               (lambda (k) (declare (function k))
                 (when (> left 0)
                   (block take
                     (%with-fold (x fd)
                       (decf left)
                       (funcall k x)
                       (when (<= left 0) (return-from take))))))))
     :size-hint (lambda ()
                  (multiple-value-bind (lo hi) (size-hint src)
                    (values (cl:min n lo) (if hi (cl:min n hi) n)))))))

(defun take-while (pred it)
  "Elements of IT up to, excluding, the first that fails PRED (which is consumed)."
  (let ((p (ensure-fn pred)) (src (iter it)))
    (declare (function p))
    (make-iterator
     :sources (list src)
     :next (lambda ()
             (%with-next (nx src)
               (let ((done nil))
                 (lambda ()
                   (if done
                       (values nil nil)
                       (multiple-value-bind (x ok) (funcall nx)
                         (cond ((not ok) (values nil nil))
                               ((funcall p x) (values x t))
                               (t (setf done t) (values nil nil)))))))))
     :fold (lambda ()
             (let ((fd (open-fold src)) (done nil))
               (lambda (k) (declare (function k))
                 (unless done
                   (block fold
                     (%with-fold (x fd)
                       (if (funcall p x)
                           (funcall k x)
                           (progn (setf done t) (return-from fold)))))))))
     :size-hint (upper-hint src))))

(defun skip (n it)
  "Drop the first N elements of IT (lazily, when a traversal starts pulling)."
  (check-type n (integer 0))
  (let ((src (iter it)))
    (make-iterator
     :sources (list src)
     :next (lambda ()
             (%with-next (nx src)
               (let ((left n))
                 (declare (type (integer 0) left))
                 (lambda ()
                   (loop while (> left 0)
                         do (multiple-value-bind (x ok) (funcall nx)
                              (declare (ignore x))
                              (unless ok (setf left 0) (return))
                              (decf left)))
                   (funcall nx)))))
     :fold (lambda ()
             (let ((fd (open-fold src)) (left n))
               (declare (type (integer 0) left))
               (lambda (k) (declare (function k))
                 (%with-fold (x fd)
                   (if (> left 0) (decf left) (funcall k x))))))
     :size-hint (lambda ()
                  (multiple-value-bind (lo hi) (size-hint src)
                    (values (cl:max 0 (- lo n)) (and hi (cl:max 0 (- hi n)))))))))

(defun enumerate (it)
  "Yield (index element) lists, indices counting from 0."
  (let ((src (iter it)))
    (make-iterator
     :sources (list src)
     :next (lambda ()
             (%with-next (nx src)
               (let ((i 0))
                 (declare (fixnum i))
                 (lambda () (multiple-value-bind (x ok) (funcall nx)
                              (if ok (values (list (prog1 i (incf i)) x) t) (values nil nil)))))))
     :fold (lambda ()
             (let ((fd (open-fold src)) (i 0))
               (declare (fixnum i))
               (lambda (k) (declare (function k))
                 (%with-fold (x fd) (let ((j i)) (incf i) (funcall k (list j x)))))))
     :size-hint (pass-hint src))))

(defun map-while (f it)
  "Apply F to each element, ending the iteration at the first nil result."
  (let ((f (ensure-fn f)) (src (iter it)))
    (declare (function f))
    (make-iterator
     :sources (list src)
     :next (lambda ()
             (%with-next (nx src)
               (let ((done nil))
                 (lambda ()
                   (if done
                       (values nil nil)
                       (multiple-value-bind (x ok) (funcall nx)
                         (if ok
                             (let ((y (funcall f x)))
                               (if y (values y t) (progn (setf done t) (values nil nil))))
                             (values nil nil))))))))
     :fold (lambda ()
             (let ((fd (open-fold src)) (done nil))
               (lambda (k) (declare (function k))
                 (unless done
                   (block fold
                     (%with-fold (x fd)
                       (let ((y (funcall f x)))
                         (if y
                             (funcall k y)
                             (progn (setf done t) (return-from fold))))))))))
     :size-hint (upper-hint src))))

(defun skip-while (pred it)
  "Drop the leading elements of IT that satisfy PRED, then yield the rest."
  (let ((p (ensure-fn pred)) (src (iter it)))
    (declare (function p))
    (make-iterator
     :sources (list src)
     :next (lambda ()
             (%with-next (nx src)
               (let ((skipping t))
                 (lambda ()
                   (if skipping
                       (loop (multiple-value-bind (x ok) (funcall nx)
                               (unless ok (return (values nil nil)))
                               (unless (funcall p x)
                                 (setf skipping nil)
                                 (return (values x t)))))
                       (funcall nx))))))
     :fold (lambda ()
             (let ((fd (open-fold src)) (skipping t))
               (lambda (k) (declare (function k))
                 (%with-fold (x fd)
                   (cond ((not skipping) (funcall k x))
                         ((not (funcall p x)) (setf skipping nil) (funcall k x)))))))
     :size-hint (upper-hint src))))

(defun step-by (n it)
  "The first element of IT, then every Nth element after it.  N must be a
positive integer."
  (check-type n (integer 1))
  (let ((src (iter it)))
    (flet ((count-hint (r) (if (<= r 0) 0 (ceiling r n))))
      (make-iterator
       :sources (list src)
       :next (lambda ()
               (%with-next (nx src)
                 (let ((c 0))
                   (declare (type (integer 0) c))
                   (lambda ()
                     (loop (multiple-value-bind (x ok) (funcall nx)
                             (unless ok (return (values nil nil)))
                             (if (zerop c)
                                 (progn (setf c (1- n)) (return (values x t)))
                                 (decf c))))))))
       :fold (lambda ()
               (let ((fd (open-fold src)) (c 0))
                 (declare (type (integer 0) c))
                 (lambda (k) (declare (function k))
                   (%with-fold (x fd)
                     (if (zerop c)
                         (progn (setf c (1- n)) (funcall k x))
                         (decf c))))))
       :size-hint (lambda ()
                    (multiple-value-bind (lo hi) (size-hint src)
                      (values (count-hint lo) (and hi (count-hint hi)))))))))

(defun chain (&rest its)
  "Concatenate the iterables ITS lazily.  Each is opened when the traversal
reaches it."
  (let ((srcs (cl:map 'list #'iter its)))
    (make-iterator
     :sources srcs
     :next (lambda ()
             (let ((rest srcs) (nx nil))
               (lambda ()
                 (loop
                   (when (null nx)
                     (when (null rest) (return (values nil nil)))
                     (setf nx (open-next (pop rest))))
                   (multiple-value-bind (x ok) (funcall (the function nx))
                     (if ok (return (values x t)) (setf nx nil)))))))
     :fold (lambda ()
             (let ((rest srcs))
               (lambda (k) (declare (function k))
                 (loop (when (null rest) (return))
                       (funcall (the function (open-fold (pop rest))) k)))))
     :size-hint (lambda ()
                  (let ((lo 0) (hi 0))
                    (dolist (s srcs)
                      (multiple-value-bind (l h) (size-hint s)
                        (setf lo (cl:min most-positive-fixnum (+ lo l)))
                        (setf hi (and hi h (+ hi h)))))
                    (values lo hi))))))

(defun zip (it &rest its)
  "Lazily yield lists of lock-step elements of IT and ITS, stopping at the
shortest.  Sources after the first are not pulled once an earlier one ends."
  (let ((srcs (cons (iter it) (cl:map 'list #'iter its))))
    (make-iterator
     :sources srcs
     :next (lambda ()
             (let ((nxs (cl:map 'list #'open-next srcs)))
               (lambda ()
                 (let ((out '()))
                   (dolist (nx nxs (values (nreverse out) t))
                     (multiple-value-bind (x ok) (funcall (the function nx))
                       (unless ok (return (values nil nil)))
                       (push x out)))))))
     :size-hint (min-hint srcs))))

(defun flat-map (f it)
  "Apply F to each element of IT, which must return an iterable, and yield the
elements of each result in turn."
  (let ((f (ensure-fn f)) (src (iter it)))
    (declare (function f))
    (make-iterator
     :sources (list src)
     :next (lambda ()
             (%with-next (nx src)
               (let ((inner nil))
                 (lambda ()
                   (loop
                     (when inner
                       (multiple-value-bind (x ok) (funcall (the function inner))
                         (if ok (return (values x t)) (setf inner nil))))
                     (multiple-value-bind (x ok) (funcall nx)
                       (unless ok (return (values nil nil)))
                       (setf inner (open-next (iter (funcall f x))))))))))
     :fold (lambda ()
             (let ((fd (open-fold src)))
               (lambda (k) (declare (function k))
                 (%with-fold (x fd)
                   (%do-fold (y (iter (funcall f x))) (funcall k y)))))))))

(defun flatten (it)
  "Flatten one level: IT's elements must themselves be iterables."
  (flat-map #'identity it))

(defun tap (f it)
  "Lazily call F on each element as it passes through, for side effects."
  (let ((f (ensure-fn f)) (src (iter it)))
    (declare (function f))
    (make-iterator
     :sources (list src)
     :next (lambda ()
             (%with-next (nx src)
               (lambda () (multiple-value-bind (x ok) (funcall nx)
                            (when ok (funcall f x))
                            (values x ok)))))
     :fold (lambda ()
             (let ((fd (open-fold src)))
               (lambda (k) (declare (function k))
                 (%with-fold (x fd) (funcall f x) (funcall k x)))))
     :size-hint (pass-hint src))))

(defun scan (f init it)
  "Yield each successive accumulator (F acc x), starting from INIT (which
itself is not yielded)."
  (let ((f (ensure-fn f)) (src (iter it)))
    (declare (function f))
    (make-iterator
     :sources (list src)
     :next (lambda ()
             (%with-next (nx src)
               (let ((acc init))
                 (lambda () (multiple-value-bind (x ok) (funcall nx)
                              (if ok (values (setf acc (funcall f acc x)) t) (values nil nil)))))))
     :fold (lambda ()
             (let ((fd (open-fold src)) (acc init))
               (lambda (k) (declare (function k))
                 (%with-fold (x fd) (funcall k (setf acc (funcall f acc x)))))))
     :size-hint (pass-hint src))))

(defun chunks (n it)
  "Lists of up to N consecutive elements of IT (the last may be shorter).  N must
be a positive integer."
  (check-type n (integer 1))
  (let ((src (iter it)))
    (make-iterator
     :sources (list src)
     :next (lambda ()
             (%with-next (nx src)
               (lambda ()
                 (let ((buf '()) (c 0))
                   (declare (fixnum c))
                   (loop (multiple-value-bind (x ok) (funcall nx)
                           (unless ok (return))
                           (push x buf)
                           (when (= (incf c) n) (return))))
                   (if buf (values (nreverse buf) t) (values nil nil))))))
     :fold (lambda ()
             (let ((fd (open-fold src)))
               (lambda (k) (declare (function k))
                 (let ((buf '()) (c 0))
                   (declare (fixnum c))
                   (%with-fold (x fd)
                     (push x buf)
                     (when (= (incf c) n)
                       (let ((chunk (nreverse buf)))
                         (setf buf '() c 0)
                         (funcall k chunk))))
                   (when buf (funcall k (nreverse buf)))))))
     :size-hint (lambda ()
                  (multiple-value-bind (lo hi) (size-hint src)
                    (values (ceiling lo n) (and hi (ceiling hi n))))))))

(defun windows (n it)
  "Overlapping lists of exactly N consecutive elements of IT.  Fewer than N
elements give an empty iterator.  N must be a positive integer."
  (check-type n (integer 1))
  (let ((src (iter it)))
    (make-iterator
     :sources (list src)
     :next (lambda ()
             (%with-next (nx src)
               (let ((ring (make-array n)) (filled 0) (head 0) (done nil))
                 (declare (simple-vector ring) (fixnum filled head))
                 (lambda ()
                   (block win
                     (when done (return-from win (values nil nil)))
                     (if (< filled n)
                         (loop while (< filled n)
                               do (multiple-value-bind (x ok) (funcall nx)
                                    (unless ok (setf done t) (return-from win (values nil nil)))
                                    (setf (svref ring filled) x)
                                    (incf filled)))
                         (multiple-value-bind (x ok) (funcall nx)
                           (unless ok (setf done t) (return-from win (values nil nil)))
                           (setf (svref ring head) x
                                 head (mod (1+ head) n))))
                     (let ((out '()))
                       (dotimes (j n)
                         (push (svref ring (mod (+ head (- n 1 j)) n)) out))
                       (values out t)))))))
     :size-hint (lambda ()
                  (multiple-value-bind (lo hi) (size-hint src)
                    (flet ((f (r) (cl:max 0 (+ (- r n) 1))))
                      (values (f lo) (and hi (f hi)))))))))

(defun cycle (it)
  "Repeat the elements of IT forever; an empty IT gives an empty iterator.  A
re-iterable IT is reopened for each round.  A single-pass IT can only be read
once, so its first pass is buffered and replayed."
  (let ((src (iter it)))
    (make-iterator
     :sources (list src)
     :next (lambda ()
             (if (eq (%pass src) :multi)
                 (let ((nx (open-next src)) (any nil) (done nil))
                   (declare (function nx))
                   (lambda ()
                     (loop
                       (when done (return (values nil nil)))
                       (multiple-value-bind (x ok) (funcall nx)
                         (cond (ok (setf any t) (return (values x t)))
                               ((not any) (setf done t))
                               (t (setf nx (open-next src) any nil)))))))
                 (let ((nx (open-next src)) (buf '()) (replay nil) (i 0) (len 0))
                   (declare (function nx) (fixnum i len))
                   (lambda ()
                     (block cyc
                       (when (null replay)
                         (multiple-value-bind (x ok) (funcall nx)
                           (when ok (push x buf) (return-from cyc (values x t)))
                           (setf replay (coerce (nreverse buf) 'simple-vector)
                                 buf '()
                                 len (length (the simple-vector replay)))))
                       (if (zerop len)
                           (values nil nil)
                           (let ((x (svref (the simple-vector replay) i)))
                             (setf i (if (= (1+ i) len) 0 (1+ i)))
                             (values x t))))))))
     :fold (lambda ()
             (if (eq (%pass src) :multi)
                 (lambda (k) (declare (function k))
                   (loop (let ((any nil))
                           (%do-fold (x src) (setf any t) (funcall k x))
                           (unless any (return)))))
                 (let ((fd (open-fold src)))
                   (lambda (k) (declare (function k))
                     (let ((buf '()))
                       (%with-fold (x fd) (push x buf) (funcall k x))
                       (when buf
                         (let* ((r (coerce (nreverse buf) 'simple-vector)) (len (length r)) (i 0))
                           (declare (simple-vector r) (fixnum i len))
                           (loop (let ((x (svref r i)))
                                   (setf i (if (= (1+ i) len) 0 (1+ i)))
                                   (funcall k x))))))))))
     :size-hint (lambda ()
                  (multiple-value-bind (lo hi) (size-hint src)
                    (declare (ignore lo))
                    (if (eql hi 0) (values 0 0) (values 0 nil)))))))

(defun dedup (it &key (test #'eql) key)
  "Drop consecutive duplicates: an element is dropped when TEST holds between
its KEY and the KEY of the previously yielded element."
  (let ((test (ensure-fn test)) (key (and key (ensure-fn key))) (src (iter it)))
    (declare (function test))
    (macrolet ((fresh-p (x)
                 `(let ((kx (if key (funcall (the function key) ,x) ,x)))
                    (if (and has-last (funcall test last kx))
                        nil
                        (progn (setf last kx has-last t) t)))))
      (make-iterator
       :sources (list src)
       :next (lambda ()
               (%with-next (nx src)
                 (let ((last nil) (has-last nil))
                   (lambda () (loop (multiple-value-bind (x ok) (funcall nx)
                                      (unless ok (return (values nil nil)))
                                      (when (fresh-p x) (return (values x t)))))))))
       :fold (lambda ()
               (let ((fd (open-fold src)) (last nil) (has-last nil))
                 (lambda (k) (declare (function k))
                   (%with-fold (x fd) (when (fresh-p x) (funcall k x))))))
       :size-hint (upper-hint src)))))

