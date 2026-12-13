;;;; Adapters: lazy transformations of iterators.  See docs/PLAN.md.
;;;;
;;;; Every adapter takes its iterable last, calls ITER on it once (at
;;;; construction), and returns a new re-iterable ITERATOR.  The pattern (see the
;;;; header of iterator.lisp for the protocol and its invariants):
;;;;
;;;;   (defun map (f it)
;;;;     (let ((f (ensure-fn f)) (src (iter it)))   ; parameters: captured once
;;;;       (make-iterator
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
;;;;    traversals).  Single-pass then propagates by itself.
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

(defun map (f it &rest its)
  "Lazily apply F to each element of IT; with several iterables, to the
lock-step elements of all of them, stopping at the shortest."
  (let ((f (ensure-fn f)))
    (declare (function f))
    (if (null its)
        (let ((src (iter it)))
          (make-iterator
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

;;; ---------------------------------------------------------------------------
;;; NOT YET PORTED to the opener protocol (old single-pass code, kept verbatim
;;; for reference and disabled with #+(or)).  Port each one in the style above,
;;; delete PEEK (it now lives on cursors, in iterator.lisp), and remove this
;;; block.  Owner: the adapters workstream (docs/PLAN.md, Phase B).
;;; ---------------------------------------------------------------------------
#+(or)
(progn
(defun map-while (f it)
  "Apply F to each element, ending the iteration at the first nil result."
  (let ((f (ensure-fn f)) (done nil))
    (declare (function f))
    (with-source (src nx fd) it
      (make-iterator
       (lambda ()
         (if done
             (values nil nil)
             (multiple-value-bind (x ok) (funcall nx)
               (if ok
                   (let ((y (funcall f x)))
                     (if y (values y t) (progn (setf done t) (values nil nil))))
                   (values nil nil)))))
       :fold (lambda (k) (declare (function k))
               (unless done
                 (block fold
                   (flet ((s (x) (let ((y (funcall f x)))
                                   (if y
                                       (funcall k y)
                                       (progn (setf done t) (return-from fold))))))
                     (declare (dynamic-extent #'s))
                     (funcall fd #'s)))))
       :size-hint (lambda () (if done (values 0 0) (funcall (the function (upper-hint src)))))))))

(defun skip-while (pred it)
  "Drop the leading elements of IT that satisfy PRED, then yield the rest."
  (let ((p (ensure-fn pred)) (skipping t))
    (declare (function p))
    (with-source (src nx fd) it
      (make-iterator
       (lambda ()
         (if skipping
             (loop (multiple-value-bind (x ok) (funcall nx)
                     (unless ok (return (values nil nil)))
                     (unless (funcall p x)
                       (setf skipping nil)
                       (return (values x t)))))
             (funcall nx)))
       :fold (lambda (k) (declare (function k))
               (block fold
                 (when skipping
                   (loop (multiple-value-bind (x ok) (funcall nx)
                           (unless ok (return-from fold))
                           (unless (funcall p x)
                             (setf skipping nil)
                             (funcall k x)
                             (return)))))
                 (funcall fd k)))
       :size-hint (lambda ()
                    (if skipping
                        (funcall (the function (upper-hint src)))
                        (size-hint src)))))))

(defun step-by (n it)
  "The first element of IT, then every Nth element after it.  N must be a
positive integer."
  (check-type n (integer 1))
  (with-source (src nx fd) it
    (let ((c 0))
      (declare (type (integer 0) c))
      (make-iterator
       (lambda ()
         (loop (multiple-value-bind (x ok) (funcall nx)
                 (unless ok (return (values nil nil)))
                 (if (zerop c)
                     (progn (setf c (1- n)) (return (values x t)))
                     (decf c)))))
       :fold (lambda (k) (declare (function k))
               (flet ((s (x) (if (zerop c)
                                 (progn (setf c (1- n)) (funcall k x))
                                 (decf c))))
                 (declare (dynamic-extent #'s))
                 (funcall fd #'s)))
       :size-hint (lambda ()
                    (flet ((f (r) (if (<= r c) 0 (ceiling (- r c) n))))
                      (multiple-value-bind (lo hi) (size-hint src)
                        (values (f lo) (and hi (f hi))))))))))

(defun chain (&rest its)
  "Concatenate the iterables ITS lazily."
  (let ((rest (cl:map 'list #'iter its)) (cur nil))
    (make-iterator
     (lambda ()
       (loop
         (when (null cur)
           (when (null rest) (return (values nil nil)))
           (setf cur (pop rest)))
         (multiple-value-bind (x ok) (next cur)
           (if ok (return (values x t)) (setf cur nil)))))
     :fold (lambda (k) (declare (function k))
             (loop
               (when (null cur)
                 (when (null rest) (return))
                 (setf cur (pop rest)))
               (funcall (the function (fold-fn cur)) k)
               (setf cur nil)))
     :size-hint (lambda ()
                  (let ((lo 0) (hi 0))
                    (dolist (s (if cur (cons cur rest) rest))
                      (multiple-value-bind (l h) (size-hint s)
                        (setf lo (cl:min most-positive-fixnum (+ lo l)))
                        (setf hi (and hi h (+ hi h)))))
                    (values lo hi))))))

(defun zip (it &rest its)
  "Lazily yield lists of lock-step elements of IT and ITS, stopping at the
shortest.  Sources after the first are not pulled once an earlier one ends."
  (let* ((srcs (cons (iter it) (cl:map 'list #'iter its)))
         (nxs (cl:map 'list #'%next srcs)))
    (make-iterator
     (lambda ()
       (let ((out '()))
         (dolist (nx nxs (values (nreverse out) t))
           (multiple-value-bind (x ok) (funcall (the function nx))
             (unless ok (return (values nil nil)))
             (push x out)))))
     :size-hint (min-hint srcs))))

(defun flat-map (f it)
  "Apply F to each element of IT, which must return an iterable, and yield the
elements of each result in turn."
  (let ((f (ensure-fn f)) (inner nil))
    (declare (function f))
    (with-source (src nx fd) it
      (make-iterator
       (lambda ()
         (loop
           (when inner
             (multiple-value-bind (x ok) (next inner)
               (if ok (return (values x t)) (setf inner nil))))
           (multiple-value-bind (x ok) (funcall nx)
             (unless ok (return (values nil nil)))
             (setf inner (iter (funcall f x))))))
       :fold (lambda (k) (declare (function k))
               (when inner
                 (funcall (the function (fold-fn inner)) k)
                 (setf inner nil))
               (flet ((s (x)
                        (let ((in (iter (funcall f x))))
                          (setf inner in)
                          (funcall (the function (fold-fn in)) k)
                          (setf inner nil))))
                 (declare (dynamic-extent #'s))
                 (funcall fd #'s)))))))

(defun flatten (it)
  "Flatten one level: IT's elements must themselves be iterables."
  (flat-map #'identity it))

(defun inspect (f it)
  "Call F on each element as it passes through, for side effects."
  (let ((f (ensure-fn f)))
    (declare (function f))
    (with-source (src nx fd) it
      (make-iterator
       (lambda () (multiple-value-bind (x ok) (funcall nx)
                    (when ok (funcall f x))
                    (values x ok)))
       :fold (lambda (k) (declare (function k))
               (flet ((s (x) (funcall f x) (funcall k x)))
                 (declare (dynamic-extent #'s))
                 (funcall fd #'s)))
       :size-hint (pass-hint src)))))

(defun scan (f init it)
  "Yield each successive accumulator (F acc x), starting from INIT (which
itself is not yielded)."
  (let ((f (ensure-fn f)) (acc init))
    (declare (function f))
    (with-source (src nx fd) it
      (make-iterator
       (lambda () (multiple-value-bind (x ok) (funcall nx)
                    (if ok (values (setf acc (funcall f acc x)) t) (values nil nil))))
       :fold (lambda (k) (declare (function k))
               (flet ((s (x) (funcall k (setf acc (funcall f acc x)))))
                 (declare (dynamic-extent #'s))
                 (funcall fd #'s)))
       :size-hint (pass-hint src)))))

(defun peek (it)
  "Return (values x t) for the next element of the iterator IT without consuming
it, or (values nil nil) when exhausted.  Works on any iterator: one element is
pulled and the iterator's closures are swapped for ones that deliver it first and
then restore the originals.  Peek the outermost iterator: an adapter built on IT
before the peek captured IT's closures and would not see a later peeked element."
  (check-type it iterator)
  (multiple-value-bind (x ok) (next it)
    (if (not ok)
        (values nil nil)
        (let ((orig-next (%next it))
              (orig-fold-slot (%fold it))
              (orig-fold (fold-fn it))
              (orig-hint (%size-hint it))
              (pending t))
          (declare (function orig-next orig-fold))
          (flet ((restore ()
                   (setf pending nil
                         (%next it) orig-next
                         (%fold it) orig-fold-slot
                         (%size-hint it) orig-hint)))
            (setf (%next it)
                  (lambda () (if pending
                                 (progn (restore) (values x t))
                                 (funcall orig-next)))
                  (%fold it)
                  (lambda (k) (declare (function k))
                    (when pending (restore) (funcall k x))
                    (funcall orig-fold k))
                  (%size-hint it)
                  (lambda ()
                    (multiple-value-bind (lo hi)
                        (if orig-hint (funcall (the function orig-hint)) (values 0 nil))
                      (if pending
                          (values (1+ lo) (and hi (1+ hi)))
                          (values lo hi))))))
          (values x t)))))

(defun chunks (n it)
  "Lists of up to N consecutive elements of IT (the last may be shorter).  N must
be a positive integer."
  (check-type n (integer 1))
  (with-source (src nx fd) it
    (make-iterator
     (lambda ()
       (let ((buf '()) (c 0))
         (declare (fixnum c))
         (loop (multiple-value-bind (x ok) (funcall nx)
                 (unless ok (return))
                 (push x buf)
                 (when (= (incf c) n) (return))))
         (if buf (values (nreverse buf) t) (values nil nil))))
     :fold (lambda (k) (declare (function k))
             (let ((buf '()) (c 0))
               (declare (fixnum c))
               (flet ((s (x)
                        (push x buf)
                        (when (= (incf c) n)
                          (let ((chunk (nreverse buf)))
                            (setf buf '() c 0)
                            (funcall k chunk)))))
                 (declare (dynamic-extent #'s))
                 (funcall fd #'s))
               (when buf (funcall k (nreverse buf)))))
     :size-hint (lambda ()
                  (multiple-value-bind (lo hi) (size-hint src)
                    (values (ceiling lo n) (and hi (ceiling hi n))))))))

(defun windows (n it)
  "Overlapping lists of exactly N consecutive elements of IT.  Fewer than N
elements give an empty iterator.  N must be a positive integer."
  (check-type n (integer 1))
  (with-source (src nx fd) it
    (let ((ring (make-array n)) (filled 0) (head 0) (done nil))
      (declare (simple-vector ring) (fixnum filled head))
      (make-iterator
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
             (values out t))))
       :size-hint (lambda ()
                    (if done
                        (values 0 0)
                        (multiple-value-bind (lo hi) (size-hint src)
                          (flet ((f (r) (cl:max 0 (if (< filled n) (+ r filled (- n) 1) r))))
                            (values (f lo) (and hi (f hi)))))))))))

(defun cycle (it)
  "Repeat the elements of IT forever.  The first pass is buffered while it is
passed through; an empty IT gives an empty iterator."
  (let ((buf '()) (replay nil) (i 0) (len 0))
    (declare (fixnum i len))
    (with-source (src nx fd) it
      (labels ((start-replay ()
                 (setf replay (coerce (nreverse buf) 'simple-vector)
                       buf '()
                       len (length (the simple-vector replay)))))
        (make-iterator
         (lambda ()
           (block cyc
             (when (null replay)
               (multiple-value-bind (x ok) (funcall nx)
                 (when ok (push x buf) (return-from cyc (values x t)))
                 (start-replay)))
             (if (zerop len)
                 (values nil nil)
                 (let ((x (svref (the simple-vector replay) i)))
                   (setf i (if (= (1+ i) len) 0 (1+ i)))
                   (values x t)))))
         :fold (lambda (k) (declare (function k))
                 (when (null replay)
                   (flet ((s (x) (push x buf) (funcall k x)))
                     (declare (dynamic-extent #'s))
                     (funcall fd #'s))
                   (start-replay))
                 (when (plusp len)
                   (let ((r replay))
                     (declare (simple-vector r))
                     (loop (let ((x (svref r i)))
                             (setf i (if (= (1+ i) len) 0 (1+ i)))
                             (funcall k x))))))
         :size-hint (lambda ()
                      (cond ((and replay (zerop len)) (values 0 0))
                            (t (values 0 nil)))))))))

(defun dedup (it &key (test #'eql) key)
  "Drop consecutive duplicates: an element is dropped when TEST holds between
its KEY and the KEY of the previously yielded element."
  (let ((test (ensure-fn test)) (key (and key (ensure-fn key)))
        (last nil) (has-last nil))
    (declare (function test))
    (with-source (src nx fd) it
      (flet ((fresh-p (x)
               (let ((kx (if key (funcall (the function key) x) x)))
                 (if (and has-last (funcall test last kx))
                     nil
                     (progn (setf last kx has-last t) t)))))
        (declare (inline fresh-p))
        (make-iterator
         (lambda () (loop (multiple-value-bind (x ok) (funcall nx)
                            (unless ok (return (values nil nil)))
                            (when (fresh-p x) (return (values x t))))))
         :fold (lambda (k) (declare (function k))
                 (flet ((s (x) (when (fresh-p x) (funcall k x))))
                   (declare (dynamic-extent #'s))
                   (funcall fd #'s)))
         :size-hint (upper-hint src))))))

) ; end #+(or)
