;;;; Adapters: lazy transformations of seqs.  See docs/PLAN.md.
;;;;
;;;; Every adapter takes its iterable last, calls SEQ on it once (at
;;;; construction), and returns a new re-iterable SEQ.  One-source adapters
;;;; describe what happens to each element and %ADAPTER builds both sides:
;;;;
;;;;   (defun filter (pred it)
;;;;     (let ((p (ensure-fn pred)) (src (seq it)))   ; parameters: captured once
;;;;       (%adapter (x src :size-hint (upper-hint src))
;;;;         (when (funcall p x) (emit x)))))
;;;;
;;;; The others call make-seq directly (see the header of seq.lisp for
;;;; the protocol), following these rules, which %ADAPTER also obeys:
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

(declaim (optimize (speed 3) (safety 1) (debug 1)))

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

(declaim (ftype (function (seq) (values function &optional))
                pass-hint))
(defun pass-hint (src)
  (lambda () (size-hint src)))

(declaim (ftype (function (seq) (values function &optional))
                upper-hint))
(defun upper-hint (src)
  "Hint for adapters that may drop any number of elements."
  (lambda () (multiple-value-bind (lo hi) (size-hint src)
               (declare (ignore lo))
               (values 0 hi))))

(declaim (ftype (function (list) (values function &optional))
                min-hint))
(defun min-hint (srcs)
  "Hint for lock-step adapters over SRCS: bounds of the shortest."
  (%hint
    (let ((lo most-positive-fixnum) (hi nil))
      (dolist (s srcs)
        (multiple-value-bind (l h) (size-hint s)
          (setf lo (cl:min lo l))
          (when h (setf hi (if hi (cl:min hi h) h)))))
      (values lo hi))))

(defmacro %adapter ((x src &key state declare while flush (size-hint `(pass-hint ,src)))
                    &body step)
  "Build a one-source adapter over the seq SRC from a per-element STEP.
Both the :NEXT (pull) and :FOLD (push) sides are generated from it.

STEP runs with X bound to each element of SRC.  It may call (EMIT v) at most
once, in tail position, to yield v; or (STOP) to end the iteration without
running FLUSH.  An element STEP does not emit is dropped.
STATE   LET bindings made fresh for each traversal, in scope of everything else;
DECLARE declarations for them.
WHILE   a form checked before pulling each element (and after each step on the
        push side); once false the iteration ends.  It must not touch SRC.
FLUSH   a form run once after SRC is exhausted, which may EMIT once.
SIZE-HINT  the :SIZE-HINT function (default: SRC's own)."
  (let* ((stops (labels ((walk (f) (or (eq f 'stop)
                                       (and (consp f) (or (walk (car f)) (walk (cdr f)))))))
                  (walk step)))
         (done (and (or stops flush) (gensym "DONE")))
         (nx (gensym "NX")) (fd (gensym "FD")) (k (gensym "K")) (ok (gensym "OK")))
    `(make-seq
      :sources (list ,src)
      :next (lambda ()
              (%with-next (,nx ,src)
                (let (,@state ,@(and done `((,done nil))))
                  (declare ,@declare)
                  (lambda ()
                    (block pull
                      ,@(and done `((when ,done (return-from pull (values nil nil)))))
                      (loop
                        ,@(and while `((unless ,while (return-from pull (values nil nil)))))
                        (multiple-value-bind (,x ,ok) (funcall ,nx)
                          (unless ,ok
                            ,@(and done `((setf ,done t)))
                            ,@(and flush
                                   `((macrolet ((emit (v) `(return-from pull (values ,v t))))
                                       ,flush)))
                            (return-from pull (values nil nil)))
                          (macrolet ((emit (v) `(return-from pull (values ,v t)))
                                     (stop () `(progn (setf ,',done t)
                                                      (return-from pull (values nil nil)))))
                            ,@step))))))))
      :fold (lambda ()
              (let ((,fd (open-fold ,src)) ,@state)
                (declare ,@declare)
                (lambda (,k)
                  (declare (function ,k))
                  (macrolet ((emit (v) `(funcall ,',k ,v)))
                    (block fold
                      ,@(and while `((unless ,while (return-from fold))))
                      (%with-fold (,x ,fd)
                        (macrolet ((stop () `(return-from fold)))
                          ,@step)
                        ,@(and while `((unless ,while (return-from fold)))))
                      ,flush)))))
      :size-hint ,size-hint)))

(declaim (ftype (function (function-designator iterable &rest iterable)
                          (values seq &optional))
                fmap))
(defun fmap (f it &rest its)
  "Lazily apply F to each element of IT; with several iterables, to the
lock-step elements of all of them, stopping at the shortest.  Returns a
seq; (MAP 'SEQ:SEQ F IT ...) is the same thing."
  (let ((f (ensure-fn f)))
    (declare (function f))
    (if (null its)
        (let ((src (seq it)))
          (%adapter (x src) (emit (funcall f x))))
        (let ((srcs (cons (seq it) (cl:map 'list #'seq its))))
          (make-seq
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

(declaim (ftype (function (function-designator iterable)
                          (values seq &optional))
                filter))
(defun filter (pred it)
  "Lazily keep the elements of IT satisfying PRED."
  (let ((p (ensure-fn pred)) (src (seq it)))
    (declare (function p))
    (%adapter (x src :size-hint (upper-hint src))
      (when (funcall p x) (emit x)))))

(declaim (ftype (function (function-designator iterable)
                          (values seq &optional))
                filter-map))
(defun filter-map (f it)
  "Lazily apply F to each element, keeping the non-nil results."
  (let ((f (ensure-fn f)) (src (seq it)))
    (declare (function f))
    (%adapter (x src :size-hint (upper-hint src))
      (let ((y (funcall f x))) (when y (emit y))))))

(declaim (ftype (function (unsigned-byte iterable)
                          (values seq &optional))
                take))
(defun take (n it)
  "The first N elements of IT.  Never pulls more than N elements from IT; the
size hint is exact when that of IT is, or when IT is infinite."
  (declare #+sbcl (sb-ext:muffle-conditions sb-ext:compiler-note))  ; entry check: see %UNMUFFLED
  (%unmuffled
    (let ((src (seq it)) (k (%count-arg n 0 nil)))
      (%adapter (x src :state ((left k)) :declare ((fixnum left))
                       :while (> left 0)
                       :size-hint (%hint
                                    (multiple-value-bind (lo hi) (size-hint src)
                                      (values (cl:min n lo) (if hi (cl:min n hi) n)))))
        (decf left)
        (emit x)))))

(declaim (ftype (function (function-designator iterable)
                          (values seq &optional))
                take-while))
(defun take-while (pred it)
  "Elements of IT before the first that fails PRED.  That element is consumed."
  (let ((p (ensure-fn pred)) (src (seq it)))
    (declare (function p))
    (%adapter (x src :size-hint (upper-hint src))
      (if (funcall p x) (emit x) (stop)))))

(declaim (ftype (function (unsigned-byte iterable)
                          (values seq &optional))
                skip))
(defun skip (n it)
  "Drop the first N elements of IT (lazily, when a traversal starts pulling)."
  (declare #+sbcl (sb-ext:muffle-conditions sb-ext:compiler-note))  ; entry check: see %UNMUFFLED
  (%unmuffled
    (let ((src (seq it)) (k (%count-arg n 0 nil)))
      (%adapter (x src :state ((left k)) :declare ((fixnum left))
                       :size-hint (%hint
                                    (multiple-value-bind (lo hi) (size-hint src)
                                      (values (cl:max 0 (- lo n)) (and hi (cl:max 0 (- hi n)))))))
        (if (> left 0) (decf left) (emit x))))))

(declaim (ftype (function (iterable)
                          (values seq &optional))
                enumerate))
(defun enumerate (it)
  "Yield (index . element) conses, indices counting from 0."
  (let ((src (seq it)))
    (%adapter (x src :state ((i 0)) :declare ((fixnum i)))
      (emit (cons (prog1 i (incf i)) x)))))

(declaim (ftype (function (function-designator iterable)
                          (values seq &optional))
                map-while))
(defun map-while (f it)
  "Apply F to each element, ending the iteration at the first nil result."
  (let ((f (ensure-fn f)) (src (seq it)))
    (declare (function f))
    (%adapter (x src :size-hint (upper-hint src))
      (let ((y (funcall f x))) (if y (emit y) (stop))))))

(declaim (ftype (function (function-designator iterable)
                          (values seq &optional))
                skip-while))
(defun skip-while (pred it)
  "Drop the leading elements of IT that satisfy PRED, then yield the rest."
  (let ((p (ensure-fn pred)) (src (seq it)))
    (declare (function p))
    (%adapter (x src :state ((skipping t)) :size-hint (upper-hint src))
      (cond ((not skipping) (emit x))
            ((not (funcall p x)) (setf skipping nil) (emit x))))))

(declaim (ftype (function ((integer 1) iterable)
                          (values seq &optional))
                step-by))
(defun step-by (n it)
  "The first element of IT, then every Nth element after it.  N must be a
positive integer."
  (declare #+sbcl (sb-ext:muffle-conditions sb-ext:compiler-note))  ; entry check: see %UNMUFFLED
  (%unmuffled
    (let ((src (seq it)) (k (%count-arg n 1 nil)))
      (declare (fixnum k))
      (%adapter (x src :state ((c 0)) :declare ((fixnum c))
                       :size-hint (%hint
                                    (flet ((count-hint (r) (if (<= r 0) 0 (ceiling r n))))
                                      (multiple-value-bind (lo hi) (size-hint src)
                                        (values (count-hint lo) (and hi (count-hint hi)))))))
        (if (zerop c)
            (progn (setf c (1- k)) (emit x))
            (decf c))))))

(declaim (ftype (function (&rest iterable)
                          (values seq &optional))
                chain))
(defun chain (&rest its)
  "Concatenate the iterables ITS lazily.  Each is opened when the traversal
reaches it."
  (let ((srcs (cl:map 'list #'seq its)))
    (make-seq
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
                 (loop while rest
                       do (funcall (the function (open-fold (pop rest))) k)))))
     :size-hint (%hint
                  (let ((lo 0) (hi 0))
                    (dolist (s srcs)
                      (multiple-value-bind (l h) (size-hint s)
                        (setf lo (cl:min most-positive-fixnum (+ lo l)))
                        (setf hi (and hi h (+ hi h)))))
                    (values lo hi))))))

(declaim (ftype (function (iterable &rest iterable)
                          (values seq &optional))
                zip))
(defun zip (it &rest its)
  "Lazily yield lists of lock-step elements of IT and ITS, stopping at the
shortest.  Sources after the first are not pulled once an earlier one ends."
  (let ((srcs (cons (seq it) (cl:map 'list #'seq its))))
    (make-seq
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

(declaim (ftype (function (function-designator iterable)
                          (values seq &optional))
                flat-map))
(defun flat-map (f it)
  "Apply F to each element of IT, which must return an iterable, and yield the
elements of each result in turn.  List and simple-vector results are walked in
place, without making a seq for each."
  (let ((f (ensure-fn f)) (src (seq it)))
    (declare (function f))
    (make-seq
     :sources (list src)
     :next (lambda ()
             (%with-next (nx src)
               ;; The current inner result: a list being walked (LST), a
               ;; simple-vector being indexed (VEC, I), or any other iterable's
               ;; NEXT thunk (INNER).  At most one is active.
               (let ((lst nil) (vec nil) (i 0) (inner nil))
                 (declare (list lst) (type (or null simple-vector) vec) (fixnum i)
                          (type (or null function) inner))
                 (lambda ()
                   (loop
                     (cond (lst (return (values (pop lst) t)))
                           (vec (if (< i (length vec))
                                    (return (values (prog1 (svref vec i) (incf i)) t))
                                    (setf vec nil)))
                           (inner (multiple-value-bind (x ok) (funcall (the function inner))
                                    (if ok (return (values x t)) (setf inner nil)))))
                     (multiple-value-bind (x ok) (funcall nx)
                       (unless ok (return (values nil nil)))
                       (let ((r (funcall f x)))
                         (typecase r
                           (list (setf lst r))
                           (simple-vector (setf vec r i 0))
                           (t (setf inner (open-next (seq r))))))))))))
     :fold (lambda ()
             (let ((fd (open-fold src)))
               (lambda (k) (declare (function k))
                 (%with-fold (x fd)
                   (let ((r (funcall f x)))
                     (typecase r
                       (list (loop for y in r do (funcall k y)))
                       (simple-vector (loop for y across r do (funcall k y)))
                       (t (%do-fold (y (seq r)) (funcall k y))))))))))))

(declaim (ftype (function (iterable)
                          (values seq &optional))
                flatten))
(defun flatten (it)
  "The non-NIL leaves of a tree of conses, in order, like ALEXANDRIA:FLATTEN:
only conses are descended (dotted cdrs included), NIL is dropped, and any other
atom, strings and vectors included, is a leaf.  A list IT is the tree itself;
any other iterable is flattened lazily, element by element, so IT may be
infinite.  To flatten one level of arbitrary iterables, use (FLAT-MAP #'IDENTITY IT)."
  (if (null it)
      (empty)
      (%flatten (seq (if (listp it) (list it) it)))))

(declaim (ftype (function (seq) (values seq &optional))
                %flatten))
(defun %flatten (src)
  (make-seq
   :sources (list src)
   :next (lambda ()
           (%with-next (nx src)
             (let ((stack '()))         ; subtrees still to visit, leftmost first
               (lambda ()
                 (loop
                   (let ((node (if stack
                                   (pop stack)
                                   (multiple-value-bind (x ok) (funcall nx)
                                     (unless ok (return (values nil nil)))
                                     x))))
                     ;; Walk down the leftmost path, saving each cdr for later.
                     (loop while (consp node)
                           do (when (cdr node) (push (cdr node) stack))
                              (setf node (car node)))
                     (when node (return (values node t)))))))))
   :fold (lambda ()
           (let ((fd (open-fold src)))
             (lambda (k)
               (declare (function k))
               (labels ((walk (node)
                          ;; Recurse on cars, loop on cdrs: depth is the
                          ;; tree's nesting, not its length.
                          (loop while (consp node)
                                do (walk (car node))
                                   (setf node (cdr node)))
                          (when node (funcall k node))))
                 (%with-fold (x fd) (walk x))))))
   :size-hint (lambda ()
                (multiple-value-bind (lo hi) (size-hint src)
                  (declare (ignore lo))
                  (if (eql hi 0) (values 0 0) (values 0 nil))))))

(declaim (ftype (function (function-designator iterable)
                          (values seq &optional))
                tap))
(defun tap (f it)
  "Lazily call F on each element as it passes through, for side effects."
  (let ((f (ensure-fn f)) (src (seq it)))
    (declare (function f))
    (%adapter (x src) (funcall f x) (emit x))))

(declaim (ftype (function (function-designator t iterable)
                          (values seq &optional))
                scan))
(defun scan (f init it)
  "Yield each successive accumulator (F acc x), starting from INIT (which
itself is not yielded)."
  (let ((f (ensure-fn f)) (src (seq it)))
    (declare (function f))
    (%adapter (x src :state ((acc init)))
      (emit (setf acc (funcall f acc x))))))

;;; Grouping adapters (CHUNKS, WINDOWS, SPLIT, SPLIT-IF).  When IT is a vector
;;; and no :TYPE is given, each group is a SUBSEQ of IT, so it has IT's type and
;;; element type; the vector is scanned by index (%VECTOR-GROUPS).  Otherwise
;;; each group is built as a list (the default) and converted for :TYPE: SEQ:SEQ,
;;; or any type COLLECT accepts.  An explicit :TYPE always takes the list path.

(defmacro %vector-groups ((it &key state declare size-hint) &body step)
  "A seq of groups of the vector IT, specialised on the common vector types.
STATE is a list of LET* bindings made for each traversal, after VEC (IT) and LEN
(its length then) are bound; DECLARE are declarations for them.  STEP runs per
pull and returns (values group t) or (values nil nil), advancing STATE itself;
the :FOLD side is derived from it.  SIZE-HINT is a form returning the two hint
values, in scope of VEC and LEN (read when the hint is asked for)."
  (let ((v (gensym "V")) (st (gensym "STEP")) (k (gensym "K"))
        (g (gensym "G")) (ok (gensym "OK")))
    (flet ((one (type)
             `(let ((vec ,v))
                (declare (type ,type vec))
                (make-seq
                 :next (lambda ()
                         (let* ((len (length vec)) ,@state)
                           (declare (fixnum len) ,@declare)
                           (lambda () ,@step)))
                 :fold (lambda ()
                         (let* ((len (length vec)) ,@state)
                           (declare (fixnum len) ,@declare)
                           (flet ((,st () ,@step))
                             (declare (inline ,st))
                             (lambda (,k)
                               (declare (function ,k))
                               (loop (multiple-value-bind (,g ,ok) (,st)
                                       (unless ,ok (return))
                                       (funcall ,k ,g)))))))
                 :size-hint (lambda () (%generic (let ((len (length vec))) ,size-hint)))))))
      `(let ((,v ,it))
         (typecase ,v
           (simple-vector ,(one 'simple-vector))
           ((simple-array character (*)) ,(one '(simple-array character (*))))
           ((simple-array (unsigned-byte 8) (*)) ,(one '(simple-array (unsigned-byte 8) (*))))
           (t (if (typep ,v 'simple-base-string)
                  ,(one 'simple-base-string)
                  (%generic ,(one 'vector)))))))))

(declaim (ftype (function (type-specifier) (values (or null function) &optional))
                %grouper))
(defun %grouper (type)
  "The conversion applied to each list group for the :TYPE argument TYPE: NIL
for LIST, otherwise a function of the list."
  (cond ((eq type 'list) nil)
        ((eq type 'seq) #'seq)
        ;; Sequence types: COERCE, much faster than COLLECT's generic path, with
        ;; a constant type for the common cases so it compiles to a direct copy.
        ((member type '(string simple-string)) (lambda (g) (declare (list g)) (coerce g 'simple-string)))
        ((member type '(vector simple-vector)) (lambda (g) (declare (list g)) (coerce g 'simple-vector)))
        ((subtypep type 'sequence) (lambda (g) (declare (list g)) (%generic (coerce g type))))
        (t (lambda (g) (%collect-group g type)))))

(declaim (inline %group))
(declaim (ftype (function ((or null function) list) (values t &optional))
                %group))
(defun %group (wrap g)
  (if wrap (funcall (the function wrap) g) g))

(declaim (ftype (function ((integer 1) iterable &key (:type type-specifier))
                          (values seq &optional))
                chunks))
(defun chunks (n it &key (type nil type-p))
  "Groups of up to N consecutive elements of IT (the last may be shorter).  N must
be a positive integer.  If IT is a vector, each group is a subsequence of it, of
the same type; otherwise a list.  TYPE overrides that: SEQ:SEQ or any type
COLLECT accepts."
  (declare #+sbcl (sb-ext:muffle-conditions sb-ext:compiler-note))  ; entry check: see %UNMUFFLED
  (%unmuffled
    (let ((k (%count-arg n 1 nil)))
      (declare (fixnum k))
      (if (and (not type-p) (vectorp it))
          (%vector-groups (it :state ((i 0)) :declare ((fixnum i))
                              :size-hint (values (ceiling len k) (ceiling len k)))
            (if (>= i len)
                (values nil nil)
                (let* ((s i) (e (if (> (- len s) k) (+ s k) len)))
                  (setf i e)
                  (values (subseq vec s e) t))))
          (let ((src (seq it)) (wrap (%grouper (if type-p type 'list))))
            (%adapter (x src :state ((buf '()) (c 0)) :declare ((fixnum c))
                             :flush (when buf (emit (%group wrap (nreverse buf))))
                             :size-hint (%hint
                                          (multiple-value-bind (lo hi) (size-hint src)
                                            (values (ceiling lo n) (and hi (ceiling hi n))))))
              (push x buf)
              (when (= (incf c) k)
                (let ((chunk (nreverse buf)))
                  (setf buf '() c 0)
                  (emit (%group wrap chunk))))))))))

(declaim (ftype (function ((integer 1) iterable &key (:type type-specifier))
                          (values seq &optional))
                windows))
(defun windows (n it &key (type nil type-p))
  "Overlapping groups of exactly N consecutive elements of IT.  Fewer than N
elements give an empty seq.  N must be a positive integer.  If IT is a vector,
each group is a subsequence of it, of the same type; otherwise a list.  TYPE
overrides that: SEQ:SEQ or any type COLLECT accepts."
  (declare #+sbcl (sb-ext:muffle-conditions sb-ext:compiler-note))  ; entry check: see %UNMUFFLED
  (%unmuffled
    (let ((n (%count-arg n 1 nil)))
      (declare (fixnum n))
      (if (and (not type-p) (vectorp it))
          (%vector-groups (it :state ((i 0)) :declare ((fixnum i))
                              :size-hint (let ((r (cl:max 0 (+ (- len n) 1)))) (values r r)))
            (if (> n (- len i))
                (values nil nil)
                (let ((s i))
                  (incf i)
                  (values (subseq vec s (+ s n)) t))))
          (%list-windows n it (%grouper (if type-p type 'list)))))))

(defun %list-windows (n it wrap)
  (declare (fixnum n))
  (let ((src (seq it)))
    (make-seq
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
                       (values (%group wrap out) t)))))))
     :size-hint (%hint
                  (multiple-value-bind (lo hi) (size-hint src)
                    (flet ((f (r) (cl:max 0 (+ (- r n) 1))))
                      (values (f lo) (and hi (f hi)))))))))

(defun %split (match it remove-empty type type-p)
  "Groups of the elements of IT between elements satisfying MATCH."
  (declare (function match))
  (if (and (not type-p) (vectorp it))
      (%vector-groups (it :state ((i 0)) :declare ((fixnum i))
                          :size-hint (values (if remove-empty 0 1) (1+ len)))
        (loop
          (when (> i len) (return (values nil nil)))
          (let ((s i) (e i))
            (declare (fixnum s e))
            (loop while (and (< e len) (not (funcall match (aref vec e)))) do (incf e))
            (setf i (1+ e))
            (unless (and remove-empty (= s e))
              (return (values (subseq vec s e) t))))))
      (let ((src (seq it)) (wrap (%grouper (if type-p type 'list))))
        (%adapter (x src :state ((buf '()))
                         :flush (unless (and remove-empty (null buf))
                                  (emit (%group wrap (nreverse buf))))
                         :size-hint (%hint
                                      (multiple-value-bind (lo hi) (size-hint src)
                                        (declare (ignore lo))
                                        (values (if remove-empty 0 1) (and hi (1+ hi))))))
          (if (funcall match x)
              (let ((g (nreverse buf)))
                (setf buf '())
                (when (or g (not remove-empty))
                  (emit (%group wrap g))))
              (push x buf))))))

(declaim (ftype (function (t iterable &key (:key function-designator)
                           (:test function-designator)
                           (:test-not function-designator) (:remove-empty generalized-boolean)
                           (:type type-specifier))
                          (values seq &optional))
                split))
(defun split (item it &key key (test nil test-p) (test-not nil test-not-p) remove-empty (type nil type-p))
  "Lazily split IT into the groups of elements between delimiters: elements
matching ITEM under TEST / TEST-NOT and KEY, as for CL:FIND.  Delimiters are
dropped.  Like SPLIT-SEQUENCE, empty groups are kept (\"a,,b\" gives three
groups, \"\" gives one) unless REMOVE-EMPTY.  If IT is a vector (a string
included), each group is a subsequence of it, of the same type; otherwise a
list.  TYPE overrides that: SEQ:SEQ or any type COLLECT accepts.  For
SPLIT-SEQUENCE's :START, :END and :COUNT, compose with SKIP and TAKE."
  (%split (%keyed (%item-matcher item test test-not (and test-p test-not-p)) key)
          it remove-empty type type-p))

(declaim (ftype (function (function-designator iterable &key
                           (:key function-designator) (:remove-empty generalized-boolean)
                           (:type type-specifier))
                          (values seq &optional))
                split-if))
(defun split-if (pred it &key key remove-empty (type nil type-p))
  "Like SPLIT, with delimiters the elements whose KEY satisfies PRED."
  (%split (%keyed (ensure-fn pred) key) it remove-empty type type-p))

(declaim (ftype (function (iterable)
                          (values seq &optional))
                cycle))
(defun cycle (it)
  "Repeat the elements of IT forever; an empty IT gives an empty seq.  A
re-iterable IT is reopened for each round.  A single-pass IT can only be read
once, so its first pass is buffered and replayed."
  (let ((src (seq it)))
    (make-seq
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
                         (let ((r (coerce (nreverse buf) 'simple-vector)))
                           (declare (simple-vector r))
                           (loop (loop for x across r do (funcall k x))))))))))
     :size-hint (%hint
                  (multiple-value-bind (lo hi) (size-hint src)
                    (declare (ignore lo))
                    (if (eql hi 0) (values 0 0) (values 0 nil)))))))

(declaim (ftype (function (iterable &key (:test function-designator)
                           (:key function-designator))
                          (values seq &optional))
                dedup))
(defun dedup (it &key (test #'eql) key)
  "Drop consecutive duplicates: an element is dropped when TEST holds between
its KEY and the KEY of the previously yielded element."
  (let ((test (ensure-fn test)) (key (and key (ensure-fn key))) (src (seq it)))
    (declare (function test))
    (%adapter (x src :state ((last nil) (has-last nil)) :size-hint (upper-hint src))
      (let ((kx (if key (funcall (the function key) x) x)))
        (unless (and has-last (funcall test last kx))
          (setf last kx has-last t)
          (emit x))))))
