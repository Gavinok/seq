;;;; Core types and protocol: re-iterable SEQs and stateful CURSORs.
;;;;
;;;; A SEQ is an immutable, lazy recipe holding no traversal state.  Each
;;;; traversal OPENS it, building fresh state and returning either side of the
;;;; protocol:
;;;;   (open-next it) -> NEXT thunk: () -> (values element t), or (values nil nil)  [pull]
;;;;   (open-fold it) -> FOLD function: (k) -> calls K on each element              [push]
;;;; make-seq takes openers (called once per traversal) for each side; only
;;;; the side a consumer asks for is built.  Parameters are captured outside the
;;;; openers, per-traversal state inside them.  A CURSOR is one open traversal
;;;; with an identity (see below).  See docs/PLAN.md.
;;;;
;;;; Invariants every source and adapter must keep:
;;;;  * Opening never computes elements.
;;;;  * Traversals are independent and yield the same elements, unless the
;;;;    seq is SINGLE-PASS (reads a stream, channel or thunk): it may be
;;;;    opened once, then signals SINGLE-PASS-ERROR.  Adapters inherit this from
;;;;    their sources.
;;;;  * An exhausted NEXT thunk keeps returning (values nil nil).
;;;;  * A FOLD function advances its state past an element BEFORE calling K, so a
;;;;    non-local exit out of K consumes exactly the delivered elements.
;;;;  * SIZE-HINT is a function of no arguments returning (values lower
;;;;    upper-or-nil); lower = upper means exact.  It must not open the seq.
;;;;    A cursor's hint is its seq's minus the elements already taken.
(in-package #:seq)

(defmacro %generic (&body body)
  "BODY with SBCL's efficiency notes muffled.  Only for code that is generic on
purpose (any real, any vector, size hints that may be bignums) or cold (error
paths), so that the notes left are the ones worth reading."
  `(locally #+sbcl (declare (sb-ext:muffle-conditions sb-ext:compiler-note)) ,@body))

(defmacro %hint (&body body)
  "A :SIZE-HINT function whose arithmetic is generic (see %GENERIC)."
  `(lambda () (%generic ,@body)))

(deftype function-designator ()
  "Anything ENSURE-FN accepts: a function or the name of one."
  '(or function symbol))

(deftype iterable ()
  "Anything SEQ accepts: a CL sequence, hash table, SEQ or CURSOR, or an object
that has a SEQ method (structures and standard objects, e.g. channels)."
  '(or sequence hash-table seq cursor structure-object standard-object))

(deftype generalized-boolean ()
  "Any object, read as true unless NIL (a flag argument)."
  't)

(deftype type-specifier ()
  "A type specifier naming a class or sequence type, as taken by COLLECT and MAP."
  '(or symbol cons class))

(deftype optional-count ()
  "A non-negative integer count, or NIL for no limit.  Counts beyond
MOST-POSITIVE-FIXNUM are accepted and clamped (see %COUNT-ARG)."
  '(or null unsigned-byte))

(deftype index ()
  "A position in a sequence: the same type as SBCL's SB-INT:INDEX, (MOD
ARRAY-DIMENSION-LIMIT), and so an argument type like those of CL:SUBSEQ's and
CL:POSITION's :START and :END.  Never beyond a fixnum, so counters can be
fixnums (see %COUNT-ARG)."
  '(mod #.(min array-dimension-limit (1+ most-positive-fixnum))))

(defun %infinite-hint ()
  "The :SIZE-HINT of an endless source."
  (values most-positive-fixnum nil))

(declaim (inline %count-arg))
(declaim (ftype (function (t fixnum t)
                          (values fixnum &optional))
                %count-arg))
(defun %count-arg (n lower nil-ok)
  "Check that N is an integer >= LOWER (or NIL when NIL-OK, meaning no limit) and
clamp it to a fixnum, so that counters can be declared fixnum.  No traversal can
reach a count beyond MOST-POSITIVE-FIXNUM."
  (declare (fixnum lower))
  (cond ((and nil-ok (null n)) most-positive-fixnum)
        ((typep n 'fixnum) (if (>= n lower) n (error 'type-error :datum n :expected-type `(integer ,lower))))
        ((typep n 'unsigned-byte) most-positive-fixnum)
        (t (error 'type-error :datum n :expected-type `(integer ,lower)))))

;;; Count arguments (TAKE, SKIP, NTH, REPEAT ...) are typed UNSIGNED-BYTE or
;;; (INTEGER 1), as CL:NTH and CL:NTHCDR type theirs: any integer is valid and
;;; huge ones are clamped (see %COUNT-ARG).  Checking a bignum-capable type at a
;;; function's entry makes SBCL print a "forced to do <-integer-fixnum" note,
;;; which is the contract and not something to optimise.  So such a defun
;;; muffles compiler notes at its top (covering only the entry check) and wraps
;;; its body in %UNMUFFLED, so that notes inside the body still show.
(defmacro %unmuffled (&body body)
  "BODY with SBCL's compiler notes shown again (undoes a muffling declaration)."
  `(locally #+sbcl (declare (sb-ext:unmuffle-conditions sb-ext:compiler-note)) ,@body))

(defclass seq (#+sbcl sequence standard-object)
  ((open-next :initarg :next :type function :reader %open-next)
   (open-fold :initarg :fold :initform nil :type (or null function) :reader %open-fold)
   (size-hint :initarg :size-hint :initform nil :type (or null function) :reader %size-hint)
   ;; bits 0-1: 0 multi-pass, 1 single-pass, 2 spent; bit 2: endless
   (flags :initarg :flags :initform 0 :type fixnum :accessor %flags))
  (:documentation "A lazy, re-iterable sequence of elements, computed on demand.
Each traversal starts from the beginning (see OPEN-NEXT); a single-pass seq
can be traversed once.  Also a CL sequence.  Use CURSOR to step through one."))

(declaim (inline %pass (setf %pass) %endless))
(defun %pass (it)
  (case (logand (the fixnum (%flags it)) 3) (0 :multi) (1 :single) (t :spent)))
(defun (setf %pass) (v it)
  (setf (%flags it) (logior (logandc2 (the fixnum (%flags it)) 3)
                            (ecase v (:multi 0) (:single 1) (:spent 2))))
  v)
(defun %endless (it)
  (logbitp 2 (the fixnum (%flags it))))

(declaim (ftype (function (&key (:next (or null function)) (:fold (or null function))
                           (:size-hint (or null function)) (:single-pass generalized-boolean)
                           (:sources list) (:endless generalized-boolean))
                          (values seq &optional))
                make-seq))
(defun make-seq (&key next fold size-hint single-pass sources endless)
  "Make a SEQ from openers.  NEXT (required) is a function of no
arguments, called once per traversal, that creates the traversal's state and
returns its NEXT thunk: () -> (values element t), or (values nil nil) at the end.
FOLD (optional, a faster push path) is likewise called once per traversal and
returns a function (k) that calls K on each element.  SIZE-HINT is a function
returning (values lower upper-or-nil) for a full traversal.  SINGLE-PASS true
means the seq reads external state and may be opened only once.  SOURCES
is a list of the seqs an adapter reads; the result is single-pass when any
of them is."
  ;; Redundant with the ftype on SBCL, which then notes the dead error branches;
  ;; kept for Lisps that do not check declared argument types.
  (%generic
    (check-type next function)
    (check-type fold (or null function))
    (check-type size-hint (or null function)))
  (make-instance 'seq :next next :fold fold :size-hint size-hint
                           :flags (logior (if endless 4 0)
                                          (if (or single-pass
                                                  (cl:some (lambda (s) (not (eq (%pass s) :multi))) sources))
                                              1 0))))

(declaim (inline seqp))
(declaim (ftype (function (t) (values boolean &optional))
                seqp))
(defun seqp (x)
  "True when X is a SEQ."
  (typep x 'seq))

(define-condition single-pass-error (error)
  ((seq :initarg :seq :reader single-pass-error-seq))
  (:report (lambda (c s)
             (format s "~S is single-pass (it reads a stream, a channel or a thunk) ~
                        and has already been traversed.  To traverse it more than once, ~
                        collect it first: (seq:collect it 'vector)."
                     (single-pass-error-seq c))))
  (:documentation "Signalled when a single-pass seq is opened a second time."))

(declaim (ftype (function (seq) (values boolean &optional))
                single-pass-p))
(defun single-pass-p (it)
  (not (eq (%pass it) :multi)))

;;; Endless seqs: a full traversal is known never to reach its end (see
;;; docs/endless.md).  The mark is set by infinite sources and propagated by
;;; adapters at construction; it is conservative: unmarked does not mean finite.

(defvar *check-endless* t
  "When true, consumers that must reach the end of their input (SUM, SIZE,
COLLECT, FOLD, ...) signal ENDLESS-SEQ-ERROR on a seq known to be endless
instead of looping forever.  FOR-EACH and DO-SEQ are never checked.")

(define-condition endless-seq-error (error)
  ((seq :initarg :seq :initform nil :reader endless-seq-error-seq)
   (operation :initarg :operation :reader endless-seq-error-operation))
  (:report (lambda (c s)
             (format s "~S needs the whole of its input, which never ends~@[: ~S~].  ~
                        Bound it first, e.g. with TAKE or TAKE-WHILE, or use a ~
                        consumer that can stop early (FIND-IF, SOME, NTH, DO-SEQ)."
                     (endless-seq-error-operation c)
                     (endless-seq-error-seq c))))
  (:documentation "Signalled when a consumer that must reach the end of its input
is given a seq that never ends.  The CONTINUE restart traverses it anyway."))

(defun %endless-seq-error (it operation)
  (restart-case (error 'endless-seq-error :seq it :operation operation)
    (continue () :report "Traverse it anyway (the consumer may never return)." nil)))

(declaim (inline %check-ends))
(defun %check-ends (it operation)
  "Signal ENDLESS-SEQ-ERROR when the seq IT is known never to end."
  (when (and (%endless it) *check-endless*)
    (%endless-seq-error it operation)))

(declaim (inline %claim))
(declaim (ftype (function (seq) (values null &optional))
                %claim))
(defun %claim (it)
  "Account for opening IT: a single-pass seq becomes spent."
  (case (%pass it)
    (:multi nil)
    (:single (setf (%pass it) :spent) nil)
    (t (error 'single-pass-error :seq it))))

(declaim (inline open-next))
(declaim (ftype (function (seq)
                          (values function &optional))
                open-next))
(defun open-next (it)
  "Start a traversal of the SEQ IT and return its NEXT thunk:
() -> (values element t), or (values nil nil) once exhausted."
  (%claim it)
  (funcall (the function (%open-next it))))

(declaim (ftype (function (function) (values function &optional))
                %fold-from-next))
(defun %fold-from-next (nx)
  (declare (function nx))
  (lambda (k)
    (declare (function k))
    (loop (multiple-value-bind (x ok) (funcall nx)
            (unless ok (return))
            (funcall k x)))))

(declaim (inline open-fold))
(declaim (ftype (function (seq)
                          (values function &optional))
                open-fold))
(defun open-fold (it)
  "Start a traversal of the SEQ IT and return its FOLD function: (k) calls
K on each element in order.  Stop early with a non-local exit from K."
  (%claim it)
  (let ((of (%open-fold it)))
    (if of
        (funcall (the function of))
        (%fold-from-next (funcall (the function (%open-next it)))))))

(defmacro %with-fold ((x fd) &body body)
  "Call the fold function FD with a stack-allocated function of X running BODY."
  (let ((s (gensym "S")))
    `(flet ((,s (,x) ,@body))
       (declare (dynamic-extent #',s))
       (funcall (the function ,fd) #',s))))

(defmacro %do-fold ((var it) &body body)
  "Traverse the SEQ IT through its FOLD path, running BODY for each element.
Use RETURN-FROM an enclosing block to stop early."
  `(%with-fold (,var (open-fold ,it)) ,@body))

;;; Specialising code on the common vector types.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *fast-vector-types*
    '(simple-vector (simple-array character (*)) (simple-array (unsigned-byte 8) (*))
      simple-base-string)
    "The vector types that %VECTOR-CASE compiles a specialised copy of its body for."))

(defmacro %vector-case ((var form &key (types '*fast-vector-types*) (otherwise 'vector)) &body body)
  "Evaluate FORM and run BODY with VAR bound to it and declared of the first of
TYPES (a list, or the symbol naming one) that it belongs to, else OTHERWISE
\(compiled generically, see %GENERIC).  VAR is bound afresh in each copy, so closures
in BODY see the declared type.  Tested with TYPEP in order rather than with
TYPECASE: where BASE-CHAR is CHARACTER (CCL) a TYPECASE clause for
SIMPLE-BASE-STRING would be shadowed, which is a compiler warning there."
  (let ((v (gensym "V"))
        (types (if (symbolp types) (symbol-value types) types)))
    (flet ((copy (type) `(let ((,var ,v)) (declare (type ,type ,var)) ,@body)))
      `(let ((,v ,form))
         (cond ,@(loop for type in types collect `((typep ,v ',type) ,(copy type)))
               (t (%generic ,(copy otherwise))))))))

;;; Helper for sources whose traversal is one step form.

(defmacro %stepper ((&rest bindings) step &key declare size-hint single-pass endless)
  "A SEQ whose traversal state is BINDINGS (a LET* list, evaluated afresh
at every open, with DECLARE a list of declaration specifiers for them) and whose
NEXT is the form STEP, returning (values x ok).  The FOLD path loops over STEP
inline.  STEP must keep returning (values nil nil) once exhausted."
  (let ((k (gensym "K")) (x (gensym "X")) (ok (gensym "OK")))
    `(make-seq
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
      :single-pass ,single-pass
      :endless ,endless)))

(defmacro %latched-stepper ((&rest bindings) step &rest keys)
  "Like %STEPPER, for a STEP that returns (values x ok) but must not run again
once OK has been NIL (a thunk or a stream): the end is
remembered and STEP is not called after it."
  (let ((done (gensym "DONE")) (x (gensym "X")) (ok (gensym "OK")))
    `(%stepper (,@bindings (,done nil))
               (if ,done
                   (values nil nil)
                   (multiple-value-bind (,x ,ok) ,step
                     (if ,ok (values ,x t) (progn (setf ,done t) (values nil nil)))))
               ,@keys)))

;;; Cursors

(defstruct (cursor (:constructor %make-cursor (nx hint &optional endless))
                   (:predicate cursorp)
                   (:copier nil))
  "One traversal of a seq: NEXT and PEEK step through it.  Used as an
iterable, it continues from its current position."
  (nx #'values :type function :read-only t)
  (hint nil :type (or null function) :read-only t)
  (taken 0 :type fixnum)
  (buffered nil :type boolean)
  (buf nil)
  (done nil :type boolean)
  (endless nil :type boolean :read-only t))

(declaim (inline %leaf-endless-p))
(defun %leaf-endless-p (x)
  "ENDLESS-P for the runtime values of fused loops (inlined there)."
  (typecase x
    (seq (%endless x))
    (cursor (cursor-endless x))))

(defun endless-p (x)
  "True when X is a seq (or cursor) whose traversal is known never to end.  NIL
means only that it is not known to be endless."
  (%leaf-endless-p x))

(defmethod print-object ((c cursor) stream)
  (print-unreadable-object (c stream :type t :identity t)
    (format stream "~:[at ~D~;done~]" (cursor-done c) (cursor-taken c))))

;;; Printing.  A re-iterable seq shows its first few elements, read by a
;;; fresh traversal of its own (so printing runs that much of the pipeline,
;;; side effects included); a single-pass one is never read by printing.  On
;;; SBCL the preview is time-boxed, since e.g. (filter (constantly nil) (range))
;;; never yields.
(defvar *print-preview* #+sbcl 5 #-sbcl nil
  "How many elements of a re-iterable SEQ to show when printing it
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

(defmethod print-object ((it seq) stream)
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

(defgeneric seq (object)
  (:documentation "Return a SEQ over OBJECT (Rust's IntoIterator).
Methods exist for seqs (identity), cursors (continuing from the cursor's
position), lists, vectors, hash tables (yielding (key . value) conses) and
any other extensible sequence.  Wrap a NEXT thunk with FROM-FN.  Libraries add methods for their own collections."))

(defmethod seq ((it seq)) it)

(declaim (ftype (function (iterable)
                          (values cursor &optional))
                cursor))
(defun cursor (iterable)
  "A CURSOR over ITERABLE: a single traversal you step through with NEXT and
PEEK, or hand to any adapter or consumer to continue from where it is.  A cursor
given a cursor returns it unchanged."
  (if (cursorp iterable)
      iterable
      (let ((it (seq iterable)))
        (%make-cursor (open-next it) (%size-hint it) (%endless it)))))

(defun %not-a-cursor (x operation)
  (error 'simple-type-error
         :datum x :expected-type 'cursor
         :format-control "~S needs a SEQ:CURSOR, got ~S.  Seqs are re-iterable ~
                          values; step through one with (~S (seq:cursor it))."
         :format-arguments (list operation x operation)))

(defmacro %with-cursor ((c x operation) &body body)
  `(let ((,c ,x))
     (if (cursorp ,c) (progn ,@body) (%not-a-cursor ,c ',operation))))

(declaim (inline %cursor-next))
(declaim (ftype (function (cursor) (values t boolean &optional))
                %cursor-next))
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
;; NEXT and PEEK take T on purpose: they signal a friendlier error themselves
;; (%NOT-A-CURSOR).
(declaim (ftype (function (t)
                          (values t boolean &optional))
                next))
(defun next (cursor)
  "Take the next element of CURSOR: (values element t), or (values nil nil) when
exhausted (and from then on)."
  (%with-cursor (c cursor next) (%cursor-next c)))

(declaim (ftype (function (t)
                          (values t boolean &optional))
                peek))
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

(declaim (ftype (function (cursor)
                          (values unsigned-byte (or null unsigned-byte) &optional))
                %cursor-size-hint))
(defun %cursor-size-hint (c)
  (declare (cursor c))
  (cond ((cursor-done c) (values 0 0))
        ((cursor-hint c)
         (multiple-value-bind (lo hi) (funcall (the function (cursor-hint c)))
           (let ((n (cursor-taken c)))
             (values (cl:max 0 (- lo n)) (and hi (cl:max 0 (- hi n)))))))
        ((cursor-buffered c) (values 1 nil))
        (t (values 0 nil))))

(declaim (ftype (function ((or seq cursor))
                          (values unsigned-byte (or null unsigned-byte) &optional))
                size-hint))
(defun size-hint (x)
  "(values lower upper-or-nil) bounds on the number of elements: for an
SEQ, those of a full traversal; for a CURSOR, those remaining."
  (cond ((seqp x)
         (let ((f (%size-hint x)))
           (if f (funcall (the function f)) (values 0 nil))))
        ((cursorp x) (%cursor-size-hint x))
        (t (error 'type-error :datum x :expected-type '(or seq cursor)))))

(defmethod seq ((c cursor))
  "A single-pass seq continuing from C's position.  Each call makes a new
one, so (SUM C) after (NEXT C) sums the rest."
  (make-seq :next (lambda () (lambda () (%cursor-next c)))
                 :size-hint (lambda () (%cursor-size-hint c))
                 :single-pass t
                 :endless (cursor-endless c)))

(declaim (inline ensure-fn))
(declaim (ftype (function (function-designator)
                          (values function &optional))
                ensure-fn))
(defun ensure-fn (f)
  "Coerce a function designator F to a FUNCTION."
  (if (functionp f) f (coerce f 'function)))

(declaim (inline %fn-or-nil))
(declaim (ftype (function (function-designator)
                          (values (or null function) &optional))
                %fn-or-nil))
(defun %fn-or-nil (f)
  (and f (ensure-fn f)))

