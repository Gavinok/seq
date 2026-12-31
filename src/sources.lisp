;;;; Sources: range, repeat, iterate, unfold, from-fn, once, empty, lines, words, chars,
;;;; and the SEQ methods for built-in collections.  See docs/PLAN.md.
;;;;
;;;; Every source captures its parameters at construction and creates its
;;;; traversal state inside its openers (see seq.lisp), so it can be
;;;; traversed any number of times.  Sources over external state (FROM-FN,
;;;; LINES, CHARS, function thunks) are single-pass.
(in-package #:seq)
(declaim (optimize (speed 3) (safety 1) (debug 1)))

(declaim (ftype (function (&optional (or real null) (or real null) real)
                          (values seq &optional))
                range))
(defun range (&optional (start nil start-p) (end nil end-p) (step 1))
  "Arithmetic progression.  (range) counts 0, 1, 2, ... forever; (range END)
yields 0 .. END-1; (range START END &optional STEP) yields START, START+STEP, ...
while below END (above END when STEP is negative).  END = NIL means infinite.
STEP must be a non-zero real.  Fixnum arguments take a fast path.  The size hint
is exact for finite rational ranges."
  (let (a b)
    (cond ((not start-p) (setf a 0 b nil))
          ((not end-p) (setf a 0 b start))
          (t (setf a start b end)))
    (unless (and (realp a) (realp step) (or (null b) (realp b)))
      (error 'type-error :datum (list a b step) :expected-type '(or real null)))
    (when (%generic (zerop step)) (error "RANGE: step must be non-zero."))
    (cond
      ;; infinite integer progression (may grow into bignums)
      ((and (null b) (typep a 'fixnum) (typep step 'fixnum))
       (let ((a a) (step step))
         (declare (fixnum a step))
         (%generic
           (%stepper ((cur a)) (values (prog1 cur (incf cur step)) t)
                     :declare ((integer cur))
                     :size-hint (lambda () (values most-positive-fixnum nil))))))
      ;; finite fixnum progression; END+STEP fitting in a fixnum rules out overflow
      ((and (typep a 'fixnum) (typep b 'fixnum) (typep step 'fixnum)
            (typep (+ (the fixnum b) step) 'fixnum))
       (let ((a a) (end b) (step step))
         (declare (fixnum a end step))
         (macrolet ((fin (cmp total)
                      `(let ((n (%generic (cl:max 0 ,total))))
                         (%stepper ((cur a))
                                   (if (,cmp cur end)
                                       (values (prog1 cur (incf cur step)) t)
                                       (values nil nil))
                                   :declare ((fixnum cur))
                                   :size-hint (lambda () (values n n))))))
           (if (plusp step)
               (fin < (ceiling (- end a) step))
               (fin > (ceiling (- a end) (- step)))))))
      ;; anything else: generic real arithmetic
      (t
       (%generic
       (let* ((end b) (step step) (up (plusp step))
              (n (and end (rationalp a) (rationalp step) (rationalp end)
                      (cl:max 0 (if up
                                    (ceiling (- end a) step)
                                    (ceiling (- a end) (- step)))))))
         (declare (real step))
         (%stepper ((cur a))
                   (if (or (null end) (if up (< cur (the real end)) (> cur (the real end))))
                       (values (prog1 cur (setf cur (+ cur step))) t)
                       (values nil nil))
                   :declare ((real cur))
                   :size-hint (lambda ()
                                (cond ((null end) (values most-positive-fixnum nil))
                                      (n (values n n))
                                      (t (values 0 nil)))))))))))

(declaim (ftype (function (t &optional (or null unsigned-byte))
                          (values seq &optional))
                repeat))
(defun repeat (x &optional n)
  "X forever, or N times when N is given.  Exact size hint when N is given."
  (declare #+sbcl (sb-ext:muffle-conditions sb-ext:compiler-note))  ; entry check: see %UNMUFFLED
  (%unmuffled
    (if n
        (let ((k (%count-arg n 0 nil)))
          (%stepper ((left k))
                    (if (> left 0) (progn (decf left) (values x t)) (values nil nil))
                    :declare ((fixnum left))
                    :size-hint (lambda () (values n n))))
        (%stepper () (values x t)
                  :size-hint (lambda () (values most-positive-fixnum nil))))))

(declaim (ftype (function (function-designator t)
                          (values seq &optional))
                iterate))
(defun iterate (f seed)
  "SEED, (F SEED), (F (F SEED)), ... forever.  F is called only when the next
element is requested."
  (let ((f (ensure-fn f)))
    (declare (function f))
    (%stepper ((cur seed) (first t))
              (progn (if first (setf first nil) (setf cur (funcall f cur)))
                     (values cur t))
              :size-hint (lambda () (values most-positive-fixnum nil)))))

(declaim (ftype (function (function-designator t)
                          (values seq &optional))
                unfold))
(defun unfold (f seed)
  "F is called with the current seed and returns (values element next-seed ok).
Iteration stops, for good, the first time OK is nil."
  (let ((f (ensure-fn f)))
    (declare (function f))
    (%stepper ((s seed) (done nil))
              (if done
                  (values nil nil)
                  (multiple-value-bind (el ns ok) (funcall f s)
                    (if ok
                        (progn (setf s ns) (values el t))
                        (progn (setf done t) (values nil nil))))))))

(declaim (ftype (function (function-designator)
                          (values seq &optional))
                from-fn))
(defun from-fn (thunk)
  "Single-pass seq whose NEXT is THUNK: a function of no arguments
returning (values x t), or (values nil nil) at the end.  Note that a thunk
returning a single value signals the end on its first call.  Once THUNK reports
the end it is not called again.  For a re-iterable generator use ITERATE,
UNFOLD, or make-seq with a :next opener."
  (let ((thunk (ensure-fn thunk)))
    (declare (function thunk))
    (%stepper ((done nil))
              (if done
                  (values nil nil)
                  (multiple-value-bind (x ok) (funcall thunk)
                    (if ok (values x t) (progn (setf done t) (values nil nil)))))
              :single-pass t)))

(declaim (ftype (function (t)
                          (values seq &optional))
                once))
(defun once (x)
  "A seq yielding X exactly once."
  (%stepper ((done nil))
            (if done (values nil nil) (progn (setf done t) (values x t)))
            :size-hint (lambda () (values 1 1))))

(declaim (ftype (function ()
                          (values seq &optional))
                empty))
(defun empty ()
  "A seq yielding nothing."
  (make-seq :next (lambda () (lambda () (values nil nil)))
                 :fold (lambda () (lambda (k) (declare (ignore k)) nil))
                 :size-hint (lambda () (values 0 0))))

(defmacro %string-case ((var string) &body body)
  "BODY with VAR bound to STRING, specialised for the common simple string types."
  ;; Each branch rebinds VAR to a fresh, exactly typed variable: narrowing the
  ;; outer variable leaves SBCL intersecting with the caller's declared type
  ;; (e.g. (OR STRING STREAM)), which defeats the specialisation.
  (let ((tmp (gensym "STRING")))
    `(let ((,tmp ,string))
       (typecase ,tmp
         ((simple-array character (*))
          (let ((,var ,tmp)) (declare (type (simple-array character (*)) ,var)) ,@body))
         (simple-base-string
          (let ((,var ,tmp)) (declare (type simple-base-string ,var)) ,@body))
         (t (%generic (let ((,var ,tmp)) (declare (string ,var)) ,@body)))))))

(declaim (ftype (function ((or string stream))
                          (values seq &optional))
                lines))
(defun lines (source)
  "Lines of SOURCE, without their newlines.  A string gives a re-iterable seq
of fresh strings, split at #\\Newline.  As with READ-LINE, a final newline ends
the last line rather than starting an empty one, so a string with or without a
trailing newline gives the same lines, and the empty string gives none.  A
character input stream is read lazily with READ-LINE (single-pass)."
  (etypecase source
    (string
     (%string-case (s source)
       (%stepper ((i 0) (n (length s)))
                 (if (< i n)
                     (let ((e (or (cl:position #\Newline s :start i) n)))
                       (declare (fixnum e))
                       (values (prog1 (subseq s i e) (setf i (1+ e))) t))
                     (values nil nil))
                 :declare ((fixnum i n))
                 :size-hint (lambda () (let ((n (length s))) (values (min n 1) n))))))
    (stream
     (%stepper ((done nil))
               (if done
                   (values nil nil)
                   (let ((line (read-line source nil nil)))
                     (if line (values line t) (progn (setf done t) (values nil nil)))))
               :single-pass t))))

(declaim (inline %space-char-p))
(defun %space-char-p (c)
  "True for the ASCII whitespace characters: space, tab, newline, vertical tab,
page (form feed) and return."
  (case (char-code c) ((9 10 11 12 13 32) t)))

(declaim (ftype (function ((or string stream))
                          (values seq &optional))
                words))
(defun words (source)
  "The words of SOURCE: its maximal runs of characters other than ASCII
whitespace (space, tab, newline, vertical tab, page, return), as fresh strings.
Like Haskell's words, leading, trailing and repeated whitespace yield no empty
words.  A string gives a re-iterable seq; a character input stream is read
lazily with READ-CHAR (single-pass)."
  (etypecase source
    (string
     (%string-case (s source)
       (%stepper ((i 0) (n (length s)))
                 (let ((b (cl:position-if-not #'%space-char-p s :start (cl:min i n))))
                   (if b
                       (let ((e (or (cl:position-if #'%space-char-p s :start b) n)))
                         (declare (fixnum b e))
                         (setf i e)
                         (values (subseq s b e) t))
                       (progn (setf i n) (values nil nil))))
                 :declare ((fixnum i n))
                 :size-hint (lambda () (values 0 (ceiling (length s) 2))))))
    (stream
     (%stepper ((done nil)
                (buf (make-array 16 :element-type 'character :adjustable t :fill-pointer 0)))
               (if done
                   (values nil nil)
                   (progn
                     (setf (fill-pointer buf) 0)
                     (loop (let ((c (read-char source nil nil)))
                             (cond ((null c) (setf done t) (return))
                                   ((%space-char-p c) (when (> (fill-pointer buf) 0) (return)))
                                   (t (vector-push-extend c buf)))))
                     (if (> (fill-pointer buf) 0)
                         (values (coerce buf 'simple-string) t)
                         (values nil nil))))
               :single-pass t))))

(declaim (ftype (function (stream)
                          (values seq &optional))
                chars))
(defun chars (stream)
  "Characters of the input STREAM, read lazily with READ-CHAR.  Single-pass."
  (%stepper ((done nil))
            (if done
                (values nil nil)
                (let ((c (read-char stream nil nil)))
                  (if c (values c t) (progn (setf done t) (values nil nil)))))
            :single-pass t))

;;; SEQ methods

(defmethod seq ((l list))
  "Iterate a list.  The size hint is exact for proper lists (computed on demand)."
  (%stepper ((cur l))
            (if cur (values (pop cur) t) (values nil nil))
            :declare ((list cur))
            :size-hint (lambda ()
                         (let ((n (ignore-errors (list-length l))))
                           (if n (values n n) (values 0 nil))))))

(defmacro %vector-seq (v type)
  `(let ((vec ,v))
     (declare (type ,type vec))
     (%stepper ((i 0) (n (length vec)))
               (if (< i n)
                   (values (prog1 (aref vec i) (incf i)) t)
                   (values nil nil))
               :declare ((fixnum i n))
               :size-hint (lambda () (let ((n (length vec))) (values n n))))))

(defmethod seq ((v vector))
  "Iterate a vector (its length is read when each traversal starts); simple
vectors and strings have specialised fast paths.  Exact size hint."
  (typecase v
    (simple-vector (%vector-seq v simple-vector))
    ((simple-array character (*)) (%vector-seq v (simple-array character (*))))
    ((simple-array (unsigned-byte 8) (*)) (%vector-seq v (simple-array (unsigned-byte 8) (*))))
    ;; Not a TYPECASE clause: where BASE-CHAR is CHARACTER (CCL) it would be
    ;; shadowed by the clause above, which is a compiler warning there.
    (t (if (typep v 'simple-base-string)
           (%vector-seq v simple-base-string)
           (%generic (%vector-seq v vector))))))

(defmethod seq ((h hash-table))
  "Iterate a hash table as (key . value) conses.  Each traversal snapshots the
entries when it starts, so the table may be modified during iteration."
  (%stepper ((n (hash-table-count h))
             (keys (make-array n))
             (vals (make-array n))
             (i (let ((j 0))
                  (declare (fixnum j))
                  (maphash (lambda (key value)
                             (setf (svref keys j) key (svref vals j) value)
                             (incf j))
                           h)
                  0)))
            (if (< i n)
                (values (cons (svref keys i) (svref vals i)) (progn (incf i) t))
                (values nil nil))
            :declare ((fixnum n i) (simple-vector keys vals))
            :size-hint (lambda () (let ((n (hash-table-count h))) (values n n)))))

#-sbcl
(defmethod seq ((s t))
  "Lists, vectors and hash tables have their own methods; anything else is a TYPE-ERROR."
  (error 'type-error :datum s :expected-type '(or sequence hash-table)))

#+sbcl
(defmethod seq ((s t))
  "Iterate any other extensible sequence through the sequence-iterator protocol,
opening a new sequence iterator for each traversal.  This is a method on T
rather than on SEQUENCE because, in SBCL, a SEQUENCE method makes dispatch on
SEQ (itself a SEQUENCE subclass) pick the wrong method after the first
call.  Non-sequences are a TYPE-ERROR."
  (unless (%generic (typep s 'sequence))
    (error 'type-error :datum s :expected-type '(or sequence hash-table)))
  (flet ((open1 ()
           (multiple-value-bind (state limit from-end step endp elt)
               (%generic (sequence:make-sequence-iterator s))
             (declare (function step endp elt))
             (lambda ()
               (if (funcall endp s state limit from-end)
                   (values nil nil)
                   (values (prog1 (funcall elt s state)
                             (setf state (funcall step s state from-end)))
                           t))))))
    (make-seq
     :next #'open1
     :size-hint (%hint
                  (let ((n (handler-case (sequence:length s) (error () nil))))
                    (if n (values n n) (values 0 nil)))))))
