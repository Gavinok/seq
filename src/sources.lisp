;;;; Sources: range, repeat, iterate, unfold, from-fn, once, empty, lines, chars,
;;;; and the ITER methods for built-in collections.  See docs/PLAN.md.
(in-package #:seq)
(declaim (optimize (speed 3) (safety 1) (debug 0))
         (sb-ext:muffle-conditions sb-ext:compiler-note))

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
    (when (zerop step) (error "RANGE: step must be non-zero."))
    (cond
      ;; infinite integer progression
      ((and (null b) (typep a 'fixnum) (typep step 'fixnum))
       (let ((cur a))
         (declare (integer cur) (fixnum step))
         (make-iterator
          (lambda () (values (prog1 cur (incf cur step)) t))
          :fold (lambda (k) (declare (function k))
                  (loop (let ((x cur)) (incf cur step) (funcall k x))))
          :size-hint (lambda () (values most-positive-fixnum nil)))))
      ;; finite fixnum progression; END+STEP fitting in a fixnum rules out overflow
      ((and (typep a 'fixnum) (typep b 'fixnum) (typep step 'fixnum)
            (typep (+ (the fixnum b) step) 'fixnum))
       (let ((cur a) (end b))
         (declare (fixnum cur end step))
         (macrolet ((fin (cmp remaining)
                      `(make-iterator
                        (lambda ()
                          (if (,cmp cur end)
                              (values (prog1 cur (incf cur step)) t)
                              (values nil nil)))
                        :fold (lambda (k) (declare (function k))
                                (loop while (,cmp cur end)
                                      do (let ((x cur)) (incf cur step) (funcall k x))))
                        :size-hint (lambda ()
                                     (let ((n (if (,cmp cur end) ,remaining 0)))
                                       (values n n))))))
           (if (plusp step)
               (fin < (ceiling (- end cur) step))
               (fin > (ceiling (- cur end) (- step)))))))
      ;; anything else: generic real arithmetic
      (t
       (let ((cur a) (end b) (up (plusp step)) (exact (and (rationalp a) (rationalp step)
                                                           (or (null b) (rationalp b)))))
         (declare (real cur step))
         (flet ((more-p () (or (null end) (if up (< cur (the real end)) (> cur (the real end))))))
           (declare (inline more-p))
           (make-iterator
            (lambda () (if (more-p)
                           (values (prog1 cur (setf cur (+ cur step))) t)
                           (values nil nil)))
            :fold (lambda (k) (declare (function k))
                    (loop while (more-p)
                          do (let ((x cur)) (setf cur (+ cur step)) (funcall k x))))
            :size-hint (lambda ()
                         (cond ((null end) (values most-positive-fixnum nil))
                               ((not exact) (values 0 nil))
                               ((not (more-p)) (values 0 0))
                               (t (let ((n (if up
                                               (ceiling (- end cur) step)
                                               (ceiling (- cur end) (- step)))))
                                    (values n n))))))))))))

(defun repeat (x &optional n)
  "X forever, or N times when N is given.  Exact size hint when N is given."
  (if n
      (let ((n n))
        (declare (type (integer 0) n))
        (make-iterator
         (lambda () (if (> n 0) (progn (decf n) (values x t)) (values nil nil)))
         :fold (lambda (k) (declare (function k))
                 (loop while (> n 0) do (decf n) (funcall k x)))
         :size-hint (lambda () (values n n))))
      (make-iterator
       (lambda () (values x t))
       :fold (lambda (k) (declare (function k)) (loop (funcall k x)))
       :size-hint (lambda () (values most-positive-fixnum nil)))))

(defun iterate (f seed)
  "SEED, (F SEED), (F (F SEED)), ... forever.  F is called only when the next
element is requested."
  (let ((f (ensure-fn f)) (cur seed) (first t))
    (declare (function f))
    (make-iterator
     (lambda ()
       (if first (setf first nil) (setf cur (funcall f cur)))
       (values cur t))
     :fold (lambda (k) (declare (function k))
             (loop (if first (setf first nil) (setf cur (funcall f cur)))
                   (funcall k cur)))
     :size-hint (lambda () (values most-positive-fixnum nil)))))

(defun unfold (f seed)
  "F is called with the current seed and returns (values element next-seed ok).
Iteration stops, for good, the first time OK is nil."
  (let ((f (ensure-fn f)) (done nil))
    (declare (function f))
    (flet ((step1 ()
             (if done
                 (values nil nil)
                 (multiple-value-bind (el ns ok) (funcall f seed)
                   (if ok
                       (progn (setf seed ns) (values el t))
                       (progn (setf done t) (values nil nil)))))))
      (declare (inline step1))
      (make-iterator
       (lambda () (step1))
       :fold (lambda (k) (declare (function k))
               (loop (multiple-value-bind (el ok) (step1)
                       (unless ok (return))
                       (funcall k el))))))))

(defun from-fn (thunk)
  "Iterator whose NEXT is THUNK: a function of no arguments returning
(values x t), or (values nil nil) at the end.  Once THUNK reports the end it is
not called again."
  (let ((thunk (ensure-fn thunk)) (done nil))
    (declare (function thunk))
    (flet ((step1 ()
             (if done
                 (values nil nil)
                 (multiple-value-bind (x ok) (funcall thunk)
                   (if ok (values x t) (progn (setf done t) (values nil nil)))))))
      (declare (inline step1))
      (make-iterator
       (lambda () (step1))
       :fold (lambda (k) (declare (function k))
               (loop (multiple-value-bind (x ok) (step1)
                       (unless ok (return))
                       (funcall k x))))))))

(defun once (x)
  "An iterator yielding X exactly once."
  (let ((done nil))
    (make-iterator
     (lambda () (if done (values nil nil) (progn (setf done t) (values x t))))
     :fold (lambda (k) (declare (function k))
             (unless done (setf done t) (funcall k x)))
     :size-hint (lambda () (let ((n (if done 0 1))) (values n n))))))

(defun empty ()
  "An iterator yielding nothing."
  (make-iterator (lambda () (values nil nil))
                 :fold (lambda (k) (declare (ignore k)) nil)
                 :size-hint (lambda () (values 0 0))))

(defun lines (stream)
  "Lines of the character input STREAM, read lazily with READ-LINE."
  (let ((done nil))
    (flet ((step1 ()
             (if done
                 (values nil nil)
                 (multiple-value-bind (line eof) (read-line stream nil nil)
                   (declare (ignore eof))
                   (if line (values line t) (progn (setf done t) (values nil nil)))))))
      (declare (inline step1))
      (make-iterator
       (lambda () (step1))
       :fold (lambda (k) (declare (function k))
               (loop (multiple-value-bind (x ok) (step1)
                       (unless ok (return))
                       (funcall k x))))))))

(defun chars (stream)
  "Characters of the input STREAM, read lazily with READ-CHAR."
  (let ((done nil))
    (flet ((step1 ()
             (if done
                 (values nil nil)
                 (let ((c (read-char stream nil nil)))
                   (if c (values c t) (progn (setf done t) (values nil nil)))))))
      (declare (inline step1))
      (make-iterator
       (lambda () (step1))
       :fold (lambda (k) (declare (function k))
               (loop (multiple-value-bind (x ok) (step1)
                       (unless ok (return))
                       (funcall k x))))))))

;;; ITER methods

(defmethod iter ((l list))
  "Iterate a list.  The size hint is exact for proper lists (computed on demand)."
  (let ((cur l))
    (make-iterator
     (lambda () (if cur (values (pop cur) t) (values nil nil)))
     :fold (lambda (k) (declare (function k))
             (loop while cur
                   do (let ((x (car cur))) (setf cur (cdr cur)) (funcall k x))))
     :size-hint (lambda ()
                  (let ((n (ignore-errors (list-length cur))))
                    (if n (values n n) (values 0 nil)))))))

(defmacro %vector-iter (v type)
  `(let ((vec ,v) (i 0))
     (declare (type ,type vec) (fixnum i))
     (let ((n (length vec)))
       (declare (fixnum n))
       (make-iterator
        (lambda () (if (< i n)
                       (values (prog1 (aref vec i) (incf i)) t)
                       (values nil nil)))
        :fold (lambda (k) (declare (function k))
                (loop while (< i n)
                      do (let ((x (aref vec i))) (incf i) (funcall k x))))
        :size-hint (lambda () (let ((r (- n i))) (values r r)))))))

(defmethod iter ((v vector))
  "Iterate a vector (length snapshot at call time); simple vectors and strings
have specialised fast paths.  Exact size hint."
  (typecase v
    (simple-vector (%vector-iter v simple-vector))
    ((simple-array character (*)) (%vector-iter v (simple-array character (*))))
    (simple-base-string (%vector-iter v simple-base-string))
    ((simple-array (unsigned-byte 8) (*)) (%vector-iter v (simple-array (unsigned-byte 8) (*))))
    (t (%vector-iter v vector))))

(defmethod iter ((h hash-table))
  "Iterate a hash table as (key . value) conses.  The entries are snapshotted
when ITER is called, so the table may be modified during iteration."
  (let ((entries '()))
    (maphash (lambda (key value) (push (cons key value) entries)) h)
    (iter (nreverse entries))))

(defmethod iter ((f function))
  "A function is treated as a NEXT thunk; see FROM-FN."
  (from-fn f))

(defmethod iter ((s t))
  "Iterate any other extensible sequence through the sequence-iterator protocol.
This is a method on T rather than on SEQUENCE because, in SBCL, a SEQUENCE
method makes dispatch on ITERATOR (itself a SEQUENCE subclass) pick the wrong
method after the first call.  Non-sequences are a TYPE-ERROR."
  (unless (typep s 'sequence)
    (error 'type-error :datum s :expected-type '(or sequence function hash-table)))
  (multiple-value-bind (state limit from-end step endp elt)
      (sequence:make-sequence-iterator s)
    (declare (function step endp elt))
    (let ((taken 0))
     (declare (fixnum taken))
     (flet ((step1 ()
             (if (funcall endp s state limit from-end)
                 (values nil nil)
                 (values (prog1 (funcall elt s state)
                           (incf taken)
                           (setf state (funcall step s state from-end)))
                         t))))
      (declare (inline step1))
      (make-iterator
       (lambda () (step1))
       :fold (lambda (k) (declare (function k))
               (loop (multiple-value-bind (x ok) (step1)
                       (unless ok (return))
                       (funcall k x))))
       :size-hint (lambda ()
                    (let ((n (handler-case (sequence:length s) (error () nil))))
                      (if n
                          (let ((r (cl:max 0 (- n taken)))) (values r r))
                          (values 0 nil)))))))))
