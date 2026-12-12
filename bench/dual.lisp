;;;; C. Dual iterator: one object carrying NEXT (pull) and FOLD (push) closures over
;;;;    shared state.  Consumers prefer FOLD; zip/take-style adapters use NEXT.
;;;;    This is the "dynamic" tier: what runs when a chain isn't visible at compile time.
(in-package #:seq-bench)
(declaim (optimize (speed 3) (safety 0) (debug 0)))

(defstruct (it (:constructor %it (next &optional fold)))
  (next nil :type function)
  (fold nil :type (or null function)))

(declaim (inline it-fold*))
(defun it-fold* (it)
  (or (it-fold it)
      (let ((nx (it-next it)))
        (lambda (k) (declare (function k))
          (loop (multiple-value-bind (x ok) (funcall nx)
                  (unless ok (return))
                  (funcall k x)))))))

(defun du-range (a &optional b)
  (declare (fixnum a))
  (if b
      (let ((b b)) (declare (fixnum b))
        (%it (lambda () (if (< a b) (values (prog1 a (incf a)) t) (values nil nil)))
             (lambda (k) (declare (function k))
               (loop while (< a b) do (let ((x a)) (incf a) (funcall k x))))))
      (%it (lambda () (values (prog1 a (incf a)) t))
           (lambda (k) (declare (function k))
             (loop (let ((x a)) (incf a) (funcall k x)))))))

(defun du-vector (v)
  (declare (simple-vector v))
  (let ((i 0)) (declare (fixnum i))
    (%it (lambda () (if (< i (length v)) (values (prog1 (svref v i) (incf i)) t) (values nil nil)))
         (lambda (k) (declare (function k))
           (loop while (< i (length v)) do (let ((x (svref v i))) (incf i) (funcall k x)))))))

(defun du-map (f src)
  (declare (function f))
  (let ((nx (it-next src)) (fd (it-fold* src)))
    (declare (function nx fd))
    (%it (lambda () (multiple-value-bind (x ok) (funcall nx)
                      (if ok (values (funcall f x) t) (values nil nil))))
         (lambda (k) (declare (function k))
           (flet ((s (x) (funcall k (funcall f x)))) (declare (dynamic-extent #'s))
             (funcall fd #'s))))))

(defun du-filter (p src)
  (declare (function p))
  (let ((nx (it-next src)) (fd (it-fold* src)))
    (declare (function nx fd))
    (%it (lambda () (loop (multiple-value-bind (x ok) (funcall nx)
                            (when (or (not ok) (funcall p x)) (return (values x ok))))))
         (lambda (k) (declare (function k))
           (flet ((s (x) (when (funcall p x) (funcall k x)))) (declare (dynamic-extent #'s))
             (funcall fd #'s))))))

(defun du-take (n src)
  (declare (fixnum n))
  (let ((nx (it-next src)) (fd (it-fold* src)))
    (declare (function nx fd))
    (%it (lambda () (if (<= n 0) (values nil nil) (progn (decf n) (funcall nx))))
         (lambda (k) (declare (function k))
           (when (> n 0)
             (block take
               (flet ((s (x) (decf n) (funcall k x) (when (<= n 0) (return-from take))))
                 (declare (dynamic-extent #'s))
                 (funcall fd #'s))))))))

(defun du-zip-with (f a b)
  (declare (function f))
  (let ((na (it-next a)) (nb (it-next b)))
    (declare (function na nb))
    (%it (lambda () (multiple-value-bind (x ok) (funcall na)
                      (if ok
                          (multiple-value-bind (y ok2) (funcall nb)
                            (if ok2 (values (funcall f x y) t) (values nil nil)))
                          (values nil nil)))))))

(defun du-sum (src)
  (let ((acc 0)) (declare (fixnum acc))
    (flet ((s (x) (incf acc (the fixnum x)))) (declare (dynamic-extent #'s))
      (funcall (it-fold* src) #'s))
    acc))

(defun du-find-if (p src)
  (declare (function p))
  (block find
    (flet ((s (x) (when (funcall p x) (return-from find x)))) (declare (dynamic-extent #'s))
      (funcall (it-fold* src) #'s))
    nil))

;;; ------------------------------------------------------------------
;;; D. Compile-time fusion.  FZ-SUM / FZ-FIND-IF are the same functions as the
;;; DU- consumers, plus compiler macros that rewrite a literal DU- chain into one
;;; TAGBODY loop (stream-fusion style, pull-shaped so ZIP fuses too).  Unknown
;;; sub-forms fall back to the runtime NEXT closure, so fusion never changes results.
;;; The expansion uses only LET*/TAGBODY/GO/LOOP, which conc's CPS transformer accepts.

(defun fz-sum (src) (du-sum src))
(defun fz-find-if (p src) (du-find-if p src))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *fz-sources* (make-hash-table)
    "Operator -> (lambda (form done) -> (values bindings decls next-form)).  Lets other
libraries (e.g. conc channels) add fusable sources.")

  (defun fn-call (f)
    "Return (values bindings caller): CALLER builds a call form to F, inlining literal lambdas."
    (cond ((and (consp f) (eq (car f) 'lambda))
           (values nil (lambda (&rest args) `(,f ,@args))))
          ((and (consp f) (eq (car f) 'function) (consp (second f)) (eq (car (second f)) 'lambda))
           (values nil (lambda (&rest args) `(,(second f) ,@args))))
          ((and (consp f) (eq (car f) 'function) (symbolp (second f)))
           (values nil (lambda (&rest args) `(,(second f) ,@args))))
          (t (let ((v (gensym "FN")))
               (values `((,v ,f)) (lambda (&rest args) `(funcall (the function ,v) ,@args)))))))

  (defun fz-expand (form done)
    "Return (values bindings declarations next-form).  NEXT-FORM yields the next
element or does (GO DONE)."
    (case (and (consp form) (car form))
      (du-range
       (destructuring-bind (a &optional b) (cdr form)
         (let ((i (gensym "I")) (e (gensym "END")))
           (if b
               (values `((,i ,a) (,e ,b)) `((fixnum ,i ,e))
                       `(if (< ,i ,e) (prog1 ,i (incf ,i)) (go ,done)))
               (values `((,i ,a)) `((fixnum ,i)) `(prog1 ,i (incf ,i)))))))
      (du-vector
       (let ((v (gensym "V")) (i (gensym "I")))
         (values `((,v ,(second form)) (,i 0)) `((simple-vector ,v) (fixnum ,i))
                 `(if (< ,i (length ,v)) (prog1 (svref ,v ,i) (incf ,i)) (go ,done)))))
      (du-map
       (destructuring-bind (f src) (cdr form)
         (multiple-value-bind (fb call) (fn-call f)
           (multiple-value-bind (b d n) (fz-expand src done)
             (values (append fb b) d (funcall call n))))))
      (du-filter
       (destructuring-bind (p src) (cdr form)
         (multiple-value-bind (fb call) (fn-call p)
           (multiple-value-bind (b d n) (fz-expand src done)
             ;; TAGBODY/GO rather than LOOP/RETURN: a block exit across a yield costs
             ;; conc's CPS transform a continuation per element; a GO does not.
             (let ((x (gensym "X")) (retry (gensym "RETRY")))
               (values (append fb b) d
                       `(let ((,x nil))
                          (tagbody ,retry
                             (setq ,x ,n)
                             (unless ,(funcall call x) (go ,retry)))
                          ,x)))))))
      (du-take
       (destructuring-bind (k src) (cdr form)
         (let ((c (gensym "N")))
           (multiple-value-bind (b d n) (fz-expand src done)
             (values (cons `(,c ,k) b) (cons `(fixnum ,c) d)
                     `(if (<= ,c 0) (go ,done) (progn (decf ,c) ,n)))))))
      (du-zip-with
       (destructuring-bind (f a b) (cdr form)
         (multiple-value-bind (fb call) (fn-call f)
           (multiple-value-bind (ba da na) (fz-expand a done)
             (multiple-value-bind (bb db nb) (fz-expand b done)
               (let ((x (gensym "X")))
                 (values (append fb ba bb) (append da db)
                         `(let ((,x ,na)) ,(funcall call x nb)))))))))
      (t
       (let ((nx (gensym "NEXT")) (x (gensym "X")) (ok (gensym "OK"))
             (ext (and (consp form) (symbolp (car form)) (gethash (car form) *fz-sources*))))
         (if ext
             (funcall ext form done)
             (values `((,nx (it-next ,form))) `((function ,nx))
                     `(multiple-value-bind (,x ,ok) (funcall ,nx) (if ,ok ,x (go ,done)))))))))

  (defun fz-sum-expansion (src)
    (let ((done (gensym "DONE")) (top (gensym "TOP")) (acc (gensym "ACC")))
      (multiple-value-bind (b d n) (fz-expand src done)
        `(let* ,b (declare ,@d)
           (let ((,acc 0)) (declare (fixnum ,acc))
             (tagbody ,top (incf ,acc (the fixnum ,n)) (go ,top) ,done)
             ,acc)))))

  (defun fz-for-each-expansion (var src body)
    (let ((done (gensym "DONE")) (top (gensym "TOP")))
      (multiple-value-bind (b d n) (fz-expand src done)
        `(let* ,b (declare ,@d)
           (tagbody ,top (let ((,var ,n)) ,@body) (go ,top) ,done))))))

(defmacro fz-do ((var src) &body body)
  "Fused DOSEQUENCE-style loop over a literal adapter chain (a real macro, so it also
expands inside conc's CPS transformer)."
  (fz-for-each-expansion var src body))

(define-compiler-macro fz-sum (src) (fz-sum-expansion src))

(define-compiler-macro fz-find-if (p src)
  (let ((done (gensym "DONE")) (top (gensym "TOP")) (blk (gensym "FIND")) (x (gensym "X")))
    (multiple-value-bind (pb call) (fn-call p)
      (multiple-value-bind (b d n) (fz-expand src done)
        `(block ,blk
           (let* (,@pb ,@b) (declare ,@d)
             (tagbody ,top (let ((,x ,n)) (when ,(funcall call x) (return-from ,blk ,x)))
                (go ,top) ,done))
           nil)))))

;;; ------------------------------------------------------------------
;;; E. Native CL sequence integration: the dual iterator wrapped in a SEQUENCE subclass
;;;    and consumed by CL:REDUCE / CL:FIND-IF.

;; E1: only the simple iterator protocol (generic function per step) - the default path
(defclass seq-simple (sequence standard-object) ((it :initarg :it :reader seq-it)))
;; E2: make-sequence-iterator returning closures (no generic dispatch per element)
(defclass seq-closures (sequence standard-object) ((it :initarg :it :reader seq-it)))
;; E3: E2 plus specialised SB-SEQUENCE:REDUCE / FIND-IF methods running FOLD directly
(defclass seq-fast (seq-closures) ())

(macrolet ((no-length (class)
             `(defmethod sb-sequence:length ((s ,class))
                (error 'sb-sequence:protocol-unimplemented
                       :datum s :expected-type 'sequence :operation 'length))))
  (no-length seq-simple)
  (no-length seq-closures))

(defmethod sb-sequence:make-simple-sequence-iterator ((s seq-simple) &key from-end start end)
  (declare (ignore from-end start end))
  (let* ((nx (it-next (seq-it s)))
         (state (multiple-value-call #'cons (funcall (the function nx)))))
    (values (cons state nx) nil nil)))
(defmethod sb-sequence:iterator-step ((s seq-simple) it from-end)
  (declare (ignore from-end))
  (let ((state (car it)))
    (multiple-value-bind (x ok) (funcall (the function (cdr it)))
      (setf (car state) x (cdr state) ok)))
  it)
(defmethod sb-sequence:iterator-endp ((s seq-simple) it limit from-end)
  (declare (ignore limit from-end))
  (not (cdr (car it))))
(defmethod sb-sequence:iterator-element ((s seq-simple) it)
  (car (car it)))

(defmethod sb-sequence:make-sequence-iterator ((s seq-closures) &key from-end start end)
  (declare (ignore from-end start end))
  (let ((nx (it-next (seq-it s))) (cur nil) (ok nil))
    (declare (function nx))
    (multiple-value-setq (cur ok) (funcall nx))
    (values nil nil nil
            (lambda (seq st fe) (declare (ignore seq fe)) (multiple-value-setq (cur ok) (funcall nx)) st)
            (lambda (seq st lim fe) (declare (ignore seq st lim fe)) (not ok))
            (lambda (seq st) (declare (ignore seq st)) cur)
            nil nil nil)))

(defmethod sb-sequence:reduce (function (s seq-fast) &key from-end (start 0) end initial-value key)
  (declare (ignore from-end start end key))
  (let ((f (the function function)) (acc initial-value))
    (flet ((s (x) (setf acc (funcall f acc x)))) (declare (dynamic-extent #'s))
      (funcall (it-fold* (seq-it s)) #'s))
    acc))

(defmethod sb-sequence:find-if (pred (s seq-fast) &key from-end start end key)
  (declare (ignore from-end start end key))
  (du-find-if (the function pred) (seq-it s)))
