;;;; Fusion: compiler macros and macros that rewrite a literal chain such as
;;;; (sum (map f (filter p (range n)))) into one TAGBODY/GO loop.  See docs/PLAN.md.
;;;;
;;;; The expansion is pull-shaped: every source and adapter is an expander that
;;;; returns (values BINDINGS DECLS NEXT-FORM).  NEXT-FORM is an expression that
;;;; yields the next element or does (GO DONE) when the stream is exhausted, so
;;;; zip and multi-iterable map fuse naturally.  Expanders are registered with
;;;; DEFINE-FUSION-SOURCE; consumers (fold, sum, ...) wrap a chain's NEXT-FORM in a loop.
;;;;
;;;; Extension API (for other libraries, e.g. seq/conc):
;;;;   DEFINE-FUSION-SOURCE         register an expander
;;;;   FUSION-EXPAND                expand a sub-form recursively
;;;;   FUSION-DEFER                 add a binding that runs after every argument was evaluated
;;;;   FUSION-FN-CALL               inline a function argument
;;;;   FUSION-EXPAND-CONSUMER       whole consumer form -> fused expansion, or NIL to decline
;;;;   FUSION-EXPAND-DO-ITER        the DO-ITER expansion
;;;; A consumer applied to a bare, unrecognized form such as (sum xs) is not fused:
;;;; the dynamic tier's FOLD path is at least as fast there.
;;;;
;;;; Templates use SETF, never SETQ, to assign several variables: ABCL's compiler
;;;; rejects a multi-pair SETQ that comes from a compiler-macro expansion.
(in-package #:seq)

;;; Clasp 2.6's compiler crashes (BIR verification) when constant folding deletes the
;;; slow branch of a fused loop, e.g. (find-if #'evenp (range 10)).  Hide the fast-path
;;; guard's value from it.  Other Lisps fold freely.
#+clasp (declaim (notinline %opaque))
#+clasp (defun %opaque (x) x)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *fusion-sources* (make-hash-table :test 'eq)
    "Operator -> (expander min-args max-args).  The expander is called with the
done tag and the call's arguments, and returns (values bindings decls next-form).")

  (defvar *fusion-consumers* (make-hash-table :test 'eq)
    "Consumer operator -> (function min-args max-args).  The function receives the
call's arguments and returns the fused expansion or NIL.")

  (defvar *fusion-env* nil "Macroexpansion environment of the form being fused.")
  (defvar *fusion-inits* nil "Deferred bindings (reversed); see FUSION-DEFER.")
  (defvar *fusion-init-decls* nil "Declarations of the deferred bindings (reversed).")
  (defvar *fusion-split* nil
    "True when the consumer builds its loop twice (see FUSE-LOOP): sources may then
emit a (%FZ-CHOICE fast slow) next-form and register a guard in *FUSION-GUARDS*.")
  (defvar *fusion-guards* nil "Forms that are true when the fast version of the loop is usable.")
  (defvar *fusion-top* nil "The consumer loop's top tag, for retries (see RETRY-FORM).")
  (defvar *fusion-outer* nil
    "True while expanding a node whose pull is the first thing the consumer's loop
does, so that retrying means (GO *FUSION-TOP*): no state of an enclosing adapter
has been touched yet.  Adapters pass it down only when that stays true.")
  (defvar *fusion-self-outer* nil "The value *FUSION-OUTER* had for the node being expanded.")
  (defvar *fusion-leaves* nil
    "(form . variable) for each runtime value bound by EXPAND-UNKNOWN, so that
FUSION-ENDLESS can test it with ENDLESS-P.")

  (defun fusion-choose (form which)
    "Replace every (%FZ-CHOICE fast slow) in FORM by the WHICH (:fast or :slow) branch."
    (cond ((atom form) form)
          ((eq (car form) 'quote) form)
          ((and (eq (car form) '%fz-choice) (consp (cdr form)))
           (fusion-choose (if (eq which :fast) (second form) (third form)) which))
          (t (cons (fusion-choose (car form) which) (fusion-choose (cdr form) which)))))

  (defun lambda-list-arity (lambda-list)
    "(values min max) argument counts of a lambda list with &optional and &rest only."
    (let ((min 0) (max 0) (mode :req))
      (dolist (x lambda-list (values min max))
        (case x
          (&optional (setf mode :opt))
          ((&rest &body) (return (values min nil)))
          ((&key &aux &allow-other-keys &whole &environment)
           (error "Unsupported lambda-list keyword ~S." x))
          (t (when (eq mode :req) (incf min))
             (incf max))))))

  (defun arity-ok-p (entry nargs)
    (and nargs (>= nargs (second entry)) (or (null (third entry)) (<= nargs (third entry)))))

  (defun fusion-defer (var form &optional (type t))
    "Bind VAR to FORM in the fused expansion's LET*, after the bindings that
evaluate the call's arguments (so argument forms run in their original order
before any SEQ call or argument check).  TYPE is declared when not T."
    (push `(,var ,form) *fusion-inits*)
    (unless (eq type t) (push `(type ,type ,var) *fusion-init-decls*))
    var)

  (defun fusion-fn-call (f &key nullable)
    "Prepare to call the function argument form F.  Returns (values bindings decls
caller): CALLER builds a call form to F, inlining literal lambdas and #'NAME;
any other form is evaluated once into a bound variable.  With NULLABLE a
runtime NIL means \"identity\" and CALLER must be given exactly one variable."
    (loop while (and (consp f) (symbolp (car f)) (not (member (car f) '(lambda function quote))))
          do (multiple-value-bind (expansion expanded) (macroexpand-1 f *fusion-env*)
               (unless expanded (return))
               (setf f expansion)))
    (let ((callee (cond ((and (consp f) (eq (car f) 'lambda)) f)
                        ((and (consp f) (eq (car f) 'function) (consp (cdr f)) (null (cddr f))
                              (second f)
                              (or (symbolp (second f))
                                  (and (consp (second f)) (eq (car (second f)) 'lambda))))
                         (second f)))))
      (cond ((and nullable (null f))
             (values nil nil (lambda (a) a)))
            (callee
             (values nil nil (lambda (&rest args) `(,callee ,@args))))
            (nullable
             (let ((v (gensym "FN")))
               (values `((,v (%fn-or-nil ,f))) `((type (or null function) ,v))
                       (lambda (a) `(if ,v (funcall ,v ,a) ,a)))))
            (t
             (let ((v (gensym "FN")))
               (values `((,v (ensure-fn ,f))) `((type function ,v))
                       (lambda (&rest args) `(funcall ,v ,@args))))))))

  (defun fusion-recognize (form)
    "FORM, macroexpanded until its operator is a registered fusion source, or NIL."
    (loop
      (unless (and (consp form) (symbolp (car form))) (return nil))
      (let ((entry (gethash (car form) *fusion-sources*)))
        (when entry
          (return (and (arity-ok-p entry (ignore-errors (list-length (cdr form)))) form)))
        (multiple-value-bind (expansion expanded) (macroexpand-1 form *fusion-env*)
          (unless expanded (return nil))
          (setf form expansion)))))

  (defun fusion-expand (form done)
    "Expand the source form FORM.  Returns (values bindings decls next-form);
NEXT-FORM yields the next element or does (GO DONE).  Forms that are not
fusable sources become runtime seqs with a list/simple-vector fast path."
    (let ((recognized (fusion-recognize form))
          (mine *fusion-outer*)
          (*fusion-outer* nil))
      (if recognized
          (let ((*fusion-self-outer* mine))
            (funcall (first (gethash (car recognized) *fusion-sources*)) done (cdr recognized)))
          (expand-unknown form done t))))

  (defparameter *fusion-array-types*
    '((simple-array (unsigned-byte 8) (*))
      (simple-array double-float (*))
      (simple-array fixnum (*))
      (simple-array character (*)))
    "Specialized array types that sources walk in place (besides lists and simple-vectors).")

  (defun fusion-distinct-array-types ()
    "*FUSION-ARRAY-TYPES* without the types this Lisp does not specialise: ABCL
upgrades FIXNUM and DOUBLE-FLOAT arrays to SIMPLE-VECTOR, and a type equal to an
earlier one is redundant.  Walking such a type would visit a vector twice."
    (let ((kept '()))
      (dolist (type *fusion-array-types* (nreverse kept))
        (unless (or (subtypep type 'simple-vector)
                    (cl:some (lambda (k) (subtypep type k)) kept))
          (push type kept)))))

  (defun empty-array (type)
    "A zero-length array of the simple-array TYPE, standing in for a value of another type."
    (make-array 0 :element-type (second type)))

  (defun expand-unknown (form done fast-paths)
    "Source for an arbitrary FORM.  With FAST-PATHS, lists and simple-vectors are
walked in place; everything else is pulled through (OPEN-NEXT (SEQ FORM))."
    (let ((v (gensym "V")) (nx (gensym "NX")) (x (gensym "X")) (ok (gensym "OK")))
      (push (cons form v) *fusion-leaves*)
      (flet ((pull ()
               `(multiple-value-bind (,x ,ok) (funcall ,nx) (if ,ok ,x (go ,done)))))
        (if (not fast-paths)
            (progn (fusion-defer nx `(locally (declare (notinline open-next)) (open-next (seq ,v))) 'function)
                   (values `((,v ,form)) nil (pull)))
            (let ((cur (gensym "CUR")) (vec (gensym "VEC"))
                  (n (gensym "N")) (i (gensym "I"))
                  ;; (type vec n i) for each specialized array type walked in place
                  (extra (loop for type in (fusion-distinct-array-types)
                               collect (list type (gensym "AV") (gensym "AN") (gensym "AI")))))
              ;; T, not LIST: a dotted tail must reach the TYPE-ERROR clause below
              ;; rather than be trusted as a list (CCL does not check SETQ types).
              (fusion-defer cur `(if (listp ,v) ,v nil) t)
              (fusion-defer vec `(if (simple-vector-p ,v) ,v #()) 'simple-vector)
              (fusion-defer n `(length ,vec) 'fixnum)
              (fusion-defer i 0 'fixnum)
              (loop for (type av an ai) in extra
                    do (fusion-defer av `(if (typep ,v ',type) ,v (load-time-value (empty-array ',type))) type)
                       (fusion-defer an `(length ,av) 'fixnum)
                       (fusion-defer ai 0 'fixnum))
              (fusion-defer nx `(#+clasp %opaque #-clasp progn
                                 (if (or (listp ,v) (simple-vector-p ,v)
                                         ,@(loop for (type) in extra collect `(typep ,v ',type)))
                                     nil
                                     (locally (declare (notinline open-next)) (open-next (seq ,v)))))
                            '(or null function))
              (values `((,v ,form)) nil
                      `(cond ((consp ,cur) (prog1 (car ,cur) (setq ,cur (cdr ,cur))))
                             (,cur (error 'type-error :datum ,cur :expected-type 'list))
                             ((< ,i ,n) (prog1 (svref ,vec ,i) (setq ,i (1+ ,i))))
                             ,@(loop for (nil av an ai) in extra
                                     collect `((< ,ai ,an) (prog1 (aref ,av ,ai) (setq ,ai (1+ ,ai)))))
                             (,nx ,(pull))
                             (t (go ,done))))))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defmacro define-fusion-source (name (done-var &rest lambda-list) &body body)
    "Register an expander so that forms (NAME ...) are fused into loops.
LAMBDA-LIST destructures the call's arguments (&optional and &rest only; calls
that do not fit are left as runtime seqs).  DONE-VAR is bound to the tag to
(GO) when the stream is exhausted.  BODY returns (values bindings decls next-form):
BINDINGS (var form) pairs for a LET* that evaluate the argument forms exactly once
and in order, DECLS for those variables, and NEXT-FORM an expression yielding the
next element or doing (GO DONE-VAR).  Expand argument sub-forms with FUSION-EXPAND
(append their bindings after your own, in argument order); use FUSION-DEFER for
state that must be created after all argument forms ran (conversions via SEQ,
argument checks); never expand a sub-form twice.  Adapters and sources use the
same protocol.  Use only TAGBODY/GO-style control flow in NEXT-FORM."
    (multiple-value-bind (min max) (lambda-list-arity lambda-list)
      (let ((args (gensym "ARGS")))
        `(eval-when (:compile-toplevel :load-toplevel :execute)
           (setf (gethash ',name *fusion-sources*)
                 (list (lambda (,done-var ,args)
                         (declare (ignorable ,done-var))
                         (destructuring-bind ,lambda-list ,args ,@body))
                       ,min ,max))
           ',name)))))

;;; Sources

(define-fusion-source seq (done x) (expand-unknown x done t))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun fixnum-step-p (step)
    (and (typep step 'fixnum) (/= step 0))))

(define-fusion-source range (done &rest args)
  (let* ((n (length args))
         (step (if (= n 3) (third args) 1)))
    (if (or (> n 3) (not (fixnum-step-p step)))
        (expand-unknown `(range ,@args) done nil)
        (let* ((start (if (>= n 2) (first args) 0))
               (end (case n (0 nil) (1 (first args)) (t (second args))))
               (a (gensym "A")) (e (gensym "E")) (i (gensym "I")) (lim (gensym "LIM"))
               (nx (gensym "NX")) (x (gensym "X")) (ok (gensym "OK"))
               (cmp (if (plusp step) '< '>))
               (infinite (null end)))
          (fusion-defer nx `(#+clasp %opaque #-clasp progn
                             (if ,(if infinite
                                     ;; The start must be 2^50 steps away from the fixnum
                                     ;; limit, so that I + STEP cannot overflow in practice
                                     ;; (a check in the loop costs up to 2x).
                                     (if (plusp step)
                                         `(and (typep ,a 'fixnum)
                                               (<= ,a ,(- most-positive-fixnum (* step (expt 2 50)))))
                                         `(and (typep ,a 'fixnum)
                                               (>= ,a ,(- most-negative-fixnum (* step (expt 2 50))))))
                                     `(and (typep ,a 'fixnum) (typep ,e 'fixnum)
                                           (typep (+ ,e ,step) 'fixnum)))
                                nil
                                (locally (declare (notinline open-next)) (open-next (range ,a ,e ,step)))))
                        '(or null function))
          (fusion-defer i `(if ,nx 0 (if (typep ,a 'fixnum) ,a 0)) 'fixnum)
          (unless infinite
            (fusion-defer lim `(if ,nx 0 (if (typep ,e 'fixnum) ,e 0)) 'fixnum))
          (let ((fast (if infinite
                          `(prog1 ,i (setq ,i (the fixnum (+ ,i ,step))))
                          `(if (,cmp ,i ,lim)
                               (prog1 ,i (setq ,i (the fixnum (+ ,i ,step))))
                               (go ,done))))
                (slow `(multiple-value-bind (,x ,ok) (funcall ,nx) (if ,ok ,x (go ,done)))))
            (cond (*fusion-split*
                   (push `(null ,nx) *fusion-guards*)
                   (values `((,a ,start) (,e ,end)) `((ignorable ,e))
                           `(%fz-choice ,fast (if ,nx ,slow ,fast))))
                  (t (values `((,a ,start) (,e ,end)) `((ignorable ,e))
                             `(if ,nx ,slow ,fast)))))))))

(define-fusion-source repeat (done x &optional (n nil n-p))
  (let ((xv (gensym "X")) (nv (gensym "N")) (c (gensym "C")))
    (if n-p
        (progn
          (fusion-defer c `(%count-arg ,nv 0 t) '(and fixnum unsigned-byte))
          (values `((,xv ,x) (,nv ,n)) nil
                  `(if (> ,c 0) (progn (setq ,c (1- ,c)) ,xv) (go ,done))))
        (values `((,xv ,x)) nil xv))))

(define-fusion-source iterate (done f seed)
  (multiple-value-bind (fb fd call) (fusion-fn-call f)
    (let ((cur (gensym "CUR")) (first (gensym "FIRST")))
      (values `(,@fb (,cur ,seed) (,first t)) fd
              `(progn (if ,first (setq ,first nil) (setq ,cur ,(funcall call cur)))
                      ,cur)))))

(define-fusion-source unfold (done f seed)
  (multiple-value-bind (fb fd call) (fusion-fn-call f)
    (let ((s (gensym "SEED")) (el (gensym "EL")) (ns (gensym "NS")) (ok (gensym "OK")))
      (values `(,@fb (,s ,seed)) fd
              `(multiple-value-bind (,el ,ns ,ok) ,(funcall call s)
                 (if ,ok (progn (setq ,s ,ns) ,el) (go ,done)))))))

(define-fusion-source from-fn (done thunk)
  (multiple-value-bind (fb fd call) (fusion-fn-call thunk)
    (let ((x (gensym "X")) (ok (gensym "OK")))
      (values fb fd
              `(multiple-value-bind (,x ,ok) ,(funcall call) (if ,ok ,x (go ,done)))))))

(define-fusion-source once (done x)
  (let ((xv (gensym "X")) (fresh (gensym "FRESH")))
    (values `((,xv ,x) (,fresh t)) nil
            `(if ,fresh (progn (setq ,fresh nil) ,xv) (go ,done)))))

(define-fusion-source empty (done) (values nil nil `(go ,done)))

;;; Adapters

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun wrap-child (src done bindings decls make-next &key (outer t))
    "Expand SRC, then return (values BINDINGS+child DECLS+child (MAKE-NEXT child-next)).
BINDINGS and DECLS (argument forms before SRC) come first.  OUTER is false for
adapters that change state before pulling SRC (so SRC must not retry via the top)."
    (multiple-value-bind (b d n)
        (let ((*fusion-outer* (and outer *fusion-self-outer*))) (fusion-expand src done))
      (values (append bindings b) (append decls d) (funcall make-next n))))

  (defun retry-form (x retry pull test)
    "An expression that pulls into the variable X until TEST (which may (GO RETRY))
lets the element through, and yields it."
    (if (and *fusion-self-outer* *fusion-top*)
        `(let ((,x ,pull))
           ,(subst *fusion-top* retry test)
           ,x)
        `(let ((,x nil))
           (tagbody ,retry
              (setq ,x ,pull)
              ,test)
           ,x))))

(define-fusion-source fmap (done f it &rest its)
  (multiple-value-bind (fb fd call) (fusion-fn-call f)
    (let ((bs fb) (ds fd) (ns '()))
      (dolist (s (cons it its))
        (multiple-value-bind (b d n)
            (let ((*fusion-outer* (and (null its) *fusion-self-outer*))) (fusion-expand s done))
          (setf bs (append bs b) ds (append ds d))
          (push n ns)))
      (values bs ds (apply call (nreverse ns))))))

(define-fusion-source zip (done it &rest its)
  (let ((bs '()) (ds '()) (ns '()))
    (dolist (s (cons it its))
      (multiple-value-bind (b d n) (fusion-expand s done)
        (setf bs (append bs b) ds (append ds d))
        (push n ns)))
    (values bs ds `(list ,@(nreverse ns)))))

(define-fusion-source filter (done p it)
  (multiple-value-bind (fb fd call) (fusion-fn-call p)
    (wrap-child it done fb fd
                (lambda (n)
                  (let ((x (gensym "X")) (retry (gensym "RETRY")))
                    (retry-form x retry n `(unless ,(funcall call x) (go ,retry))))))))

(define-fusion-source filter-map (done f it)
  (multiple-value-bind (fb fd call) (fusion-fn-call f)
    (wrap-child it done fb fd
                (lambda (n)
                  (let ((y (gensym "Y")) (r (gensym "R")) (retry (gensym "RETRY")))
                    (retry-form y retry `(let ((,r ,n)) ,(funcall call r))
                                `(unless ,y (go ,retry))))))))

(define-fusion-source map-while (done f it)
  (multiple-value-bind (fb fd call) (fusion-fn-call f)
    (wrap-child it done fb fd
                (lambda (n)
                  (let ((y (gensym "Y")) (x (gensym "X")))
                    `(let* ((,x ,n) (,y ,(funcall call x)))
                       (if ,y ,y (go ,done))))))))

(define-fusion-source take-while (done p it)
  (multiple-value-bind (fb fd call) (fusion-fn-call p)
    (wrap-child it done fb fd
                (lambda (n)
                  (let ((x (gensym "X")))
                    `(let ((,x ,n)) (if ,(funcall call x) ,x (go ,done))))))))

(define-fusion-source tap (done f it)
  (multiple-value-bind (fb fd call) (fusion-fn-call f)
    (wrap-child it done fb fd
                (lambda (n)
                  (let ((x (gensym "X")))
                    `(let ((,x ,n)) ,(funcall call x) ,x))))))

;; SCAN keeps its accumulator in the loop; it yields each new accumulator.
(define-fusion-source scan (done f init it)
  (multiple-value-bind (fb fd call) (fusion-fn-call f)
    (let ((acc (gensym "ACC")))
      (wrap-child it done `(,@fb (,acc ,init)) fd
                  (lambda (child)
                    (let ((x (gensym "X")))
                      `(let ((,x ,child)) (setq ,acc ,(funcall call acc x)))))))))

;; DEDUP fuses when its keyword arguments are literal :TEST / :KEY pairs (each
;; given once); otherwise the whole call stays a runtime seq.
(define-fusion-source dedup (done it &rest keys)
  (if (not (and (evenp (length keys))
                (loop for (k) on keys by #'cddr always (member k '(:test :key)))
                (<= (cl:count :test keys) 1) (<= (cl:count :key keys) 1)))
      (expand-unknown `(dedup ,it ,@keys) done nil)
      ;; The iterable is the first argument, so its forms run first; then the
      ;; keyword arguments in the order given, as in a call.
      (multiple-value-bind (cb cd cn)
          (let ((*fusion-outer* *fusion-self-outer*)) (fusion-expand it done))
        (let ((test-call nil) (key-call (lambda (a) a)) (bs cb) (ds cd)
              (last (gensym "LAST")) (has (gensym "HAS")))
          (loop for (k v) on keys by #'cddr
                do (multiple-value-bind (b d call)
                       (if (eq k :test) (fusion-fn-call v) (fusion-fn-call v :nullable t))
                     (setf bs (append bs b) ds (append ds d))
                     (if (eq k :test) (setf test-call call) (setf key-call call))))
          (unless test-call (setf test-call (lambda (a b) `(eql ,a ,b))))
          (setf bs (append bs `((,last nil) (,has nil))))
          (let ((x (gensym "X")) (kx (gensym "KX")) (retry (gensym "RETRY")))
            (values bs ds
                    (retry-form x retry cn
                                `(let ((,kx ,(funcall key-call x)))
                                   (if (and ,has ,(funcall test-call last kx))
                                       (go ,retry)
                                       (setf ,last ,kx ,has t))))))))))

(define-fusion-source take (done n it)
  (let ((nv (gensym "N")) (c (gensym "C")))
    (wrap-child it done `((,nv ,n)) nil
                (lambda (child)
                  (fusion-defer c `(%count-arg ,nv 0 nil) '(and fixnum unsigned-byte))
                  `(if (<= ,c 0) (go ,done) (progn (setq ,c (1- ,c)) ,child)))
                :outer nil)))

(define-fusion-source skip (done n it)
  (let ((nv (gensym "N")) (c (gensym "C")))
    (wrap-child it done `((,nv ,n)) nil
                (lambda (child)
                  (fusion-defer c `(%count-arg ,nv 0 nil) '(and fixnum unsigned-byte))
                  (let ((x (gensym "X")) (retry (gensym "RETRY")))
                    (retry-form x retry child
                                `(when (> ,c 0) (setq ,c (1- ,c)) (go ,retry))))))))

(define-fusion-source skip-while (done p it)
  (multiple-value-bind (fb fd call) (fusion-fn-call p)
    (let ((skipping (gensym "SKIPPING")))
      (wrap-child it done `(,@fb (,skipping t)) fd
                  (lambda (child)
                    (let ((x (gensym "X")) (retry (gensym "RETRY")))
                      (retry-form x retry child
                                  `(when ,skipping
                                     (if ,(funcall call x) (go ,retry) (setq ,skipping nil))))))))))

(define-fusion-source step-by (done n it)
  (let ((nv (gensym "N")) (stride (gensym "STRIDE")) (c (gensym "C")))
    (wrap-child it done `((,nv ,n)) nil
                (lambda (child)
                  (fusion-defer stride `(%count-arg ,nv 1 nil) '(and fixnum unsigned-byte))
                  (fusion-defer c 0 '(and fixnum unsigned-byte))
                  (let ((x (gensym "X")) (retry (gensym "RETRY")))
                    (retry-form x retry child
                                `(if (eql ,c 0)
                                     (setq ,c (1- ,stride))
                                     (progn (setq ,c (1- ,c)) (go ,retry)))))))))

(define-fusion-source enumerate (done it)
  (let ((i (gensym "I")))
    (wrap-child it done `((,i 0)) `((type fixnum ,i))
                (lambda (child)
                  (let ((x (gensym "X")))
                    `(let ((,x ,child))
                       (cons (prog1 ,i (setq ,i (1+ ,i))) ,x)))))))

(define-fusion-source chain (done &rest its)
  (if (null its)
      (values nil nil `(go ,done))
      (let ((bs '()) (ds '()) (x (gensym "X")) (ph (gensym "PH")) (out (gensym "OUT"))
            (pulls '()) (dispatch '()) (k 0))
        ;; Each part gets its own exhaustion tag, which advances to the next part.
        (dolist (s its)
          (let ((e (gensym "E")) (p (gensym "P")))
            (multiple-value-bind (b d n) (fusion-expand s e)
              (setf bs (append bs b) ds (append ds d))
              (push `(,k (go ,p)) dispatch)
              (push p pulls)
              (push `(setq ,x ,n) pulls)
              (push `(go ,out) pulls)
              (push e pulls)
              (push `(setq ,ph ,(1+ k)) pulls))
            (incf k)))
        (values (append `((,ph 0) (,x nil)) bs) `((type fixnum ,ph) ,@ds)
                `(progn
                   (tagbody
                      (case ,ph ,@(nreverse dispatch) (t (go ,done)))
                      ,@(nreverse pulls)
                      (go ,done)
                      ,out)
                   ,x)))))

;;; (map 'seq:seq f ...) is FMAP; any other result type is a runtime value.

(define-fusion-source map (done result-type f it &rest its)
  (if (and (consp result-type) (eq (car result-type) 'quote) (eq (second result-type) 'seq)
           (null (cddr result-type)))
      (funcall (first (gethash 'fmap *fusion-sources*)) done (list* f it its))
      (expand-unknown `(map ,result-type ,f ,it ,@its) done t)))

;;; Bounding indices (:start/:end) of CL-style consumers.  (%WINDOW seq start end
;;; ss strict) applies START and END (variables or constants, bound after SEQ) to
;;; SEQ.  SS is bound to the checked start, so a consumer can add it to an index.

(define-fusion-source %window (done seq sv ev ss strict)
  (let ((idx (gensym "IDX")) (e (gensym "E")) (x (gensym "X")) (again (gensym "AGAIN"))
        (out (gensym "OUT")) (exh (gensym "EXH")))
    (if (fusion-recognize seq)
        ;; A literal chain is a seq: no length to check against.
        (multiple-value-bind (b d n) (let ((*fusion-outer* nil)) (fusion-expand seq done))
          (fusion-defer ss `(%count-arg ,sv 0 nil) 'fixnum)
          (fusion-defer e `(%window-end :chain ,ss ,ev ,strict) 'fixnum)
          (fusion-defer idx 0 'fixnum)
          (values b d
                  `(let ((,x nil))
                     (tagbody
                      ,again
                        (when (>= ,idx ,e) (go ,done))
                        (setq ,x ,n)
                        (setq ,idx (1+ ,idx))
                        (when (<= ,idx ,ss) (go ,again)))
                     ,x)))
        (let ((sq (gensym "SQ")) (need (gensym "NEED")))
          (fusion-defer ss `(%count-arg ,sv 0 nil) 'fixnum)
          (fusion-defer e `(%window-end ,sq ,ss ,ev ,strict) 'fixnum)
          (fusion-defer need `(%window-need ,sq ,ss ,ev ,strict) 'fixnum)
          (fusion-defer idx 0 'fixnum)
          (multiple-value-bind (b d n) (let ((*fusion-outer* nil)) (fusion-expand sq exh))
            (values `((,sq ,seq) ,@b) d
                    `(let ((,x nil))
                       (tagbody
                        ,again
                          (when (>= ,idx ,e) (go ,done))
                          (setq ,x ,n)
                          (setq ,idx (1+ ,idx))
                          (when (<= ,idx ,ss) (go ,again))
                          (go ,out)
                        ,exh
                          (when (< ,idx ,need) (%bounds-error ,sq ,sv ,ev))
                          (go ,done)
                        ,out)
                       ,x)))))))

;;; Endlessness of a literal chain (see docs/endless.md).  FUSION-ENDLESS
;;; returns T when the chain is statically known never to end, NIL when it is
;;; not known to, or a form testing the runtime values the answer depends on.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *endless-rules*
    '((iterate . t) (take . nil) (take-while . nil) (map-while . nil)
      (zip . :all) (chain . :any) (fmap . :fmap) (map . :map)
      (range . :range) (repeat . :repeat) (cycle . :cycle) (%window . :window)
      (seq . 0) (enumerate . 0) (dedup . 0) (flatten . 0)
      (filter . 1) (filter-map . 1) (skip . 1) (skip-while . 1) (step-by . 1)
      (tap . 1) (flat-map . 1) (chunks . 1) (windows . 1) (split . 1) (split-if . 1)
      (scan . 2))
    "Operator -> how its endlessness follows from its arguments: T or NIL, the
index of the iterable argument whose mark it keeps, or a keyword for the special
cases in FUSION-ENDLESS.  Operators not listed are not known to be endless.")

  (defun endless-or (xs)
    (let ((xs (remove nil xs)))
      (cond ((member t xs) t) ((null xs) nil) ((null (cdr xs)) (car xs)) (t `(or ,@xs)))))

  (defun endless-and (xs)
    (if (member nil xs)
        nil
        (let ((xs (remove t xs)))
          (cond ((null xs) t) ((null (cdr xs)) (car xs)) (t `(and ,@xs))))))

  (defun constant-nil-p (form)
    (and (constantp form *fusion-env*) (null (eval form))))

  (defun fusion-endless (form)
    "T, NIL or a test form (see above) for the source FORM."
    (let* ((leaf (cdr (assoc form *fusion-leaves* :test #'eq)))
           (dynamic (and leaf `(%leaf-endless-p ,leaf)))
           (rule-form (loop for f = form then (macroexpand-1 f *fusion-env*)
                            while (and (consp f) (symbolp (car f)))
                            when (assoc (car f) *endless-rules*) return f
                            unless (macro-function (car f) *fusion-env*) return nil))
           (static
             (when rule-form
               (let ((rule (cdr (assoc (car rule-form) *endless-rules*)))
                     (args (cdr rule-form)))
                 (flet ((arg (i) (and (< i (length args)) (fusion-endless (cl:nth i args)))))
                   (case rule
                     ((t) t)
                     ((nil) nil)
                     (:all (endless-and (cl:map 'list #'fusion-endless args)))
                     (:any (endless-or (cl:map 'list #'fusion-endless args)))
                     (:fmap (endless-and (cl:map 'list #'fusion-endless (cdr args))))
                     (:map (and (equal (first args) ''seq)
                                (endless-and (cl:map 'list #'fusion-endless (cddr args)))))
                     (:range (case (length args)
                               (0 t)
                               (1 (constant-nil-p (first args)))
                               (t (constant-nil-p (second args)))))
                     (:repeat (or (null (cdr args)) (constant-nil-p (second args))))
                     (:cycle (let ((a (first args)))
                               (or (eq (arg 0) t)
                                   (and (constantp a *fusion-env*) (consp (eval a))))))
                     ;; (%window seq start end ss strict): bounded when END is given
                     (:window (let ((ev (third args)))
                                (cond ((null ev) (arg 0))
                                      ((symbolp ev) (endless-and (list `(null ,ev) (arg 0))))
                                      (t nil))))
                     (t (arg rule))))))))
      (cond ((eq static t) t)
            ((and static dynamic) `(or ,static ,dynamic))
            (t (or static dynamic)))))

  (define-condition endless-seq-style-warning (style-warning)
    ((form :initarg :form :reader endless-seq-style-warning-form)
     (operation :initarg :operation :reader endless-seq-style-warning-operation))
    (:report (lambda (c s)
               (format s "~S never returns: its input ~S never ends.  ~
                          Bound it with TAKE or TAKE-WHILE."
                       (endless-seq-style-warning-operation c)
                       (endless-seq-style-warning-form c))))))

;;; Consumers

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defmacro define-fusion-consumer (name lambda-list &body body)
    "Register the fused expansion of consumer NAME and the compiler macro that uses it."
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (setf (gethash ',name *fusion-consumers*)
               (list (lambda ,lambda-list ,@body)
                     ,@(multiple-value-list (lambda-list-arity lambda-list)))))
       (define-compiler-macro ,name (&whole form &rest args &environment env)
         (declare (ignore args))
         (or (fusion-expand-consumer form env) form))))

  (defun fusion-expand-consumer (form &optional env)
    "Fuse the consumer call FORM, e.g. (sum (map f (range n))), into a single loop.
Returns the expansion, or NIL to decline (unknown consumer, bad arguments, or a
source that is not a recognizable chain).  ENV is the macroexpansion environment."
    (let ((entry (and (consp form) (symbolp (car form))
                      (gethash (car form) *fusion-consumers*))))
      (when (and entry (arity-ok-p entry (ignore-errors (list-length (cdr form)))))
        (let ((*fusion-env* env) (*fusion-inits* nil) (*fusion-init-decls* nil)
              (*fusion-split* t) (*fusion-guards* nil) (*fusion-leaves* nil))
          (apply (first entry) (cdr form))))))

  (defun fuse-loop (src &key pre post decls body check)
    "Wrap the chain SRC in a LET*.  PRE and POST are binding lists evaluated before
and after SRC's argument forms; BODY is called with (next-form top-tag done-tag)
and returns the form that runs the loop.  Returns NIL unless SRC is a fusable chain.
CHECK names a consumer that must reach the end of SRC: the loop then signals
ENDLESS-SEQ-ERROR first when SRC never ends (with a compile-time style warning
when that is known statically)."
    (let ((orig src) (src (fusion-recognize src)))
      (when src
        (let ((done (gensym "DONE")) (top (gensym "TOP")))
          (multiple-value-bind (b d n)
              (let ((*fusion-outer* t) (*fusion-top* top)) (fusion-expand src done))
            `(let* (,@pre ,@b ,@post ,@(reverse *fusion-inits*))
               (declare ,@decls ,@d ,@(reverse *fusion-init-decls*))
               ,@(let ((e (and check (fusion-endless orig))))
                   (when (eq e t)
                     (warn 'endless-seq-style-warning :form orig :operation check))
                   (when e
                     `((when (and *check-endless* ,e) (%endless-seq-error nil ',check)))))
               ,(if *fusion-guards*
                    `(if (and ,@(reverse *fusion-guards*))
                         ,(funcall body (fusion-choose n :fast) top done)
                         ,(funcall body (fusion-choose n :slow) top done))
                    (funcall body n top done)))))))))

(defmacro fuse-body ((n top done) &body forms)
  "The loop-building function for FUSE-LOOP."
  `(lambda (,n ,top ,done) (declare (ignorable ,n ,top ,done)) ,@forms))

(define-fusion-consumer fold (f init it)
  (multiple-value-bind (fb fd call) (fusion-fn-call f)
    (let ((acc (gensym "ACC")) (x (gensym "X")))
      (fuse-loop it :check 'fold :pre `(,@fb (,acc ,init)) :decls fd
                    :body (fuse-body (n top done)
                            `(progn (tagbody ,top
                                       (let ((,x ,n)) (setq ,acc ,(funcall call acc x)))
                                       (go ,top) ,done)
                                    ,acc))))))

;;; CL-style keyword arguments.  A consumer fuses only when every keyword is a
;;; literal keyword that is allowed for it and appears once, and :from-end is a
;;; literal T or NIL; otherwise it declines and the function runs.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun literal-boolean (form)
    "(values value known-p) for the literal booleans T, NIL, 'T and 'NIL."
    (cond ((member form '(t nil)) (values form t))
          ((and (consp form) (eq (car form) 'quote) (member (second form) '(t nil)))
           (values (second form) t))
          (t (values nil nil))))

  (defun cl-keys (keys allowed)
    "Parse the keyword arguments KEYS of a CL-style call.  Returns (values PARSED
FROM-END OK): PARSED is a list of (keyword form) in written order without
:FROM-END, whose literal boolean value is FROM-END.  OK is NIL (decline) unless
every keyword is in ALLOWED and unique, :FROM-END is a literal boolean and
:TEST and :TEST-NOT are not both given."
    (let ((seen '()) (parsed '()) (from-end nil))
      (loop
        (when (null keys) (return))
        (unless (and (consp (cdr keys)) (member (first keys) allowed)
                     (not (member (first keys) seen)))
          (return-from cl-keys (values nil nil nil)))
        (push (first keys) seen)
        (if (eq (first keys) :from-end)
            (multiple-value-bind (v known) (literal-boolean (second keys))
              (unless known (return-from cl-keys (values nil nil nil)))
              (setf from-end v))
            (push (list (first keys) (second keys)) parsed))
        (setf keys (cddr keys)))
      ;; both given: undefined in CLHS 17.2.1, so warn and decline; the call signals
      (when (and (member :test seen) (member :test-not seen))
        (warn "Both :TEST and :TEST-NOT were supplied (undefined in CLHS 17.2.1).")
        (return-from cl-keys (values nil nil nil)))
      (values (nreverse parsed) from-end t)))

  (defun fusion-test-call (f negate)
    "Like FUSION-FN-CALL for a :TEST/:TEST-NOT argument F, where a runtime NIL
means EQL.  CALLER takes the item and the (keyed) element."
    (flet ((wrap (form) (if negate `(not ,form) form)))
      (cond ((null f) (values nil nil (lambda (item x) `(eql ,item ,x))))
            ((and (consp f) (member (car f) '(lambda function)))
             (multiple-value-bind (b d call) (fusion-fn-call f)
               (values b d (lambda (item x) (wrap (funcall call item x))))))
            (t (let ((v (gensym "TEST")))
                 (values `((,v (%fn-or-nil ,f))) `((type (or null function) ,v))
                         (lambda (item x)
                           `(if ,v ,(wrap `(funcall ,v ,item ,x)) (eql ,item ,x)))))))))

  (defun cl-key-plan (parsed seq strict)
    "Bind the keyword arguments PARSED (see CL-KEYS), in written order.  Returns a
plist: :POST bindings, :DECLS, :KEY (element form -> keyed form), :TEST (item and
keyed form -> test form), :SOURCE (SEQ, wrapped in %WINDOW when :START or :END is
given), :SS (the variable holding the checked start, or NIL), :IV (the variable
holding :INITIAL-VALUE, or NIL)."
    (let ((post '()) (decls '()) (key (lambda (x) x)) (test nil)
          (sv nil) (ev nil) (iv nil) (ss (gensym "SS")))
      (dolist (kw parsed)
        (destructuring-bind (k form) kw
          (ecase k
            (:key (multiple-value-bind (b d call) (fusion-fn-call form :nullable t)
                    (setf post (append post b) decls (append decls d) key call)))
            ((:test :test-not)
             (multiple-value-bind (b d call) (fusion-test-call form (eq k :test-not))
               (setf post (append post b) decls (append decls d))
               (when (or (null test) form) (setf test call))))
            (:start (setf sv (gensym "START") post (append post `((,sv ,form)))))
            (:end (setf ev (gensym "END") post (append post `((,ev ,form)))))
            (:initial-value (setf iv (gensym "IV") post (append post `((,iv ,form))))))))
      (list :post post :decls decls :key key
            :test (or test (nth-value 2 (fusion-test-call nil nil)))
            :source (if (or sv ev) `(%window ,seq ,(or sv 0) ,ev ,ss ,strict) seq)
            :ss (and (or sv ev) ss) :iv iv))))

(define-fusion-consumer reduce (f seq &rest keys)
  (multiple-value-bind (parsed from-end ok)
      (cl-keys keys '(:key :start :end :initial-value :from-end))
    (when (and ok (not from-end))
      (multiple-value-bind (fb fd call) (fusion-fn-call f)
        (let* ((plan (cl-key-plan parsed seq t))
               (key (getf plan :key)) (iv (getf plan :iv))
               (acc (gensym "ACC")) (have (gensym "HAVE")) (x (gensym "X")))
          (fuse-loop (getf plan :source) :check 'reduce :pre fb :post (getf plan :post)
                                         :decls (append fd (getf plan :decls))
            :body (fuse-body (n top done)
                    (if iv
                        `(let ((,acc ,iv))
                           (tagbody ,top
                              (let ((,x ,n)) (setq ,acc ,(funcall call acc (funcall key x))))
                              (go ,top) ,done)
                           ,acc)
                        `(let ((,acc nil) (,have nil))
                           (tagbody ,top
                              (let ((,x ,n))
                                (if ,have
                                    (setq ,acc ,(funcall call acc (funcall key x)))
                                    (setf ,acc ,(funcall key x) ,have t)))
                              (go ,top) ,done)
                           (if ,have ,acc ,(funcall call)))))))))))

(define-fusion-consumer for-each (f it)
  (multiple-value-bind (fb fd call) (fusion-fn-call f)
    (let ((x (gensym "X")))
      (fuse-loop it :pre fb :decls fd
                    :body (fuse-body (n top done)
                            `(progn (tagbody ,top
                                       (let ((,x ,n)) ,(funcall call x))
                                       (go ,top) ,done)
                                    nil))))))

(define-fusion-consumer collect (it &optional (type nil type-p))
  (let* ((literal (cond ((not type-p) 'list)
                        ((and (consp type) (eq (car type) 'quote)
                              (member (second type) '(list vector simple-vector)))
                         (second type))))
         (acc (gensym "ACC")) (x (gensym "X")) (ty (gensym "TYPE")))
    (cond
      ((eq literal 'list)
       (fuse-loop it :check 'collect :pre `((,acc nil))
                     :body (fuse-body (n top done)
                             `(progn (tagbody ,top
                                        (let ((,x ,n)) (setq ,acc (cons ,x ,acc)))
                                        (go ,top) ,done)
                                     (nreverse ,acc)))))
      (literal
       (let ((v (gensym "V")) (len (gensym "LEN")) (i (gensym "I")))
         (fuse-loop it :check 'collect :pre `((,v (make-array 16)) (,len 16) (,i 0))
                       :decls `((type simple-vector ,v) (type fixnum ,len ,i))
                       :body (fuse-body (n top done)
                               `(progn (tagbody ,top
                                          (let ((,x ,n))
                                            (when (= ,i ,len)
                                              (setf ,len (* 2 ,len)
                                                    ,v (replace (make-array ,len) ,v)))
                                            (setf (svref ,v ,i) ,x)
                                            (setq ,i (1+ ,i)))
                                          (go ,top) ,done)
                                       (if (= ,i ,len) ,v (subseq ,v 0 ,i)))))))
      (t
       (fuse-loop it :check 'collect :pre `((,acc nil)) :post `((,ty ,type))
                     :body (fuse-body (n top done)
                             `(progn (tagbody ,top
                                        (let ((,x ,n)) (setq ,acc (cons ,x ,acc)))
                                        (go ,top) ,done)
                                     (collect (nreverse ,acc) ,ty))))))))

(declaim (notinline %sum-add))
(defun %sum-add (a b)
  "Generic addition for the non-fixnum phase of fused SUM (not inlined, so that
constant non-numbers do not make the compiler emit type-conflict warnings)."
  (+ a b))

(define-fusion-consumer sum (it)
  ;; Phase one adds fixnums into the fixnum FA, spilling to the generic ACC on
  ;; overflow.  The first non-fixnum flushes FA and continues with plain generic
  ;; addition (phase two), so the sequence of intermediate sums is unchanged.
  (let ((acc (gensym "ACC")) (fa (gensym "FA")) (x (gensym "X")) (r (gensym "R"))
        (slow (gensym "SLOW")))
    (fuse-loop it :check 'sum :pre `((,acc 0) (,fa 0))
                  :decls `((type fixnum ,fa))
                  :body (fuse-body (n top done)
                          `(progn (tagbody ,top
                                     (let ((,x ,n))
                                       (if (typep ,x 'fixnum)
                                           (let ((,r (+ ,fa ,x)))
                                             (declare (type (signed-byte 64) ,r))
                                             (if (typep ,r 'fixnum)
                                                 (setq ,fa ,r)
                                                 (setf ,acc (+ ,acc ,r) ,fa 0))
                                             (go ,top))
                                           (setf ,acc (%sum-add (+ ,acc ,fa) ,x) ,fa 0)))
                                   ,slow
                                     (let ((,x ,(subst slow top n))) (setq ,acc (%sum-add ,acc ,x)))
                                     (go ,slow)
                                   ,done)
                                  (+ ,acc ,fa))))))

(define-fusion-consumer product (it)
  (let ((acc (gensym "ACC")) (x (gensym "X")))
    (fuse-loop it :check 'product :pre `((,acc 1))
                  :body (fuse-body (n top done)
                          `(progn (tagbody ,top
                                     (let ((,x ,n)) (setq ,acc (* ,acc (the number ,x))))
                                     (go ,top) ,done)
                                  ,acc)))))

(define-fusion-consumer size (it)
  (let ((c (gensym "C")) (x (gensym "X")))
    (fuse-loop it :check 'size :pre `((,c 0)) :decls `((type fixnum ,c))
                  :body (fuse-body (n top done)
                          `(progn (tagbody ,top
                                     (let ((,x ,n)) (declare (ignore ,x)) (setq ,c (1+ ,c)))
                                     (go ,top) ,done)
                                  ,c)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun fuse-search (kind sense head seq keys)
    "The fused FIND, POSITION or COUNT (KIND) with the item or predicate form HEAD.
SENSE is :ITEM (HEAD is an item, with :TEST/:TEST-NOT), :IF or :IF-NOT.
Returns NIL (decline) for keywords that cannot be fused."
    (multiple-value-bind (parsed from-end ok)
        (cl-keys keys (if (eq sense :item)
                          '(:key :test :test-not :start :end :from-end)
                          '(:key :start :end :from-end)))
      (when ok
        (let ((iv (gensym "ITEM")) (pre '()) (decls '()) (call nil))
          (if (eq sense :item)
              (setf pre `((,iv ,head)))
              (multiple-value-bind (b d c) (fusion-fn-call head)
                (setf pre b decls d call c)))
          (let* ((plan (cl-key-plan parsed seq (or from-end (eq kind :count))))
                 (key (getf plan :key)) (ss (getf plan :ss))
                 (res (gensym "RES")) (found (gensym "FOUND")) (i (gensym "I"))
                 (x (gensym "X")) (kx (gensym "KX"))
                 (stop (not (or from-end (eq kind :count)))))
            (flet ((loop-form (n top done hit finish)
                     `(progn (tagbody ,top
                                (let* ((,x ,n) (,kx ,(funcall key x)))
                                  (declare (ignorable ,kx))
                                  (when ,(ecase sense
                                           (:item (funcall (getf plan :test) iv kx))
                                           (:if (funcall call kx))
                                           (:if-not `(not ,(funcall call kx))))
                                    ,hit
                                    ,@(when stop `((go ,done)))))
                                (setq ,i (1+ ,i))
                                (go ,top) ,done)
                             ,finish)))
              (fuse-loop (getf plan :source)
                         :pre `(,@pre (,res ,(if (eq kind :count) 0 nil)) (,found nil) (,i 0))
                         :post (getf plan :post)
                         :decls `((type fixnum ,i) ,@(and (eq kind :count) `((type fixnum ,res)))
                                  (ignorable ,found ,i) ,@decls ,@(getf plan :decls))
                         :body (fuse-body (n top done)
                                 (ecase kind
                                   (:find (loop-form n top done `(setf ,res ,x ,found t)
                                                     `(values ,res ,found)))
                                   (:position (loop-form n top done `(setf ,res ,i ,found t)
                                                         `(and ,found ,(if ss `(+ ,res ,ss) res))))
                                   (:count (loop-form n top done `(setq ,res (1+ ,res)) res))))))))))))

(macrolet ((def (name kind sense)
             `(define-fusion-consumer ,name (head seq &rest keys)
                (fuse-search ,kind ,sense head seq keys))))
  (def find :find :item) (def find-if :find :if) (def find-if-not :find :if-not)
  (def position :position :item) (def position-if :position :if)
  (def position-if-not :position :if-not)
  (def count :count :item) (def count-if :count :if) (def count-if-not :count :if-not))

;;; (map 'list f xs ...) is a COLLECT over FMAP.
(define-fusion-consumer map (type f seq &rest seqs)
  (let ((ty (cond ((null type) :nil)
                  ((and (consp type) (eq (car type) 'quote) (null (cddr type))
                        (member (second type) '(nil seq list vector simple-vector string)))
                   (or (second type) :nil)))))
    (case ty
      ((nil) nil)
      (:nil `(for-each #'identity (fmap ,f ,seq ,@seqs)))
      (seq `(fmap ,f ,seq ,@seqs))
      (t `(collect (fmap ,f ,seq ,@seqs) ',ty)))))

;;; Several iterables are zipped by FMAP with PRED, and the results tested by IDENTITY.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun fuse-quantifier (kind pred seq seqs)
    (multiple-value-bind (pred src) (if seqs
                                        (values '#'identity `(fmap ,pred ,seq ,@seqs))
                                        (values pred seq))
      (multiple-value-bind (fb fd call) (fusion-fn-call pred)
        (let* ((res (gensym "RES")) (v (gensym "V")) (x (gensym "X"))
               (somep (member kind '(some notany))))
          (fuse-loop src :pre `(,@fb (,res ,(not somep))) :decls fd
                         :body (fuse-body (n top done)
                                 `(progn (tagbody ,top
                                            (let* ((,x ,n) (,v ,(funcall call x)))
                                              ,(if somep
                                                   `(when ,v (setq ,res ,v) (go ,done))
                                                   `(unless ,v (setq ,res nil) (go ,done))))
                                            (go ,top) ,done)
                                         ,(if (member kind '(notany notevery)) `(not ,res) res)))))))))

(macrolet ((def (name)
             `(define-fusion-consumer ,name (pred seq &rest seqs)
                (fuse-quantifier ',name pred seq seqs))))
  (def some) (def every) (def notany) (def notevery))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun fuse-extremum (it keys better)
    (when (or (null keys) (and (eq (first keys) :key) (= (length keys) 2)))
      (multiple-value-bind (kb kd call) (fusion-fn-call (second keys) :nullable t)
        (let ((best (gensym "BEST")) (bk (gensym "BKEY")) (found (gensym "FOUND"))
              (x (gensym "X")) (kx (gensym "KX")))
          (fuse-loop it :check (if (eq better '<) 'minimum 'maximum) :post kb :decls kd
                        :body (fuse-body (n top done)
                                `(let ((,best nil) (,bk nil) (,found nil))
                                   (tagbody ,top
                                      (let* ((,x ,n) (,kx ,x))
                                        (setq ,kx ,(funcall call kx))
                                        (when (or (not ,found) (,better ,kx ,bk))
                                          (setf ,best ,x ,bk ,kx ,found t)))
                                      (go ,top) ,done)
                                   (if ,found (values ,best t) (values nil nil))))))))))

(define-fusion-consumer minimum (it &rest keys) (fuse-extremum it keys '<))
(define-fusion-consumer maximum (it &rest keys) (fuse-extremum it keys '>))

(define-fusion-consumer last-elt (it)
  (let ((res (gensym "RES")) (found (gensym "FOUND")) (x (gensym "X")))
    (fuse-loop it :check 'last-elt :pre `((,res nil) (,found nil))
                  :body (fuse-body (n top done)
                          `(progn (tagbody ,top
                                     (let ((,x ,n)) (setf ,res ,x ,found t))
                                     (go ,top) ,done)
                                  (if ,found (values ,res t) (values nil nil)))))))

(define-fusion-consumer nth (idx it)
  (let ((nv (gensym "N")) (c (gensym "C")) (res (gensym "RES")) (found (gensym "FOUND"))
        (x (gensym "X")))
    (fuse-loop it :pre `((,nv ,idx) (,res nil) (,found nil))
                  :post `((,c (%count-arg ,nv 0 nil)))
                  :decls `((type (and fixnum unsigned-byte) ,c))
                  :body (fuse-body (n top done)
                          `(progn (tagbody ,top
                                     (let ((,x ,n))
                                       (when (eql ,c 0) (setf ,res ,x ,found t) (go ,done))
                                       (setq ,c (1- ,c)))
                                     (go ,top) ,done)
                                  (values ,res ,found))))))

;;; do-seq

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun fusion-expand-do-seq (var iterable body result &optional env)
    "The expansion of (DO-ITER (VAR ITERABLE RESULT) . BODY)."
    (let ((*fusion-env* env) (*fusion-inits* nil) (*fusion-init-decls* nil)
          (*fusion-split* nil) (*fusion-guards* nil)
          (done (gensym "DONE")) (top (gensym "TOP")))
      (multiple-value-bind (b d n)
          (let ((*fusion-outer* t) (*fusion-top* top)) (fusion-expand iterable done))
        (let ((decls '()) (forms body))
          (loop while (and (consp (car forms)) (eq (caar forms) 'declare))
                do (push (pop forms) decls))
          `(block nil
             (let* (,@b ,@(reverse *fusion-inits*))
               (declare ,@d ,@(reverse *fusion-init-decls*))
               (tagbody ,top
                  (let ((,var ,n))
                    (declare (ignorable ,var))
                    ,@(nreverse decls)
                    (tagbody ,@forms))
                  (go ,top)
                  ,done))
             (let ((,var nil))
               (declare (ignorable ,var))
               ,result)))))))

(defmacro do-seq ((var iterable &optional result) &body body &environment env)
  "Like DOLIST over any iterable, with an implicit NIL block: run BODY with VAR
bound to each element of ITERABLE, then evaluate RESULT (with VAR bound to NIL).
When ITERABLE is a literal chain of fusable sources and adapters (see
DEFINE-FUSION-SOURCE) the whole chain is compiled into this one loop; other
forms are walked in place when they are lists or simple-vectors, and through
SEQ otherwise.  BODY may start with declarations and may contain tags."
  (fusion-expand-do-seq var iterable body result env))
