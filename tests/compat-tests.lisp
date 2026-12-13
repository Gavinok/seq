(in-package #:seq/tests)
(def-suite compat-tests :in seq)
(in-suite compat-tests)

;;; Every shadowed seq function must agree with its cl: counterpart on lists,
;;; vectors and strings: same primary value, and an error exactly when CL signals
;;; one.  Each case is compiled three ways: fused (the sequence is a variable),
;;; with the consumer NOTINLINE (the function), and with the sequence a literal
;;; chain (ITER XS).  The chain form has no length to check bounds against, so it
;;; is only compared when CL does not signal.  The same calls on (ITER list)
;;; must give CL's primary value whenever CL does not signal.

(defparameter *samples*
  '(() (#\a) (#\b #\a) (#\a #\b #\c #\a #\b) (#\a #\b #\c #\a #\b #\c #\a #\b))
  "Contents of the sequences the cases are run on.")

(defun make-sample (kind data)
  (ecase kind
    (:list (copy-list data))
    (:vector (coerce data 'simple-vector))
    (:string (coerce data 'string))
    (:fill-pointer (let ((v (make-array (+ 2 (length data)) :fill-pointer (length data)
                                                            :initial-element #\z)))
                     (replace v data)))))

(defun same-outcome (a b)
  (equal (prin1-to-string a) (prin1-to-string b)))

(defun outcome (fn arg)
  (handler-case (list :ok (first (multiple-value-list (funcall fn arg))))
    ;; CL called a NIL :TEST as a function (SBCL's COUNT does; FIND does not).
    ;; NIL is not a function designator, so the behaviour is undefined.
    (undefined-function () :undefined)
    (error () :error)))

(defvar *compat-bad* nil)

(defun compat-run (form cl-fn it-fn &key (kinds '(:list :vector :string :fill-pointer)))
  "Compare IT-FN with CL-FN on every sample; record mismatches in *COMPAT-BAD*."
  (dolist (data *samples*)
    (dolist (kind kinds)
      (let ((r1 (outcome cl-fn (make-sample kind data)))
            (r2 (outcome it-fn (make-sample kind data))))
        (unless (or (eq r1 :undefined) (same-outcome r1 r2))
          (push (list form kind data :cl r1 :seq r2) *compat-bad*))))))

(defun compat-run-iter (form cl-fn it-fn &key (kinds '(:list :vector :string :fill-pointer)))
  "Like COMPAT-RUN, but IT-FN gets an iterator over the sample, and the cases in
which CL signals are skipped."
  (dolist (data *samples*)
    (dolist (kind kinds)
      (let ((r1 (outcome cl-fn (make-sample kind data))))
        (unless (member r1 '(:error :undefined))
          (let ((r2 (outcome it-fn (it:iter (make-sample kind data)))))
            (unless (same-outcome r1 r2) (push (list form :iter kind data :cl r1 :seq r2) *compat-bad*))))))))

(defun cl-twin (form)
  (cons (find-symbol (symbol-name (car form)) :cl) (cdr form)))

(defmacro compat (form &key (iter t))
  "FORM is a call of a seq function on the variable XS."
  `(progn
     (compat-run ',form (lambda (xs) ,(cl-twin form)) (lambda (xs) ,form))
     (compat-run ',form (lambda (xs) ,(cl-twin form))
                 (lambda (xs) (locally (declare (notinline it:map it:reduce it:find it:find-if
                                                           it:find-if-not it:position
                                                           it:position-if it:position-if-not
                                                           it:count it:count-if it:count-if-not))
                                ,form)))
     ,@(when iter
         `((compat-run-iter ',form (lambda (xs) ,(cl-twin form)) (lambda (xs) ,form))
           (compat-run-iter ',form (lambda (xs) ,(cl-twin form))
                            (lambda (xs) ,(subst '(it:iter xs) 'xs form)))))))

(defmacro compat-grid (head args &rest keyword-values)
  "Run COMPAT on (HEAD ,@ARGS xs ,@keywords) for the product of the KEYWORD-VALUES,
a list of (keyword value...) where :absent leaves the keyword out."
  (labels ((product (specs)
             (if (null specs)
                 (list '())
                 (destructuring-bind (kw &rest vals) (car specs)
                   (loop for rest in (product (cdr specs))
                         append (loop for v in vals
                                      collect (if (eq v :absent) rest (list* kw v rest))))))))
    `(progn ,@(loop for kws in (product keyword-values)
                    for s = (getf kws :start) for e = (getf kws :end)
                    unless (and (integerp s) (integerp e) (> s e)) ; the compiler warns
                      collect `(compat-case (,head ,@args xs ,@kws))))))

(defmacro compat-case (form)
  "Each case is its own toplevel test, to keep compilation units small."
  `(test ,(gensym "COMPAT") (check-compat (compat ,form))))

(defmacro check-compat (&body body)
  `(let ((*compat-bad* nil))
     ,@body
     (is (null *compat-bad*) "~D mismatches, first: ~S" (length *compat-bad*)
         (first (last *compat-bad*)))))

(defmacro item-grid (fn)
  `(progn
     ,@(loop for item in '(#\b #\B)
             collect `(compat-grid ,fn (,item)
                        (:test :absent nil #'char= #'char<)
                        (:key :absent nil #'char-upcase)
                        (:from-end :absent t)))
     ,@(loop for item in '(#\b #\B)
             collect `(compat-grid ,fn (,item)
                        (:test-not :absent nil #'char= #'char>)
                        (:key :absent #'char-upcase)))
     (compat-grid ,fn (#\b)
       (:start :absent 1 5 6)
       (:end :absent nil 0 2 5 6)
       (:from-end :absent t nil))
     (compat-grid ,fn (#\a)
       (:start 2 :absent)
       (:end 4 3)
       (:key #'char-upcase :absent)
       (:test #'char= #'char<))
     (compat-grid ,fn (#\b)
       (:end 2 :absent)
       (:start 0 :absent)
       (:from-end t nil)
       (:test-not #'char= :absent))
     ;; invalid bounding indices and keyword values the compiler cannot see
     (compat-grid ,fn (#\b)
       (:start :absent (opaque -1) (opaque nil) (opaque 1.5) (opaque 'a) (opaque 100) (opaque 3))
       (:end :absent (opaque -1) (opaque 1.5) (opaque 100) (opaque 1)))
     (compat-grid ,fn (#\b)
       (:test (opaque nil) (opaque #'char=))
       (:key (opaque nil) (opaque #'char-upcase))
       (:start :absent 1))))

(defmacro pred-grid (fn pred)
  `(progn
     (compat-grid ,fn (,pred)
       (:key :absent nil #'char-upcase #'char-downcase)
       (:from-end :absent t))
     (compat-grid ,fn (,pred)
       (:start :absent 1 5 6)
       (:end :absent nil 0 2 5 6)
       (:from-end :absent t nil))
     (compat-grid ,fn (,pred)
       (:start 2 :absent)
       (:end 4 :absent)
       (:key #'char-upcase :absent))
     (compat-grid ,fn (,pred)
       (:start :absent (opaque -1) (opaque nil) (opaque 100))
       (:end :absent (opaque -1) (opaque 1.5) (opaque 100)))))

(item-grid it:find)
(item-grid it:position)
(item-grid it:count)

(pred-grid it:find-if #'upper-case-p)
(pred-grid it:find-if (lambda (c) (char= c #\b)))
(pred-grid it:find-if-not #'upper-case-p)
(pred-grid it:find-if-not (lambda (c) (char= c #\b)))
(pred-grid it:position-if #'upper-case-p)
(pred-grid it:position-if (lambda (c) (char= c #\b)))
(pred-grid it:position-if-not #'upper-case-p)
(pred-grid it:position-if-not (lambda (c) (char= c #\b)))
(pred-grid it:count-if #'upper-case-p)
(pred-grid it:count-if (lambda (c) (char= c #\b)))
(pred-grid it:count-if-not #'upper-case-p)
(pred-grid it:count-if-not (lambda (c) (char= c #\b)))

(defmacro reduce-grid (f)
  `(progn
     (compat-grid it:reduce (,f)
       (:key :absent nil #'char-code #'char-upcase)
       (:from-end :absent t)
       (:initial-value :absent :init nil))
     (compat-grid it:reduce (,f)
       (:start :absent 1 5 6)
       (:end :absent nil 0 2 5 6)
       (:from-end :absent t nil)
       (:initial-value :absent :init))
     (compat-grid it:reduce (,f)
       (:start 2 :absent)
       (:end 4 :absent)
       (:key #'char-code :absent)
       (:initial-value 7 :absent))
     (compat-grid it:reduce (,f)
       (:start :absent (opaque -1) (opaque nil) (opaque 100))
       (:end :absent (opaque -1) (opaque 1.5) (opaque 100)))))

(reduce-grid #'list)
(reduce-grid (lambda (&rest args) (reverse args)))
(reduce-grid (lambda (&rest args) (cons :f args)))

(defmacro map-cases (&rest forms)
  `(progn ,@(loop for f in forms collect `(compat-case ,f))))

(map-cases
 (it:map 'list #'char-upcase xs)
 (it:map 'vector #'char-upcase xs)
 (it:map 'simple-vector #'identity xs)
 (it:map 'string #'char-upcase xs)
 (it:map 'string (lambda (c) (opaque (char-code c))) xs)
 (it:map '(vector t 2) #'identity xs)
 (it:map '(vector character) #'char-upcase xs)
 (it:map nil #'identity xs)
 (it:map 'list #'list xs "xyz")
 (it:map 'string (lambda (a b) (declare (ignore b)) a) xs "xyz")
 (it:map 'list (lambda (c) (opaque c)) xs)
 (it:map (opaque 'list) #'char-upcase xs)
 (it:map (opaque 'foo) #'identity xs))

(test compat-nth
  (dolist (data *samples*)
    (dotimes (n 8)
      (is (equal (nth n data) (it:nth n data)))
      (is (equal (nth n data) (it:nth n (it:iter data)))))
    (is (equal (nth 1 data) (it:nth 1 (coerce data 'simple-vector))))))

(test both-tests-always-signal
  ;; CLHS 17.2.1 leaves both :TEST and :TEST-NOT undefined, so seq always signals,
  ;; even when one is NIL, and fusion declines rather than picking one.
  (dolist (keys (list (list :test #'eql :test-not #'eql)
                      (list :test nil :test-not #'eql)
                      (list :test #'eql :test-not nil)))
    (dolist (f (list #'it:find #'it:position #'it:count))
      (dolist (xs (list '(1 2) (it:range 3)))
        (handler-case (progn (apply f 1 xs (opaque keys)) (fail "no error from ~S ~S" f keys))
          (simple-error (e)
            (is (search "Both :TEST and :TEST-NOT" (princ-to-string e))))))))
  (dolist (form '((lambda (xs) (it:find 1 xs :test #'eql :test-not #'eql))
                  (lambda (xs) (it:count 1 xs :test nil :test-not #'eql))))
    (let ((warned nil))
      (handler-bind ((warning (lambda (w)
                                (when (search "Both :TEST and :TEST-NOT" (princ-to-string w))
                                  (setf warned t))
                                (muffle-warning w))))
        (is (eq :error (outcome (compile nil form) (it:range 3)))))
      (is-true warned)))
  (dolist (f (list #'find #'position #'count))
    (signals error (apply f 1 (it:range 3) (opaque (list :test #'eql :test-not #'eql))))))

(test compat-both-tests-signal
  (dolist (kind '(:list :vector :string))
    (is (eq :error (outcome (lambda (xs) (apply #'it:find #\a xs '(:test char= :test-not char=)))
                            (make-sample kind '(#\a)))))
    (is (eq :error (outcome (lambda (xs) (apply #'it:position #\a xs (opaque (list :test #'char= :test-not #'char=))))
                            (make-sample kind '(#\a)))))
    (is (eq :error (outcome (lambda (xs) (it:count #\a xs :foo 1)) (make-sample kind '(#\a)))))
    (is (equal '(:ok #\a) (outcome (lambda (xs) (it:find #\a xs :allow-other-keys t :foo 1))
                                   (make-sample kind '(#\a)))))
    (is (equal '(:ok #\a) (outcome (lambda (xs) (apply #'it:find #\a xs '(:start 0 :start 9)))
                                   (make-sample kind '(#\a)))))))

;;; seq's extras: iterables, extra values, laziness

(test find-and-position-extras
  (is (equal '(nil t) (multiple-value-list (it:find nil '(1 nil 2)))))
  (is (equal '(nil nil) (multiple-value-list (it:find 3 '(1 2)))))
  (is (equal '(#\b t) (multiple-value-list (it:find #\B "abc" :key #'char-upcase))))
  (is (eql 10 (it:find 10 (it:range))))
  (is (eql 3 (it:position 3 (it:range))))
  (is (eql 3 (it:position 3 (it:range) :start 2)))   ; relative to the start, as in CL
  (is (eql 12 (it:find-if (lambda (x) (> x 11)) (it:range) :start 5)))
  (is (eql 12 (it:position-if (lambda (x) (> x 11)) (it:range) :start 5)))
  ;; :from-end on an iterator scans everything and keeps the last match
  (is (eql 6 (it:position-if #'evenp (it:take 8 (it:range)) :from-end t)))
  (is (eql 5 (it:position 3 (it:iter '(3 3 0 0 0 3 0)) :from-end t :end 6)))
  ;; a cursor is left just after the match; an iterator is unchanged
  (let ((c (it:cursor (it:range 10))))
    (is (eql 4 (it:find 4 c)))
    (is (eql 5 (it:next c))))
  (let ((it (it:range 10)))
    (is (eql 4 (it:find 4 it)))
    (is (eql 0 (it:find-if #'evenp it))))
  ;; bounds beyond the end of an iterator just stop
  (is (equal '(nil nil) (multiple-value-list (it:find 99 (it:take 3 (it:range)) :end 50))))
  (is (eql 3 (it:count-if #'evenp (it:range 10) :start 2 :end 8)))
  (is (eql 4 (it:count 2 '(2 2 2 2 1) :from-end t)))
  (is (eql 1 (it:count-if-not #'evenp (it:range 10) :start 8)))
  (let ((h (make-hash-table)))
    (setf (gethash :a h) 1)
    (is (equal '((:a . 1) t) (multiple-value-list (it:find :a h :key #'car))))))

(test reduce-extras
  (is (eql 45 (it:reduce #'+ (it:range 10))))
  (is (eql 23 (it:reduce #'+ (it:range 10) :start 3 :end 7 :initial-value 5)))
  (is (equal '(1 (2 (3 0))) (it:reduce #'list (it:range 1 4) :from-end t :initial-value 0)))
  (is (equal '(1 (2 3)) (it:reduce #'list (it:iter '(1 2 3)) :from-end t)))
  (is (eql 3 (it:reduce #'+ (it:iter '(1 2 3)) :key #'1+ :start 1 :end 2)))
  (is (eql 9 (it:reduce (opaque #'max) (it:range) :end 10 :key (lambda (x) (- 9 (abs (- x 3)))))))
  (is (eql 4 (it:reduce #'+ (it:iter '(1 1 1 1)) :initial-value 0)))
  (let ((c (it:cursor (it:range 10))))
    (is (eql 6 (it:reduce #'+ c :end 4)))
    (is (eql 4 (it:next c))))
  (let ((it (it:range 10)))
    (is (eql 6 (it:reduce #'+ it :end 4)))
    (is (eql 45 (it:reduce #'+ it)))))

(test map-result-types
  (is (typep (it:map 'it:iterator #'1+ (it:range)) 'it:iterator))
  (is (equal '(1 2 3) (it:collect (it:take 3 (it:map 'it:iterator #'1+ (it:range))))))
  (is (equal '(11 23) (it:collect (it:map 'it:iterator #'+ '(1 2 3) (it:range 10) '(10 20)))))
  (is (equal '(2 3 4) (it:map 'list #'1+ (it:range 1 4))))
  (is (equalp #(2 3 4) (it:map 'vector #'1+ (it:iter '(1 2 3)))))
  (is (equal "ABC" (it:map 'string #'char-upcase (it:iter "abc"))))
  (is (null (it:map nil #'identity '(1 2))))
  (let ((seen '()))
    (is (null (it:map nil (lambda (x y) (push (+ x y) seen)) '(1 2 3) (it:range 10))))
    (is (equal '(5 3 1) seen)))
  ;; a non-literal result type works too
  (let ((ty 'list)) (is (equal '(1 2) (it:map ty #'identity '(1 2)))))
  (let ((ty 'it:iterator)) (is (typep (it:map ty #'identity '(1 2)) 'it:iterator))))
