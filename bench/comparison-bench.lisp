;;;; Comparison of everything: seq fused / seq dynamic / cl: on seqs / hand loops /
;;;; CL SERIES / user-defined extensible sequences.   ./bench.ros compare [N]
;;;; Needs lib-bench.lisp loaded first (it supplies the hand loops and fused pipelines).
;;;;
;;;; Part 1  PIPELINES    lib-bench's W1-W5 with CL SERIES added.
;;;; Part 2  SEQUENCES    cl: sequence functions over the same N elements held in:
;;;;   vector / list                    native CL sequences
;;;;   extensible (elt)                 user class, only LENGTH and ELT defined: SBCL's default,
;;;;                                    index-based iterator protocol
;;;;   extensible (iter)                user class with its own MAKE-SEQUENCE-ITERATOR
;;;;   seq range / seq vector          seq:seq driven through sb-sequence
;;;; plus seq's own consumers: dynamic on the same sources, and fused on a literal chain.
(defpackage #:seq-comparison-bench
  (:use #:cl #:series)
  (:shadowing-import-from #:series #:until)
  (:local-nicknames (#:it #:seq) (#:h #:seq-bench) (#:l #:seq-lib-bench))
  (:export #:run-all #:run-arrays #:child-main #:compare-isolated))
(in-package #:seq-comparison-bench)
(series::install)
(declaim (optimize (speed 3) (safety 0) (debug 0))
         (sb-ext:muffle-conditions sb-ext:compiler-note))

(declaim (inline fx+))
(defun fx+ (a b) (declare (fixnum a b)) (the fixnum (+ a b)))

;;; ---- Part 1: SERIES versions of W1-W5 ---------------------------------------------------

(defvar *extra-rows* '()
  "Part 1 rows added by optional benchmark files (clj-coll-bench.lisp): lists of
(NAME W1 W2 W3 W4 W5), each W a function of N (W2 of the vector).")

(defmacro fn1 (x &body body) `(lambda (,x) (declare (fixnum ,x)) ,@body))
(defmacro fn2 (a b &body body) `(lambda (,a ,b) (declare (fixnum ,a ,b)) ,@body))

(defun s-w1 (n) (declare (fixnum n))
  (collect-sum (map-fn 'fixnum (fn1 x (the fixnum (* 3 x)))
                       (choose-if (fn1 x (evenp x)) (scan-range :below n)))))
(defun s-w2 (v) (declare (simple-vector v))
  (collect-sum (choose-if (fn1 x (zerop (mod x 3)))
                          (map-fn 'fixnum (fn1 x (the fixnum (1+ x))) (scan v)))))
(defun s-w3 (n) (declare (fixnum n))
  (let ((lim (the fixnum (* 3 n)))) (declare (fixnum lim))
  (collect-first (choose-if (fn1 x (> x lim))
                            (map-fn 'fixnum (fn1 x (the fixnum (* 3 x)))
                                    (choose-if (fn1 x (evenp x)) (scan-range)))))))
(defun s-w4 (n) (declare (fixnum n))
  (collect-sum (map-fn 'fixnum (fn2 a b (the fixnum (+ a b)))
                       (scan-range :below n)
                       (map-fn 'fixnum (fn1 x (the fixnum (* 2 x)))
                               (choose-if (fn1 x (evenp x)) (scan-range))))))
(defun s-w5 (n) (declare (fixnum n))
  (collect-sum (subseries (map-fn 'fixnum (fn1 x (the fixnum (* 3 x)))
                                  (choose-if (fn1 x (oddp x)) (scan-range)))
                          0 (floor n 2))))

;;; ---- Part 2: user-defined extensible sequences ------------------------------------------

(defclass ext-elt (sequence standard-object)
  ((data :initarg :data :reader ext-data :type simple-vector))
  (:documentation "Minimal extensible sequence: LENGTH and ELT only."))

(defmethod sequence:length ((s ext-elt)) (length (the simple-vector (ext-data s))))
(defmethod sequence:elt ((s ext-elt) i) (svref (ext-data s) i))
(defmethod (setf sequence:elt) (new (s ext-elt) i) (setf (svref (ext-data s) i) new))
(defmethod sequence:make-sequence-like ((s ext-elt) n &key initial-element initial-contents)
  (make-instance (class-of s)
                 :data (if initial-contents
                           (coerce initial-contents 'simple-vector)
                           (make-array n :initial-element initial-element))))

(defclass ext-iter (ext-elt) ()
  (:documentation "Same data, plus a hand-written iterator protocol (state = index)."))

(defmethod sequence:make-sequence-iterator ((s ext-iter) &key from-end start end)
  (let* ((n (length (the simple-vector (ext-data s))))
         (start (or start 0)) (end (or end n)))
    (if from-end
        (values (1- end) (1- start) t
                (lambda (seq st fe) (declare (ignore seq fe)) (1- (the fixnum st)))
                (lambda (seq st lim fe) (declare (ignore seq fe)) (= (the fixnum st) (the fixnum lim)))
                (lambda (seq st) (svref (ext-data seq) st))
                (lambda (new seq st) (setf (svref (ext-data seq) st) new))
                (lambda (seq st) (declare (ignore seq)) st)
                (lambda (seq st) (declare (ignore seq)) st))
        (values start end nil
                (lambda (seq st fe) (declare (ignore seq fe)) (1+ (the fixnum st)))
                (lambda (seq st lim fe) (declare (ignore seq fe)) (= (the fixnum st) (the fixnum lim)))
                (lambda (seq st) (svref (ext-data seq) st))
                (lambda (new seq st) (setf (svref (ext-data seq) st) new))
                (lambda (seq st) (declare (ignore seq)) st)
                (lambda (seq st) (declare (ignore seq)) st)))))

;;; Each workload is (name fn expected), FN taking a sequence.  Predicates take fixnums.
(declaim (inline even-p))   ; so #'even-p fuses to the same code as the hand loops
(defun even-p (x) (declare (fixnum x)) (evenp x))
(defmacro cl-workloads (n)
  `(list
    (list "reduce"      (lambda (s) (cl:reduce #'fx+ s :initial-value 0))             (/ (* ,n (1- ,n)) 2))
    (list "find-if"     (lambda (s) (cl:find-if (fn1 x (>= x (- ,n 3))) s))           (- ,n 3))
    (list "count-if"    (lambda (s) (cl:count-if #'even-p s))                         (ceiling ,n 2))
    (list "position-if" (lambda (s) (cl:position-if (fn1 x (>= x (- ,n 3))) s))       (- ,n 3))
    (list "every"       (lambda (s) (and (cl:every (fn1 x (>= x 0)) s) 1))            1)
    (list "map list"    (lambda (s) (length (the list (cl:map 'list (fn1 x (1+ x)) s)))) ,n)))

;;; ---- Part 3: specialized arrays ------------------------------------------------------------
;;; Literal chains over arrays that are not SIMPLE-VECTOR.  Predicates carry their own type
;;; declarations, so any gap to the hand loop comes from how the source is walked.

(deftype u8vec () '(simple-array (unsigned-byte 8) (*)))
(deftype dfvec () '(simple-array double-float (*)))
(deftype fxvec () '(simple-array fixnum (*)))
(deftype chvec () '(simple-array character (*)))

(defmacro def-array-workload (name type pred-lambda sum-type)
  "Defines HAND-, FUSED-, DYN- and CL- count-if functions NAME, plus sum functions when SUM-TYPE."
  (flet ((sym (fmt) (intern (format nil fmt (string name)))))
    `(progn
       (defun ,(sym "HAND-COUNT-~a") (v) (declare (type ,type v))
         (let ((c 0)) (declare (fixnum c))
           (loop for x across v when (funcall ,pred-lambda x) do (incf c)) c))
       (defun ,(sym "FUSED-COUNT-~a") (v) (declare (type ,type v))
         (it:count-if ,pred-lambda (it:seq v)))
       (defun ,(sym "DYN-COUNT-~a") (v) (declare (type ,type v))
         (locally (declare (notinline it:count-if it:seq)) (it:count-if ,pred-lambda (it:seq v))))
       (defun ,(sym "CL-COUNT-~a") (v) (declare (type ,type v))
         (cl:count-if ,pred-lambda v))
       ,@(when sum-type
           `((defun ,(sym "HAND-SUM-~a") (v) (declare (type ,type v))
               (let ((acc ,(coerce 0 sum-type))) (declare (type ,sum-type acc))
                 (loop for x across v do (incf acc x)) acc))
             (defun ,(sym "FUSED-SUM-~a") (v) (declare (type ,type v))
               (it:sum (it:seq v)))
             (defun ,(sym "DYN-SUM-~a") (v) (declare (type ,type v))
               (locally (declare (notinline it:sum it:seq)) (it:sum (it:seq v))))
             (defun ,(sym "CL-SUM-~a") (v) (declare (type ,type v))
               (cl:reduce #'+ v :initial-value ,(coerce 0 sum-type))))))))

(def-array-workload u8 u8vec (lambda (x) (declare (type (unsigned-byte 8) x)) (evenp x)) fixnum)
(def-array-workload df dfvec (lambda (x) (declare (double-float x)) (> x 0.5d0)) double-float)
(def-array-workload fx fxvec (lambda (x) (declare (fixnum x)) (evenp x)) fixnum)
(def-array-workload ch chvec (lambda (x) (declare (character x)) (char= x #\a)) nil)

(defun run-arrays (&key (n 10000000) (reps 5))
  (let* ((h::*reps* reps)
         (u8 (make-array n :element-type '(unsigned-byte 8) :initial-element 3))
         (df (make-array n :element-type 'double-float :initial-element 0.75d0))
         (fx (let ((a (make-array n :element-type 'fixnum))) (dotimes (i n a) (setf (aref a i) i))))
         (ch (make-string n :initial-element #\a)))
    (clrhash h::*results*) (setf h::*approaches* nil h::*workloads* nil)
    (setf h::*part* 3)
    (format t "~&~%== Part 3: specialized arrays, N = ~:d~%" n)
    (flet ((go-row (name prefix)
             (flet ((f (kind suffix) (intern (format nil "~a-~a-~a" prefix kind suffix) :seq-comparison-bench)))
               (h::run-bench "count u8" name (lambda () (funcall (f "COUNT" "U8") u8)) 0)
               (h::run-bench "count double" name (lambda () (funcall (f "COUNT" "DF") df)) n)
               (h::run-bench "count fixnum" name (lambda () (funcall (f "COUNT" "FX") fx)) (ceiling n 2))
               (h::run-bench "count string" name (lambda () (funcall (f "COUNT" "CH") ch)) n)
               (h::run-bench "sum u8" name (lambda () (funcall (f "SUM" "U8") u8)) (* 3 n))
               (h::run-bench "sum double" name (lambda () (funcall (f "SUM" "DF") df)) (* 0.75d0 n))
               (h::run-bench "sum fixnum" name (lambda () (funcall (f "SUM" "FX") fx)) (/ (* n (1- n)) 2)))))
      (go-row "hand loop" "HAND")
      (go-row "seq fused" "FUSED")
      (go-row "seq dynamic" "DYN")
      (go-row "cl: function" "CL"))
    (h::print-matrix)))

(defun run-all (&key (n 10000000) (reps 5) (parts '(1 2)))
  (let* ((h::*reps* reps)
         (v (let ((v (make-array n))) (dotimes (i n v) (setf (svref v i) i))))
         (lst (coerce v 'list))
         (e1 (l::hand-w1 n)) (e2 (l::hand-w2 v)) (e3 (l::hand-w3 n)) (e4 (l::hand-w4 n)) (e5 (l::hand-w5 n)))
    (clrhash h::*results*) (setf h::*approaches* nil h::*workloads* nil)
    ;; Part 1
    (setf h::*part* 1)
    (format t "~&== Part 1: pipelines, N = ~:d~%" n)
    (macrolet ((row (name w1 w2 w3 w4 w5)
                 `(progn
                    (h::run-bench "W1 pipeline" ,name (lambda () (,w1 n)) e1)
                    (h::run-bench "W2 vector" ,name (lambda () (,w2 v)) e2)
                    (h::run-bench "W3 find inf" ,name (lambda () (,w3 n)) e3)
                    (h::run-bench "W4 zip inf" ,name (lambda () (,w4 n)) e4)
                    (h::run-bench "W5 take inf" ,name (lambda () (,w5 n)) e5))))
      (row "hand loop" l::hand-w1 l::hand-w2 l::hand-w3 l::hand-w4 l::hand-w5)
      (row "seq fused" l::fused-w1 l::fused-w2 l::fused-w3 l::fused-w4 l::fused-w5)
      (row "seq dynamic" l::dyn-w1 l::dyn-w2 l::dyn-w3 l::dyn-w4 l::dyn-w5)
      (row "cl: on seqs" l::cl-w1 l::cl-w2 l::cl-w3 l::cl-w4 l::cl-w5)
      (row "series" s-w1 s-w2 s-w3 s-w4 s-w5)
      (loop for (name f1 f2 f3 f4 f5) in (reverse *extra-rows*)
            do (let ((f1 f1) (f2 f2) (f3 f3) (f4 f4) (f5 f5))
                 (declare (function f1 f2 f3 f4 f5))
                 (h::run-bench "W1 pipeline" name (lambda () (funcall f1 n)) e1)
                 (h::run-bench "W2 vector" name (lambda () (funcall f2 v)) e2)
                 (h::run-bench "W3 find inf" name (lambda () (funcall f3 n)) e3)
                 (h::run-bench "W4 zip inf" name (lambda () (funcall f4 n)) e4)
                 (h::run-bench "W5 take inf" name (lambda () (funcall f5 n)) e5))))
    (format t "~&~%Part 1 summary (baseline: hand loop)~%")
    (h::print-matrix)
    (when (member 2 parts)
    (setf h::*part* 2)
    (format t "~&~%== Part 2: sequence functions, N = ~:d~%" n)
    (clrhash h::*results*) (setf h::*approaches* nil h::*workloads* nil)
    (let ((sources
            (list (cons "cl: vector"             v)
                  (cons "cl: list"               lst)
                  (cons "cl: extensible (elt)"   (make-instance 'ext-elt :data v))
                  (cons "cl: extensible (iter)"  (make-instance 'ext-iter :data v))
                  (cons "cl: seq range" (it:range 0 n))
                  (cons "cl: seq vector" (it:seq v))))
          (workloads (cl-workloads n)))
      (dolist (w workloads)
        (destructuring-bind (wname fn expected) w
          (dolist (src sources)
            (let ((s (cdr src)))
              (h::run-bench wname (car src) (lambda () (funcall (the function fn) s)) expected)))
          ;; seq's own consumers, same sources
          (let ((sfn (cdr (assoc wname
                                 `(("reduce"      . ,(lambda (s) (it:reduce #'fx+ s :initial-value 0)))
                                   ("find-if"     . ,(lambda (s) (it:find-if (fn1 x (>= x (- n 3))) s)))
                                   ("count-if"    . ,(lambda (s) (it:count-if #'even-p s)))
                                   ("position-if" . ,(lambda (s) (it:position-if (fn1 x (>= x (- n 3))) s)))
                                   ("every"       . ,(lambda (s) (and (it:every (fn1 x (>= x 0)) s) 1))))
                                 :test #'string=))))
            (when sfn
              (h::run-bench wname "seq: dynamic, vector" (lambda () (funcall (the function sfn) v)) expected)
              (h::run-bench wname "seq: dynamic, extensible" (lambda () (funcall (the function sfn) (cdr (third sources)))) expected)
              (h::run-bench wname "seq: dynamic, range" (lambda () (funcall (the function sfn) (it:range 0 n))) expected)))))
      ;; Same data (the vector) for every row below, so they compare with "cl: vector".
      ;; hand loops: what the fused chains aim for.
      (flet ((vec () (the simple-vector v)))
        (declare (inline vec))
        (h::run-bench "reduce" "hand loop, vector"
                      (lambda () (let ((acc 0) (v (vec))) (declare (fixnum acc))
                                   (loop for x fixnum across v do (setf acc (fx+ acc x))) acc))
                      (/ (* n (1- n)) 2))
        (h::run-bench "find-if" "hand loop, vector"
                      (lambda () (loop for x fixnum across (vec) when (>= x (- n 3)) return x)) (- n 3))
        (h::run-bench "count-if" "hand loop, vector"
                      (lambda () (let ((c 0)) (declare (fixnum c))
                                   (loop for x fixnum across (vec) when (evenp x) do (incf c)) c))
                      (ceiling n 2))
        (h::run-bench "position-if" "hand loop, vector"
                      (lambda () (loop for x fixnum across (vec) for i fixnum from 0
                                       when (>= x (- n 3)) return i)) (- n 3))
        (h::run-bench "every" "hand loop, vector"
                      (lambda () (and (loop for x fixnum across (vec) always (>= x 0)) 1)) 1))
      ;; fused, literal chains over the vector
      (h::run-bench "reduce" "seq: fused literal, vector"
                    (lambda () (it:fold #'fx+ 0 (it:seq (the simple-vector v)))) (/ (* n (1- n)) 2))
      (h::run-bench "find-if" "seq: fused literal, vector"
                    (lambda () (it:find-if (fn1 x (>= x (- n 3))) (it:seq (the simple-vector v)))) (- n 3))
      (h::run-bench "count-if" "seq: fused literal, vector"
                    (lambda () (it:count-if #'even-p (it:seq (the simple-vector v)))) (ceiling n 2))
      (h::run-bench "position-if" "seq: fused literal, vector"
                    (lambda () (it:position-if (fn1 x (>= x (- n 3))) (it:seq (the simple-vector v)))) (- n 3))
      (h::run-bench "every" "seq: fused literal, vector"
                    (lambda () (and (it:every (fn1 x (>= x 0)) (it:seq (the simple-vector v))) 1)) 1)
      ;; fused, literal chains over a range (a counted loop with no memory traffic)
      (h::run-bench "reduce" "seq: fused literal, range" (lambda () (it:fold #'fx+ 0 (it:range 0 n))) (/ (* n (1- n)) 2))
      (h::run-bench "find-if" "seq: fused literal, range" (lambda () (it:find-if (fn1 x (>= x (- n 3))) (it:range 0 n))) (- n 3))
      (h::run-bench "count-if" "seq: fused literal, range" (lambda () (it:count-if #'even-p (it:range 0 n))) (ceiling n 2))
      (h::run-bench "position-if" "seq: fused literal, range" (lambda () (it:position-if (fn1 x (>= x (- n 3))) (it:range 0 n))) (- n 3))
      (h::run-bench "every" "seq: fused literal, range" (lambda () (and (it:every (fn1 x (>= x 0)) (it:range 0 n)) 1)) 1))
    (format t "~&~%Part 2 summary (baseline: cl: vector)~%")
    (h::print-matrix :baseline "cl: vector"))))

;;; ---- Isolated runner ---------------------------------------------------------------------
;;; The speed of a tight loop on this machine depends on where the code happens to sit in memory
;;; (the same W3 cell measured 21 ms or 50 ms depending on how the benchmark was launched).  So
;;; each cell runs in its own child process, all started from one saved core image (so every child
;;; has the same layout), several times; the cell reports the fastest median.

(defun child-main (part workload approach n reps)
  "Run one cell and print a single machine-readable CELL line."
  (let ((h::*only* (list workload approach)))
    (ecase part
      (1 (run-all :n n :reps reps :parts '(1)))
      (2 (run-all :n n :reps reps :parts '(2)))
      (3 (run-arrays :n n :reps reps))))
  (let ((r (gethash (list workload approach) h::*results*)))
    (if (or (null r) (getf r :error))
        (format t "~&CELL ERROR ~a~%" (or (getf r :error) "cell did not run"))
        (format t "~&CELL ~f ~d ~:[WRONG~;ok~]~%" (getf r :ms) (getf r :bytes) (getf r :ok)))
    (finish-output)))

(defun list-cells ()
  "All (part workload approach) cells, in table order."
  (let ((h::*only* :list) (h::*cells* nil))
    (run-all :n 1000 :parts '(1 2))
    (run-arrays :n 1000)
    (reverse h::*cells*)))

(defun loaded-system-directories ()
  (remove-duplicates
   (loop for name in (asdf:already-loaded-systems)
         for dir = (ignore-errors (asdf:system-source-directory name))
         when dir collect (namestring dir))
   :test #'string=))

(defun build-core (here core)
  (let ((script (merge-pathnames "make-core.lisp" core)))
    (with-open-file (s script :direction :output :if-exists :supersede)
      ;; No Quicklisp in the child: it finds SERIES (and clj-coll with its dependencies, when
      ;; loaded) through the directories of every system loaded here.
      (format s "(require :asdf)~%~
                 (asdf:initialize-source-registry '(:source-registry (:directory ~s) ~{(:directory ~s) ~}:inherit-configuration))~%~
                 (asdf:load-asd ~s)~%~
                 (load ~s)~%~
                 (sb-ext:save-lisp-and-die ~s)~%"
              (namestring here) (loaded-system-directories)
              (namestring (merge-pathnames "seq.asd" here))
              (namestring (merge-pathnames "bench/load-compare.lisp" here)) (namestring core)))
    (multiple-value-bind (out err code)
        (uiop:run-program (list (namestring sb-ext:*runtime-pathname*) "--dynamic-space-size" "4096"
                                "--noinform" "--non-interactive" "--no-sysinit" "--no-userinit"
                                "--load" (namestring script))
                          :output :string :error-output :string :ignore-error-status t)
      (declare (ignore out))
      (unless (zerop code) (error "building the benchmark core failed:~%~a" err)))))

(defun run-child (core part workload approach n reps)
  "Run one cell in a fresh process; return (values ms bytes ok) or NIL."
  (let* ((form (format nil "(seq-comparison-bench:child-main ~s ~s ~s ~s ~s)" part workload approach n reps))
         (out (uiop:run-program (list (namestring sb-ext:*runtime-pathname*) "--core" (namestring core)
                                      "--dynamic-space-size" "4096" "--noinform" "--non-interactive"
                                      "--no-sysinit" "--no-userinit" "--eval" form)
                                :output :string :error-output nil :ignore-error-status t))
         (line (find-if (lambda (l) (and (> (length l) 5) (string= "CELL " l :end2 5)))
                        (uiop:split-string out :separator '(#\Newline)))))
    (when line
      (let ((fields (uiop:split-string (subseq line 5) :separator " ")))
        (unless (string= (first fields) "ERROR")
          (values (let ((*read-default-float-format* 'double-float)) (read-from-string (first fields)))
                  (parse-integer (second fields))
                  (string= (third fields) "ok")))))))

(defun compare-isolated (&key (n 10000000) (reps 5) (runs 3) (here nil) (parts '(1 2 3)))
  "Run the whole comparison with every cell in its own processes: RUNS children per cell,
each taking the median of REPS; report the fastest."
  (let* ((here (or here (asdf:system-source-directory :seq)))
         (core (merge-pathnames "bench/fasl/bench.core" here))
         (cells (remove-if-not (lambda (c) (member (first c) parts)) (list-cells))))
    (ensure-directories-exist core)
    (format t "~&Building the benchmark core ...~%") (finish-output)
    (build-core here core)
    (format t "~&~d cells x ~d fresh processes, N = ~:d~%" (length cells) runs n) (finish-output)
    (dolist (part parts)
      (clrhash h::*results*) (setf h::*approaches* nil h::*workloads* nil)
      (format t "~&~%== Part ~d~%" part)
      (loop for (cpart workload approach) in cells
            when (= cpart part)
              do (h::note-order workload 'h::*workloads*)
                 (h::note-order approach 'h::*approaches*)
                 (let (best bytes (ok t) (done 0))
                   (dotimes (i runs)
                     (multiple-value-bind (ms b good) (run-child core part workload approach n reps)
                       (when ms
                         (incf done)
                         (setf ok (and ok good) bytes b)
                         (when (or (null best) (< ms best)) (setf best ms)))))
                   (setf (gethash (list workload approach) h::*results*)
                         (if best (list :ms best :bytes bytes :ok ok) (list :error "child failed")))
                   (format t "  ~12a ~28a ~8,1f ms~:[ (WRONG)~;~]~%" workload approach (or best 0) ok)
                   (finish-output)))
      (h::print-matrix :baseline (if (= part 2) "cl: vector" "hand loop")))))

