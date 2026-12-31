;;;; Group representation benchmark: what would it cost for CHUNKS, WINDOWS and a
;;;; future SPLIT-IF to yield SEQs instead of lists?
;;;;
;;;; Each grouping adapter is rebuilt here (with seq's own %ADAPTER, so the outer
;;;; machinery is identical to the library's) in several variants that differ only
;;;; in the group they emit:
;;;;   list          a fresh list                     (what chunks/windows do today)
;;;;   vector        a fresh simple-vector / string   (what :type 'vector / 'string would give)
;;;;   seq(list)    (seq:seq list)                  buffered seq over a list
;;;;   seq(vector)  (seq:seq vector)                buffered seq over a vector
;;;; plus "list (lib)", the real seq:chunks / seq:windows, as a sanity row.
;;;;
;;;; Every workload is a realistic way of consuming the groups, written the way a
;;;; user would for that representation:
;;;;   sum/K        batch sums with a seq consumer          (seq:sum group)
;;;;   native/K     batch handed to plain CL code           LOOP over a list / vector;
;;;;                                                        seqs must COLLECT first
;;;;   win-avg      moving sum over windows of 5           (seq:sum window)
;;;;   win-pairs    count rising pairs in windows of 2      FIRST/SECOND, SVREF, or SEQ:NTH
;;;;   csv-parse    split a CSV string, PARSE-INTEGER each field (needs a string)
;;;;   csv-fold     split a CSV string, fold digits with SEQ:FOLD (any representation)
;;;;
;;;; Run (SBCL):
;;;;   sbcl --noinform --non-interactive \
;;;;        --eval '(require :asdf)' --eval '(asdf:load-asd (truename "seq.asd"))' \
;;;;        --eval '(asdf:load-system :seq)' \
;;;;        --load bench/package.lisp --load bench/harness.lisp \
;;;;        --eval '(load (compile-file "bench/group-bench.lisp" :output-file (merge-pathnames "fasl/group-bench.fasl" (truename "bench/"))))' \
;;;;        --eval '(seq-group-bench:run-all :n 2000000)'
(defpackage #:seq-group-bench
  (:use #:cl)
  (:local-nicknames (#:it #:seq) (#:h #:seq-bench))
  (:export #:run-all))
(in-package #:seq-group-bench)
(declaim (optimize (speed 3) (safety 0) (debug 0))
         (sb-ext:muffle-conditions sb-ext:compiler-note))

;;; ---- Variant builders ---------------------------------------------------------------

(defmacro def-chunks-list (name wrap)
  "CHUNKS accumulating into a list, emitting (WRAP list)."
  `(defun ,name (n it)
     (let ((src (it:seq it)) (k n))
       (declare (fixnum k))
       (seq::%adapter (x src :state ((buf '()) (c 0)) :declare ((fixnum c))
                             :flush (when buf (seq::emit (,wrap (nreverse buf)))))
         (push x buf)
         (when (= (incf c) k)
           (let ((chunk (nreverse buf)))
             (setf buf '() c 0)
             (seq::emit (,wrap chunk))))))))

(defmacro def-chunks-vector (name wrap)
  "CHUNKS filling a fresh simple-vector, emitting (WRAP vector)."
  `(defun ,name (n it)
     (let ((src (it:seq it)) (k n))
       (declare (fixnum k))
       (seq::%adapter (x src :state ((buf (make-array k)) (c 0))
                             :declare ((simple-vector buf) (fixnum c))
                             :flush (when (> c 0) (seq::emit (,wrap (subseq buf 0 c)))))
         (setf (svref buf c) x)
         (when (= (incf c) k)
           (let ((chunk buf))
             (setf buf (make-array k) c 0)
             (seq::emit (,wrap chunk))))))))

(defmacro def-windows (name snapshot wrap)
  "WINDOWS over a ring buffer, emitting (WRAP (SNAPSHOT ring i k))."
  `(defun ,name (n it)
     (let ((src (it:seq it)) (k n))
       (declare (fixnum k))
       (seq::%adapter (x src :state ((ring (make-array k)) (i 0))
                             :declare ((simple-vector ring) (fixnum i)))
         (setf (svref ring (mod i k)) x)
         (incf i)
         (when (>= i k)
           (seq::emit (,wrap (,snapshot ring i k))))))))

(declaim (inline ring->list ring->vector))
(defun ring->list (ring i k)
  (declare (simple-vector ring) (fixnum i k))
  (loop for j of-type fixnum from (- i k) below i collect (svref ring (mod j k))))
(defun ring->vector (ring i k)
  (declare (simple-vector ring) (fixnum i k))
  (let ((v (make-array k)))
    (loop for j of-type fixnum from 0 below k
          do (setf (svref v j) (svref ring (mod (+ (- i k) j) k))))
    v))

(defmacro def-split-list (name wrap)
  "SPLIT-IF on a character delimiter, accumulating into a list.  Keeps empty
groups, like SPLIT-SEQUENCE."
  `(defun ,name (delim it)
     (let ((src (it:seq it)))
       (seq::%adapter (x src :state ((buf '()) (any nil))
                             :flush (when any (seq::emit (,wrap (nreverse buf)))))
         (setf any t)
         (if (char= (the character x) (the character delim))
             (let ((g (nreverse buf))) (setf buf '()) (seq::emit (,wrap g)))
             (push x buf))))))

(defmacro def-split-string (name wrap)
  "SPLIT-IF on a character delimiter, accumulating into a reused string buffer
and emitting a fresh simple-string per group."
  `(defun ,name (delim it)
     (let ((src (it:seq it)))
       (seq::%adapter (x src :state ((buf (make-array 16 :element-type 'character
                                                         :adjustable t :fill-pointer 0))
                                     (any nil))
                             :flush (when any (seq::emit (,wrap (subseq buf 0)))))
         (setf any t)
         (if (char= (the character x) (the character delim))
             (let ((g (subseq buf 0))) (setf (fill-pointer buf) 0) (seq::emit (,wrap g)))
             (vector-push-extend x buf))))))

(defmacro id (x) x)

(def-chunks-list   chunks/list        id)
(def-chunks-list   chunks/seq-list   it:seq)
(def-chunks-vector chunks/vector      id)
(def-chunks-vector chunks/seq-vector it:seq)
(def-windows windows/list        ring->list   id)
(def-windows windows/seq-list   ring->list   it:seq)
(def-windows windows/vector      ring->vector id)
(def-windows windows/seq-vector ring->vector it:seq)
(def-split-list   split/list        id)
(def-split-list   split/seq-list   it:seq)
(def-split-string split/string      id)
(def-split-string split/seq-string it:seq)

;;; ---- Workloads ---------------------------------------------------------------------------

(defmacro fx (form) `(the fixnum ,form))

(defun scrambled (n)
  "N pseudo-random fixnums in [0,1000), as a lazy seq."
  (it:fmap (lambda (x) (declare (fixnum x)) (fx (mod (fx (* x 7919)) 1000))) (it:range n)))

(defun csv-string (fields)
  (with-output-to-string (s)
    (dotimes (i fields)
      (when (> i 0) (write-char #\, s))
      (format s "~d" (mod (* i 7919) 100000)))))

(defun digits (acc c)
  (declare (fixnum acc) (character c))
  (fx (+ (fx (* acc 10)) (the fixnum (digit-char-p c)))))

(defun run-all (&key (n 2000000) (reps 5))
  (declare (fixnum n))
  (setf h::*reps* reps
        h::*results* (make-hash-table :test 'equal)
        h::*approaches* '()
        h::*workloads* '())
  (format t "~&Group representation benchmark, N = ~:d (median of ~d)~%" n reps)
  (let* ((total (fx (/ (* n (1- n)) 2)))
         ;; Reference answers computed with plain loops.
         (win-avg (let ((xs (it:collect (scrambled n) 'vector)))
                    (declare (simple-vector xs))
                    (loop for i of-type fixnum from 4 below n
                          sum (loop for j of-type fixnum from (- i 4) to i
                                    sum (the fixnum (svref xs j)) fixnum)
                          fixnum)))
         (win-pairs (let ((xs (it:collect (scrambled n) 'vector)))
                      (declare (simple-vector xs))
                      (loop for i of-type fixnum from 1 below n
                            count (< (the fixnum (svref xs (1- i))) (the fixnum (svref xs i))))))
         (fields (floor n 6))
         (csv (csv-string fields))
         (csv-sum (loop for i below fields sum (mod (* i 7919) 100000))))
    (macrolet ((chunk-row (label ctor k consume)
                 `(h::run-bench ,(format nil "~a/~d" (car consume) k) ,label
                               (lambda () (it:sum (it:fmap (lambda (g) ,(cadr consume))
                                                           (,ctor ,k (it:range n)))))
                               total))
               (chunk-group (k consume &rest variants)
                 `(progn ,@(loop for (label ctor) on variants by #'cddr
                                 collect `(chunk-row ,label ,ctor ,k ,consume)))))
      ;; sum/K: groups consumed by a seq consumer.
      (dolist (k '(4 64 4096))
        (format t "~&-- sum/~d~%" k)
        (ecase k
          (4    (chunk-group 4    ("sum" (it:sum g))
                             "list (lib)" it:chunks "list" chunks/list "vector" chunks/vector
                             "seq(list)" chunks/seq-list "seq(vector)" chunks/seq-vector))
          (64   (chunk-group 64   ("sum" (it:sum g))
                             "list (lib)" it:chunks "list" chunks/list "vector" chunks/vector
                             "seq(list)" chunks/seq-list "seq(vector)" chunks/seq-vector))
          (4096 (chunk-group 4096 ("sum" (it:sum g))
                             "list (lib)" it:chunks "list" chunks/list "vector" chunks/vector
                             "seq(list)" chunks/seq-list "seq(vector)" chunks/seq-vector))))
      ;; native/64: the batch goes to plain CL code.  Seqs must be collected first.
      (format t "~&-- native/64~%")
      (chunk-row "list (lib)" it:chunks 64 ("native" (loop for x in g sum (the fixnum x) fixnum)))
      (chunk-row "list" chunks/list 64 ("native" (loop for x in g sum (the fixnum x) fixnum)))
      (chunk-row "vector" chunks/vector 64
                 ("native" (loop for x across (the simple-vector g) sum (the fixnum x) fixnum)))
      (chunk-row "seq(list)" chunks/seq-list 64
                 ("native" (loop for x in (it:collect g) sum (the fixnum x) fixnum)))
      (chunk-row "seq(vector)" chunks/seq-vector 64
                 ("native" (loop for x across (the simple-vector (it:collect g 'vector))
                                 sum (the fixnum x) fixnum))))
    ;; win-avg: moving sum over windows of 5.
    (format t "~&-- win-avg~%")
    (macrolet ((win (label ctor k body expected)
                 `(h::run-bench ,(if (= k 5) "win-avg" "win-pairs") ,label
                               (lambda () ,(subst ctor 'ctor body)) ,expected)))
      (win "list (lib)"   it:windows          5 (it:sum (it:fmap #'it:sum (ctor 5 (scrambled n)))) win-avg)
      (win "list"         windows/list        5 (it:sum (it:fmap #'it:sum (ctor 5 (scrambled n)))) win-avg)
      (win "vector"       windows/vector      5 (it:sum (it:fmap #'it:sum (ctor 5 (scrambled n)))) win-avg)
      (win "seq(list)"   windows/seq-list   5 (it:sum (it:fmap #'it:sum (ctor 5 (scrambled n)))) win-avg)
      (win "seq(vector)" windows/seq-vector 5 (it:sum (it:fmap #'it:sum (ctor 5 (scrambled n)))) win-avg)
      ;; win-pairs: element access, each representation's natural accessor.
      (format t "~&-- win-pairs~%")
      (win "list (lib)" it:windows 2
           (it:count-if (lambda (w) (< (the fixnum (first w)) (the fixnum (second w))))
                        (ctor 2 (scrambled n)))
           win-pairs)
      (win "list" windows/list 2
           (it:count-if (lambda (w) (< (the fixnum (first w)) (the fixnum (second w))))
                        (ctor 2 (scrambled n)))
           win-pairs)
      (win "vector" windows/vector 2
           (it:count-if (lambda (w) (< (the fixnum (svref w 0)) (the fixnum (svref w 1))))
                        (ctor 2 (scrambled n)))
           win-pairs)
      (win "seq(list)" windows/seq-list 2
           (it:count-if (lambda (w) (< (the fixnum (it:nth 0 w)) (the fixnum (it:nth 1 w))))
                        (ctor 2 (scrambled n)))
           win-pairs)
      (win "seq(vector)" windows/seq-vector 2
           (it:count-if (lambda (w) (< (the fixnum (it:nth 0 w)) (the fixnum (it:nth 1 w))))
                        (ctor 2 (scrambled n)))
           win-pairs))
    ;; csv-parse / csv-fold over a CSV string of about N characters.
    (format t "~&-- csv (~:d chars, ~:d fields)~%" (length csv) fields)
    (flet ((parse (s) (parse-integer s)))
      (h::run-bench "csv-parse" "list"
                   (lambda () (it:sum (it:fmap (lambda (g) (parse (coerce g 'string)))
                                               (split/list #\, csv))))
                   csv-sum)
      (h::run-bench "csv-parse" "vector"
                   (lambda () (it:sum (it:fmap #'parse (split/string #\, csv)))) csv-sum)
      (h::run-bench "csv-parse" "seq(list)"
                   (lambda () (it:sum (it:fmap (lambda (g) (parse (it:collect g 'string)))
                                               (split/seq-list #\, csv))))
                   csv-sum)
      (h::run-bench "csv-parse" "seq(vector)"
                   (lambda () (it:sum (it:fmap (lambda (g) (parse (it:collect g 'string)))
                                               (split/seq-string #\, csv))))
                   csv-sum))
    (dolist (v (list (cons "list" #'split/list) (cons "vector" #'split/string)
                     (cons "seq(list)" #'split/seq-list) (cons "seq(vector)" #'split/seq-string)))
      (let ((ctor (cdr v)))
        (declare (function ctor))
        (h::run-bench "csv-fold" (car v)
                     (lambda () (it:sum (it:fmap (lambda (g) (it:fold #'digits 0 g))
                                                 (funcall ctor #\, csv))))
                     csv-sum)))
    (h::print-matrix :baseline "list")))
