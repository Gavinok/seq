(in-package #:seq/tests)
(def-suite sources-tests :in seq)
(in-suite sources-tests)

(defun take-list (n it)
  "Pull up to N elements of IT with NEXT."
  (loop repeat n
        for (x ok) = (multiple-value-list (it:next it))
        while ok collect x))

(defun hint (it) (multiple-value-list (it:size-hint it)))

(defun fold-list (it)
  "Drain IT through its FOLD path."
  (let ((acc '())) (it::%do-fold (x it) (push x acc)) (nreverse acc)))

(defun exhausted-p (it)
  (and (equal '(nil nil) (multiple-value-list (it:next it)))
       (equal '(nil nil) (multiple-value-list (it:next it)))
       (null (fold-list it))))

(defun check-early-exit-then-next (make expected)
  "Stop a fold after 2 elements, then continue with NEXT and FOLD: no loss, no repeat."
  (let ((it (funcall make)) (got '()))
    (block stop
      (it::%do-fold (x it) (push x got) (when (= (length got) 2) (return-from stop))))
    (is (equal (subseq expected 0 2) (reverse got)))
    (is (equal (list (third expected) t) (multiple-value-list (it:next it))))
    (is (equal (nthcdr 3 expected) (fold-list it)))
    (is (exhausted-p it))))

(test range-basic
  (is (equal '(0 1 2 3) (it:collect (it:range 4))))
  (is (equal '(2 3 4) (it:collect (it:range 2 5))))
  (is (equal '(0 3 6 9) (it:collect (it:range 0 10 3))))
  (is (equal '(5 3 1) (it:collect (it:range 5 0 -2))))
  (is (null (it:collect (it:range 0))))
  (is (null (it:collect (it:range 5 5))))
  (is (null (it:collect (it:range 5 1))))
  (is (null (it:collect (it:range 1 5 -1))))
  (is (equal '(0 1/2 1 3/2) (it:collect (it:range 0 2 1/2))))
  (is (equal '(0.0 0.5 1.0) (it:collect (it:range 0.0 1.5 0.5))))
  (signals error (it:range 0 5 0)))

(test range-infinite-and-big
  (is (equal '(0 1 2 3 4) (take-list 5 (it:range))))
  (is (equal '(7 8 9) (take-list 3 (it:range 7 nil))))
  (is (equal '(10 7 4) (take-list 3 (it:range 10 nil -3))))
  (let ((m most-positive-fixnum))
    (is (equal (list (- m 1) m) (it:collect (it:range (- m 1) (1+ m)))))
    (is (equal (list m (1+ m) (+ m 2)) (take-list 3 (it:range m nil))))
    (is (equal (list (- m 2) m) (it:collect (it:range (- m 2) (1+ m) 2))))))

(test range-hints
  (is (equal '(4 4) (hint (it:range 4))))
  (is (equal '(4 4) (hint (it:range 0 10 3))))
  (is (equal '(3 3) (hint (it:range 5 0 -2))))
  (is (equal '(0 0) (hint (it:range 5 1))))
  (let ((r (it:range 10)))
    (it:next r) (it:next r)
    (is (equal '(8 8) (hint r))))
  (is (equal '(3 3) (hint (it:range 0 3/2 1/2))))
  (destructuring-bind (lo hi) (hint (it:range)) (is (and (> lo 0) (null hi)))))

(test range-protocol
  (check-early-exit-then-next (lambda () (it:range 6)) '(0 1 2 3 4 5))
  (check-early-exit-then-next (lambda () (it:range 0 6 1/1)) '(0 1 2 3 4 5))
  (let ((r (it:range 5 0 -1)))
    (it:next r)
    (is (equal '(4 3 2 1) (fold-list r))))
  (let ((r (it:range)) (got '()))
    (block stop (it::%do-fold (x r) (push x got) (when (= x 4) (return-from stop))))
    (is (equal '(5 6) (take-list 2 r)))))

(test repeat-tests
  (is (equal '(x x x) (it:collect (it:repeat 'x 3))))
  (is (null (it:collect (it:repeat 'x 0))))
  (is (equal '(x x x x) (take-list 4 (it:repeat 'x))))
  (is (equal '(3 3) (hint (it:repeat 1 3))))
  (check-early-exit-then-next (lambda () (it:repeat 7 6)) '(7 7 7 7 7 7)))

(test iterate-is-lazy
  (is (equal '(1 2 4 8 16) (take-list 5 (it:iterate (lambda (x) (* 2 x)) 1))))
  (let ((calls 0))
    (let ((it (it:iterate (lambda (x) (incf calls) (1+ x)) 0)))
      (is (= 0 calls))
      (it:next it)
      (is (= 0 calls))
      (it:next it)
      (is (= 1 calls))))
  (check-early-exit-then-next (lambda () (it:take 6 (it:iterate #'1+ 0))) '(0 1 2 3 4 5)))

(test unfold-tests
  (let ((mk (lambda () (it:unfold (lambda (s) (if (< s 5) (values (* s s) (1+ s) t) (values nil nil nil))) 0))))
    (is (equal '(0 1 4 9 16) (it:collect (funcall mk))))
    (check-early-exit-then-next (lambda () (funcall mk)) '(0 1 4 9 16))
    (let ((it (funcall mk))) (it:collect it) (is (exhausted-p it))))
  (let ((calls 0))
    (let ((it (it:unfold (lambda (s) (incf calls) (values s s nil)) 0)))
      (it:next it) (it:next it) (fold-list it)
      (is (= 1 calls)))))

(test from-fn-tests
  (let* ((i 0)
         (it (it:from-fn (lambda () (if (< i 3) (values (incf i) t) (values nil nil))))))
    (is (equal '(1 2 3) (it:collect it)))
    (is (exhausted-p it)))
  ;; a thunk that would start producing again must not be called after the end
  (let* ((i 0)
         (it (it:from-fn (lambda () (incf i) (if (= i 2) (values nil nil) (values i t))))))
    (is (equal '(1) (it:collect it)))
    (is (exhausted-p it))
    (is (= 2 i)))
  (let ((i 0))
    (check-early-exit-then-next
     (lambda () (setf i 0) (it:from-fn (lambda () (if (< i 6) (values (prog1 i (incf i)) t) (values nil nil)))))
     '(0 1 2 3 4 5))))

(test once-and-empty
  (is (equal '(5) (it:collect (it:once 5))))
  (is (equal '(1 1) (hint (it:once 5))))
  (let ((o (it:once 5))) (it:next o) (is (equal '(0 0) (hint o))) (is (exhausted-p o)))
  (is (null (it:collect (it:empty))))
  (is (equal '(0 0) (hint (it:empty))))
  (is (exhausted-p (it:empty))))

(test lines-and-chars
  (with-input-from-string (s (format nil "a~%bb~%~%ccc"))
    (is (equal '("a" "bb" "" "ccc") (it:collect (it:lines s)))))
  (with-input-from-string (s (format nil "x~%y~%z"))
    (let ((it (it:lines s)))
      (is (equal '("x" t) (multiple-value-list (it:next it))))
      (is (equal '("y" "z") (fold-list it)))
      (is (exhausted-p it))))
  (with-input-from-string (s "abc")
    (is (equal '(#\a #\b #\c) (it:collect (it:chars s)))))
  (with-input-from-string (s "")
    (is (null (it:collect (it:chars s)))))
  (with-input-from-string (s "ab")
    (let ((it (it:chars s)))
      (is (eql #\a (it:next it)))
      (is (equal '(#\b) (fold-list it))))))

(test iter-list
  (is (equal '(1 2 3) (it:collect (it:iter '(1 2 3)))))
  (is (null (it:collect (it:iter nil))))
  (is (equal '(3 3) (hint (it:iter '(1 2 3)))))
  (let ((it (it:iter '(1 2 3)))) (it:next it) (is (equal '(2 2) (hint it))))
  (is (equal '(0 nil) (hint (it:iter (let ((l (list 1 2))) (setf (cddr l) l) l)))))
  (check-early-exit-then-next (lambda () (it:iter '(0 1 2 3 4 5))) '(0 1 2 3 4 5))
  (is (exhausted-p (it:iter nil))))

(test iter-vector
  (dolist (v (list (vector 1 2 3) "abc" (coerce "abc" 'simple-base-string)
                   (make-array 3 :element-type '(unsigned-byte 8) :initial-contents '(1 2 3))
                   (make-array 3 :initial-contents '(1 2 3) :adjustable t)
                   (make-array 5 :initial-contents '(1 2 3 4 5) :fill-pointer 3)
                   (make-array 3 :element-type 'fixnum :initial-contents '(1 2 3))))
    (let ((expected (coerce v 'list)))
      (is (equal expected (it:collect (it:iter v))))
      (is (equal '(3 3) (hint (it:iter v))))
      (let ((it (it:iter v)))
        (is (eql (first expected) (it:next it)))
        (is (equal '(2 2) (hint it)))
        (is (equal (rest expected) (fold-list it)))
        (is (exhausted-p it)))))
  (is (null (it:collect (it:iter #()))))
  (is (null (it:collect (it:iter ""))))
  (check-early-exit-then-next (lambda () (it:iter (vector 0 1 2 3 4 5))) '(0 1 2 3 4 5))
  (check-early-exit-then-next (lambda () (it:iter "012345")) (coerce "012345" 'list)))

(test iter-hash-table
  (let ((h (make-hash-table)))
    (setf (gethash :a h) 1 (gethash :b h) 2)
    (is (equal '((:a . 1) (:b . 2))
               (sort (it:collect (it:iter h)) #'string< :key #'car)))
    (is (equal '(2 2) (hint (it:iter h))))
    ;; snapshot: mutation during iteration is harmless
    (let ((n 0))
      (it:for-each (lambda (kv) (incf n) (setf (gethash (list (car kv)) h) 0)) (it:iter h))
      (is (= 2 n))))
  (is (null (it:collect (it:iter (make-hash-table))))))

(test iter-function
  (let* ((i 0) (f (lambda () (if (< i 3) (values (incf i) t) (values nil nil)))))
    (is (equal '(1 2 3) (it:collect (it:iter f))))))

(defclass counter-seq (sequence standard-object)
  ((n :initarg :n :reader counter-n)))
(defmethod sequence:length ((s counter-seq)) (counter-n s))
(defmethod sequence:elt ((s counter-seq) i) i)
(defmethod sequence:make-sequence-iterator ((s counter-seq) &key from-end start end)
  (declare (ignore from-end start end))
  (values 0 (counter-n s) nil
          (lambda (seq st fe) (declare (ignore seq fe)) (1+ st))
          (lambda (seq st lim fe) (declare (ignore seq fe)) (>= st lim))
          (lambda (seq st) (declare (ignore seq)) st)
          nil nil nil))

(test iter-generic-sequence
  (let ((it (it:iter (make-instance 'counter-seq :n 5))))
    (is (equal '(5 5) (hint it)))
    (is (eql 0 (it:next it)))
    (is (equal '(4 4) (hint it)))
    (is (equal '(1 2 3 4) (fold-list it)))
    (is (exhausted-p it)))
  (check-early-exit-then-next (lambda () (it:iter (make-instance 'counter-seq :n 6))) '(0 1 2 3 4 5))
  (is (null (it:collect (it:iter (make-instance 'counter-seq :n 0))))))

(test iter-identity
  (let* ((r (it:range 3)) (same (eq r (it:iter r)))) (is-true same)))
