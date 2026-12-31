(in-package #:seq/tests)
(def-suite consumers-tests :in seq)
(in-suite consumers-tests)

(defmacro mv-list (form) `(multiple-value-list ,form))

(test fold-and-reduce
  (is (= 10 (it:fold #'+ 0 (it:range 5))))
  (is (equal '(3 2 1) (it:fold (lambda (acc x) (cons x acc)) nil '(1 2 3))))
  (is (eql 7 (it:fold #'+ 7 nil)))
  (is (= 10 (it:reduce #'+ (it:range 5))))
  (is (= 20 (it:reduce #'+ (it:range 5) :initial-value 10)))
  (is (= 0 (it:reduce #'+ nil)))
  (is (= 1 (it:reduce #'* nil)))
  (is (eql 5 (it:reduce #'+ nil :initial-value 5)))
  (is (eql 9 (it:reduce #'max '(9))))
  (is (equal '((1 . 2) . 3) (it:reduce #'cons '(1 2 3))))
  (is (equal '(1 2 3) (it:reduce (lambda (a b) (declare (ignore a)) b) '((1 2 3)))))
  (is (= 3 (it:reduce #'+ (it:take 3 (it:repeat 1))))))

(test for-each-tests
  (let ((acc '()))
    (is (null (it:for-each (lambda (x) (push x acc)) (it:range 4))))
    (is (equal '(3 2 1 0) acc)))
  (is (null (it:for-each #'identity nil))))

(test collect-tests
  (is (equal '(0 1 2) (it:collect (it:range 3))))
  (is (equal '(0 1 2) (it:collect (it:range 3) 'list)))
  (is (null (it:collect nil)))
  (is (equalp #(0 1 2) (it:collect (it:range 3) 'vector)))
  (is (typep (it:collect (it:range 3) 'simple-vector) 'simple-vector))
  (is (equalp #() (it:collect (it:range 0) 'vector)))
  ;; inexact size hint (filter) and growth beyond 16
  (is (= 50 (length (it:collect (it:filter #'evenp (it:range 100)) 'vector))))
  (is (equalp (coerce (loop for i below 100 collect i) 'vector)
              (it:collect (it:from-fn (let ((i 0)) (lambda () (if (< i 100) (values (prog1 i (incf i)) t) (values nil nil))))) 'vector)))
  (is (equal "abc" (it:collect '(#\a #\b #\c) 'string)))
  (is (equal "" (it:collect nil 'string)))
  (is (equal "abc" (it:collect (it:fmap #'char-downcase "ABC") 'string)))
  (is (equal '(1 2) (coerce (it:collect '(1 2) '(vector fixnum)) 'list)))
  (is (typep (it:collect '(1 2) '(vector fixnum)) '(vector fixnum)))
  (let ((h (it:collect '((:a . 1) (:b . 2)) 'hash-table)))
    (is (= 2 (hash-table-count h)))
    (is (= 1 (gethash :a h)))
    (is (= 2 (gethash :b h))))
  (let ((h (it:collect '(("k" . 1)) '(hash-table :test equal))))
    (is (= 1 (gethash "k" h))))
  (signals type-error (it:collect '(1 2) 'hash-table))
  (is (= 100000 (length (it:collect (it:range 100000) 'vector)))))

(test sum-product-count
  (is (= 45 (it:sum (it:range 10))))
  (is (= 0 (it:sum nil)))
  (is (= 7/2 (it:sum '(1 1/2 2))))
  (is (= 24 (it:product '(1 2 3 4))))
  (is (= 1 (it:product nil)))
  (is (= (expt 2 100) (it:product (it:repeat 2 100))))
  (is (= (1+ most-positive-fixnum) (it:sum (list most-positive-fixnum 1))))
  (is (= 0 (it:size nil)))
  (is (= 5 (it:size (it:range 5))))
  (is (= 50 (it:size (it:filter #'evenp (it:range 100))))))

(test find-position-any-all
  (is (equal '(4 t) (mv-list (it:find-if #'evenp '(1 3 4 5 6)))))
  (is (equal '(nil nil) (mv-list (it:find-if #'evenp '(1 3)))))
  (is (equal '(nil nil) (mv-list (it:find-if #'evenp nil))))
  (is (equal '(nil t) (mv-list (it:find-if #'null '(1 nil 2)))))
  (is (equal '(10 t) (mv-list (it:find-if (lambda (x) (> x 9)) (it:range)))))
  (is (eql 2 (it:position-if #'evenp '(1 3 4 5 6))))
  (is (null (it:position-if #'evenp '(1 3))))
  (is (null (it:position-if #'evenp nil)))
  (is (eql 0 (it:position-if #'evenp (it:range))))
  (is (eq t (it:some #'evenp '(1 2))))
  (is (null (it:some #'evenp '(1 3))))
  (is (null (it:some #'evenp nil)))
  (is (eq t (it:some (lambda (x) (> x 5)) (it:range))))
  (is (eq t (it:every #'evenp '(2 4))))
  (is (eq t (it:every #'evenp nil)))
  (is (null (it:every #'evenp '(2 3 4))))
  (is (null (it:every (lambda (x) (< x 5)) (it:range))))
  ;; CL:SOME returns the predicate's value; several iterables go in lock-step
  (is (eql 4 (it:some (lambda (x) (and (evenp x) (* x 2))) '(1 2 3))))
  (is (eql 3 (it:some (lambda (a b) (and (> b a) b)) (it:range) '(0 0 3 9))))
  (is (eq t (it:every #'< '(1 2 3) (it:range 2 nil))))
  (is (null (it:every #'< '(1 2 3) '(2 3 1))))
  (is (eq t (it:notany #'evenp (it:range 1 10 2))))
  (is (null (it:notany #'= '(1 2) '(0 2))))
  (is (eq t (it:notevery #'evenp (it:range))))
  (is (null (it:notevery #'evenp nil))))

(test consumers-early-exit-leaves-cursor
  (let ((c (it:cursor (it:range 10))))
    (is (equal '(3 t) (mv-list (it:find-if (lambda (x) (= x 3)) c))))
    (is (equal '(4 t) (mv-list (it:next c))))
    (is (eql 1 (it:position-if #'evenp c)))   ; 5 odd, 6 even at index 1
    (is (equal '(7 t) (mv-list (it:next c))))
    (is (eq t (it:some (lambda (x) (= x 8)) c)))
    (is (equal '(9 t) (mv-list (it:peek c))))
    (is (null (it:every (lambda (x) (< x 9)) c)))
    (is (exhausted-p c)))
  (let ((c (it:cursor (it:range 10))))
    (is (equal '(0 t) (mv-list (it:nth 0 c))))
    (is (equal '(3 t) (mv-list (it:nth 2 c))))
    (is (equal '(4 t) (mv-list (it:peek c))))
    (is (= 9 (it:sum (it:take 2 c))))
    (is (equal '(6 t) (mv-list (it:next c)))))
  ;; consumers that run to the end exhaust the cursor
  (let ((c (it:cursor (it:range 5))))
    (it:next c)
    (is (= 10 (it:sum c)))
    (is (exhausted-p c)))
  (let ((c (it:cursor (it:range 5))))
    (it:next c)
    (is (equal '(1 2 3 4) (it:collect c)))
    (is (null (it:collect c)))))

(test interleaving-next-and-consumers
  (let ((c (it:cursor (it:fmap #'1+ (it:range 10)))))
    (is (equal '(1 t) (mv-list (it:next c))))
    (is (= 2 (it:fold (lambda (a x) (declare (ignore a)) x) 0 (it:take 1 c))))
    (is (equal '(3 t) (mv-list (it:next c))))
    (is (= (+ 4 5 6 7 8 9 10) (it:sum c)))
    (is (= 0 (it:sum c)))
    (is (exhausted-p c))))

(test consumers-are-re-iterable
  ;; every consumer on a re-iterable seq gives the same answer twice
  (let ((it (it:fmap #'1+ (it:range 6)))
        (calls (list (lambda (x) (it:fold #'+ 0 x))
                     (lambda (x) (it:reduce #'+ x))
                     (lambda (x) (it:reduce #'+ x :initial-value 10))
                     (lambda (x) (it:for-each #'identity x))
                     #'it:collect
                     (lambda (x) (it:collect x 'vector))
                     #'it:sum #'it:product #'it:size
                     (lambda (x) (mv-list (it:find-if #'evenp x)))
                     (lambda (x) (it:position-if #'evenp x))
                     (lambda (x) (it:some (lambda (e) (> e 5)) x))
                     (lambda (x) (it:every #'plusp x))
                     (lambda (x) (mv-list (it:minimum x)))
                     (lambda (x) (mv-list (it:maximum x)))
                     (lambda (x) (mv-list (it:minimum x :key #'-)))
                     (lambda (x) (mv-list (it:last-elt x)))
                     (lambda (x) (mv-list (it:nth 3 x)))
                     (lambda (x) (mv-list (it:partition #'evenp x))))))
    (dolist (f calls)
      (is (equalp (funcall f it) (funcall f it)))))
  (let ((it (it:range 5)))
    (is (equal '(2 t) (mv-list (it:find-if (lambda (x) (> x 1)) it))))
    (is (= 5 (it:size it)))
    (is (equal '(2 t) (mv-list (it:find-if (lambda (x) (> x 1)) it))))))

(test consumers-on-single-pass
  ;; the first call works, the second signals; checked for every consumer
  (dolist (f (list (lambda (x) (it:fold #'+ 0 x))
                   (lambda (x) (it:reduce #'+ x))
                   (lambda (x) (it:for-each #'identity x))
                   #'it:collect
                   (lambda (x) (it:collect x 'vector))
                   #'it:sum #'it:product #'it:size
                   (lambda (x) (it:find-if #'evenp x))
                   (lambda (x) (it:position-if #'evenp x))
                   (lambda (x) (it:some #'evenp x))
                   (lambda (x) (it:every #'evenp x))
                   #'it:minimum #'it:maximum
                   (lambda (x) (it:minimum x :key #'-))
                   #'it:last-elt
                   (lambda (x) (it:nth 1 x))
                   (lambda (x) (it:partition #'evenp x))))
    (let ((s (sp-range 5)))
      (funcall f s)
      (signals it:single-pass-error (funcall f s))))
  ;; also through an adapter
  (let ((s (it:fmap #'1+ (sp-range 3))))
    (is (equal '(1 2 3) (it:collect s)))
    (signals it:single-pass-error (it:collect s))
    (signals it:single-pass-error (it:sum s))))

(test reduce-without-initial-value
  (let ((calls 0))
    (flet ((f (&optional a b) (incf calls) (+ (or a 0) (or b 0))))
      (is (equal '(7 0) (list (it:reduce #'f '(7)) calls)))
      (is (= 6 (it:reduce #'f (it:range 4))))
      (is (= 3 calls))))
  ;; empty: F is called with no arguments, with and without fusion
  (is (eql 0 (it:reduce #'+ (it:range 0))))
  (is (eql 1 (it:reduce #'* (it:empty))))
  (is (equal '(nil) (list (it:reduce #'list (it:empty)))))
  (is (eq :none (it:reduce (lambda (&rest args) (if args :some :none)) (it:empty))))
  ;; a nil element is still the first element
  (is (eq 'x (it:reduce (lambda (a b) (declare (ignore a)) b) (list nil 'x))))
  (is (null (it:reduce (lambda (&rest args) (declare (ignore args)) :called) (list nil))))
  ;; a one-element seq never calls F
  (is (eql 5 (it:reduce (lambda (&optional a b) (declare (ignore a b)) (error "no")) (it:once 5))))
  ;; with an initial value an empty seq returns it, F untouched
  (is (eql 9 (it:reduce (lambda (&optional a b) (declare (ignore a b)) (error "no")) (it:empty) :initial-value 9)))
  ;; continuing from a cursor
  (let ((c (it:cursor (it:range 5))))
    (it:next c)
    (is (= 10 (it:reduce #'+ c)))
    (is (eql 0 (it:reduce #'+ c)))))

(test consumers-are-lazy
  (flet ((pulled (consumer)
           (counting (n)
             (funcall consumer (it:fmap (lambda (x) (funcall n) x) (it:range))))))
    (is (= 4 (pulled (lambda (s) (it:find-if (lambda (x) (= x 3)) s)))))
    (is (= 4 (pulled (lambda (s) (it:position-if (lambda (x) (= x 3)) s)))))
    (is (= 4 (pulled (lambda (s) (it:some (lambda (x) (= x 3)) s)))))
    (is (= 4 (pulled (lambda (s) (it:every (lambda (x) (< x 3)) s)))))
    (is (= 4 (pulled (lambda (s) (it:nth 3 s)))))
    (is (= 3 (pulled (lambda (s) (it:sum (it:take 3 s))))))
    (is (= 3 (pulled (lambda (s) (it:reduce #'+ (it:take 3 s)))))))
  ;; the same, from a variable so the runtime fallback runs
  (let ((src (it:range)))
    (is (= 4 (counting (n) (it:find-if (lambda (x) (funcall n) (= x 3)) src))))
    (is (= 4 (counting (n) (it:find-if (lambda (x) (funcall n) (= x 3)) src)))))
  ;; nothing is computed until a consumer asks
  (is (= 0 (counting (n) (it:fmap (lambda (x) (funcall n) x) (it:range 10)))))
  (is (= 0 (counting (n) (it:cursor (it:fmap (lambda (x) (funcall n) x) (it:range 10)))))))

(test min-max
  (is (equal '(1 t) (mv-list (it:minimum '(3 1 2)))))
  (is (equal '(3 t) (mv-list (it:maximum '(3 1 2)))))
  (is (equal '(nil nil) (mv-list (it:minimum nil))))
  (is (equal '(nil nil) (mv-list (it:maximum nil))))
  (is (equal '(5 t) (mv-list (it:minimum '(5)))))
  (is (equal '(-3 t) (mv-list (it:minimum '(1 -3 2)))))
  (is (equal '(1 t) (mv-list (it:minimum '(1 -3 2) :key #'abs))))
  (is (equal '(-3 t) (mv-list (it:maximum '(1 -3 2) :key #'abs))))
  (is (equal '(1.5 t) (mv-list (it:minimum '(2 1.5 3)))))
  ;; ties keep the first element
  (is (equal '((1 a) t) (mv-list (it:minimum '((1 a) (1 b) (2 c)) :key #'first))))
  (is (equal '((2 c) t) (mv-list (it:maximum '((1 a) (2 c) (2 d)) :key #'first)))))

(test last-and-nth
  (is (equal '(3 t) (mv-list (it:last-elt '(1 2 3)))))
  (is (equal '(nil nil) (mv-list (it:last-elt nil))))
  (is (equal '(nil t) (mv-list (it:last-elt '(1 nil)))))
  (is (equal '(9 t) (mv-list (it:last-elt (it:range 10)))))
  (is (equal '(a t) (mv-list (it:nth 0 '(a b)))))
  (is (equal '(b t) (mv-list (it:nth 1 '(a b)))))
  (is (equal '(nil nil) (mv-list (it:nth 2 '(a b)))))
  (is (equal '(nil nil) (mv-list (it:nth 0 nil))))
  (is (equal '(1000 t) (mv-list (it:nth 1000 (it:range)))))
  (signals error (it:nth (opaque -1) '(1))))

(test last-and-nth-on-vectors
  ;; vectors are indexed directly; results match a traversal
  (dolist (v (list #(a b c) "abc" (make-array 3 :element-type '(unsigned-byte 8) :initial-contents '(1 2 3))
                   (make-array 5 :fill-pointer 3 :initial-contents '(x y z extra more))))
    (let ((l (it:collect v)))
      (is (equal (list (car (last l)) t) (mv-list (it:last-elt v))))
      (dotimes (i 5)
        (is (equal (if (< i 3) (list (cl:nth i l) t) '(nil nil)) (mv-list (it:nth i v)))))))
  (is (equal '(nil nil) (mv-list (it:last-elt #()))))
  (is (equal '(nil nil) (mv-list (it:last-elt ""))))
  (is (equal '(nil nil) (mv-list (it:nth 0 #()))))
  (is (equal '(nil nil) (mv-list (it:nth (expt 10 30) #(1 2)))))
  (is (equal '(nil nil) (mv-list (it:last-elt (make-array 3 :fill-pointer 0)))))
  (signals type-error (it:nth (opaque -1) #(1)))
  (signals type-error (it:nth (opaque 1.5) #(1 2))))

(test partition-tests
  (is (equal '((0 2 4) (1 3)) (mv-list (it:partition #'evenp (it:range 5)))))
  (is (equal '(nil nil) (mv-list (it:partition #'evenp nil))))
  (is (equal '(nil (1 3)) (mv-list (it:partition #'evenp '(1 3)))))
  (is (equal '((2 4) nil) (mv-list (it:partition #'evenp '(2 4))))))

(test consumers-on-collections
  (is (= 6 (it:sum #(1 2 3))))
  (is (= 3 (it:size "abc")))
  (is (equal '(#\c t) (mv-list (it:last-elt "abc"))))
  (let ((h (make-hash-table)))
    (setf (gethash 1 h) 10)
    (is (equal '((1 . 10)) (it:collect h)))
    (is (= 10 (it:sum (it:fmap #'cdr h))))))
