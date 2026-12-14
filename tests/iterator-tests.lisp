(in-package #:seq/tests)
(def-suite iterator-tests :in seq)
(in-suite iterator-tests)

(defun counter-iterator (n &key fold single-pass)
  "0..N-1 built directly on the protocol: a :next opener, and a :fold opener when FOLD."
  (it:make-iterator
   :next (lambda () (let ((i 0)) (lambda () (if (< i n) (values (prog1 i (incf i)) t) (values nil nil)))))
   :fold (and fold
              (lambda () (let ((i 0))
                           (lambda (k) (loop while (< i n) do (let ((x i)) (incf i) (funcall k x)))))))
   :single-pass single-pass))

(test make-iterator-contract
  (check-iterable (lambda () (counter-iterator 5)) '(0 1 2 3 4))
  (check-iterable (lambda () (counter-iterator 5 :fold t)) '(0 1 2 3 4))
  (check-iterable (lambda () (counter-iterator 0)) '())
  (check-iterable (lambda () (counter-iterator 4 :single-pass t)) '(0 1 2 3) :single-pass t)
  (signals type-error (it:make-iterator :next 3))
  (signals error (it:make-iterator)))

(test openers-run-per-traversal
  (let* ((opens 0)
         (x (it:make-iterator :next (lambda () (incf opens) (let ((i 0)) (lambda () (if (< i 2) (values (incf i) t) (values nil nil))))))))
    (is (= 0 opens))
    (is (equal '(1 2) (it:collect x)))
    (is (equal '(1 2) (it:collect x)))
    (is (= 2 opens))))

(test only-the-used-side-is-opened
  (let* ((log '())
         (x (it:make-iterator :next (lambda () (push :next log) (lambda () (values nil nil)))
                              :fold (lambda () (push :fold log) (lambda (k) (declare (ignore k)))))))
    (it:collect x)
    (is (equal '(:fold) log))
    (it:open-next x)
    (is (equal '(:next :fold) log))))

(test single-pass-error-on-second-open
  (let ((x (counter-iterator 3 :single-pass t)))
    (is (equal '(0 1 2) (it:collect x)))
    (signals it:single-pass-error (it:open-next x))
    (signals it:single-pass-error (it:open-fold x))
    (signals it:single-pass-error (it:cursor x))
    (handler-case (it:collect x)
      (it:single-pass-error (e)
        (is (eq x (it:single-pass-error-iterator e)))
        (is (search "collect it first" (princ-to-string e)))))))

(test single-pass-propagates-through-adapters
  (let ((m (it:fmap #'1+ (counter-iterator 3 :single-pass t))))
    (is (equal '(1 2 3) (it:collect m)))
    (signals it:single-pass-error (it:collect m))))

(test printing
  ;; Implementations differ in how they print the type name: SBCL prints
  ;; #<SEQ:ITERATOR (0 1 2)>, ECL #<iterator (0 1 2)>.
  (flet ((pr (x) (let ((*print-length* nil) (it:*print-preview* 5))
                   (string-downcase (prin1-to-string x)))))
    #+sbcl (is (string= "#<SEQ:ITERATOR (0 1 2)>"
                        (let ((*package* (find-package :keyword))) (prin1-to-string (it:range 3)))))
    (is (search "iterator (0 1 2)>" (pr (it:range 3))))
    (is (search "iterator ()>" (pr (it:empty))))
    (is (search "iterator (0 1 2 3 4 ...)>" (pr (it:range))))
    (is (search "iterator (\"a\")>" (pr (it:iter '("a")))))
    (let ((*print-length* 2) (it:*print-preview* 5))
      (is (search "iterator (0 1 ...)>" (string-downcase (prin1-to-string (it:range))))))
    (let ((it:*print-preview* nil))
      (is (search "iterator ..." (string-downcase (prin1-to-string (it:range 3))))))
    ;; single-pass iterators are not read by printing
    (let ((x (counter-iterator 3 :single-pass t)))
      (is (search "single-pass" (pr x)))
      (is (equal '(0 1 2) (it:collect x)))
      (is (search "spent" (pr x))))
    ;; an error while previewing doesn't break printing
    (is (search "error while previewing"
                (pr (it:fmap (lambda (x) (/ 1 x)) (it:range 3)))))
    ;; nor does a preview that never finds an element (SBCL only: elsewhere the
    ;; preview has no time limit and is off by default)
    #+sbcl (is (search "preview timed out" (pr (it:filter (constantly nil) (it:range)))))))

(test iterator-is-a-sequence
  #+sbcl (is (typep (counter-iterator 1) 'sequence))
  (is (it:iteratorp (counter-iterator 1)))
  (is (not (it:iteratorp '(1))))
  (is (eq 'it:iterator (type-of (it:iter (counter-iterator 1)))))
  (let ((x (counter-iterator 1))) (is (eq x (it:iter x)))))

(test default-size-hint
  (is (equal '(0 nil) (hint (counter-iterator 3))))
  (is (equal '(2 2) (hint (it:make-iterator :next (lambda () (lambda () (values nil nil)))
                                            :size-hint (lambda () (values 2 2))))))
  (signals type-error (it:size-hint '(1 2))))

;;; Cursors

(test cursor-next-and-peek
  (let ((c (it:cursor (it:range 3))))
    (is (it:cursorp c))
    (is (eq c (it:cursor c)))
    (is (equal '(0 t) (multiple-value-list (it:peek c))))
    (is (equal '(0 t) (multiple-value-list (it:peek c))))
    (is (equal '(0 t) (multiple-value-list (it:next c))))
    (is (equal '(1 t) (multiple-value-list (it:next c))))
    (is (equal '(2 t) (multiple-value-list (it:peek c))))
    (is (equal '(2 t) (multiple-value-list (it:next c))))
    (is (exhausted-p c))))

(test cursor-peek-is-lazy
  (is (= 0 (counting (n) (it:cursor (it:fmap (lambda (x) (funcall n) x) (it:range 5))))))
  (is (= 1 (counting (n) (let ((c (it:cursor (it:fmap (lambda (x) (funcall n) x) (it:range 5)))))
                           (it:peek c) (it:peek c) (it:next c))))))

(test cursor-over-any-iterable
  (is (equal '(a b) (take-list 2 '(a b c))))
  (is (equal '(#\x) (take-list 1 "xyz")))
  (let ((c (it:cursor (vector 1 2 3))))
    (it:next c)
    (is (equal '(2 3) (it:collect c)))))

(test peek-does-not-alias-other-traversals
  ;; The old design swapped closures inside the iterator, so peeking lost an
  ;; element for adapters built earlier.  Cursors are independent traversals.
  (let* ((r (it:range 5))
         (m (it:fmap #'1+ r))
         (c (it:cursor r)))
    (it:peek c)
    (is (equal '(1 2 3 4 5) (it:collect m)))
    (is (equal '(0 1 2 3 4) (it:collect r)))
    (is (equal '(0 1 2 3 4) (it:collect c)))))

(test next-and-peek-need-a-cursor
  (dolist (f (list #'it:next #'it:peek))
    (signals type-error (funcall f (it:range 3)))
    (signals type-error (funcall f '(1 2)))
    (handler-case (funcall f (it:range 3))
      (type-error (e) (is (search "seq:cursor" (princ-to-string e)))))))

(test cursor-continues-as-an-iterable
  ;; "read the header, then process the rest"
  (let ((c (it:cursor (it:range 1 6))))
    (is (= 1 (it:next c)))
    (is (= 14 (it:sum c)))
    (is (exhausted-p c)))
  (let ((c (it:cursor '(:h 1 2 3 4))))
    (it:next c)
    (is (equal '(1 2) (it:collect (it:take 2 c))))
    (is (equal '(3 4) (it:collect c))))
  ;; an iterator made from a cursor is single-pass: its elements depend on the cursor
  (let* ((c (it:cursor (it:range 4))) (x (it:iter c)))
    (it:collect x)
    (signals it:single-pass-error (it:collect x))))

(test cursor-size-hint
  (let ((c (it:cursor (it:range 5))))
    (is (equal '(5 5) (hint c)))
    (it:next c)
    (is (equal '(4 4) (hint c)))
    (it:peek c)
    (is (equal '(4 4) (hint c)))
    (it:collect c)
    (is (equal '(0 0) (hint c))))
  (let ((c (it:cursor (it:filter #'evenp (it:range 10)))))
    (it:next c)
    (is (equal '(0 9) (hint c))))
  (let ((c (it:cursor (it:from-fn (lambda () (values 1 t))))))
    (is (equal '(0 nil) (hint c)))
    (it:peek c)
    (is (equal '(1 nil) (hint c)))))

(test cursor-prints
  (let ((c (it:cursor (it:range 3))))
    (is (search "at 0" (princ-to-string c)))
    (it:collect c)
    (is (search "done" (princ-to-string c)))))

;;; The bugs that motivated re-iterable iterators.

(test re-traversal-regressions
  (let ((s (it:fmap #'1+ (it:range 5))))   ; 1 2 3 4 5
    (is (eql 4 (it:find-if (lambda (x) (= x 4)) s)))
    (is (= 2 (it:size (it:filter #'evenp s))))
    (is (= 5 (it:size s)))
    (is (= 15 (it:sum s)))
    (is (equal '(1 2 3 4 5) (it:collect s)))
    (is (equal '(1 2 3 4 5) (it:collect s)))))
