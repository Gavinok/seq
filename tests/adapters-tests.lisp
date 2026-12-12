(in-package #:seq/tests)
(def-suite adapters-tests :in seq)
(in-suite adapters-tests)

(defun check-protocol (make expected)
  "MAKE builds a fresh iterator that must yield EXPECTED via fold, via next, with early
exit followed by next/fold, and stay exhausted."
  (is (equal expected (fold-list (funcall make))))
  (is (equal expected (let ((it (funcall make)))
                        (prog1 (take-list (+ 5 (length expected)) it)
                          (is (exhausted-p it))))))
  (when (>= (length expected) 3)
    (check-early-exit-then-next make expected))
  ;; alternate next and a one-element fold
  (let ((it (funcall make)) (got '()))
    (loop
      (multiple-value-bind (x ok) (it:next it)
        (unless ok (return))
        (push x got))
      (block one (it::%do-fold (x it) (push x got) (return-from one))))
    (is (equal expected (nreverse got)))))

(test map-tests
  (check-protocol (lambda () (it:map #'1+ (it:range 5))) '(1 2 3 4 5))
  (check-protocol (lambda () (it:map #'+ '(1 2 3 4) (it:range 10) #(10 20 30 40 50))) '(11 23 35 47))
  (is (null (it:collect (it:map #'1+ nil))))
  (is (equal '(5 5) (hint (it:map #'1+ (it:range 5)))))
  (is (equal '(3 3) (hint (it:map #'+ '(1 2 3) (it:range 10)))))
  (is (equal '(3 3) (hint (it:map #'+ (it:range) '(1 2 3)))))
  (is (equal '(2 4 6) (it:collect (it:map '* '(1 2 3) '(2 2 2)))))
  ;; laziness: infinite source, and f only called on demand
  (let ((calls 0))
    (let ((it (it:map (lambda (x) (incf calls) x) (it:range))))
      (is (= 0 calls))
      (is (equal '(0 1 2) (take-list 3 it)))
      (is (= 3 calls)))))

(test filter-tests
  (check-protocol (lambda () (it:filter #'evenp (it:range 10))) '(0 2 4 6 8))
  (is (null (it:collect (it:filter #'evenp '(1 3 5)))))
  (is (null (it:collect (it:filter #'evenp nil))))
  (is (equal '(0 5) (hint (it:filter #'evenp (it:range 5)))))
  (is (equal '(0 2 4 6) (take-list 4 (it:filter #'evenp (it:range))))))

(test filter-map-and-map-while
  (check-protocol (lambda () (it:filter-map (lambda (x) (and (oddp x) (* x x))) (it:range 8)))
                  '(1 9 25 49))
  (check-protocol (lambda () (it:map-while (lambda (x) (and (< x 5) (* 2 x))) (it:range)))
                  '(0 2 4 6 8))
  (is (null (it:collect (it:map-while (lambda (x) (and (< x 5) x)) '(7 1)))))
  (is (null (it:collect (it:filter-map #'identity nil))))
  ;; map-while stops for good even if later elements would pass
  (let ((it (it:map-while (lambda (x) (and (< x 2) x)) '(0 1 5 0 1))))
    (is (equal '(0 1) (it:collect it)))
    (is (exhausted-p it))))

(test take-tests
  (check-protocol (lambda () (it:take 5 (it:range))) '(0 1 2 3 4))
  (check-protocol (lambda () (it:take 3 '(a b c d e))) '(a b c))
  (is (null (it:collect (it:take 0 (it:range)))))
  (is (equal '(1 2) (it:collect (it:take 5 '(1 2)))))
  (is (equal '(5 5) (hint (it:take 5 (it:range)))))
  (is (equal '(3 3) (hint (it:take 5 '(1 2 3)))))
  (is (equal '(2 2) (hint (it:take 2 (it:repeat 0)))))
  ;; never pulls beyond n
  (let* ((pulled 0)
         (src (it:from-fn (lambda () (values (incf pulled) t))))
         (it (it:take 3 src)))
    (is (equal '(1 2 3) (it:collect it)))
    (is (= 3 pulled))
    (is (equal '(0 0) (hint it)))
    (it:take 0 src)
    (is (null (it:collect (it:take 0 src))))
    (is (= 3 pulled)))
  (signals error (it:take -1 '(1))))

(test take-while-tests
  (check-protocol (lambda () (it:take-while (lambda (x) (< x 5)) (it:range))) '(0 1 2 3 4))
  (is (null (it:collect (it:take-while #'evenp '(1 2)))))
  (is (null (it:collect (it:take-while #'evenp nil))))
  (is (equal '(0 3) (hint (it:take-while #'evenp (it:range 3))))))

(test skip-tests
  (check-protocol (lambda () (it:skip 2 (it:range 6))) '(2 3 4 5))
  (check-protocol (lambda () (it:skip 0 '(1 2 3))) '(1 2 3))
  (is (null (it:collect (it:skip 10 (it:range 3)))))
  (is (equal '(3 3) (hint (it:skip 2 (it:range 5)))))
  (is (equal '(0 0) (hint (it:skip 9 (it:range 5)))))
  (is (equal '(100 101) (take-list 2 (it:skip 100 (it:range)))))
  ;; lazy: nothing is pulled until first use
  (let* ((pulled 0) (it (it:skip 2 (it:from-fn (lambda () (values (incf pulled) t))))))
    (is (= 0 pulled))
    (is (eql 3 (it:next it)))))

(test skip-while-tests
  (check-protocol (lambda () (it:skip-while (lambda (x) (< x 3)) (it:range 6))) '(3 4 5))
  (check-protocol (lambda () (it:skip-while #'evenp '(0 2 3 4 5 6))) '(3 4 5 6))
  (is (null (it:collect (it:skip-while #'numberp '(1 2)))))
  (is (null (it:collect (it:skip-while #'numberp nil))))
  (is (equal '(a) (it:collect (it:skip-while #'numberp '(1 2 a))))))

(test step-by-tests
  (check-protocol (lambda () (it:step-by 3 (it:range 10))) '(0 3 6 9))
  (check-protocol (lambda () (it:step-by 1 '(a b c))) '(a b c))
  (is (equal '(0 5) (it:collect (it:step-by 5 (it:range 6)))))
  (is (equal '(4 4) (hint (it:step-by 3 (it:range 10)))))
  (is (equal '(1 1) (hint (it:step-by 3 (it:range 1)))))
  (is (equal '(0 5 10) (take-list 3 (it:step-by 5 (it:range)))))
  (is (null (it:collect (it:step-by 2 nil))))
  (signals error (it:step-by 0 '(1))))

(test chain-tests
  (check-protocol (lambda () (it:chain '(1 2) (it:range 3) #(7 8))) '(1 2 0 1 2 7 8))
  (check-protocol (lambda () (it:chain nil '(1) nil '(2 3) nil)) '(1 2 3))
  (is (null (it:collect (it:chain))))
  (is (null (it:collect (it:chain nil nil))))
  (is (equal '(7 7) (hint (it:chain '(1 2) (it:range 5)))))
  (is (equal '(1 2 0 1) (take-list 4 (it:chain '(1 2) (it:range)))))
  (let ((it (it:chain '(1 2) '(3 4))))
    (it:next it)
    (is (equal '(3 3) (hint it)))))

(test zip-tests
  (check-protocol (lambda () (it:zip '(1 2 3) "abcd")) '((1 #\a) (2 #\b) (3 #\c)))
  (check-protocol (lambda () (it:zip (it:range) '(a b c) (it:range 10 20))) '((0 a 10) (1 b 11) (2 c 12)))
  (is (equal '((1) (2)) (it:collect (it:zip '(1 2)))))
  (is (null (it:collect (it:zip nil (it:range)))))
  (is (null (it:collect (it:zip (it:range) nil))))
  (is (equal '(3 3) (hint (it:zip '(1 2 3) (it:range 10)))))
  (is (equal '((0 0) (1 1)) (take-list 2 (it:zip (it:range) (it:range))))))

(test enumerate-tests
  (check-protocol (lambda () (it:enumerate '(a b c d))) '((0 a) (1 b) (2 c) (3 d)))
  (is (null (it:collect (it:enumerate nil))))
  (is (equal '((0 0) (1 1)) (take-list 2 (it:enumerate (it:range)))))
  (is (equal '(4 4) (hint (it:enumerate '(a b c d))))))

(test flat-map-and-flatten
  (check-protocol (lambda () (it:flat-map (lambda (x) (it:range x)) '(0 1 2 3))) '(0 0 1 0 1 2))
  (check-protocol (lambda () (it:flat-map (lambda (x) (list x x)) (it:range 3))) '(0 0 1 1 2 2))
  (check-protocol (lambda () (it:flatten '((1 2) nil #(3) "ab" (4)))) '(1 2 3 #\a #\b 4))
  (is (null (it:collect (it:flatten nil))))
  (is (null (it:collect (it:flatten '(nil nil)))))
  (is (equal '(0 0 1 0 1 2) (take-list 6 (it:flat-map (lambda (x) (it:range x)) (it:range))))))

(test inspect-tests
  (let ((seen '()))
    (check-protocol (lambda () (setf seen nil)
                      (it:inspect (lambda (x) (push x seen)) (it:range 5)))
                    '(0 1 2 3 4))
    (setf seen nil)
    (let ((it (it:inspect (lambda (x) (push x seen)) (it:range))))
      (is (null seen))
      (take-list 3 it)
      (is (equal '(2 1 0) seen)))))

(test scan-tests
  (check-protocol (lambda () (it:scan #'+ 0 (it:range 1 6))) '(1 3 6 10 15))
  (is (null (it:collect (it:scan #'+ 0 nil))))
  (is (equal '(1 3 6) (take-list 3 (it:scan #'+ 0 (it:range 1 nil)))))
  (is (equal '(5 5) (hint (it:scan #'+ 0 (it:range 5))))))

(test peek-tests
  (let ((it (it:range 5)))
    (is (equal '(0 t) (multiple-value-list (it:peek it))))
    (is (equal '(0 t) (multiple-value-list (it:peek it))))
    (is (equal '(5 5) (hint it)))
    (is (equal '(0 t) (multiple-value-list (it:next it))))
    (is (equal '(1 t) (multiple-value-list (it:peek it))))
    (is (equal '(4 4) (hint it)))
    (is (equal '(1 2 3 4) (fold-list it)))
    (is (equal '(nil nil) (multiple-value-list (it:peek it))))
    (is (exhausted-p it)))
  ;; peek then fold delivers the peeked element first
  (let ((it (it:map #'1+ (it:range 4))))
    (it:peek it)
    (is (equal '(1 2 3 4) (it:collect it)))
    (is (exhausted-p it)))
  ;; peek then early-exit fold then next
  (let ((it (it:iter '(a b c d e))))
    (it:peek it)
    (block stop (it::%do-fold (x it) (when (eq x 'b) (return-from stop))))
    (is (equal '(c t) (multiple-value-list (it:peek it))))
    (is (equal '(c d e) (it:collect it))))
  ;; peek works on any iterator, even next-only ones, and on infinite ones
  (let ((it (it:zip (it:range) (it:range 10))))
    (is (equal '((0 0) t) (multiple-value-list (it:peek it))))
    (is (equal '((0 0) (1 1)) (take-list 2 it))))
  (let ((it (it:range)))
    (it:peek it)
    (is (equal '(0 1 2) (take-list 3 it))))
  ;; an adapter built on a peeked iterator still sees the peeked element
  (let ((it (it:range 4)))
    (it:peek it)
    (is (equal '(0 2 4 6) (it:collect (it:map (lambda (x) (* 2 x)) it)))))
  (is (equal '(nil nil) (multiple-value-list (it:peek (it:empty))))))

(test chunks-tests
  (check-protocol (lambda () (it:chunks 2 (it:range 5))) '((0 1) (2 3) (4)))
  (check-protocol (lambda () (it:chunks 3 '(1 2 3 4 5 6))) '((1 2 3) (4 5 6)))
  (is (null (it:collect (it:chunks 3 nil))))
  (is (equal '((1) (2)) (it:collect (it:chunks 1 '(1 2)))))
  (is (equal '(3 3) (hint (it:chunks 2 (it:range 5)))))
  (is (equal '((0 1 2) (3 4 5)) (take-list 2 (it:chunks 3 (it:range)))))
  (signals error (it:chunks 0 '(1))))

(test windows-tests
  (check-protocol (lambda () (it:windows 2 (it:range 5))) '((0 1) (1 2) (2 3) (3 4)))
  (check-protocol (lambda () (it:windows 3 '(a b c d e))) '((a b c) (b c d) (c d e)))
  (is (equal '((a)) (it:collect (it:windows 1 '(a)))))
  (is (equal '((1 2)) (it:collect (it:windows 2 '(1 2)))))
  (is (null (it:collect (it:windows 3 '(1 2)))))
  (is (null (it:collect (it:windows 2 nil))))
  (is (equal '(4 4) (hint (it:windows 2 (it:range 5)))))
  (is (equal '(0 0) (hint (it:windows 9 (it:range 5)))))
  (is (equal '((0 1 2) (1 2 3)) (take-list 2 (it:windows 3 (it:range)))))
  (signals error (it:windows 0 '(1))))

(test cycle-tests
  (is (equal '(1 2 3 1 2 3 1) (take-list 7 (it:cycle '(1 2 3)))))
  (is (null (it:collect (it:take 5 (it:cycle nil)))))
  (is (equal '(x x x) (it:collect (it:take 3 (it:cycle '(x))))))
  (let ((it (it:cycle nil)))
    (is (exhausted-p it)))
  ;; fold: first pass through fold, then replay
  (let ((it (it:cycle '(1 2))) (got '()))
    (block stop (it::%do-fold (x it) (push x got) (when (= (length got) 5) (return-from stop))))
    (is (equal '(1 2 1 2 1) (reverse got)))
    (is (equal '(2 1 2) (take-list 3 it))))
  ;; mixed: partway through the first pass with next, then fold
  (let ((it (it:cycle '(1 2 3))) (got '()))
    (it:next it)
    (block stop (it::%do-fold (x it) (push x got) (when (= (length got) 6) (return-from stop))))
    (is (equal '(2 3 1 2 3 1) (reverse got))))
  ;; the source is not pulled again after the first pass
  (let* ((pulls 0) (n 0)
         (it (it:cycle (it:from-fn (lambda () (incf pulls) (if (< (incf n) 3) (values n t) (values nil nil)))))))
    (take-list 10 it)
    (is (= 3 pulls))))

(test dedup-tests
  (check-protocol (lambda () (it:dedup '(1 1 2 2 2 3 1 1))) '(1 2 3 1))
  (check-protocol (lambda () (it:dedup '("a" "A" "b" "B" "b" "c") :test #'string-equal)) '("a" "b" "c"))
  (check-protocol (lambda () (it:dedup '((1 a) (1 b) (2 c) (1 d)) :key #'first)) '((1 a) (2 c) (1 d)))
  (is (null (it:collect (it:dedup nil))))
  (is (equal '(1) (it:collect (it:dedup '(1 1 1)))))
  (is (equal '(nil) (it:collect (it:dedup '(nil nil)))))
  (is (equal '(0 1 2) (take-list 3 (it:dedup (it:map (lambda (x) (floor x 2)) (it:range)))))))

(test composed-chains
  (let ((it (it:map #'1+ (it:filter #'evenp (it:take 100 (it:range))))))
    (is (equal '(1 3 5) (take-list 3 it)))
    (is (= 47 (length (fold-list it))))
    (is (exhausted-p it)))
  (is (equal '(1 3 5) (it:collect (it:take 3 (it:map #'1+ (it:filter #'evenp (it:range))))))))
