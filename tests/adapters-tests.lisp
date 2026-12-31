(in-package #:seq/tests)
(def-suite adapters-tests :in seq)
(in-suite adapters-tests)

(test map-tests
  (check-iterable (lambda () (it:fmap #'1+ (it:range 5))) '(1 2 3 4 5))
  (check-iterable (lambda () (it:fmap #'+ '(1 2 3 4) (it:range 10) #(10 20 30 40 50))) '(11 23 35 47))
  (check-iterable (lambda () (it:fmap #'1+ nil)) '())
  (check-iterable (lambda () (it:fmap #'1+ (sp '(1 2 3 4)))) '(2 3 4 5) :single-pass t)
  (check-iterable (lambda () (it:fmap #'+ (sp '(1 2 3)) '(10 20 30))) '(11 22 33) :single-pass t)
  (check-prefix (lambda () (it:fmap #'1+ (it:range))) '(1 2 3))
  (is (equal '(5 5) (hint (it:fmap #'1+ (it:range 5)))))
  (is (equal '(3 3) (hint (it:fmap #'+ (it:range) '(1 2 3)))))
  (is (= 3 (counting (n) (take-list 3 (it:fmap (lambda (x) (funcall n) x) (it:range)))))))

(test filter-tests
  (check-iterable (lambda () (it:filter #'evenp (it:range 10))) '(0 2 4 6 8))
  (check-iterable (lambda () (it:filter #'evenp '(1 3 5))) '())
  (check-iterable (lambda () (it:filter #'evenp nil)) '())
  (check-iterable (lambda () (it:filter #'evenp (sp '(1 2 3 4)))) '(2 4) :single-pass t)
  (check-prefix (lambda () (it:filter #'evenp (it:range))) '(0 2 4 6))
  (is (equal '(0 5) (hint (it:filter #'evenp (it:range 5)))))
  (is (= 5 (counting (n) (take-list 3 (it:filter (lambda (x) (funcall n) (evenp x)) (it:range)))))))

(test filter-map-tests
  (check-iterable (lambda () (it:filter-map (lambda (x) (and (oddp x) (* x x))) (it:range 8)))
                  '(1 9 25 49))
  (check-iterable (lambda () (it:filter-map #'identity nil)) '())
  (check-iterable (lambda () (it:filter-map (lambda (x) (and (oddp x) x)) (sp '(1 2 3)))) '(1 3)
                  :single-pass t)
  (check-prefix (lambda () (it:filter-map (lambda (x) (and (oddp x) x)) (it:range))) '(1 3 5))
  (is (equal '(0 5) (hint (it:filter-map #'identity (it:range 5))))))

(test map-while-tests
  (check-iterable (lambda () (it:map-while (lambda (x) (and (< x 5) (* 2 x))) (it:range 20)))
                  '(0 2 4 6 8))
  (check-iterable (lambda () (it:map-while (lambda (x) (and (< x 5) x)) '(7 1))) '())
  (check-iterable (lambda () (it:map-while #'identity nil)) '())
  (check-iterable (lambda () (it:map-while (lambda (x) (and (< x 2) x)) '(0 1 5 0 1))) '(0 1))
  (check-iterable (lambda () (it:map-while (lambda (x) (and (< x 3) x)) (sp '(0 1 2 3 0))))
                  '(0 1 2) :single-pass t)
  (check-prefix (lambda () (it:map-while (lambda (x) (and (< x 5) (* 2 x))) (it:range)))
                '(0 2 4 6 8))
  (is (equal '(0 3) (hint (it:map-while #'identity (it:range 3)))))
  ;; stops pulling at the first nil
  (is (= 3 (counting (n)
             (it:collect (it:map-while (lambda (x) (funcall n) (and (< x 2) x)) (it:range)))))))

(test take-tests
  (check-iterable (lambda () (it:take 5 (it:range))) '(0 1 2 3 4))
  (check-iterable (lambda () (it:take 3 '(a b c d e))) '(a b c))
  (check-iterable (lambda () (it:take 0 (it:range))) '())
  (check-iterable (lambda () (it:take 5 '(1 2))) '(1 2))
  (check-iterable (lambda () (it:take 3 (sp '(1 2 3 4 5)))) '(1 2 3) :single-pass t)
  (is (equal '(5 5) (hint (it:take 5 (it:range)))))
  (is (equal '(3 3) (hint (it:take 5 '(1 2 3)))))
  (is (equal '(2 2) (hint (it:take 2 (it:repeat 0)))))
  ;; never pulls beyond n
  (is (= 3 (counting (n) (it:collect (it:take 3 (it:fmap (lambda (x) (funcall n) x) (it:range)))))))
  (is (= 0 (counting (n) (it:collect (it:take 0 (it:fmap (lambda (x) (funcall n) x) (it:range)))))))
  (signals error (it:take (opaque -1) '(1))))

(test take-while-tests
  (check-iterable (lambda () (it:take-while (lambda (x) (< x 5)) (it:range 20))) '(0 1 2 3 4))
  (check-iterable (lambda () (it:take-while #'evenp '(1 2))) '())
  (check-iterable (lambda () (it:take-while #'evenp nil)) '())
  (check-iterable (lambda () (it:take-while (lambda (x) (< x 3)) (sp '(0 1 2 3 4)))) '(0 1 2)
                  :single-pass t)
  (check-prefix (lambda () (it:take-while (lambda (x) (< x 5)) (it:range))) '(0 1 2 3 4))
  (is (equal '(0 3) (hint (it:take-while #'evenp (it:range 3))))))

(test skip-tests
  (check-iterable (lambda () (it:skip 2 (it:range 6))) '(2 3 4 5))
  (check-iterable (lambda () (it:skip 0 '(1 2 3))) '(1 2 3))
  (check-iterable (lambda () (it:skip 10 (it:range 3))) '())
  (check-iterable (lambda () (it:skip 2 (sp '(1 2 3 4)))) '(3 4) :single-pass t)
  (check-prefix (lambda () (it:skip 100 (it:range))) '(100 101))
  (is (equal '(3 3) (hint (it:skip 2 (it:range 5)))))
  (is (equal '(0 0) (hint (it:skip 9 (it:range 5)))))
  ;; lazy: nothing is pulled until first use
  (is (= 0 (counting (n) (it:skip 2 (it:fmap (lambda (x) (funcall n) x) (it:range))))))
  (is (= 3 (counting (n) (take-list 1 (it:skip 2 (it:fmap (lambda (x) (funcall n) x) (it:range))))))))

(test skip-while-tests
  (check-iterable (lambda () (it:skip-while (lambda (x) (< x 3)) (it:range 6))) '(3 4 5))
  (check-iterable (lambda () (it:skip-while #'evenp '(0 2 3 4 5 6))) '(3 4 5 6))
  (check-iterable (lambda () (it:skip-while #'numberp '(1 2))) '())
  (check-iterable (lambda () (it:skip-while #'numberp nil)) '())
  (check-iterable (lambda () (it:skip-while #'numberp '(1 2 a))) '(a))
  (check-iterable (lambda () (it:skip-while (lambda (x) (< x 2)) (sp '(0 1 2 0 3)))) '(2 0 3)
                  :single-pass t)
  (check-prefix (lambda () (it:skip-while (lambda (x) (< x 3)) (it:range))) '(3 4 5))
  (is (equal '(0 5) (hint (it:skip-while #'evenp (it:range 5))))))

(test step-by-tests
  (check-iterable (lambda () (it:step-by 3 (it:range 10))) '(0 3 6 9))
  (check-iterable (lambda () (it:step-by 1 '(a b c))) '(a b c))
  (check-iterable (lambda () (it:step-by 5 (it:range 6))) '(0 5))
  (check-iterable (lambda () (it:step-by 2 nil)) '())
  (check-iterable (lambda () (it:step-by 2 (sp '(1 2 3 4 5)))) '(1 3 5) :single-pass t)
  (check-prefix (lambda () (it:step-by 5 (it:range))) '(0 5 10))
  (is (equal '(4 4) (hint (it:step-by 3 (it:range 10)))))
  (is (equal '(1 1) (hint (it:step-by 3 (it:range 1)))))
  (is (equal '(0 0) (hint (it:step-by 3 (it:empty)))))
  (signals error (it:step-by (opaque 0) '(1))))

(test chain-tests
  (check-iterable (lambda () (it:chain '(1 2) (it:range 3) #(7 8))) '(1 2 0 1 2 7 8))
  (check-iterable (lambda () (it:chain nil '(1) nil '(2 3) nil)) '(1 2 3))
  (check-iterable (lambda () (it:chain)) '())
  (check-iterable (lambda () (it:chain nil nil)) '())
  (check-iterable (lambda () (it:chain (sp '(1 2)) '(3))) '(1 2 3) :single-pass t)
  (check-iterable (lambda () (it:chain '(1) (sp '(2 3)))) '(1 2 3) :single-pass t)
  (check-prefix (lambda () (it:chain '(1 2) (it:range))) '(1 2 0 1))
  (is (equal '(7 7) (hint (it:chain '(1 2) (it:range 5)))))
  (is (null (second (hint (it:chain '(1 2) (it:range))))))
  ;; later sources are not touched until reached
  (is (= 0 (counting (n) (take-list 2 (it:chain '(1 2) (it:fmap (lambda (x) (funcall n) x) (it:range))))))))

(test zip-tests
  (check-iterable (lambda () (it:zip '(1 2 3) "abcd")) '((1 #\a) (2 #\b) (3 #\c)))
  (check-iterable (lambda () (it:zip (it:range) '(a b c) (it:range 10 20))) '((0 a 10) (1 b 11) (2 c 12)))
  (check-iterable (lambda () (it:zip '(1 2))) '((1) (2)))
  (check-iterable (lambda () (it:zip nil (it:range))) '())
  (check-iterable (lambda () (it:zip (it:range) nil)) '())
  (check-iterable (lambda () (it:zip (sp '(1 2 3)) '(a b c))) '((1 a) (2 b) (3 c)) :single-pass t)
  (check-prefix (lambda () (it:zip (it:range) (it:range))) '((0 0) (1 1)))
  (is (equal '(3 3) (hint (it:zip '(1 2 3) (it:range 10)))))
  ;; later sources are not pulled once an earlier one ends
  (is (= 2 (counting (n) (it:collect (it:zip '(1 2) (it:fmap (lambda (x) (funcall n) x) (it:range))))))))

(test enumerate-tests
  (check-iterable (lambda () (it:enumerate '(a b c d))) '((0 . a) (1 . b) (2 . c) (3 . d)))
  (check-iterable (lambda () (it:enumerate nil)) '())
  (check-iterable (lambda () (it:enumerate (sp '(a b)))) '((0 . a) (1 . b)) :single-pass t)
  (check-prefix (lambda () (it:enumerate (it:range))) '((0 . 0) (1 . 1)))
  (is (equal '(4 4) (hint (it:enumerate '(a b c d))))))

(test flat-map-tests
  (check-iterable (lambda () (it:flat-map (lambda (x) (it:range x)) '(0 1 2 3))) '(0 0 1 0 1 2))
  (check-iterable (lambda () (it:flat-map (lambda (x) (list x x)) (it:range 3))) '(0 0 1 1 2 2))
  (check-iterable (lambda () (it:flat-map #'list nil)) '())
  (check-iterable (lambda () (it:flat-map (lambda (x) (list x x)) (sp '(1 2)))) '(1 1 2 2)
                  :single-pass t)
  ;; single-pass inner iterables are fine: each is opened once per traversal
  (check-iterable (lambda () (it:flat-map (lambda (x) (sp (list x x))) '(1 2))) '(1 1 2 2))
  (check-prefix (lambda () (it:flat-map (lambda (x) (it:range x)) (it:range))) '(0 0 1 0 1 2))
  ;; the mapping function runs only on demand
  (is (= 2 (counting (n) (take-list 3 (it:flat-map (lambda (x) (funcall n) (list x x)) (it:range)))))))

(test flatten-tests
  ;; ALEXANDRIA:FLATTEN semantics: descend conses only, drop NIL, other atoms are leaves.
  (let ((v (vector 3)) (s "ab"))
    (check-iterable (lambda () (it:flatten (list '(1 2) nil v s '(4)))) (list 1 2 v s 4)))
  (check-iterable (lambda () (it:flatten '(1 (2 (3 (4 (5))))))) '(1 2 3 4 5))
  (check-iterable (lambda () (it:flatten '(1 (2 . 3) . 4))) '(1 2 3 4))
  (check-iterable (lambda () (it:flatten nil)) '())
  (check-iterable (lambda () (it:flatten '(nil (nil) ((nil))))) '())
  (check-iterable (lambda () (it:flatten #((1 (2)) 3 nil))) '(1 2 3))
  (check-iterable (lambda () (it:flatten (sp '((1) (2 (3)))))) '(1 2 3) :single-pass t)
  (check-prefix (lambda () (it:flatten (it:fmap (lambda (x) (list x (list x))) (it:range))))
                '(0 0 1 1 2))
  ;; long lists loop on cdrs: no deep recursion on either path
  (let ((long (make-list 1000000 :initial-element '(1))))
    (is (= 1000000 (it:sum (it:flatten long))))
    (is (= 1000000 (length (take-list 2000000 (it:flatten long))))))
  ;; one level of arbitrary iterables is FLAT-MAP #'IDENTITY
  (is (equal '(1 2 3 #\a #\b) (it:collect (it:flat-map #'identity '((1 2) #(3) "ab")))))
  (is (equal '(0 0) (hint (it:flatten nil)))))

(test inspect-tests
  (let ((seen '()))
    (check-iterable (lambda () (it:tap (lambda (x) (push x seen)) (it:range 5))) '(0 1 2 3 4))
    (check-iterable (lambda () (it:tap #'identity (sp '(1 2 3)))) '(1 2 3) :single-pass t)
    (setf seen nil)
    (let ((it (it:tap (lambda (x) (push x seen)) (it:range))))
      (is (null seen))
      (take-list 3 it)
      (is (equal '(2 1 0) seen))))
  (check-prefix (lambda () (it:tap #'identity (it:range))) '(0 1 2))
  (is (equal '(5 5) (hint (it:tap #'identity (it:range 5))))))

(test flat-map-fast-paths
  ;; list and simple-vector results are walked in place; other iterables via SEQ
  (check-iterable (lambda () (it:flat-map (lambda (x) (vector x (- x))) '(1 2))) '(1 -1 2 -2))
  (check-iterable (lambda () (it:flat-map (lambda (x) (case x (0 (list :a)) (1 (vector :b :c)) (2 "de") (t nil)))
                                          (it:range 4)))
                  '(:a :b :c #\d #\e))
  (check-iterable (lambda () (it:flat-map (lambda (x) (if (evenp x) nil (vector))) (it:range 5))) '())
  (check-iterable (lambda () (it:flat-map (lambda (x) (if (oddp x) (vector x) nil)) (it:range 6))) '(1 3 5))
  ;; the next path stops inside a result and resumes there
  (let ((c (it:cursor (it:flat-map (lambda (x) (vector x x x)) '(1 2)))))
    (is (equal '(1 1) (take-list 2 c)))
    (is (equal '(1 2 2 2) (fold-list c))))
  (signals error (it:collect (it:flat-map (lambda (x) x) '(1 2)))))

(test scan-tests
  (check-iterable (lambda () (it:scan #'+ 0 (it:range 1 6))) '(1 3 6 10 15))
  (check-iterable (lambda () (it:scan #'+ 0 nil)) '())
  (check-iterable (lambda () (it:scan #'+ 0 (sp '(1 2 3)))) '(1 3 6) :single-pass t)
  (check-prefix (lambda () (it:scan #'+ 0 (it:range 1 nil))) '(1 3 6))
  (is (equal '(5 5) (hint (it:scan #'+ 0 (it:range 5)))))
  ;; the accumulator restarts at INIT on every traversal
  (let ((it (it:scan #'+ 10 '(1 2))))
    (is (equal '(11 13) (it:collect it)))
    (is (equal '(11 13) (it:collect it)))))

;;; Vector inputs give subsequence groups (no :type); compare them with the
;;; list path, group by group.
(defun vgroup-cases ()
  "(vector delimiter) pairs: strings, simple-vectors, bytes, empty, edges, runs."
  (list (list "a,,b,c" #\,) (list ",a,b," #\,) (list ",,," #\,) (list "abc" #\,) (list "" #\,)
        (list (coerce "x,yy,,z" 'base-string) #\,)
        (list (vector 1 0 2 0 0 3 0) 0) (list (vector 0 1 2) 0) (list (vector) 0)
        (list (make-array 7 :element-type '(unsigned-byte 8) :initial-contents '(5 0 0 6 7 0 8)) 0)
        (list (make-array 0 :element-type '(unsigned-byte 8)) 0)))

(defun vgroups-agree (make)
  "True when (funcall MAKE v delim extra...) gives the same groups as with :TYPE 'LIST."
  (loop for (v d) in (vgroup-cases)
        always (equal (mapcar (lambda (g) (coerce g 'list)) (it:collect (funcall make v d)))
                      (it:collect (funcall make v d :type 'list)))))

(defun fp-string (string)
  "A fill-pointer string whose backing array is longer than its fill pointer."
  (let ((v (make-array (+ 3 (length string)) :element-type 'character :fill-pointer (length string)
                                             :initial-element #\!)))
    (replace v string)
    v))

(defun u8-array-p (g)
  "True when G's element type is (unsigned-byte 8).  ARRAY-ELEMENT-TYPE may
return an equivalent implementation type (EXT:BYTE8 on ECL), so compare types."
  (let ((et (array-element-type g)))
    (and (subtypep et '(unsigned-byte 8)) (subtypep '(unsigned-byte 8) et))))

(test chunks-tests
  (check-iterable (lambda () (it:chunks 2 (it:range 5))) '((0 1) (2 3) (4)))
  (check-iterable (lambda () (it:chunks 3 '(1 2 3 4 5 6))) '((1 2 3) (4 5 6)))
  (check-iterable (lambda () (it:chunks 3 nil)) '())
  (check-iterable (lambda () (it:chunks 1 '(1 2))) '((1) (2)))
  (check-iterable (lambda () (it:chunks 2 (sp '(1 2 3)))) '((1 2) (3)) :single-pass t)
  (check-prefix (lambda () (it:chunks 3 (it:range))) '((0 1 2) (3 4 5)))
  (is (equal '(3 3) (hint (it:chunks 2 (it:range 5)))))
  (is (= 2 (counting (n) (take-list 1 (it:chunks 2 (it:fmap (lambda (x) (funcall n) x) (it:range)))))))
  (signals error (it:chunks (opaque 0) '(1)))
  ;; :type
  (is (equal '("ab" "c") (it:collect (it:chunks 2 "abc"))))
  (is (equal '((#\a #\b) (#\c)) (it:collect (it:chunks 2 "abc" :type 'list))))
  (check-iterable (lambda () (it:chunks 2 "abcde" :type 'string)) '("ab" "cd" "e"))
  (is (equalp '(#(0 1) #(2)) (it:collect (it:chunks 2 (it:range 3) :type 'vector))))
  ;; vectors: subsequence groups, same results as the list path
  (dolist (n '(1 2 3 100))
    (is (vgroups-agree (lambda (v d &rest o) (declare (ignore d)) (apply #'it:chunks n v o)))))
  (check-iterable (lambda () (it:chunks 2 "abcde")) '("ab" "cd" "e"))
  (check-iterable (lambda () (it:chunks 2 "")) '())
  (check-iterable (lambda () (it:chunks 2 (fp-string "abcde"))) '("ab" "cd" "e"))
  (is (equal '(3 3) (hint (it:chunks 2 "abcde"))))
  (is (equal '(2 2) (hint (it:chunks 3 (fp-string "abcde")))))
  (is (every (lambda (g) (typep g 'base-string)) (it:collect (it:chunks 2 (coerce "abcde" 'base-string)))))
  (is (every #'u8-array-p
             (it:collect (it:chunks 2 (make-array 5 :element-type '(unsigned-byte 8) :initial-element 1)))))
  (is (equalp '(#(1 2) #(3)) (it:collect (it:chunks 2 (vector 1 2 3)))))
  (is (equal '((#\a #\b)) (it:collect (it:chunks 2 "ab" :type 'list))))
  ;; the length is read when each traversal starts
  (let* ((v (fp-string "ab")) (it (it:chunks 2 v)))
    (is (equal '("ab") (it:collect it)))
    (setf (fill-pointer v) 4)
    (is (equal '("ab" "!!") (it:collect it))))
  (let ((groups (it:collect (it:chunks 2 (it:range 3) :type 'it:seq))))
    (is (every #'it:seqp groups))
    (is (equal '((0 1) (2)) (mapcar #'it:collect groups)))))

(test windows-tests
  (check-iterable (lambda () (it:windows 2 (it:range 5))) '((0 1) (1 2) (2 3) (3 4)))
  (check-iterable (lambda () (it:windows 3 '(a b c d e))) '((a b c) (b c d) (c d e)))
  (check-iterable (lambda () (it:windows 1 '(a))) '((a)))
  (check-iterable (lambda () (it:windows 2 '(1 2))) '((1 2)))
  (check-iterable (lambda () (it:windows 3 '(1 2))) '())
  (check-iterable (lambda () (it:windows 2 nil)) '())
  (check-iterable (lambda () (it:windows 2 (sp '(1 2 3)))) '((1 2) (2 3)) :single-pass t)
  (check-prefix (lambda () (it:windows 3 (it:range))) '((0 1 2) (1 2 3)))
  (is (equal '(4 4) (hint (it:windows 2 (it:range 5)))))
  (is (equal '(0 0) (hint (it:windows 9 (it:range 5)))))
  (is (= 3 (counting (n) (take-list 1 (it:windows 3 (it:fmap (lambda (x) (funcall n) x) (it:range)))))))
  (signals error (it:windows (opaque 0) '(1)))
  ;; :type
  (is (equal '("ab" "bc") (it:collect (it:windows 2 "abc"))))
  (is (equal '((#\a #\b) (#\b #\c)) (it:collect (it:windows 2 "abc" :type 'list))))
  (check-iterable (lambda () (it:windows 2 "abc" :type 'string)) '("ab" "bc"))
  (is (equalp '(#(0 1) #(1 2)) (it:collect (it:windows 2 (it:range 3) :type 'vector))))
  ;; vectors
  (dolist (n '(1 2 3 100))
    (is (vgroups-agree (lambda (v d &rest o) (declare (ignore d)) (apply #'it:windows n v o)))))
  (check-iterable (lambda () (it:windows 2 "abcd")) '("ab" "bc" "cd"))
  (check-iterable (lambda () (it:windows 5 "abcd")) '())
  (check-iterable (lambda () (it:windows 2 (fp-string "abc"))) '("ab" "bc"))
  (is (equal '(3 3) (hint (it:windows 2 "abcd"))))
  (is (equal '(0 0) (hint (it:windows 9 "abcd"))))
  (is (every (lambda (g) (typep g 'base-string)) (it:collect (it:windows 2 (coerce "abcde" 'base-string)))))
  (is (every #'u8-array-p
             (it:collect (it:windows 2 (make-array 5 :element-type '(unsigned-byte 8) :initial-element 1)))))
  (is (equalp '(#(1 2) #(2 3)) (it:collect (it:windows 2 (vector 1 2 3)))))
  (is (every #'it:seqp (it:collect (it:windows 2 (it:range 3) :type 'it:seq)))))

(test split-tests
  ;; Same groups as SPLIT-SEQUENCE: delimiters dropped, empty groups kept.
  (check-iterable (lambda () (it:split 0 '(1 2 0 3 0 4))) '((1 2) (3) (4)))
  (check-iterable (lambda () (it:split #\, ",a,,b," :type 'string)) '("" "a" "" "b" ""))
  (check-iterable (lambda () (it:split #\, "" :type 'string)) '(""))
  (check-iterable (lambda () (it:split #\, "abc" :type 'string)) '("abc"))
  (check-iterable (lambda () (it:split #\, ",a,,b," :type 'string :remove-empty t)) '("a" "b"))
  (check-iterable (lambda () (it:split #\, "" :remove-empty t)) '())
  (check-iterable (lambda () (it:split 0 (sp '(1 0 2)))) '((1) (2)) :single-pass t)
  (check-prefix (lambda () (it:split 0 (it:fmap (lambda (x) (mod x 3)) (it:range))))
                '(() (1 2) (1 2)))
  ;; :test / :test-not / :key, as for CL:FIND
  (is (equal '(("a") ("b")) (it:collect (it:split "," '("a" "," "b") :test #'string=))))
  (is (equal '((1) (3)) (it:collect (it:split 2 '(1 2 3) :test-not #'/=))))
  (is (equal '(((1 . a)) ((3 . c))) (it:collect (it:split 2 '((1 . a) (2 . b) (3 . c)) :key #'car))))
  (signals error (it:split 0 '(1) :test #'eql :test-not #'eql))
  ;; lazy: only reads up to the end of the first group
  (is (= 3 (counting (n) (take-list 1 (it:split 2 (it:fmap (lambda (x) (funcall n) x) (it:range)))))))
  (is (equal '(1 nil) (hint (it:split 0 (it:range)))))
  (is (equal '(1 6) (hint (it:split 0 (it:range 5)))))
  (is (equal '(0 6) (hint (it:split 0 (it:range 5) :remove-empty t))))
  ;; default type follows the input
  (is (equal '("a" "" "b") (it:collect (it:split #\, "a,,b"))))
  (is (equal '((#\a) (#\b)) (it:collect (it:split #\, "a,b" :type 'list))))
  (is (equal '((1) (2)) (it:collect (it:split 0 '(1 0 2)))))
  ;; vectors
  (dolist (rm '(nil t))
    (is (vgroups-agree (lambda (v d &rest o) (apply #'it:split d v :remove-empty rm o))))
    (is (vgroups-agree (lambda (v d &rest o) (apply #'it:split d v :remove-empty rm :key #'identity o))))
    (is (vgroups-agree (lambda (v d &rest o) (apply #'it:split d v :remove-empty rm :test #'eql o))))
    (is (vgroups-agree (lambda (v d &rest o) (apply #'it:split d v :remove-empty rm :test-not (lambda (a b) (not (eql a b))) o)))))
  (check-iterable (lambda () (it:split #\, ",a,,b,")) '("" "a" "" "b" ""))
  (check-iterable (lambda () (it:split #\, ",a,,b," :remove-empty t)) '("a" "b"))
  (check-iterable (lambda () (it:split #\, (fp-string "a,b,"))) '("a" "b" ""))
  (is (equal '(1 6) (hint (it:split #\, "a,b,c"))))
  (is (equal '(0 6) (hint (it:split #\, "a,b,c" :remove-empty t))))
  (is (every (lambda (g) (typep g 'base-string)) (it:collect (it:split #\, (coerce "a,b" 'base-string)))))
  (is (every #'u8-array-p
             (it:collect (it:split 0 (make-array 5 :element-type '(unsigned-byte 8) :initial-contents '(1 0 2 0 3))))))
  (is (equalp '(#(1) #(2)) (it:collect (it:split 0 (vector 1 0 2)))))
  (signals error (it:split 0 (vector 1) :test #'eql :test-not #'eql))
  ;; :type seq
  (is (every #'it:seqp (it:collect (it:split 0 '(1 0 2) :type 'it:seq)))))

(test split-if-tests
  (check-iterable (lambda () (it:split-if #'zerop '(1 2 0 3 0 4))) '((1 2) (3) (4)))
  (check-iterable (lambda () (it:split-if #'upper-case-p "aBcDe" :type 'string)) '("a" "c" "e"))
  (check-iterable (lambda () (it:split-if #'evenp '(2 1 4) :remove-empty t)) '((1)))
  (check-iterable (lambda () (it:split-if #'zerop '((a . 1) (b . 0) (c . 2)) :key #'cdr))
                  '(((a . 1)) ((c . 2))))
  (is (equal '("a" "c") (it:collect (it:split-if #'upper-case-p "aBc"))))
  (is (equal '((#\a) (#\c)) (it:collect (it:split-if #'upper-case-p "aBc" :type 'list))))
  ;; vectors
  (dolist (rm '(nil t))
    (is (vgroups-agree (lambda (v d &rest o) (apply #'it:split-if (lambda (x) (eql x d)) v :remove-empty rm o))))
    (is (vgroups-agree (lambda (v d &rest o) (apply #'it:split-if (lambda (x) (eql x d)) v :remove-empty rm :key #'identity o)))))
  (check-iterable (lambda () (it:split-if #'upper-case-p "aBcDe")) '("a" "c" "e"))
  (check-iterable (lambda () (it:split-if #'upper-case-p (fp-string "aBcD"))) '("a" "c" ""))
  (check-iterable (lambda () (it:split-if #'upper-case-p "BaB" :remove-empty t)) '("a"))
  (is (every (lambda (g) (typep g 'base-string))
             (it:collect (it:split-if #'upper-case-p (coerce "aBc" 'base-string)))))
  (is (equalp '(#(1) #(2)) (it:collect (it:split-if #'zerop (vector 1 0 2)))))
  (is (equal '((1) (2)) (it:collect (it:split-if #'zerop '(1 0 2))))))

(test cycle-tests
  (check-iterable (lambda () (it:take 7 (it:cycle '(1 2 3)))) '(1 2 3 1 2 3 1))
  (check-iterable (lambda () (it:take 5 (it:cycle nil))) '())
  (check-iterable (lambda () (it:cycle nil)) '())
  (check-iterable (lambda () (it:take 3 (it:cycle '(x)))) '(x x x))
  (check-iterable (lambda () (it:take 7 (it:cycle (it:filter #'oddp (it:range 6))))) '(1 3 5 1 3 5 1))
  (check-prefix (lambda () (it:cycle '(1 2 3))) '(1 2 3 1 2 3 1))
  ;; a single-pass source is buffered, on both paths
  (check-iterable (lambda () (it:take 7 (it:cycle (sp '(1 2 3))))) '(1 2 3 1 2 3 1) :single-pass t)
  (check-iterable (lambda () (it:take 3 (it:cycle (sp '())))) '() :single-pass t)
  (is (equal '(1 2 3 1 2) (take-list 5 (it:cycle (sp '(1 2 3))))))
  (is (equal '(0 0) (hint (it:cycle nil))))
  (is (equal '(0 nil) (hint (it:cycle '(1)))))
  ;; a re-iterable source is replayed by reopening, not buffered
  (is (= 6 (counting (n) (take-list 6 (it:cycle (it:fmap (lambda (x) (funcall n) x) '(1 2)))))))
  ;; a single-pass source is read once
  (let ((pulls 0))
    (take-list 10 (it:cycle (let ((i 0))
                              (it:from-fn (lambda () (incf pulls)
                                            (if (< (incf i) 3) (values i t) (values nil nil)))))))
    (is (= 3 pulls)))
  ;; mixed: step a cursor, then fold the rest
  (let ((c (it:cursor (it:cycle '(1 2 3)))) (got '()))
    (it:next c)
    (block stop
      (it::%do-fold (x (it:seq c)) (push x got) (when (= (length got) 6) (return-from stop))))
    (is (equal '(2 3 1 2 3 1) (reverse got)))))

(test dedup-tests
  (check-iterable (lambda () (it:dedup '(1 1 2 2 2 3 1 1))) '(1 2 3 1))
  (check-iterable (lambda () (it:dedup '("a" "A" "b" "B" "b" "c") :test #'string-equal)) '("a" "b" "c"))
  (check-iterable (lambda () (it:dedup '((1 a) (1 b) (2 c) (1 d)) :key #'first)) '((1 a) (2 c) (1 d)))
  (check-iterable (lambda () (it:dedup nil)) '())
  (check-iterable (lambda () (it:dedup '(1 1 1))) '(1))
  (check-iterable (lambda () (it:dedup '(nil nil))) '(nil))
  (check-iterable (lambda () (it:dedup (sp '(1 1 2 2 3)))) '(1 2 3) :single-pass t)
  (check-prefix (lambda () (it:dedup (it:fmap (lambda (x) (floor x 2)) (it:range)))) '(0 1 2))
  (is (equal '(0 5) (hint (it:dedup (it:range 5))))))

(test single-pass-infinite-adapters
  ;; adapters over an infinite single-pass source stay lazy
  (is (equal '(1 2 3) (take-list 3 (it:fmap #'1+ (sp-nat)))))
  (is (equal '(0 2 4) (take-list 3 (it:filter #'evenp (sp-nat)))))
  (is (equal '((0 1) (1 2)) (take-list 2 (it:windows 2 (sp-nat)))))
  (is (equal '(0 0 1 1) (take-list 4 (it:flat-map (lambda (x) (list x x)) (sp-nat)))))
  (signals it:single-pass-error
    (let ((it (it:fmap #'1+ (sp '(1 2)))))
      (it:collect it)
      (it:collect it))))

(test retraversal
  ;; stateful adapters give the same result every time they are traversed
  (dolist (it (list (it:scan #'+ 0 (it:range 5))
                    (it:dedup '(1 1 2 2 3))
                    (it:windows 2 (it:range 5))
                    (it:chunks 2 (it:range 5))
                    (it:step-by 2 (it:range 7))
                    (it:skip-while #'evenp '(0 2 3 4))
                    (it:map-while (lambda (x) (and (< x 3) x)) (it:range 9))
                    (it:enumerate '(a b))
                    (it:take 3 (it:cycle '(1 2)))
                    (it:flat-map #'list '(1 2))
                    (it:chain '(1) '(2))))
    (let ((first (it:collect it)))
      (is (equal first (it:collect it)))
      (is (equal first (fold-list it)))
      (is (equal first (next-list it))))))

(test composed-chains
  (let ((it (it:fmap #'1+ (it:filter #'evenp (it:take 100 (it:range))))))
    (is (equal '(1 3 5) (take-list 3 it)))
    (is (= 50 (length (fold-list it)))))
  (is (equal '(1 3 5) (it:collect (it:take 3 (it:fmap #'1+ (it:filter #'evenp (it:range))))))))

(test single-pass-propagates-through-adapters
  (is (it::single-pass-p (it:fmap #'1+ (sp '(1 2)))))
  (is (it::single-pass-p (it:chain '(1) (sp '(2)))))
  (is (not (it::single-pass-p (it:zip '(1) (it:range 3)))))
  ;; CYCLE buffers when a single-pass source sits below another adapter.
  (is (equal '(2 3 4 2 3 4 2) (it:collect (it:take 7 (it:cycle (it:fmap #'1+ (sp '(1 2 3))))))))
  (is (equal '(2 3 2 3 2) (take-list 5 (it:cycle (it:filter #'plusp (sp '(2 3)))))))
  ;; LENGTH refuses instead of counting (and so consuming) the source.
  (let ((it (it:filter #'oddp (sp '(1 2 3)))))
    #+sbcl (signals* sb-sequence:protocol-unimplemented (length it))
    (is (equal '(1 3) (it:collect it)))
    (signals it:single-pass-error (it:collect it))))
