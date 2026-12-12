(in-package #:seq/tests)
(def-suite iterator-tests :in seq)
(in-suite iterator-tests)

(defun counter-iterator (n)
  "Minimal NEXT-only iterator over 0..N-1, built directly on the protocol."
  (let ((i 0))
    (it:make-iterator (lambda () (if (< i n) (values (prog1 i (incf i)) t) (values nil nil))))))

(test next-protocol
  (let ((c (counter-iterator 2)))
    (is (equal '(0 t) (multiple-value-list (it:next c))))
    (is (equal '(1 t) (multiple-value-list (it:next c))))
    (is (equal '(nil nil) (multiple-value-list (it:next c))))
    (is (equal '(nil nil) (multiple-value-list (it:next c))))))

(test iterator-is-a-sequence
  (is (typep (counter-iterator 1) 'sequence))
  (is (eq 'it:iterator (type-of (it:iter (counter-iterator 1))))))

(test default-size-hint
  (is (equal '(0 nil) (multiple-value-list (it:size-hint (counter-iterator 3))))))
