(in-package #:seq/tests)
(def-suite endless-tests :in seq)
(in-suite endless-tests)

;;; Calls through FDEFINITION skip the compiler macros, so these exercise the
;;; dynamic tier; the fused tier is compiled explicitly below.
(defun dyn (name &rest args) (apply (fdefinition name) args))

(defun compile-fused (form)
  "Compile FORM in a lambda.  Return the function and whether compiling it
signalled ENDLESS-SEQ-STYLE-WARNING."
  (let ((warned nil))
    (handler-bind ((style-warning
                     (lambda (w)
                       (when (search "never ends" (princ-to-string w))
                         (setf warned t))
                       (muffle-warning w))))
      ;; Expand the consumer here: ABCL's COMPILE handles warnings itself, so
      ;; they never reach a handler outside it.
      (funcall (compiler-macro-function (first form)) form nil)
      (values (compile nil `(lambda () ,form)) warned))))

(test endless-marks
  (dolist (s (list (it:range) (it:range 0 nil) (it:repeat 1) (it:iterate #'1+ 0)
                   (it:cycle '(1 2)) (it:filter #'evenp (it:range))
                   (it:fmap #'1+ (it:range)) (it:fmap #'+ (it:range) (it:range))
                   (it:chain '(1 2) (it:range)) (it:zip (it:range) (it:repeat 0))
                   (it:flat-map #'list (it:range)) (it:scan #'+ 0 (it:range))
                   (it:skip 3 (it:range)) (it:enumerate (it:range))
                   (it:dedup (it:range)) (it:chunks 2 (it:range))
                   (it:cursor (it:range))))
    (is (it:endless-p s) "~S should be endless" s))
  (dolist (s (list (it:range 10) (it:take 5 (it:range)) (it:take-while #'plusp (it:range))
                   (it:zip (it:range) '(1 2)) (it:fmap #'+ (it:range) '(1 2))
                   (it:cycle nil) (it:repeat 1 3) '(1 2) #(1 2) (it:seq '(1 2))
                   (it:unfold (lambda (s) (values s (1+ s) t)) 0)
                   (it:cursor '(1 2))))
    (is (not (it:endless-p s)) "~S should not be endless" s)))

(test dynamic-consumers-signal
  (signals it:endless-seq-error (dyn 'it:sum (it:range)))
  (signals it:endless-seq-error (dyn 'it:product (it:repeat 1)))
  (signals it:endless-seq-error (dyn 'it:size (it:iterate #'1+ 0)))
  (signals it:endless-seq-error (dyn 'it:collect (it:cycle '(1 2))))
  (signals it:endless-seq-error (dyn 'it:fold #'+ 0 (it:filter #'evenp (it:range))))
  (signals it:endless-seq-error (dyn 'it:reduce #'+ (it:range)))
  (signals it:endless-seq-error (dyn 'it:minimum (it:range)))
  (signals it:endless-seq-error (dyn 'it:maximum (it:scan #'+ 0 (it:range))))
  (signals it:endless-seq-error (dyn 'it:last-elt (it:flat-map #'list (it:range))))
  (signals it:endless-seq-error (dyn 'it:partition #'evenp (it:range)))
  (signals it:endless-seq-error (dyn 'it:count-if #'evenp (it:range)))
  (signals it:endless-seq-error (dyn 'it:sum (it:chain '(1 2) (it:range))))
  (signals it:endless-seq-error (dyn 'it:sum (it:cursor (it:range))))
  ;; Through DYN: the compiler may drop a call to LENGTH whose value is unused.
  #+sbcl (signals it:endless-seq-error (dyn 'length (it:range))))

(test bounded-and-early-exit-consumers-run
  (is (= 2 (dyn 'it:size (it:zip (it:range) '(a b)))))
  (is (= 10 (dyn 'it:sum (it:take 5 (it:range)))))
  (is (= 10 (dyn 'it:reduce #'+ (it:range) :end 5)))
  (is (= 5 (dyn 'it:count-if #'evenp (it:range) :end 10)))
  (is (eql 6 (dyn 'it:find-if (lambda (x) (> x 5)) (it:range))))
  (is (eql 3 (dyn 'it:nth 3 (it:range))))
  (is (eq t (dyn 'it:some #'evenp (it:range 1 nil))))
  (is (eql 4 (it:do-seq (x (it:range)) (when (> x 3) (return x)))))
  (is (eql 4 (block nil (dyn 'it:for-each (lambda (x) (when (> x 3) (return x))) (it:range))))))

(test endless-check-can-be-bypassed
  (flet ((early-fold ()
           (block found
             (dyn 'it:fold (lambda (acc x) (if (> x 2) (return-from found acc) (+ acc x)))
                  0 (it:range)))))
    (is (= 3 (handler-bind ((it:endless-seq-error
                              (lambda (c) (declare (ignore c)) (continue))))
               (early-fold))))
    (is (= 3 (let ((it:*check-endless* nil)) (early-fold)))))
  (handler-case (dyn 'it:sum (it:range))
    (it:endless-seq-error (c)
      (is (eq 'it:sum (it:endless-seq-error-operation c)))
      (is (search "never ends" (princ-to-string c))))))

(test fused-literal-endless-chains-warn-and-signal
  (dolist (form '((it:sum (it:range))
                  (it:sum (it:fmap #'1+ (it:filter #'evenp (it:range))))
                  (it:size (it:repeat 1))
                  (it:fold #'+ 0 (it:iterate #'1+ 0))
                  (it:collect (it:chain '(1) (it:range)))
                  (it:reduce #'+ (it:range))
                  (it:maximum (it:range))
                  (it:last-elt (it:range))))
    (multiple-value-bind (f warned) (compile-fused form)
      (is-true warned "~S should warn at compile time" form)
      (signals it:endless-seq-error (funcall f)))))

(test fused-finite-chains-stay-quiet
  (dolist (pair '((10 (it:sum (it:take 5 (it:range))))
                  (55 (it:sum (it:range 11)))
                  (10 (it:reduce #'+ (it:range) :end 5))
                  (6 (it:sum (it:take-while (lambda (x) (< x 4)) (it:range))))))
    (multiple-value-bind (f warned) (compile-fused (second pair))
      (is-false warned "~S should not warn" (second pair))
      (is (= (first pair) (funcall f))))))

(defvar *endless-input* (it:range))
(defvar *finite-input* (it:range 4))

(test fused-runtime-leaves-are-checked
  (signals it:endless-seq-error (it:sum *endless-input*))
  (signals it:endless-seq-error (it:sum (it:fmap #'1+ *endless-input*)))
  (signals it:endless-seq-error (it:collect (it:chain *finite-input* *endless-input*)))
  (is (= 6 (it:sum *finite-input*)))
  (is (= 10 (it:sum (it:fmap #'1+ *finite-input*))))
  (is (= 4 (it:size (it:zip *endless-input* *finite-input*)))))
