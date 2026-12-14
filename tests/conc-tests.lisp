(in-package #:seq/tests)
(def-suite conc-tests :in seq)
(in-suite conc-tests)

(defun await (ch &optional (seconds 20))
  "Receive one value from CH on the calling thread; fail instead of hanging."
  (conc:select ((conc:recv ch v ok) (if ok v (error "channel closed")))
               ((conc:recv (conc:after seconds)) (error "timed out"))))

(defmacro in-thread (&body body)
  "Run BODY on a thread; return its value."
  (let ((res (gensym "RES")))
    `(let ((,res (conc:make-channel 1)))
       (conc:spawn (conc:send ,res (progn ,@body)))
       (await ,res))))

(defmacro in-fiber (&body body)
  "Run BODY in a fiber; return its value."
  (let ((res (gensym "RES")))
    `(let ((,res (conc:make-channel 1)))
       (conc:spawn-fiber (conc:send ,res (progn ,@body)))
       (await ,res))))

(defun filled-channel (list &key (capacity (length list)) (close t))
  (let ((ch (conc:make-channel capacity)))
    (dolist (x list) (conc:send ch x))
    (when close (conc:close-channel ch))
    ch))

(defun drain (ch)
  "What is left in the closed channel CH."
  (loop for (v ok) = (multiple-value-list (conc:recv ch)) while ok collect v))

(defun contains-symbol-p (tree name)
  (cond ((symbolp tree) (and tree (search name (symbol-name tree)) t))
        ((consp tree) (or (contains-symbol-p (car tree) name)
                          (contains-symbol-p (cdr tree) name)))))

;;; seq on channels

(test seq-channel-methods
  (let ((it (it:seq (filled-channel '(1 2 3 4)))))
    (is (typep it 'it:seq))
    (is (equal '(1 2 3 4) (it:collect it)))
    (signals it:single-pass-error (it:collect it)))
  (is (= 10 (funcall #'it:sum (it:seq (filled-channel '(1 2 3 4))))))
  (is (null (funcall #'it:collect (it:seq (filled-channel '())))))
  (is (equal '(2 4) (funcall #'it:collect
                             (it:filter #'evenp (it:from-chan (filled-channel '(1 2 3 4)))))))
  (signals type-error (it:from-chan 42)))

(test channel-iterators-are-single-pass
  (dolist (make (list #'it:seq #'it:from-chan))
    (let* ((ch (conc:make-channel 8)) (it (funcall make ch)))
      (conc:send ch 1) (conc:send ch 2)
      (is (equal '(1 2) (progn (conc:close-channel ch) (it:collect it))))
      (signals it:single-pass-error (it:collect it))
      (signals it:single-pass-error (it:sum it))))
  ;; a fresh SEQ on the same channel sees later values
  (let ((ch (conc:make-channel 8)))
    (conc:send ch 1) (conc:send ch 2)
    (is (equal '(1) (it:collect (it:take 1 (it:seq ch)))))
    (conc:send ch 3) (conc:close-channel ch)
    (is (equal '(2 3) (it:collect (it:from-chan ch))))))

(test channel-cursor-peek
  (let* ((ch (filled-channel '(1 2 3 4 5))) (c (it:cursor (it:seq ch))))
    (is (equal '(1 t) (multiple-value-list (it:peek c))))
    (is (equal '(1 t) (multiple-value-list (it:peek c))))
    (is (= 1 (it:next c)))
    (is (= 2 (it:next c)))
    (is (= 3 (it:find-if #'oddp c)))
    (is (equal '(4 5) (it:collect c)))
    (is (equal '(nil nil) (multiple-value-list (it:next c))))))

(test send-all-reiterable-twice
  (let ((ch (conc:make-channel 16))
        (src (it:fmap #'1+ (it:range 3))))
    (it:send-all src ch)
    (it:send-all src ch :close t)
    (is (equal '(1 2 3 1 2 3) (drain ch)))))

;;; fusion of channel sources

(test from-chan-fuses
  (let ((exp (funcall (compiler-macro-function 'it:sum)
                      '(it:sum (it:fmap (lambda (x) (* 2 x)) (it:from-chan ch))) nil)))
    (is (contains-symbol-p exp "RECV"))
    (is (not (contains-symbol-p exp "MAKE-SEQ")))
    (is (not (contains-symbol-p exp "FROM-CHAN")))))

(defmacro both-ways (form &rest fns)
  "FORM compiled fused and with FNS notinline; return (values fused unfused)."
  `(values ,form (locally (declare (notinline ,@fns)) ,form)))

(test fused-equals-unfused
  (flet ((chan () (filled-channel (loop for i below 50 collect i))))
    (macrolet ((check (consumer-form)
                 `(multiple-value-bind (a b)
                      (both-ways (let ((ch (chan))) ,consumer-form)
                                 it:sum it:fmap it:filter it:take it:collect it:fold it:from-chan
                                 it:size it:find-if it:last-elt it:enumerate it:maximum)
                    (is (equalp a b)))))
      (check (it:sum (it:fmap (lambda (x) (* 3 x)) (it:filter #'evenp (it:from-chan ch)))))
      (check (it:collect (it:take 7 (it:from-chan ch))))
      (check (it:fold #'+ 100 (it:from-chan ch)))
      (check (it:size (it:filter #'oddp (it:from-chan ch))))
      (check (multiple-value-list (it:find-if (lambda (x) (> x 30)) (it:from-chan ch))))
      (check (multiple-value-list (it:last-elt (it:from-chan ch))))
      (check (multiple-value-list (it:maximum (it:enumerate (it:from-chan ch)) :key #'car)))
      (check (it:collect (it:fmap #'+ (it:from-chan ch) (it:range 1000)))))))

(test do-seq-on-channel
  (let ((ch (filled-channel '(1 2 3 4 5 6))) (seen '()))
    (is (eq :stopped
            (it:do-seq (x (it:filter #'oddp (it:from-chan ch)) (nreverse seen))
              (push x seen)
              (when (= x 3) (return :stopped)))))
    (is (equal '(1 3) (reverse seen)))
    (is (equal '(4 5 6) (drain ch)))))

;;; threads

(test thread-producer-consumer
  (let ((ch (conc:make-channel 8)))
    (conc:spawn (it:send-all (it:range 1000) ch :close t))
    (is (= 499500 (in-thread (it:sum (it:from-chan ch)))))))

(test thread-pipeline
  (let ((a (conc:make-channel 4)) (b (conc:make-channel 4)))
    (conc:spawn (it:send-all (it:range 100) a :close t))
    (conc:spawn (it:send-all (it:fmap (lambda (x) (* x x)) (it:filter #'evenp (it:from-chan a)))
                             b :close t))
    (is (= (loop for i below 100 when (evenp i) sum (* i i))
           (in-thread (it:sum (it:from-chan b)))))))

(test thread-unbuffered-multiple-consumers
  (let ((ch (conc:make-channel 0)) (out (conc:make-channel 4)))
    (dotimes (i 4)
      (conc:spawn (conc:send out (it:sum (it:from-chan ch)))))
    (conc:spawn (it:send-all (it:range 1 101) ch :close t))
    (is (= 5050 (loop repeat 4 sum (await out))))))

;;; close semantics

(test close-semantics
  (is (= 0 (it:sum (it:from-chan (filled-channel '())))))
  (let ((ch (conc:make-channel 4)))
    (conc:send ch 1)
    (conc:close-channel ch)
    (is (equal '(1) (it:collect (it:from-chan ch))))
    (is (equal '(nil nil) (multiple-value-list (conc:recv ch))))
    (is (null (it:collect (it:from-chan ch)))))
  ;; a consumer blocked on an open channel finishes when it is closed
  (let ((ch (conc:make-channel 0)))
    (conc:spawn (conc:send ch 5) (conc:send ch 6) (conc:close-channel ch))
    (is (= 11 (in-thread (it:sum (it:from-chan ch))))))
  ;; send-all closes only on request and returns the channel
  (let ((ch (conc:make-channel 8)))
    (is (eq ch (it:send-all '(1 2) ch)))
    (is (eq ch (it:send-all #(3) ch :close nil)))
    (is (not (conc:channel-closed-p ch)))
    (is (eq ch (it:send-all (it:once 4) ch :close t)))
    (is (conc:channel-closed-p ch))
    (is (equal '(1 2 3 4) (drain ch)))
    (signals conc:send-on-closed-channel (it:send-all '(9) ch))))

;;; early exit leaves the remaining values receivable

(test early-exit-leaves-values
  (let ((ch (filled-channel '(1 2 3 4 5 6 7 8 9 10))))
    (is (= 2 (it:find-if #'evenp (it:from-chan ch))))
    (is (equal '(3 4 5) (it:collect (it:take 3 (it:from-chan ch)))))
    (is (equal '(6 7) (it:collect (it:take-while (lambda (x) (< x 8)) (it:from-chan ch)))))
    (is (equal '(9 10) (drain ch))))
  (let ((ch (filled-channel '(1 2 3 4 5 6))))
    (is (it:some #'evenp (it:from-chan ch)))
    (is (equal '(3 4 5 6) (drain ch))))
  ;; the dynamic seq keeps the same invariant
  (let* ((ch (filled-channel '(1 2 3 4 5 6))) (c (it:cursor (it:seq ch))))
    (is (= 2 (funcall #'it:find-if #'evenp c)))
    (is (equal '(3 4) (funcall #'it:collect (it:take 2 c))))
    (is (equal '(5 6) (drain ch)))))

;;; fibers

(test fiber-fused-consumers
  (let ((ch (filled-channel (loop for i below 100 collect i))))
    (is (= (loop for i below 100 when (evenp i) sum (* 3 i))
           (in-fiber (it:sum (it:fmap (lambda (x) (* 3 x))
                                     (it:filter #'evenp (it:from-chan ch))))))))
  (let ((ch (filled-channel '(5 6 7 8 9 10))))
    (is (equal '(5 6 (7 8 9 10))
               (in-fiber (let* ((a (it:find-if #'oddp (it:from-chan ch)))
                                (b (it:nth 0 (it:from-chan ch))))
                           (list a b (it:collect (it:from-chan ch))))))))
  (is (equal '(10 24)
             (in-fiber (list (it:fold #'+ 0 (it:from-chan (filled-channel '(1 2 3 4))))
                             (it:reduce #'* (it:from-chan (filled-channel '(1 2 3 4))))))))
  (is (= 12 (in-fiber (it:sum (it:fmap (lambda (x) (* 2 x))
                                       (it:filter #'evenp (it:from-chan (filled-channel '(1 2 3 4))))))))))

(test fiber-producer-consumer-pipeline
  (let ((a (conc:make-channel 4)) (b (conc:make-channel 4)) (res (conc:make-channel 1)))
    (conc:spawn-fiber (it:send-all (it:range 200) a :close t))
    (conc:spawn-fiber (it:send-all (it:fmap (lambda (x) (* 2 x)) (it:from-chan a)) b :close t))
    (conc:spawn-fiber (conc:send res (it:sum (it:from-chan b))))
    (is (= 39800 (await res)))))

(test fiber-do-seq-early-exit
  (let ((ch (filled-channel '(1 2 3 4 5 6))))
    (is (eq :found
            (in-fiber (it:do-seq (x (it:from-chan ch) :none)
                        (when (> x 2) (return :found))))))
    (is (equal '(4 5 6) (drain ch))))
  (let ((ch (filled-channel '(1 2 3))) (acc '()))
    (is (equal '(:done (3 2 1))
               (in-fiber (it:do-seq (x (it:from-chan ch))
                           (push x acc))
                         (list :done acc))))))

(test fiber-send-all-and-mixed-with-threads
  (let ((ch (conc:make-channel 2)))
    (conc:spawn-fiber (let ((n 3)) (it:send-all (it:take n (it:range 10)) ch :close (> n 0))))
    (is (equal '(0 1 2) (in-thread (it:collect (it:from-chan ch))))))
  ;; non-atomic channel and close forms keep left-to-right order
  (let ((log '()) (ch (conc:make-channel 4)))
    (is (eq ch (in-fiber (it:send-all (progn (push :iterable log) '(1 2))
                                      (progn (push :channel log) ch)
                                      :close (progn (push :close log) t)))))
    (is (equal '(:iterable :channel :close) (reverse log)))
    (is (equal '(1 2) (drain ch)))))

(test fiber-fused-equals-unfused
  (let ((ch (filled-channel (loop for i below 40 collect i))))
    (let ((fused (in-fiber (it:collect (it:take 15 (it:filter #'oddp (it:from-chan ch)))))))
      (is (equal '(1 3 5 7 9 11 13 15 17 19 21 23 25 27 29) fused))
      (is (equal (loop for i from 30 below 40 collect i) (drain ch))))))

;;; fibers park

(test fused-consumer-parks-in-cps-output
  (flet ((cps (form) (conc:cps-transform form 'k)))
    (dolist (form '((it:sum (it:fmap (lambda (x) x) (it:from-chan ch)))
                    (it:find-if #'evenp (it:from-chan ch))
                    (it:collect (it:take 3 (it:from-chan ch)))
                    (it:do-seq (x (it:from-chan ch)) (print x))
                    (it:send-all '(1 2) ch)))
      (let ((out (cps form)))
        (is (contains-symbol-p out (if (eq (car form) 'it:send-all)
                                       "%CPS-CONC:SEND"
                                       "%CPS-CONC:RECV"))
            "~S: no parking primitive" form)))
    ;; a bare channel is an opaque seq: nothing to park on
    (is (not (contains-symbol-p (cps '(it:sum ch)) "%CPS-CONC:RECV")))))

(test many-fibers-on-one-thread-do-not-deadlock
  ;; With a single processor, a fiber that blocked its thread in RECV would
  ;; starve the producer fiber and the test would time out.
  (let ((sched (conc:make-scheduler :procs 1 :name "seq-conc-test"))
        (n 200)
        (res (conc:make-channel 200)))
    (unwind-protect
         (let ((chans (loop repeat n collect (conc:make-channel 0))))
           (dolist (ch chans)
             (conc:spawn* (:fiber t :scheduler sched)
               (conc:send res (it:sum (it:fmap (lambda (x) (* 2 x)) (it:from-chan ch))))))
           (conc:spawn* (:fiber t :scheduler sched)
             (dolist (ch chans)
               (it:send-all '(1 2 3) ch :close t)))
           (is (= (* n 12) (loop repeat n sum (await res)))))
      (conc:scheduler-shutdown sched :wait nil))))

(test fused-pipeline-stages-on-one-thread
  (let ((sched (conc:make-scheduler :procs 1 :name "seq-conc-test-2"))
        (a (conc:make-channel 0)) (b (conc:make-channel 0)) (res (conc:make-channel 1)))
    (unwind-protect
         (progn
           (conc:spawn* (:fiber t :scheduler sched) (it:send-all (it:range 500) a :close t))
           (conc:spawn* (:fiber t :scheduler sched)
             (it:send-all (it:filter #'evenp (it:from-chan a)) b :close t))
           (conc:spawn* (:fiber t :scheduler sched)
             (conc:send res (it:sum (it:from-chan b))))
           (is (= (loop for i below 500 when (evenp i) sum i) (await res))))
      (conc:scheduler-shutdown sched :wait nil))))

;;; from-chan :context and :timeout

(test from-chan-timeout
  ;; fused (literal chain): the timeout ends the traversal on an open, idle channel
  (let ((ch (conc:make-channel 5)))
    (conc:send ch 1) (conc:send ch 2)
    (is (equal '(2 3) (it:collect (it:fmap #'1+ (it:from-chan ch :timeout 0.05)))))
    (is (null (it:collect (it:from-chan ch :timeout 0.05)))))
  ;; dynamic (notinline): same behaviour through the %stepper path
  (let ((ch (conc:make-channel 5)))
    (conc:send ch 1)
    (is (equal '(1) (locally (declare (notinline it:collect it:from-chan))
                      (it:collect (it:from-chan ch :timeout 0.05)))))
    (conc:send ch 2) (conc:close-channel ch)
    (is (equal '(2) (locally (declare (notinline it:collect it:from-chan))
                      (it:collect (it:from-chan ch :timeout 5))))))
  ;; single-pass like the no-option path: a second traversal signals
  (let ((s (it:from-chan (conc:make-channel 1) :timeout 0.05)))
    (is (null (it:collect s)))
    (signals it:single-pass-error (it:collect s))))

(test from-chan-context
  (let ((ch (conc:make-channel 5)))
    (conc:send ch 1)
    (conc:with-timeout-context (ctx 0.05)
      (is (equal '(1) (it:collect (it:from-chan ch :context ctx)))))
    (conc:send ch 2)
    (conc:with-timeout-context (ctx 0.05)
      (is (equal '(2) (locally (declare (notinline it:collect it:from-chan))
                        (it:collect (it:from-chan ch :context ctx)))))))
  ;; a context that is not done does not end a closed channel early
  (conc:with-timeout-context (ctx 30)
    (is (equal '(1 2 3) (it:collect (it:from-chan (filled-channel '(1 2 3)) :context ctx))))
    (is (equal '(1 2 3)
               (locally (declare (notinline it:collect it:from-chan))
                 (it:collect (it:from-chan (filled-channel '(1 2 3)) :context ctx)))))))

(test from-chan-context-parks-in-fiber
  ;; an idle fiber waiting under a context parks: other fibers still run meanwhile
  (let ((res (conc:make-channel 2)) (ch (conc:make-channel)))
    (conc:spawn-fiber
      (conc:with-timeout-context (ctx 0.3)
        (conc:send res (list :a (it:size (it:from-chan ch :context ctx))))))
    (conc:spawn-fiber (conc:sleep* 0.05) (conc:send res :b))
    (is (eq :b (await res)))
    (is (equal '(:a 0) (await res)))))

(test from-chan-options-cps
  (let ((out (conc:cps-transform '(it:sum (it:from-chan ch :timeout 1)) 'k)))
    (is (contains-symbol-p out "FIBER-SELECT-FORM"))))
