;;;; Integration with ../conc: channels as iterator sources/sinks, on threads and fibers.
(in-package #:seq-bench)
(declaim (optimize (speed 3) (safety 0) (debug 0)))

;;; A channel is already a pull iterator: (recv ch) => (values v ok).
(defun ch-iter (ch) (%it (lambda () (conc:recv ch))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; Fusable source: inline RECV into the loop.  Inside a fiber RECV is a CPS
  ;; primitive, so the fused loop parks the fiber instead of blocking a thread.
  (setf (gethash 'ch-iter *fz-sources*)
        (lambda (form done)
          (let ((c (gensym "CH")) (x (gensym "X")) (ok (gensym "OK")))
            (values `((,c ,(second form))) nil
                    `(multiple-value-bind (,x ,ok) (conc:recv ,c) (if ,ok ,x (go ,done))))))))

;;; Inside CPS bodies, FZ-SUM expands to the fused loop (compiler macros never run there).
(conc:define-cps-macro fz-sum (src) (fz-sum-expansion src))

(defun du-send-all (ch src)
  "Dynamic sink: drain SRC into CH (direct style; blocks its thread when used from a fiber)."
  (flet ((s (x) (conc:send ch x))) (declare (dynamic-extent #'s))
    (funcall (it-fold* src) #'s))
  (conc:close-channel ch))

(defparameter *cn* 1000000)
(defparameter *cap* 1024)
(defun expected-k (n) (hand-w1 n))

(defmacro with-producer ((ch n &key fiber) &body body)
  `(let ((,ch (conc:make-channel *cap*)))
     ,(if fiber
          `(conc:spawn-fiber (let ((i 0)) (loop (when (>= i ,n) (return)) (conc:send ,ch i) (incf i)))
                             (conc:close-channel ,ch))
          `(conc:spawn (dotimes (i ,n) (conc:send ,ch i)) (conc:close-channel ,ch)))
     ,@body))

;;; --- single stage: channel -> filter even -> map 3x -> sum
(defun k-thread-hand (n)
  (with-producer (ch n)
    (let ((acc 0)) (declare (fixnum acc))
      (conc:do-channel (x ch) (when (evenp (the fixnum x)) (incf acc (* 3 (the fixnum x))))) acc)))
(defun k-thread-dynamic (n)
  (with-producer (ch n)
    (du-sum (du-map (λ1 x (* 3 x)) (du-filter (λ1 x (evenp x)) (ch-iter ch))))))
(defun k-thread-fused (n)
  (with-producer (ch n)
    (fz-sum (du-map (λ1 x (* 3 x)) (du-filter (λ1 x (evenp x)) (ch-iter ch))))))

(defmacro in-fiber (&body body)
  "Run BODY in a fiber; return its value to the calling thread through a channel."
  (let ((res (gensym "RES")))
    `(let ((,res (conc:make-channel 1)))
       (conc:spawn-fiber (conc:send ,res (progn ,@body)))
       (values (conc:recv ,res)))))

(defun k-fiber-hand (n)
  (with-producer (ch n :fiber t)
    (in-fiber (let ((acc 0)) (declare (fixnum acc))
                (conc:do-channel (x ch) (when (evenp (the fixnum x)) (incf acc (* 3 (the fixnum x))))) acc))))
(defun k-fiber-dynamic (n)
  (with-producer (ch n :fiber t)
    (in-fiber (du-sum (du-map (λ1 x (* 3 x)) (du-filter (λ1 x (evenp x)) (ch-iter ch)))))))
(defun k-fiber-fused (n)
  (with-producer (ch n :fiber t)
    (in-fiber (fz-sum (du-map (λ1 x (* 3 x)) (du-filter (λ1 x (evenp x)) (ch-iter ch)))))))

;;; --- 3-stage pipeline: producer -> [filter even, map 3x] -> ch2 -> sum
(defun p-thread-hand (n)
  (with-producer (ch1 n)
    (let ((ch2 (conc:make-channel *cap*)))
      (conc:spawn (conc:do-channel (x ch1) (when (evenp (the fixnum x)) (conc:send ch2 (* 3 (the fixnum x)))))
                  (conc:close-channel ch2))
      (let ((acc 0)) (declare (fixnum acc)) (conc:do-channel (x ch2) (incf acc (the fixnum x))) acc))))
(defun p-thread-fused (n)
  (with-producer (ch1 n)
    (let ((ch2 (conc:make-channel *cap*)))
      (conc:spawn (fz-do (x (du-map (λ1 x (* 3 x)) (du-filter (λ1 x (evenp x)) (ch-iter ch1)))) (conc:send ch2 x))
                  (conc:close-channel ch2))
      (fz-sum (ch-iter ch2)))))
(defun p-fiber-hand (n)
  (with-producer (ch1 n :fiber t)
    (let ((ch2 (conc:make-channel *cap*)))
      (conc:spawn-fiber (conc:do-channel (x ch1) (when (evenp (the fixnum x)) (conc:send ch2 (* 3 (the fixnum x)))))
                        (conc:close-channel ch2))
      (in-fiber (let ((acc 0)) (declare (fixnum acc)) (conc:do-channel (x ch2) (incf acc (the fixnum x))) acc)))))
(defun p-fiber-dynamic (n)
  (with-producer (ch1 n :fiber t)
    (let ((ch2 (conc:make-channel *cap*)))
      (conc:spawn-fiber (du-send-all ch2 (du-map (λ1 x (* 3 x)) (du-filter (λ1 x (evenp x)) (ch-iter ch1)))))
      (in-fiber (du-sum (ch-iter ch2))))))
(defun p-fiber-fused (n)
  (with-producer (ch1 n :fiber t)
    (let ((ch2 (conc:make-channel *cap*)))
      (conc:spawn-fiber (fz-do (x (du-map (λ1 x (* 3 x)) (du-filter (λ1 x (evenp x)) (ch-iter ch1)))) (conc:send ch2 x))
                        (conc:close-channel ch2))
      (in-fiber (fz-sum (ch-iter ch2))))))

(defun fused-parks-fiber-p ()
  "Does the CPS expansion of a fused fiber body turn RECV into a parking primitive?"
  (let ((exp (conc:cps-transform '(fz-sum (du-map (lambda (x) x) (ch-iter ch))) 'k)))
    (labels ((walk (x) (cond ((symbolp x) (search "%CPS-CONC:RECV" (symbol-name x)))
                             ((consp x) (or (walk (car x)) (walk (cdr x)))))))
      (and (walk exp) t))))

(defun run-conc (&key (n *cn*) (reps *reps*))
  (let ((*reps* reps) (e (expected-k n)))
    (clrhash *results*) (setf *approaches* nil *workloads* nil)
    (format t "~&fused fiber body parks on RECV (CPS primitive): ~a~%" (fused-parks-fiber-p))
    (macrolet ((row (name k p)
                 `(progn (run-bench "1 stage" ,name (lambda () (,k n)) e)
                         ,(if p `(run-bench "3-stage pipeline" ,name (lambda () (,p n)) e)
                              `(skip "3-stage pipeline" ,name "-")))))
      (row "thread: do-channel (hand)" k-thread-hand p-thread-hand)
      (row "thread: dual iterator" k-thread-dynamic nil)
      (row "thread: fused" k-thread-fused p-thread-fused)
      (row "fiber: do-channel (hand)" k-fiber-hand p-fiber-hand)
      (row "fiber: dual iterator (blocks thread)" k-fiber-dynamic p-fiber-dynamic)
      (row "fiber: fused (parks)" k-fiber-fused p-fiber-fused))
    (print-matrix :baseline "thread: do-channel (hand)")))
