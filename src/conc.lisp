;;;; Integration with ../conc: channels as iterator sources and sinks, on threads and fibers.
;;;;
;;;;   (iter ch)                  an iterator over a channel: NEXT is RECV, FOLD loops RECV
;;;;   (from-chan ch)             same, but a recognized fusion source: in a fused chain RECV is
;;;;                              inlined, e.g. (sum (map f (from-chan ch))) is one loop
;;;;   (send-all iterable ch &key close)   send every element, optionally close afterwards
;;;;
;;;; Inside fibers (CONC:SPAWN-FIBER, FIBER-LAMBDA, DEFGO) the CPS transformer never runs compiler
;;;; macros, but consults CONC:DEFINE-CPS-MACRO for any operator.  Every fusable consumer, DO-ITER
;;;; and SEND-ALL get one here that produces the same fused loop, so the inlined RECV (and SEND) is
;;;; a yield point: the fiber parks instead of blocking its thread.  Fused expansions are
;;;; TAGBODY/GO loops, which the transformer can split at yields.  A bare channel passed to a
;;;; consumer, e.g. (sum ch) or (sum (map f ch)), is not recognized as a source: it goes through
;;;; (ITER ch), which is correct but blocks the thread when called in a fiber.  Use FROM-CHAN.
;;;; Literal lambda arguments inside a fiber must not contain yield points (a conc restriction).
(in-package #:seq)

(defmethod iter ((ch conc:channel))
  (make-iterator (lambda () (conc:recv ch))
                 :fold (lambda (k)
                         (declare (function k))
                         (loop (multiple-value-bind (x ok) (conc:recv ch)
                                 (unless ok (return))
                                 (funcall k x))))))

(declaim (inline check-channel))
(defun check-channel (c)
  (check-type c conc:channel)
  c)

(defun from-chan (channel)
  "An iterator over the values received from CHANNEL until it is closed and drained.
Early exit (take, find, ...) leaves the remaining values in the channel.  As the source
of a literal chain it is fused with an inlined RECV (a parking RECV inside fibers)."
  (iter (check-channel channel)))

(define-fusion-source from-chan (done channel)
  (let ((c (gensym "CH")) (x (gensym "X")) (ok (gensym "OK")))
    (fusion-defer c `(check-channel ,c))
    (values `((,c ,channel))
            nil
            `(multiple-value-bind (,x ,ok) (conc:recv ,c) (if ,ok ,x (go ,done))))))

(defun send-all (iterable channel &key close)
  "Send every element of ITERABLE on CHANNEL (blocking as SEND does), then close
CHANNEL when CLOSE is true.  Returns CHANNEL.  Inside a fiber the sends park."
  (check-channel channel)
  (flet ((s (x) (conc:send channel x)))
    (declare (dynamic-extent #'s))
    (funcall (fold-fn (iter iterable)) #'s))
  (when close (conc:close-channel channel))
  channel)

;;; Fiber versions (see the header).

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun cps-fused-consumer (name args)
    "The fused loop for (NAME . ARGS), or the plain function call when it cannot be fused."
    (or (fusion-expand-consumer (cons name args) nil)
        `(funcall (function ,name) ,@args)))

  (defun cps-send-all (iterable channel close)
    (let ((it (gensym "IT")) (ch (gensym "CH")) (cl (gensym "CLOSE")) (x (gensym "X")))
      (if (and (atom channel) (atom close))
          `(let ((,ch ,channel))
             (do-iter (,x ,iterable) (conc:send ,ch ,x))
             ,@(when close `((conc:close-channel ,ch)))
             ,ch)
          ;; keep the evaluation order: iterable, channel, close
          `(let* ((,it (iter ,iterable)) (,ch ,channel) (,cl ,close))
             (do-iter (,x ,it) (conc:send ,ch ,x))
             (when ,cl (conc:close-channel ,ch))
             ,ch)))))

(macrolet ((define-cps-consumers (&rest names)
             `(progn
                ,@(mapcar (lambda (name)
                            `(conc:define-cps-macro ,name (&rest args)
                               (cps-fused-consumer ',name args)))
                          names))))
  (define-cps-consumers fold reduce for-each collect sum product count find position
    any all min max last nth))

(conc:define-cps-macro do-iter ((var iterable &optional result) &body body)
  (fusion-expand-do-iter var iterable body result nil))

(conc:define-cps-macro send-all (iterable channel &key close)
  (cps-send-all iterable channel close))
