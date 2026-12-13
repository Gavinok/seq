;;;; Integration with ../conc: channels as iterator sources and sinks, on threads and fibers.
;;;;
;;;;   (iter ch)                  a fresh single-pass iterator over a channel: each traversal is a
;;;;                              RECV loop (a second traversal of the same value signals
;;;;                              SINGLE-PASS-ERROR; call ITER on the channel again instead)
;;;;   (from-chan ch)             same, but a recognized fusion source: in a fused chain RECV is
;;;;                              inlined, e.g. (sum (map f (from-chan ch))) is one loop
;;;;   (send-all iterable ch &key close)   send every element, optionally close afterwards
;;;;                              (one traversal of ITERABLE; re-iterable ones may be sent again)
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
  "A single-pass iterator over CH (each call to ITER makes a new one, so the
channel itself can be iterated again: later traversals see later values).  Its
traversal is an ordinary closure calling RECV, so inside a fiber it blocks the worker
thread instead of parking.  In fibers, use (FROM-CHAN CH) as the source of a
literal chain instead."
  (%stepper () (conc:recv ch) :single-pass t))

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
    (funcall (open-fold (iter iterable)) #'s))
  (when close (conc:close-channel channel))
  channel)

;;; Fiber versions (see the header).

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun cps-fused-consumer (form env)
    "The fused loop for FORM, or FORM itself (EQ), which tells conc's CPS transformer
to decline and treat FORM as a plain call."
    (or (fusion-expand-consumer form env) form))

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
                            `(conc:define-cps-macro ,name
                                 (&whole form &rest args &environment env)
                               (declare (ignore args))
                               (cps-fused-consumer form env)))
                          names))))
  (define-cps-consumers fold reduce for-each collect sum product size
    find find-if find-if-not position position-if position-if-not
    count count-if count-if-not any all minimum maximum last-elt nth map))

(conc:define-cps-macro do-iter ((var iterable &optional result) &body body &environment env)
  (fusion-expand-do-iter var iterable body result env))

(conc:define-cps-macro send-all (iterable channel &key close)
  (cps-send-all iterable channel close))
