;;;; Integration with ../conc: channels as seq sources and sinks, on threads and fibers.
;;;;
;;;;   (seq ch)                  a fresh single-pass seq over a channel: each traversal is a
;;;;                              RECV loop (a second traversal of the same value signals
;;;;                              SINGLE-PASS-ERROR; call SEQ on the channel again instead)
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
;;;; (SEQ ch), which is correct but blocks the thread when called in a fiber.  Use FROM-CHAN.
;;;; Literal lambda arguments inside a fiber must not contain yield points (a conc restriction).
(in-package #:seq)

(defmethod seq ((ch conc:channel))
  "A single-pass seq over CH (each call to SEQ makes a new one, so the
channel itself can be iterated again: later traversals see later values).  Its
traversal is an ordinary closure calling RECV, so inside a fiber it blocks the worker
thread instead of parking.  In fibers, use (FROM-CHAN CH) as the source of a
literal chain instead."
  (%stepper () (conc:recv ch) :single-pass t))

(declaim (inline check-channel))
(defun check-channel (c)
  (check-type c conc:channel)
  c)

(defun from-chan (channel &key context timeout)
  "A seq over the values received from CHANNEL until it is closed and drained.
Early exit (take, find, ...) leaves the remaining values in the channel.  As the source
of a literal chain it is fused with an inlined RECV (a parking RECV inside fibers).
With CONTEXT (a conc context) the seq also ends when the context is done; with TIMEOUT
(seconds) it ends after that long.  Caveats: in fused chains the options must be literal
keywords (:context, :timeout); the timeout starts when traversal begins, not at the call; and
SELECT may pick the timeout or a cancelled context over a value that is already ready."
  (check-channel channel)
  (if (or context timeout)
      (%stepper ((ch channel)
                 (d1 (and context (conc:context-done context)))
                 (d2 (and timeout (conc:after timeout))))
        (conc:select
          ((conc:recv ch x ok) (if ok (values x t) (values nil nil)))
          ((conc:recv d1) (values nil nil))
          ((conc:recv d2) (values nil nil)))
        :single-pass t)
      (seq channel)))

(define-fusion-source from-chan (done channel &rest opts)
  (let ((c (gensym "CH")) (x (gensym "X")) (ok (gensym "OK"))
        (d1 (gensym "DONE1")) (d2 (gensym "DONE2")))
    (let ((context (getf opts :context)) (timeout (getf opts :timeout)))
      (fusion-defer c `(check-channel ,c))
      (if (or context timeout)
          (values `((,c ,channel) (,d1 ,(and context `(conc:context-done ,context)))
                    (,d2 ,(and timeout `(conc:after ,timeout))))
                  nil
                  `(conc:select
                     ((conc:recv ,c ,x ,ok) (if ,ok ,x (go ,done)))
                     ((conc:recv ,d1) (go ,done))
                     ((conc:recv ,d2) (go ,done))))
          (values `((,c ,channel))
                  nil
                  `(multiple-value-bind (,x ,ok) (conc:recv ,c) (if ,ok ,x (go ,done))))))))

(defun send-all (iterable channel &key close)
  "Send every element of ITERABLE on CHANNEL (blocking as SEND does), then close
CHANNEL when CLOSE is true.  Returns CHANNEL.  Inside a fiber the sends park."
  (check-channel channel)
  (flet ((s (x) (conc:send channel x)))
    (declare (dynamic-extent #'s))
    (funcall (open-fold (seq iterable)) #'s))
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
             (do-seq (,x ,iterable) (conc:send ,ch ,x))
             ,@(when close `((conc:close-channel ,ch)))
             ,ch)
          ;; keep the evaluation order: iterable, channel, close
          `(let* ((,it (seq ,iterable)) (,ch ,channel) (,cl ,close))
             (do-seq (,x ,it) (conc:send ,ch ,x))
             (when ,cl (conc:close-channel ,ch))
             ,ch)))))

(macrolet ((define-cps-consumers ()
             `(progn
                ,@(loop for name being the hash-keys of *fusion-consumers*
                        collect `(conc:define-cps-macro ,name
                                     (&whole form &rest args &environment env)
                                   (declare (ignore args))
                                   (cps-fused-consumer form env))))))
  (define-cps-consumers))

(conc:define-cps-macro do-seq ((var iterable &optional result) &body body &environment env)
  (fusion-expand-do-seq var iterable body result env))

(conc:define-cps-macro send-all (iterable channel &key close)
  (cps-send-all iterable channel close))
