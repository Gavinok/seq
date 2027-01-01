(defpackage #:seq
  (:use #:cl)
  #+sbcl (:local-nicknames (#:sequence #:sb-sequence))
  ;; Rust-style names that collide with CL.  Intended use is a package-local
  ;; nickname, e.g. (:local-nicknames (#:it #:seq)) and then (it:map ...).
  ;; Each shadowed name is a superset of the CL function of the same name.
  (:shadow #:map #:reduce #:count #:count-if #:count-if-not #:find #:find-if
           #:find-if-not #:position #:position-if #:position-if-not #:nth
           #:some #:every #:notany #:notevery)
  (:export
   ;; core protocol
   #:seq #:seqp #:iterable #:make-seq #:size-hint
   #:open-next #:open-fold
   #:cursor #:cursorp #:next #:peek
   #:single-pass-error #:single-pass-error-seq
   #:unknown-length-error #:unknown-length-error-hint
   #:*print-preview*
   #:endless-p #:endless-seq-error #:endless-seq-error-seq
   #:endless-seq-error-operation #:*check-endless*
   ;; sources
   #:range #:repeat #:iterate #:unfold #:from-fn #:once #:empty
   #:lines #:words #:chars
   ;; seq/conc (defined only when that system is loaded)
   #:from-chan #:send-all
   ;; adapters
   #:map #:fmap #:filter #:filter-map #:map-while #:take #:take-while #:skip
   #:skip-while #:step-by #:chain #:zip #:enumerate #:flat-map #:flatten
   #:tap #:scan #:chunks #:windows #:split #:split-if #:cycle #:dedup
   ;; consumers
   #:fold #:reduce #:for-each #:collect #:sum #:product #:size
   #:count #:count-if #:count-if-not #:find #:find-if #:find-if-not
   #:position #:position-if #:position-if-not
   #:some #:every #:notany #:notevery
   #:minimum #:maximum #:last-elt #:nth
   #:partition
   ;; macros / fusion
   #:do-seq #:define-fusion-source
   ;; fusion extension API
   #:fusion-expand #:fusion-defer #:fusion-fn-call #:fusion-expand-consumer
   #:fusion-expand-do-seq))
