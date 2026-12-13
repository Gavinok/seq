(defpackage #:seq
  (:use #:cl)
  (:local-nicknames (#:sequence #:org.shirakumo.trivial-extensible-sequences))
  ;; Rust-style names that collide with CL.  Intended use is a package-local
  ;; nickname, e.g. (:local-nicknames (#:it #:seq)) and then (it:map ...).
  ;; Each shadowed name is a superset of the CL function of the same name.
  (:shadow #:map #:reduce #:count #:count-if #:count-if-not #:find #:find-if
           #:find-if-not #:position #:position-if #:position-if-not #:nth
           #:some #:every #:notany #:notevery)
  (:export
   ;; core protocol
   #:iterator #:iteratorp #:make-iterator #:size-hint #:iter
   #:open-next #:open-fold
   #:cursor #:cursorp #:next #:peek
   #:single-pass-error #:single-pass-error-iterator
   #:unknown-length-error #:unknown-length-error-hint
   #:*print-preview*
   ;; sources
   #:range #:repeat #:iterate #:unfold #:from-fn #:once #:empty
   #:lines #:chars
   ;; seq/conc (defined only when that system is loaded)
   #:from-chan #:send-all
   ;; adapters
   #:map #:fmap #:filter #:filter-map #:map-while #:take #:take-while #:skip
   #:skip-while #:step-by #:chain #:zip #:enumerate #:flat-map #:flatten
   #:tap #:scan #:chunks #:windows #:cycle #:dedup
   ;; consumers
   #:fold #:reduce #:for-each #:collect #:sum #:product #:size
   #:count #:count-if #:count-if-not #:find #:find-if #:find-if-not
   #:position #:position-if #:position-if-not
   #:some #:every #:notany #:notevery
   #:minimum #:maximum #:last-elt #:nth
   #:partition
   ;; macros / fusion
   #:do-iter #:define-fusion-source
   ;; fusion extension API
   #:fusion-expand #:fusion-defer #:fusion-fn-call #:fusion-expand-consumer
   #:fusion-expand-do-iter))
