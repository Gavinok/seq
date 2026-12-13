(defpackage #:seq
  (:use #:cl)
  (:local-nicknames (#:sequence #:org.shirakumo.trivial-extensible-sequences))
  ;; Rust-style names that collide with CL.  Intended use is a package-local
  ;; nickname, e.g. (:local-nicknames (#:it #:seq)) and then (it:map ...).
  (:shadow #:map #:reduce #:count #:find #:position #:last #:nth
           #:min #:max #:inspect)
  (:export
   ;; core protocol
   #:iterator #:iteratorp #:make-iterator #:size-hint #:iter
   #:open-next #:open-fold
   #:cursor #:cursorp #:next #:peek
   #:empty-iterator-error #:single-pass-error #:single-pass-error-iterator
   ;; sources
   #:range #:repeat #:iterate #:unfold #:from-fn #:once #:empty
   #:lines #:chars
   ;; seq/conc (defined only when that system is loaded)
   #:from-chan #:send-all
   ;; adapters
   #:map #:filter #:filter-map #:map-while #:take #:take-while #:skip
   #:skip-while #:step-by #:chain #:zip #:enumerate #:flat-map #:flatten
   #:inspect #:scan #:chunks #:windows #:cycle #:dedup
   ;; consumers
   #:fold #:reduce #:for-each #:collect #:sum #:product #:count #:find
   #:position #:any #:all #:min #:max #:min-by #:max-by #:last #:nth
   #:partition
   ;; macros / fusion
   #:do-iter #:->> #:define-fusion-source
   ;; fusion extension API
   #:fusion-expand #:fusion-defer #:fusion-fn-call #:fusion-expand-consumer
   #:fusion-expand-do-iter))
