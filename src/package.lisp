;;;; The package of optimize-backend-local-search: a heuristic backend of
;;;; optimize-protocol 0.7.0 (slice OP8, cl-stack#1156). The contract is the
;;;; brief's subsection "optimize-backend-local-search 0.1.0" and tests/.

(defpackage #:optimize-backend-local-search
  (:use #:cl #:optimize-protocol)
  (:export
   ;; the backend and its options
   #:local-search-backend
   #:make-local-search-backend
   #:local-search-strategy
   #:local-search-patience
   #:local-search-kick
   #:local-search-temperature
   #:local-search-half-life
   #:local-search-history
   ;; its runs
   #:local-search-run
   #:local-search-statistics))
