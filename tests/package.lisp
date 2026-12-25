(defpackage #:optimize-backend-local-search/tests
  (:use #:cl #:rove #:optimize-protocol #:optimize-backend-local-search)
  ;; Rove exports RUN-TESTS (a generic function); the verdict function of these tests
  ;; is this package's own symbol.
  (:shadow #:run-tests)
  (:import-from #:optimize-protocol/acceptance
                #:*bounded-criteria*
                #:acceptance-test
                #:advance-until-accepted
                #:judge
                #:judgement-accepted-p
                #:judgement-explanation)
  (:import-from #:optimize-protocol/conformance
                #:run-conformance)
  (:import-from #:optimize-backend-simplex
                #:simplex-backend)
  (:export #:run-tests))
