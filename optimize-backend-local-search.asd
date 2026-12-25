(defsystem "optimize-backend-local-search"
  :version "0.1.0"
  :description "optimize-protocol backend: heuristic local search (hill climbing with restarts, simulated annealing, late acceptance) as seeded anytime runs, pure Lisp"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "optimize-protocol" "0.7.0"))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "backend")
               (:file "score")
               (:file "box")
               (:file "moves")
               (:file "strategies")
               (:file "run"))
  :in-order-to ((test-op (test-op "optimize-backend-local-search/tests"))))

(defsystem "optimize-backend-local-search/tests"
  :version "0.1.0"
  :description "Tests of optimize-backend-local-search, and the heuristic conformance suite of optimize-protocol on each of its strategies"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("optimize-backend-local-search"
               (:version "optimize-protocol/conformance" "0.7.0")
               (:version "optimize-protocol/acceptance" "0.7.0")
               (:version "optimize-backend-simplex" "0.3.0")
               (:version "rove" "0.15.1"))
  :serial t
  :pathname "tests"
  :components ((:file "package")
               (:file "support")
               (:file "backend")
               (:file "steps")
               (:file "strategies")
               (:file "constraints")
               (:file "moves")
               (:file "objectives")
               (:file "anytime")
               (:file "bounds")
               (:file "review"))
  :perform (test-op (o c)
                    (unless (symbol-call :optimize-backend-local-search/tests
                                         :run-tests)
                      (error "tests failed for ~A" (component-name c)))))
