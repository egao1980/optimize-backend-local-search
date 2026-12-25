(defsystem "optimize-backend-local-search"
  :version "0.1.0"
  :description "optimize-protocol backend: heuristic local search (hill climbing with restarts, simulated annealing, late acceptance) as seeded anytime runs, pure Lisp"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "optimize-protocol" "0.7.0"))
  :serial t
  :pathname "src"
  :components ((:file "package")))
