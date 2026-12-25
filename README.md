# optimize-backend-local-search

A heuristic backend for [optimize-protocol](https://github.com/egao1980/optimize-protocol) 0.7.1: local search as seeded, resumable anytime runs. Three strategies: hill climbing with restarts, simulated annealing and late acceptance. Pure Lisp, exact rational arithmetic, no native library; it depends on `optimize-protocol` only.

**It proves nothing.** A run answers `:feasible` (a point of the problem, checked exactly by the protocol) or `:budget` (it found none). It never answers `:optimal`, `:infeasible` or `:unbounded`, and it reports no bound of its own. It has no tolerance, gap or "good enough" option: whether an answer will do is the caller's acceptance criteria (`optimize-protocol/acceptance`), which are also what stops a run.

The contract is the section "OP8 contract" of `docs/capabilities/optimize.md` in [cl-stack](https://github.com/egao1980/cl-stack) (queue item [cl-stack#1156](https://github.com/egao1980/cl-stack/issues/1156)).

## Loading and naming it

```lisp
(asdf:load-system "optimize-backend-local-search")

(defpackage #:readme
  (:use #:cl #:optimize-protocol #:optimize-backend-local-search)
  (:import-from #:optimize-protocol/acceptance
                #:*bounded-criteria* #:acceptance-test #:advance-until-accepted
                #:judge #:judgement-accepted-p #:judgement-explanation)
  (:import-from #:optimize-backend-simplex #:simplex-backend))
(in-package #:readme)
```

The examples that judge an answer also need `optimize-protocol/acceptance`, and the one with an exact bound needs `optimize-backend-simplex`.

Loading the system does **not** set `*optimize-backend*`: the default backend should be one that proves its answers. This one is named with `:backend`.

```lisp
(defparameter *cargo*          ; a knapsack: eight items, the hold takes 13
  (make-problem
   :variables (loop for name in '(a b c d e f g h) collect (list name :kind :boolean))
   :constraints '((:constraint hold
                   (<= (+ (* 6 a) (* 5 b) (* 5 c) (* 4 d) (* 4 e) (* 3 f) (* 2 g) (* 2 h)) 13)))
   :objective '(:maximize (+ (* 12 a) (* 11 b) (* 9 c) (* 8 d) (* 7 e) (* 5 f) (* 4 g) (* 3 h)))))

(let ((solution (solve *cargo* :backend (make-local-search-backend) :seed 0 :budget 2000)))
  (list (solution-status solution) (solution-objective solution)
        (solution-proven-p solution) (solution-values solution)))
;; => (:FEASIBLE 27 NIL
;;     ((A . 1) (B . 1) (C . 0) (D . 0) (E . 0) (F . 0) (G . 1) (H . 0)))
```

`solve` on this backend is a run advanced once, so it needs an end: a `:budget` (steps), a `:timeout`, an `:until` or an `:on-improve`. Without one it signals `optimize-unlimited-run`, with the restart `store-value` (a budget):

```lisp
(handler-bind ((optimize-unlimited-run (lambda (c) (store-value 500 c))))
  (solution-objective (solve *cargo* :backend (make-local-search-backend) :seed 0)))
;; => 26
```

## The backend and its options

```lisp
(make-local-search-backend &key (strategy :hill-climbing) (patience 50) (kick 4)
                                (temperature 1) (half-life 100) (history 20))
(make-instance 'local-search-backend …)   ; the same keys as initargs, the same defaults
```

| Option | Reader | Strategy | Type |
| --- | --- | --- | --- |
| `:strategy` | `local-search-strategy` | | `:hill-climbing`, `:annealing` or `:late-acceptance` |
| `:patience` | `local-search-patience` | hill climbing | a positive integer, or `nil` for no restarts |
| `:kick` | `local-search-kick` | hill climbing | a positive integer |
| `:temperature` | `local-search-temperature` | annealing | a positive rational; a float is refused |
| `:half-life` | `local-search-half-life` | annealing | a positive integer |
| `:history` | `local-search-history` | late acceptance | a positive integer |

The options are read when the backend is made, by the constructor and by `make-instance` alike. A value outside its type is a `type-error` there:

```lisp
(handler-case (make-local-search-backend :temperature 1.5)
  (type-error (c) (list (type-error-datum c) (type-error-expected-type c))))
;; => (1.5 (RATIONAL (0)))
```

`reinitialize-instance` reads them the same way, before it stores any: a backend that was refused an option is as it was.

```lisp
(let ((backend (make-local-search-backend :kick 2)))
  (list (handler-case (reinitialize-instance backend :kick 0) (type-error () :refused))
        (local-search-kick backend)))
;; => (:REFUSED 2)
```

An option of another strategy than the backend's is kept and has no effect. A backend holds options only: one backend serves any number of runs, each with its own state.

## How it searches

One **step** looks at one point: one call of the objective by the backend (the protocol calls it once more for a point that becomes the incumbent). The first step looks at the start: the hint's number for each variable the hint names, else 0, put inside the bounds. Every later step asks the run's sources of moves (`:moves`, else `(default-moves problem)`) for a move at the point the search stands at, and looks at the point it leads to.

- **Bounds are kept, rows are searched through.** Every point is put inside the bounds first (an integer by `round`, then into its range). A point is scored by what it breaks, the sum over the rows of the amounts, and then by its objective. Only a point that breaks nothing is reported as an incumbent.
- **Exact.** Every number the search compares is a rational: no float, no `exp`, no tolerance. A float from a black-box function is read as its exact value.
- **Seeded.** Every random choice is a draw from one generator made from the run's seed. The same problem, options, seed, hint and moves give the same run on every implementation.
- **When no source has a move** at the point the search stands at, the run is finished, and advancing it again takes no step. So a source of your own must answer `nil` only when it has no move at that point at all, never for "nothing this time": the first such `nil` ends the run, whatever is left of the budget (below, "Moves and hints"). A problem without an objective is finished at its first point.

### Hill climbing with restarts (the default)

A candidate that is better or as good is taken, a worse one never. After `patience` move steps in a row that took nothing better, the next step is a restart: `kick` moves in a row from where the search stands, none of them looked at; the point they end at is looked at and the search stands there, whatever its score.

```lisp
(defun valleys (x) (svref #(5 4 3 3 4 5 6 2 1 0 1) x))   ; two valleys: 3 at 2 and 3, 0 at 9

(defparameter *line*
  (make-problem :variables '((x :kind :integer :lower 0 :upper 10))
                :objective '(:minimize (:function valleys (x)))))

(defun try (&rest options)
  (let* ((run (make-run *line* :backend (apply #'make-local-search-backend options) :seed 3))
         (solution (advance run :budget 200)))
    (list (solution-objective solution) (solution-values solution)
          (local-search-statistics run))))

(try :patience nil)        ; no restarts: it stays in the first valley
;; => (3 ((X . 2)) (:STEPS 200 :ACCEPTED 103 :IMPROVEMENTS 3 :RESTARTS 0))
(try :patience 5 :kick 4)
;; => (0 ((X . 9)) (:STEPS 200 :ACCEPTED 51 :IMPROVEMENTS 6 :RESTARTS 25))
```

### Simulated annealing

A worse candidate is taken by an exact chance. At move step `k` the temperature is `temperature · half-life / (half-life + k)`; a candidate worse by `Δ` is taken with the chance `T / (T + Δ)`, decided in rationals from one drawn fraction. No restarts.

```lisp
(try :strategy :annealing :temperature 2 :half-life 50)
;; => (0 ((X . 9)) (:STEPS 200 :ACCEPTED 134 :IMPROVEMENTS 6 :RESTARTS 0))
```

### Late acceptance

A history of `history` scores, all the start's at first. At move step `k` a candidate is taken when it is not worse than where the search stands, or not worse than the score in slot `k mod history`; then the slot gets the score of where the search stands now. Nothing is drawn. A history of 1 is hill climbing without restarts, step for step.

```lisp
(try :strategy :late-acceptance :history 10)
;; => (3 ((X . 2)) (:STEPS 200 :ACCEPTED 136 :IMPROVEMENTS 3 :RESTARTS 0))
(try :strategy :late-acceptance :history 1)
;; => (3 ((X . 2)) (:STEPS 200 :ACCEPTED 103 :IMPROVEMENTS 3 :RESTARTS 0))
```

### Which strategy

Start with the default. The numbers are the mean relative gap to the exact optimum over generated problems and three seeds, after 1,000 and 10,000 steps, options at their defaults:

| Problem | Hill climbing | Annealing | Late acceptance |
| --- | --- | --- | --- |
| knapsack, 12 items | 0.053, 0.003 | 0.054, 0.028 | 0.101, 0.101 |
| covering, 12 sets × 10 rows | 0.020, 0 | 0.028, 0.013 | 0.146, 0.146 |
| assignment 4 × 4 (8 equalities) | 0.239, 0 | 0.109, 0.066 | 0.519, 0.519 |

- **Hill climbing with restarts** keeps improving with the budget and was the best of the three at 10,000 steps on each family. With `:patience nil` it stops at the first local optimum.
- **Annealing** also improves with the budget, more slowly, and does well when feasibility has to be climbed to on a small budget. **Choose `:temperature` relative to the differences of your objective**: a candidate worse by `Δ` is taken with the chance `T / (T + Δ)`, so the default of 1 suits costs that differ by about 1. With costs in the thousands it takes almost nothing worse and is hill climbing without restarts (below).
- **Late acceptance** converges: once its history holds the score of a local optimum it takes nothing worse again, and it has no restarts, so more steps do not help (its two numbers are equal) and the run spends its budget without finishing. It gave the worst answers of the three from 1,000 steps on.

The two valleys above, and the same landscape in other units; how many of 20 seeds reach the lower valley:

```lisp
(defun valleys-k (x) (* 1000 (valleys x)))

(defun reached (function &rest options)
  (let ((problem (make-problem :variables '((x :kind :integer :lower 0 :upper 10))
                               :objective `(:minimize (:function ,function (x))))))
    (loop for seed below 20
          count (zerop (solution-objective
                        (solve problem :backend (apply #'make-local-search-backend options)
                                       :seed seed :budget 2000))))))

(list (reached 'valleys   :strategy :annealing)
      (reached 'valleys-k :strategy :annealing)                      ; the default temperature, 1
      (reached 'valleys-k :strategy :annealing :temperature 1000)
      (reached 'valleys-k))                                          ; hill climbing, no units to choose
;; => (8 0 8 17)
```

## What it is not for: equalities over real variables

Rows are searched through, not solved, and the built-in moves of a real variable (`:nudge`) are steps of its range divided by powers of two. A point that satisfies an equality over reals may lie off that grid, and is then **never** found, however large the budget:

```lisp
(let ((run (make-run (make-problem :variables '((c :lower 0 :upper 10))
                                   :constraints '((:constraint half (= c 1/2)))
                                   :objective '(:minimize c))
                     :backend (make-local-search-backend) :seed 1)))
  (list (solution-status (advance run :budget 20000))
        (multiple-value-list (run-nearest run))))
;; => (:BUDGET (((C . 255/512)) (HALF)))
```

The answer is honest: `:budget`, not "infeasible", and `run-nearest` has the least-violating point and the rows it breaks. For such a problem use an exact backend, eliminate a variable by the equality, or give the run a source of moves that keeps the row and a hint that satisfies it. Equalities over integers and Booleans are met by the built-in moves in the ordinary way.

## A run stopped by acceptance criteria, and resumed

`make-run` searches nothing; `advance` continues the run and returns the answer as it stands and the reason. The `:until` of an advance is a test of the answer: here "the objective is at most 1/10", stated as a fact for the acceptance checker.

```lisp
(defun dunes (x y) (+ (expt (- (* x x) 1) 2) (expt (- y 1/2) 2)))   ; not convex

(defparameter *dunes*
  (make-problem :variables '((x :kind :real :lower -2 :upper 2)
                             (y :kind :real :lower -2 :upper 2))
                :objective '(:minimize (:function dunes (x y)))))

(defparameter *run*
  (make-run *dunes* :seed 1
            :backend (make-local-search-backend :strategy :annealing
                                                :temperature 1/2 :half-life 50)))

(local-search-statistics *run*)
;; => (:STEPS 0 :ACCEPTED 0 :IMPROVEMENTS 0 :RESTARTS 0)

(multiple-value-bind (solution reason)
    (advance *run* :budget 1000
                   :until (acceptance-test :facts '((:at-most :objective 0 1/10))))
  (list reason (run-steps *run*) (solution-objective solution) (solution-values solution)))
;; => (:ACCEPTED 36 1776621457/68719476736 ((X . 525/512) (Y . 167/256)))
```

The run is still there. A stricter purpose takes it further, from where it stopped:

```lisp
(multiple-value-bind (solution reason)
    (advance *run* :budget 1000
                   :until (acceptance-test :facts '((:at-most :objective 0 1/1000))))
  (list reason (run-steps *run*) (solution-objective solution) (solution-values solution)))
;; => (:ACCEPTED 508 2622465/4294967296 ((X . -257/256) (Y . 67/128)))
```

A run stopped after any step and advanced again is the run of one longer advance: the same points, incumbents and statistics. An observer (`:on-improve`, `:until`) may also stop it with the restart `stop-run`.

## The same seed, the same run

```lisp
(defun trail (seed)
  (let* ((seen '())
         (run (make-run *cargo* :backend (make-local-search-backend) :seed seed
                        :on-improve (lambda (s) (push (solution-objective s) seen)))))
    (advance run :budget 300)
    (list (reverse seen) (local-search-statistics run))))

(trail 7)
;; => ((0 12 19 22 24 25) (:STEPS 300 :ACCEPTED 13 :IMPROVEMENTS 6 :RESTARTS 5))
(equal (trail 7) (trail 7))
;; => T
(trail 8)
;; => ((0 7 16 24 26) (:STEPS 300 :ACCEPTED 8 :IMPROVEMENTS 5 :RESTARTS 5))
```

No seed is the seed 0.

## An answer judged against an exact bound

"How far from the optimum" is a fact only when there is a bound. An exact backend gives one; the run carries it, and `*bounded-criteria*` with the caller's limit on the relative gap says whether the answer will do.

```lisp
(defparameter *optimum*
  (solution-objective (solve *cargo* :backend (make-instance 'simplex-backend))))
;; *optimum* => 27

(defparameter *judged*
  (make-run *cargo* :backend (make-local-search-backend) :seed 0 :bound *optimum*))

(multiple-value-bind (solution judgement reason)
    (advance-until-accepted *judged* :criteria *bounded-criteria* :budget 3000
                                     :facts '((:at-most :relative-gap 0 1/10)))
  (list reason (run-steps *judged*) (solution-objective solution) (solution-gap solution)
        (judgement-accepted-p judgement)))
;; => (:ACCEPTED 61 26 1 T)
```

A stricter purpose refuses that answer and says why:

```lisp
(judgement-explanation
 (judge (run-solution *judged*) :criteria *bounded-criteria*
        :facts '((:at-most :relative-gap 0 1/50))))
;; not accepted: status :feasible, accuracy 0
;;   held (:answered)
;;   failed (not (:contradicted))
;;     (:at-most :relative-gap 0 1/50)
;;     (:measured :relative-gap 0 1/26 1/26)
;;   held (not (:unsure))
;;   held (not (:coarse))
;;   held (:bounded)
```

The same run goes on until that purpose holds. Its answer then equals the proven optimum and is still not proven:

```lisp
(multiple-value-bind (solution judgement reason)
    (advance-until-accepted *judged* :criteria *bounded-criteria* :budget 3000
                                     :facts '((:at-most :relative-gap 0 1/50)))
  (list reason (run-steps *judged*) (solution-objective solution) (solution-gap solution)
        (solution-status solution) (judgement-accepted-p judgement)))
;; => (:ACCEPTED 1093 27 0 :FEASIBLE T)
```

Without a bound nothing says how near an answer is, and `*bounded-criteria*` does not accept it:

```lisp
(multiple-value-bind (solution judgement reason)
    (advance-until-accepted (make-run *cargo* :backend (make-local-search-backend) :seed 0)
                            :criteria *bounded-criteria* :budget 200
                            :facts '((:at-most :relative-gap 0 1/10)))
  (list reason (solution-objective solution) (judgement-accepted-p judgement)
        (judgement-explanation judgement)))
;; => (:BUDGET 26 NIL "not accepted: status :feasible, accuracy 0
;;   held (:answered)
;;   held (not (:contradicted))
;;   held (not (:unsure))
;;   held (not (:coarse))
;;   failed (:bounded)
;;     no (:measured :gap 0 ?lo ?hi)
;;     no (:status :optimal)")
```

## Moves and hints

A neighbourhood is passed to the run with `:moves`: built-in sources (`:flip`, `:step`, `:swap`, `:nudge`), functions of `(problem values random)`, or objects with a `propose-move` method. A hint is where the search starts. `:swap` moves keep a permutation a permutation when the variables have the same bounds (with different ones a swapped value is put inside the bounds of its new variable, and may change):

```lisp
(defun disorder (&rest order)
  (loop for (a b) on order while b count (> a b)))

(defparameter *order*
  (make-problem :variables (loop for name in '(p1 p2 p3 p4 p5)
                                 collect (list name :kind :integer :lower 1 :upper 5))
                :objective '(:minimize (:function disorder (p1 p2 p3 p4 p5)))))

(let ((run (make-run *order* :backend (make-local-search-backend) :seed 2
                             :hint '((p1 . 5) (p2 . 4) (p3 . 3) (p4 . 2) (p5 . 1))
                             :moves '(:swap)
                             :until (lambda (solution)
                                      (zerop (solution-objective solution))))))
  (multiple-value-bind (solution reason) (advance run :budget 1000)
    (list reason (run-steps run) (solution-objective solution) (solution-values solution))))
;; => (:ACCEPTED 40 0 ((P1 . 1) (P2 . 2) (P3 . 3) (P4 . 4) (P5 . 5)))
```

A source of your own that says `nil` for "nothing this time" ends the run, here after 9 of 2,000 steps. Let it propose another move instead:

```lisp
(let ((run (make-run *cargo* :backend (make-local-search-backend) :seed 1
                             :moves (list (lambda (problem values random)
                                            (if (zerop (random-integer random 10))
                                                nil
                                                (propose-move :flip problem values random)))))))
  (list (nth-value 1 (advance run :budget 2000)) (run-steps run)))
;; => (:FINISHED 9)
```

## What a step costs

The cost of a step grows in proportion to the variables plus the terms of the rows. Boolean variables, a linear objective over all of them, `:flip` moves, the default backend; SBCL 2.6.11 on one Windows workstation:

| Variables, rows × terms | A step without a new incumbent | A climb, most steps a new incumbent |
| --- | --- | --- |
| 10, no rows | 8 µs, 5 KB | 9 µs, 5 KB |
| 10, 10 × 5 | 8 µs, 5 KB | 7 µs, 5 KB |
| 100, no rows | 72 µs, 46 KB | 56 µs, 49 KB |
| 100, 100 × 10 | 61 µs, 46 KB | 71 µs, 47 KB |
| 1,000, no rows | 0.73 ms, 0.57 MB | 2.0 ms, 1.1 MB |
| 1,000, 1,000 × 10 | 0.78 ms, 0.57 MB | 2.3 ms, 1.1 MB |

The second column is the first 200 steps (100 with rows) from all zeros at 1,000 variables: the protocol checks every incumbent exactly and makes a solution of it. A black-box objective adds its own time, once a step and once more per incumbent.

## Statistics

`(local-search-statistics run)` is a fresh list of the run as it stands:

```lisp
(local-search-statistics *judged*)
;; => (:STEPS 1093 :ACCEPTED 47 :IMPROVEMENTS 7 :RESTARTS 19)
```

| Key | Meaning |
| --- | --- |
| `:steps` | the points looked at, over all advances (`run-steps`) |
| `:accepted` | the move steps after which the search stood at the candidate; the start and restarts are not among them |
| `:improvements` | the incumbents the run has had (`run-improvements`) |
| `:restarts` | the restarts taken |

Statistics are the run's, not the backend's: a backend is shared by runs. `solve` gives no run; a caller that wants statistics makes one. Anything that is not a run of this backend is a `type-error`.

A problem without a point ends as `:budget`; `(run-nearest run)` is then the least-violating point the search looked at first, and the ids of the rows it breaks.

## Capabilities

```lisp
(backend-capabilities (make-local-search-backend))
;; => (:LINEAR :INTEGER :QUADRATIC :NONCONVEX :BLACK-BOX :ANYTIME :MOVES :HEURISTIC)
```

The same for every strategy. `:quadratic` and `:nonconvex` are declared because the backend evaluates every objective through `problem-objective-value` and never looks at its shape. It declares none of `:exact`, `:duals`, `:certificate`, `:core`, `:bounds`, `:project`, `:strengths`, `:lex`, `:sessions`.

## What is refused, and how

The protocol refuses by name, with `optimize-unsupported` and the restart `use-backend`:

- a soft row (`:strengths`) and a `(:lex …)` objective: an `:anytime` backend gets no stages;
- `implied-bounds`, `entails-p` and `project` (`:exact`): a proof needs a prover.

```lisp
(handler-case (implied-bounds *cargo* 'a :backend (make-local-search-backend))
  (optimize-unsupported (c) (optimize-unsupported-missing c)))
;; => (:EXACT)
```

An advance that nothing would end is `optimize-unlimited-run` (above). Conditions of a black-box objective pass through unchanged: `optimize-black-box-error` for a value that is not a finite real, the function's own condition, `undefined-function`; the answer of the run is as it stood. The contract does not specify what advancing such a run again does. In this version the search goes on from a consistent state: a step whose own evaluation signalled is not counted, though its draws are spent, so the run is no longer the run of its seed; a point whose evaluation signalled while it was reported as the incumbent counts as not reported, and the next point better than the answer the run has is reported as usual.

There is no `backend-solve` method, on purpose: a search that proves nothing would answer "no core" for a problem it merely found no point of. What `infeasible-core` and `make-session` signal on an `:anytime` backend is the protocol's to say.

Not in 0.1.0: tabu search, strengths, `(:lex …)`, sessions, a bound of its own, adaptive step sizes, threads.

## Tests

```lisp
(asdf:test-system "optimize-backend-local-search")
```

The system's own Rove tests, then the heuristic conformance suite of `optimize-protocol/conformance` on a backend of each strategy.

License: MIT.
