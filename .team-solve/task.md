---
system: optimize-backend-local-search
test-system: optimize-backend-local-search/tests
brief: ../lane-cl-stack-optimize-op8-3d7b/docs/capabilities/optimize.md
---

# optimize-backend-local-search 0.1.0

A heuristic backend of `optimize-protocol` 0.7.0: hill climbing with restarts,
simulated annealing and late acceptance, as seeded anytime runs. Queue item
cl-stack#1156, slice OP8.

The contract is the subsection `### optimize-backend-local-search 0.1.0` of the
brief (inside "OP8 contract"), and the tests under `tests/`. Where the text is
silent the tests decide. Read the whole OP8 contract first: the run protocol,
the generator, the sources of moves and the acceptance criteria are the
protocol's and are described there.

## What to build

The contract commit holds the package, the class, the final lambda lists and
docstrings; every body signals `… is not implemented in the contract commit`.
Replace the bodies. Do not change a lambda list, an export or a test.

| File | What goes there |
| --- | --- |
| `src/package.lisp` | Done. The ten exports are the whole surface. |
| `src/backend.lisp` | `local-search-backend` (the slots, initargs and readers are there), the check of the options when the backend is made (`make-instance` and `make-local-search-backend` alike, `type-error`), `make-local-search-backend`, `backend-capabilities`. Remove `not-implemented`. |
| `src/run.lisp` | `local-search-run` (an `anytime-run`; add the slots of the search), `backend-run`, `run-advance`, `run-steps`, `local-search-statistics`. |

More source files are yours to add (the score, the box, the strategies); list
them in the `.asd`. No `backend-solve` method: the contract leaves it out on
purpose.

## Rules of the slice

- Depends on `optimize-protocol` only. No third-party library, no other
  cl-stack system in the main system.
- Public interface of the protocol only: no `optimize-protocol::`, no
  `find-symbol`. If the protocol lacks something, stop and report it; do not
  work around it.
- Exact rational arithmetic in every decision. No float, no `exp`, no `sqrt`,
  no tolerance, no epsilon anywhere in `src/`.
- Every random choice is a draw from the run's `random-source`
  (`random-integer`, `random-fraction`), in the order the contract gives.
  `cl:random` and `*random-state*` are not used.
- No option that says "good enough": no tolerance, no gap, no target. A run is
  stopped by its caller (`:until`, a budget, a clock, `stop-run`).
- All state of a search is in the run. A backend object holds options only and
  serves any number of runs.
- One evaluator: `problem-objective-value`. One call per step by the backend.
  Moves through `propose-move` and `apply-move` only; no private move table.
- No sleeps, no threads, no clock of its own (`run-deadline-passed-p` is the
  protocol's).
- Conditions: `type-error` for options; everything else passes through from
  the protocol and from the caller's functions. No new condition class.
- Lisp source is read and edited through the `lisp-code` MCP only; one live
  image; see "Machine and tools".

## Which test file pins what

| File | Pins |
| --- | --- |
| `tests/support.lisp` | `run-tests` (the own suite, then the protocol's heuristic conformance suite on each strategy), the problems, scripted sources of moves, a counting objective. |
| `tests/backend.lisp` | Options, defaults, readers, the `type-error` rows, capabilities and their order, no default backend on load, what the protocol refuses on this backend by name. |
| `tests/steps.lisp` | A run is made without a step; the first step looks at the start; the start from a hint; one step is one evaluation; only news is reported; points are kept inside the bounds (rounding, clamping); a range without an integer; a problem without variables. |
| `tests/strategies.lisp` | Each strategy's rule on scripted moves, worked by hand; patience and kick; annealing's chance against the generator, to the number; the history table of late acceptance; options of another strategy; the knapsack and the two-valley line by seed, to the step. |
| `tests/constraints.lisp` | What a point breaks, summed over the rows, before its cost; the nearest point; a problem without a point; an infeasible hint; a problem without an objective. |
| `tests/moves.lisp` | The draw that picks the source; passing round the list; no move finishes the run and costs no step; built-in sources; bad sources and moves; the round trip by `:swap`. |
| `tests/objectives.lisp` | A formula that is not convex; a quadratic over reals; a black box that gives floats; maximising; a function of some of the variables. |
| `tests/anytime.lisp` | Resume is one longer advance; runs are independent; the seed names the run; `stop-run`; `:until`; `advance-until-accepted`; the clock; the budget with `store-value`; the unlimited run; `solve`; conditions of a black box; statistics. |
| `tests/bounds.lisp` | Answers judged against the exact optimum of `optimize-backend-simplex` as `:bound`: accepted, refused with the explanation's text, accepted after going on. |

## Counts in the contract commit

`asdf:test-system "optimize-backend-local-search/tests"` fails: 147 of 147 own
tests fail, and the heuristic conformance suite fails 80 of 80 on each of the
three strategies. Each fails on its own assertion or on a stub's error
(`… is not implemented in the contract commit`); none on a load or reader
error. On a correct implementation all 147 + 3 × 80 pass in about ten seconds.

## README

Replace the placeholder README with a real one, checked against the code by
running every example: what the backend is and is not (it proves nothing); how
to load and name it; each strategy with its options and a short example; an
anytime run stopped by acceptance criteria and resumed; a seeded run (the same
seed, the same run); an answer judged against an exact bound from
`optimize-backend-simplex`; statistics; capabilities; what is refused and how.

## Machine and tools

- The lane rules are binding: `C:\Users\egao1\.cache\cl-workspace\team-solve\optimize-op8-3d7b\lane-rules.md`. Read them before the first tool call.
- The ledger of this run is `C:\Users\egao1\.cache\cl-workspace\team-solve\optimize-op8-3d7b\backend\` (never committed). `contract-proof.md` there records how the tests were proven and what each wrong implementation fails.
- Source registry: set it as the lane rules say, with both checkouts as `:tree`
  (this one and `D:/work/cl-workspace/lane-optimize-protocol-optimize-op8-3d7b/`)
  and the store's own `optimize-protocol` left out, so that
  `(asdf:system-source-directory "optimize-protocol")` answers the protocol
  checkout. `optimize-backend-simplex` 0.3.0 and `rove` 0.15.1 come from the
  store. Once the protocol is published, drop the exclusion.
- The protocol checkout is read-only for this run.
