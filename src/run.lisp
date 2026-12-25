(in-package #:optimize-backend-local-search)

;;; The run of a LOCAL-SEARCH-BACKEND: the whole state of one search.
;;;
;;; Rules of this file (the brief states each one exactly).
;;; - One step looks at one point: one call of PROBLEM-OBJECTIVE-VALUE. The
;;;   first step looks at the start.
;;; - Everything the search depends on is in the run, and the state is
;;;   complete before a point is reported: a run stopped after any step and
;;;   advanced again does what one longer advance does.
;;; - Every random choice is a draw from one RANDOM-SOURCE made from the seed
;;;   of the run. No CL:RANDOM.
;;; - Exact rationals in every decision: no float, no EXP, no tolerance.
;;; - A point is scored by what it breaks, then by its objective. Only a
;;;   point that breaks nothing goes to REPORT-INCUMBENT; while there is
;;;   none, the least-violating point goes to REPORT-NEAREST.
;;; - Evaluation through PROBLEM-OBJECTIVE-VALUE, moves through PROPOSE-MOVE
;;;   and APPLY-MOVE, rows through PROBLEM-ROWS: no private evaluator, no
;;;   private table of moves.
;;; - In RUN-ADVANCE, per step and in this order: the budget
;;;   (SIGNAL-BUDGET-EXCEEDED), the deadline (RUN-DEADLINE-PASSED-P), the step.
;;;
;;; CONTRACT COMMIT: stubs only. Each body signals; the lambda lists and the
;;; docstrings are final. The slots of LOCAL-SEARCH-RUN are the solver's.

(defclass local-search-run (anytime-run)
  ()
  (:documentation "A search of a LOCAL-SEARCH-BACKEND and all of its state."))

(defmethod backend-run ((backend local-search-backend) problem &key seed hint moves)
  "A fresh LOCAL-SEARCH-RUN of BACKEND for PROBLEM. It takes no step, draws
nothing and evaluates nothing. The options are those BACKEND has now."
  (declare (ignore problem seed hint moves))
  (not-implemented 'backend-run))

(defmethod run-advance ((run local-search-run) &key budget)
  "Continue the search of RUN: :FINISHED when no source of moves has a move
at the point the search is at, else :BUDGET."
  (declare (ignore budget))
  (not-implemented 'run-advance))

(defmethod run-steps ((run local-search-run))
  "The points RUN has looked at, over all its advances."
  (not-implemented 'run-steps))

(defun local-search-statistics (run)
  "(:steps n :accepted n :improvements n :restarts n) of RUN as it stands, a
fresh list: the steps taken (RUN-STEPS), the move steps after which the
search stood at the point it looked at, the incumbents it has had
(RUN-IMPROVEMENTS) and the restarts. RUN is a run MAKE-RUN made on a
LOCAL-SEARCH-BACKEND; anything else is a TYPE-ERROR."
  (declare (ignore run))
  (not-implemented 'local-search-statistics))
