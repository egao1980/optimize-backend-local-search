(in-package #:optimize-backend-local-search)

;;; The backend object: a strategy and its options. It holds no search: every
;;; run has its own state (src/run.lisp), so one backend serves any number of
;;; runs.
;;;
;;; Rules of this file.
;;; - Options are read when the backend is made, by MAKE-LOCAL-SEARCH-BACKEND
;;;   and by MAKE-INSTANCE alike: a value outside its type is a TYPE-ERROR
;;;   there, never later in a run.
;;; - No float is an option: the temperature is a rational.
;;; - There is no tolerance, gap or "good enough" option. That is the caller's
;;;   acceptance criteria (optimize-protocol/acceptance).
;;; - Loading this system does not set *OPTIMIZE-BACKEND*.
;;;
;;; CONTRACT COMMIT: stubs only. Each body signals; the lambda lists, the
;;; slots and the docstrings are final.

(defun not-implemented (name)
  "Signal the error of a stub of the contract commit."
  (error "~S is not implemented in the contract commit" name))

(defclass local-search-backend ()
  ((strategy :initarg :strategy :initform :hill-climbing
             :reader local-search-strategy
             :documentation ":HILL-CLIMBING, :ANNEALING or :LATE-ACCEPTANCE.")
   (patience :initarg :patience :initform 50
             :reader local-search-patience
             :documentation "Hill climbing: the move steps in a row that made the
current point no better after which the next step is a restart; a positive
integer, or NIL for no restarts.")
   (kick :initarg :kick :initform 4
         :reader local-search-kick
         :documentation "Hill climbing: the moves of a restart, a positive integer.")
   (temperature :initarg :temperature :initform 1
                :reader local-search-temperature
                :documentation "Annealing: the temperature of the first move step,
a positive rational, in the units of the objective.")
   (half-life :initarg :half-life :initform 100
              :reader local-search-half-life
              :documentation "Annealing: the move steps after which the
temperature is half the first, a positive integer.")
   (history :initarg :history :initform 20
            :reader local-search-history
            :documentation "Late acceptance: the length of the history, a
positive integer."))
  (:documentation "A heuristic backend of optimize-protocol: local search as
seeded anytime runs. Its answers are :FEASIBLE or :BUDGET, never a proof."))

(defun make-local-search-backend (&key (strategy :hill-climbing) (patience 50) (kick 4)
                                       (temperature 1) (half-life 100) (history 20))
  "A fresh LOCAL-SEARCH-BACKEND: (make-instance 'local-search-backend ...)
with the same keys and defaults. STRATEGY is :HILL-CLIMBING, :ANNEALING or
:LATE-ACCEPTANCE; PATIENCE a positive integer or NIL; KICK, HALF-LIFE and
HISTORY positive integers; TEMPERATURE a positive rational (a float is
refused). Anything else is a TYPE-ERROR. An option of another strategy than
STRATEGY is kept and has no effect."
  (declare (ignore strategy patience kick temperature half-life history))
  (not-implemented 'make-local-search-backend))

(defmethod backend-capabilities ((backend local-search-backend))
  "(:linear :integer :quadratic :nonconvex :black-box :anytime :moves
:heuristic), a fresh list, the same for every strategy."
  (not-implemented 'backend-capabilities))
