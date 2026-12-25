(in-package #:optimize-backend-local-search)

;;; The backend object: a strategy and its options. It holds no search: every
;;; run has its own state (src/run.lisp), so one backend serves any number of
;;; runs.
;;;
;;; Rules of this file.
;;; - Options are read when the backend is made, by MAKE-LOCAL-SEARCH-BACKEND
;;;   and by MAKE-INSTANCE alike: a value outside its type is a TYPE-ERROR
;;;   there, never later in a run. The check is CHECK-TYPE on the initargs, in
;;;   SHARED-INITIALIZE before any is stored, so REINITIALIZE-INSTANCE is
;;;   checked too and a refused one leaves the backend as it was.
;;; - An option is kept as given and read back by its reader.
;;; - No float is an option: the temperature is a rational.
;;; - There is no tolerance, gap or "good enough" option. That is the caller's
;;;   acceptance criteria (optimize-protocol/acceptance).
;;; - Loading this system does not set *OPTIMIZE-BACKEND*.

(deftype strategy ()
  "The name of a strategy of the backend."
  '(member :hill-climbing :annealing :late-acceptance))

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

(defun checked-option (key value)
  "VALUE, or what STORE-VALUE gives in its place, when it is of the type of the
option KEY, else a TYPE-ERROR. The value of another initarg is passed as it
is."
  (case key
    (:strategy
     (check-type value strategy "a strategy (:STRATEGY)"))
    (:patience
     (check-type value (or null (integer 1)) "a positive integer or NIL (:PATIENCE)"))
    (:kick
     (check-type value (integer 1) "a positive integer (:KICK)"))
    (:temperature
     (check-type value (rational (0)) "a positive rational (:TEMPERATURE)"))
    (:half-life
     (check-type value (integer 1) "a positive integer (:HALF-LIFE)"))
    (:history
     (check-type value (integer 1) "a positive integer (:HISTORY)")))
  value)

(defmethod shared-initialize :around ((backend local-search-backend) slot-names
                                      &rest initargs)
  "Read the options before any is stored: a value outside its type is a
TYPE-ERROR, and BACKEND is as it was."
  (apply #'call-next-method backend slot-names
         (loop for (key value) on initargs by #'cddr
               collect key
               collect (checked-option key value))))

(defun make-local-search-backend (&key (strategy :hill-climbing) (patience 50) (kick 4)
                                    (temperature 1) (half-life 100) (history 20))
  "A fresh LOCAL-SEARCH-BACKEND: (make-instance 'local-search-backend ...)
with the same keys and defaults. STRATEGY is :HILL-CLIMBING, :ANNEALING or
:LATE-ACCEPTANCE; PATIENCE a positive integer or NIL; KICK, HALF-LIFE and
HISTORY positive integers; TEMPERATURE a positive rational (a float is
refused). Anything else is a TYPE-ERROR. An option of another strategy than
STRATEGY is kept and has no effect."
  (make-instance 'local-search-backend
                 :strategy strategy :patience patience :kick kick
                 :temperature temperature :half-life half-life :history history))

(defmethod backend-capabilities ((backend local-search-backend))
  "(:linear :integer :quadratic :nonconvex :black-box :anytime :moves
:heuristic), a fresh list, the same for every strategy."
  (list :linear :integer :quadratic :nonconvex :black-box :anytime :moves
        :heuristic))
