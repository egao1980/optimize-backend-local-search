(in-package #:optimize-backend-local-search)

;;; The run of a LOCAL-SEARCH-BACKEND: the whole state of one search.
;;;
;;; Rules of this file (the brief states each one exactly).
;;; - One step looks at one point: one call of PROBLEM-OBJECTIVE-VALUE
;;;   (POINT-SCORE). The first step looks at the start. A restart is one
;;;   step however long its kick. A source without a move costs no step.
;;; - Everything the search depends on is in the run, the options of its
;;;   backend included (copied when the run is made), and the state is
;;;   complete before a point is reported: a run stopped after any step and
;;;   advanced again does what one longer advance does.
;;; - A step decides, commits, reports, in that order (TAKE-STEP). Deciding
;;;   writes no slot; it only draws from the run's generator, which is one
;;;   object for the whole run. Committing is one block of assignments that
;;;   calls nothing of the caller's. Only then is the protocol told.
;;; - The run and the protocol agree on what was reported: a report the
;;;   protocol did not record because a condition left it was none
;;;   (REPORT-NEWS). The step stays committed.
;;; - Every random choice is a draw from one RANDOM-SOURCE made from the seed
;;;   of the run. No CL:RANDOM.
;;; - Exact rationals in every decision: no float, no EXP, no tolerance.
;;; - A point is scored by what it breaks, then by its objective. Only a
;;;   point that breaks nothing goes to REPORT-INCUMBENT; while there is
;;;   none, the least-violating point goes to REPORT-NEAREST. Only news is
;;;   reported: strictly better, or strictly nearer.
;;; - Objectives through PROBLEM-OBJECTIVE-VALUE, moves through PROPOSE-MOVE
;;;   and APPLY-MOVE, rows from PROBLEM-ROWS (read once, src/score.lisp): no
;;;   private table of moves.
;;; - In RUN-ADVANCE, per step and in this order: the budget
;;;   (SIGNAL-BUDGET-EXCEEDED), the deadline (RUN-DEADLINE-PASSED-P), the step.
;;; - :IMPROVEMENTS is the protocol's count (RUN-IMPROVEMENTS), not one kept
;;;   here.

(defclass local-search-run (anytime-run)
  (;; What the run was made with: never written after BACKEND-RUN.
   (strategy :initarg :strategy :reader search-strategy :type strategy)
   (patience :initarg :patience :reader search-patience)
   (kick :initarg :kick :reader search-kick)
   (temperature :initarg :temperature :reader search-temperature)
   (half-life :initarg :half-life :reader search-half-life)
   (sources :initarg :sources :reader search-sources :type simple-vector
            :documentation "The sources of moves, in the order given.")
   (scorer :initarg :scorer :reader search-scorer :type scorer
           :documentation "The rows and the sense of the problem, read once.")
   (start :initarg :start :reader search-start
          :documentation "The point the first step looks at.")
   ;; Where the search stands: written by the commit of a step only.
   (generator :initarg :random :reader search-random
              :documentation "The one generator of the run, made from its seed:
the same object for the whole run, which every source of moves is given. Only
deciding a step draws from it.")
   (current :initform nil :accessor search-current
            :documentation "The point the search stands at.")
   (score :initform nil :accessor search-score
          :documentation "The score of CURRENT; NIL before the first step.")
   (steps :initform 0 :accessor search-steps :type (integer 0)
          :documentation "The points looked at.")
   (move-steps :initform 0 :accessor search-move-steps :type (integer 0)
               :documentation "The move steps taken: the K of the strategies.")
   (accepted :initform 0 :accessor search-accepted :type (integer 0)
             :documentation "The move steps after which the search stood at
the candidate.")
   (restarts :initform 0 :accessor search-restarts :type (integer 0))
   (idle :initform 0 :accessor search-idle :type (integer 0)
         :documentation "The move steps in a row that took nothing better.")
   (history :initarg :history :accessor search-history
            :documentation "Late acceptance: the length of the history until
the first step, then a simple vector of that many scores. NIL for another
strategy.")
   ;; What was reported: written by REPORT-NEWS only, before it reports,
   ;; and put back when the report is left before the protocol recorded it.
   (best-cost :initform nil :accessor search-best-cost
              :documentation "The cost of the last point reported as an
incumbent; NIL while there is none.")
   (least-broken :initform nil :accessor search-least-broken
                 :documentation "What the last point reported as the nearest
breaks; NIL while none was."))
  (:documentation "A search of a LOCAL-SEARCH-BACKEND and all of its state."))

(defmethod backend-run ((backend local-search-backend) problem &key seed hint moves)
  "A fresh LOCAL-SEARCH-RUN of BACKEND for PROBLEM. It takes no step, draws
nothing and evaluates nothing. The options are those BACKEND has now."
  (let ((strategy (local-search-strategy backend)))
    (make-instance 'local-search-run
                   :strategy strategy
                   :patience (local-search-patience backend)
                   :kick (local-search-kick backend)
                   :temperature (local-search-temperature backend)
                   :half-life (local-search-half-life backend)
                   :history (when (eq strategy :late-acceptance)
                              (local-search-history backend))
                   :sources (coerce moves 'simple-vector)
                   :scorer (make-scorer problem)
                   :start (start-point problem hint)
                   :random (make-random-source seed))))

;;; A step: decide, commit, report.

(defun next-point (run problem random)
  "The point the next step of RUN looks at: (values kind point found-p). KIND
is :START, :RESTART or :MOVE; FOUND-P is NIL when no source of moves had a
move. Draws from RANDOM, evaluates nothing, writes nothing."
  (flet ((walk-from-here (moves)
           (walk (search-sources run) problem (search-current run) moves random)))
    (cond ((null (search-score run))
           (values :start (search-start run) t))
          ((restart-due-p (search-strategy run) (search-patience run) (search-idle run))
           (multiple-value-bind (point found-p) (walk-from-here (search-kick run))
             (values :restart point found-p)))
          (t
           (multiple-value-bind (point found-p) (walk-from-here 1)
             (values :move point found-p))))))

(defun candidate-taken-p (run candidate random)
  "True when the search of RUN moves to a point whose score is CANDIDATE, at
this move step. Annealing draws one fraction from RANDOM for a worse one."
  (let ((standing (search-score run))
        (k (search-move-steps run)))
    (or (not (score< standing candidate))
        (ecase (search-strategy run)
          (:hill-climbing nil)
          (:annealing
           (annealing-takes-p (score-worse-by candidate standing)
                              (annealing-temperature (search-temperature run)
                                                     (search-half-life run)
                                                     k)
                              random))
          (:late-acceptance
           (late-acceptance-takes-p candidate (search-history run) k))))))

(defun commit-step (run kind point score taken-p)
  "Write the state of RUN as the step of KIND that looked at POINT, whose
score is SCORE, leaves it. Calls nothing that can signal."
  (incf (search-steps run))
  (ecase kind
    (:start
     (setf (search-current run) point
           (search-score run) score
           (search-idle run) 0)
     (when (search-history run)
       (setf (search-history run)
             (make-array (search-history run) :initial-element score))))
    (:restart
     (setf (search-current run) point
           (search-score run) score
           (search-idle run) 0)
     (incf (search-restarts run)))
    (:move
     ;; As good counts as nothing better: against the score stood at before.
     (if (score< score (search-score run))
         (setf (search-idle run) 0)
         (incf (search-idle run)))
     (when taken-p
       (setf (search-current run) point
             (search-score run) score)
       (incf (search-accepted run)))
     ;; The slot gets the score of where the search stands now.
     (let ((history (search-history run)))
       (when history
         (setf (svref history (history-slot history (search-move-steps run)))
               (search-score run))))
     (incf (search-move-steps run)))))

(defun report-news (run point score)
  "Tell the protocol of POINT, just looked at, when it is news: an incumbent
when it breaks nothing and costs less than every one before; else, while
there is no incumbent, the nearest when it breaks less than every one before.
True when the protocol says to stop now. A report that is left before the
protocol recorded POINT (its evaluation of the objective signalled) was none."
  (let ((broken (score-broken score))
        (cost (score-cost score))
        (best (search-best-cost run))
        (least (search-least-broken run))
        (improvements (run-improvements run))
        (returned-p nil))
    (unwind-protect
         (multiple-value-prog1
             (cond ((zerop broken)
                    (when (or (null best) (< cost best))
                      (setf (search-best-cost run) cost)
                      (report-incumbent run point)))
                   ((and (null best) (or (null least) (< broken least)))
                    (setf (search-least-broken run) broken)
                    (report-nearest run point)
                    nil))
           (setf returned-p t))
      ;; An observer that leaves does so after the protocol counted the point.
      (unless (or returned-p (> (run-improvements run) improvements))
        (setf (search-best-cost run) best
              (search-least-broken run) least)))))

(defun take-step (run)
  "One step of RUN: :FINISHED when there is nothing more to do (that was no
step), :STOP when the point was reported and the protocol says to stop, else
:STEP."
  (let ((problem (run-problem run))
        (random (search-random run))
        (scorer (search-scorer run)))
    (if (and (search-best-cost run) (null (scorer-sense scorer)))
        :finished
        (multiple-value-bind (kind point found-p) (next-point run problem random)
          (if (not found-p)
              :finished
              (let* ((score (point-score scorer point))
                     (taken-p (or (not (eq kind :move))
                                  (candidate-taken-p run score random))))
                (commit-step run kind point score taken-p)
                (if (report-news run point score) :stop :step)))))))

(defmethod run-advance ((run local-search-run) &key budget)
  "Continue the search of RUN: :FINISHED when no source of moves has a move
at the point the search is at, else :BUDGET."
  (let ((allowed budget)
        (taken 0))
    (loop
      (when (and allowed (>= taken allowed))
        (let ((more (signal-budget-exceeded budget)))
          (if more
              (incf allowed more)
              (return :budget))))
      (when (run-deadline-passed-p run)
        (return :budget))
      (ecase (take-step run)
        (:finished (return :finished))
        (:stop (return :budget))
        (:step (incf taken))))))

(defmethod run-steps ((run local-search-run))
  "The points RUN has looked at, over all its advances."
  (search-steps run))

(defun local-search-statistics (run)
  "(:steps n :accepted n :improvements n :restarts n) of RUN as it stands, a
fresh list: the steps taken (RUN-STEPS), the move steps after which the
search stood at the point it looked at, the incumbents it has had
(RUN-IMPROVEMENTS) and the restarts. RUN is a run MAKE-RUN made on a
LOCAL-SEARCH-BACKEND; anything else is a TYPE-ERROR."
  (check-type run local-search-run)
  (list :steps (search-steps run)
        :accepted (search-accepted run)
        :improvements (run-improvements run)
        :restarts (search-restarts run)))
