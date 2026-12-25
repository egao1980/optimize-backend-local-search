(in-package #:optimize-backend-local-search)

;;; The rules of the three strategies, as functions of scores and options.
;;;
;;; Rules of this file.
;;; - Every strategy takes a candidate that is not worse than the point the
;;;   search stands at (CANDIDATE-TAKEN-P decides that before it asks a rule
;;;   here); the rules say what else is taken. K counts the move steps of the
;;;   run from 0.
;;; - Hill climbing: a worse candidate never. A restart is due when the
;;;   patience is not NIL and the move steps in a row that took nothing
;;;   better have reached it.
;;; - Annealing: T = temperature * half-life / (half-life + k). For a
;;;   candidate worse by D one RANDOM-FRACTION U is drawn, after the candidate
;;;   was looked at, and it is taken exactly when U * (T + D) < T. This is the
;;;   only draw of a strategy, and nothing is drawn for a candidate that is
;;;   not worse.
;;; - Late acceptance: the slot of move step K is K mod the length of the
;;;   history; a worse candidate is taken when its score is not greater than
;;;   the slot's.
;;; - Exact rationals only: no float, no EXP, no tolerance.
;;; - Nothing here writes a run: the functions decide, the step commits.

(defun restart-due-p (strategy patience idle)
  "True when the next step of a search is a restart: hill climbing whose
PATIENCE, when it has one, IDLE has reached."
  (and (eq strategy :hill-climbing)
       patience
       (>= idle patience)))

(defun annealing-temperature (temperature half-life k)
  "The temperature of move step K: TEMPERATURE at 0, half of it at HALF-LIFE."
  (/ (* temperature half-life) (+ half-life k)))

(defun annealing-takes-p (worse-by temperature random)
  "Draw one fraction from RANDOM: true with the chance
TEMPERATURE / (TEMPERATURE + WORSE-BY), decided in rationals."
  (let ((u (random-fraction random)))
    (< (* u (+ temperature worse-by)) temperature)))

(defun history-slot (history k)
  "The index in the simple vector HISTORY that move step K reads and writes."
  (mod k (length history)))

(defun late-acceptance-takes-p (candidate history k)
  "True when the score CANDIDATE is not greater than the one HISTORY has for
move step K."
  (not (score< (svref history (history-slot history k)) candidate)))
