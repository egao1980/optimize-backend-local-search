(in-package #:optimize-backend-local-search)

;;; The score of a point: what it breaks, then its cost.
;;;
;;; Rules of this file.
;;; - A score is two exact rationals, compared in that order. No weights, no
;;;   count of rows, not the worst row: the plain sum over PROBLEM-ROWS (the
;;;   bound rows are among them) of the amount each row is broken by.
;;; - POINT-SCORE is the one place the backend evaluates an objective, and it
;;;   calls PROBLEM-OBJECTIVE-VALUE exactly once: scoring a point is looking
;;;   at it, which is a step.
;;; - Scores are immutable, so the history of late acceptance shares them.
;;; - No float, no tolerance: a float of a black box is already its exact
;;;   rational when PROBLEM-OBJECTIVE-VALUE returns it.

(defstruct (score (:constructor make-score (broken cost))
                  (:copier nil))
  "What a point breaks and what it costs: the less, in that order, the better."
  (broken 0 :type rational :read-only t)
  (cost 0 :type rational :read-only t))

(defun row-broken (relation left right)
  "By how much a row LEFT RELATION RIGHT is broken: 0 when it holds."
  (ecase relation
    (<= (max 0 (- left right)))
    (>= (max 0 (- right left)))
    (= (abs (- left right)))))

(defun point-broken (problem point)
  "The sum over the rows of PROBLEM of the amount POINT breaks each by."
  (loop for (nil relation terms right) in (problem-rows problem)
        for left = (loop for (name . coefficient) in terms
                         sum (* coefficient (cdr (assoc name point))))
        sum (row-broken relation left right)))

(defun point-cost (problem point)
  "The objective of PROBLEM at POINT as a number to make small: negated under
:MAXIMIZE, 0 without an objective. The one call of the evaluator."
  (let ((value (problem-objective-value problem point)))
    (cond ((null value) 0)
          ((eq (problem-objective-terms problem) :maximize) (- value))
          (t value))))

(defun point-score (problem point)
  "The score of POINT, which names every variable of PROBLEM. Looks at POINT:
PROBLEM-OBJECTIVE-VALUE is called once, also for a point that breaks a row."
  (make-score (point-broken problem point) (point-cost problem point)))

(defun score< (a b)
  "True when the score A is better than the score B."
  (or (< (score-broken a) (score-broken b))
      (and (= (score-broken a) (score-broken b))
           (< (score-cost a) (score-cost b)))))

(defun score-worse-by (new old)
  "By how much NEW is worse than OLD: the difference of what they break when
that differs, else the difference of their costs."
  (if (/= (score-broken new) (score-broken old))
      (- (score-broken new) (score-broken old))
      (- (score-cost new) (score-cost old))))
