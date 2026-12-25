(in-package #:optimize-backend-local-search)

;;; The score of a point: what it breaks, then its cost.
;;;
;;; Rules of this file.
;;; - A score is two exact rationals, compared in that order. No weights, no
;;;   count of rows, not the worst row: the plain sum over PROBLEM-ROWS (the
;;;   bound rows are among them) of the amount each row is broken by.
;;; - What a problem says does not change during a run, so it is read once: a
;;;   SCORER, made with the run, holds the rows with each variable as its place
;;;   in the declaration order, and the sense. Scoring a point then costs its
;;;   variables plus the terms of the rows.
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

(defun placed-rows (problem)
  "The rows of PROBLEM as ((relation right (place . coefficient) ...) ...): a
variable is its place, from 0, in the declaration order."
  (let ((places (make-hash-table :test 'eq)))
    (loop for variable in (problem-variables problem)
          for place from 0
          do (setf (gethash (variable-name variable) places) place))
    (loop for (nil relation terms right) in (problem-rows problem)
          collect (list* relation right
                         (loop for (name . coefficient) in terms
                               collect (cons (gethash name places) coefficient))))))

(defstruct (scorer (:constructor make-scorer
                                 (problem &aux (rows (placed-rows problem))
                                          (sense (problem-objective-terms problem))))
                   (:copier nil)
                   (:predicate nil))
  "What scoring a point needs of a problem, read once."
  (problem nil :read-only t)
  (rows '() :type list :read-only t)
  (sense nil :type (member :minimize :maximize nil) :read-only t))

(defun point-broken (scorer point)
  "The sum over the rows of the problem of SCORER of the amount POINT, in
declaration order, breaks each by."
  ;; The one piece of the protocol's logic the backend has of its own: the
  ;; protocol exports which rows a point breaks, not by how much. It goes when
  ;; optimize-protocol exports the amounts (optimize-protocol#27, item 4).
  (let ((numbers (map 'simple-vector #'cdr point)))
    (loop for (relation right . terms) in (scorer-rows scorer)
          for left = (loop for (place . coefficient) in terms
                           sum (* coefficient (svref numbers place)))
          sum (row-broken relation left right))))

(defun point-cost (scorer point)
  "The objective of the problem of SCORER at POINT as a number to make small:
negated under :MAXIMIZE, 0 without an objective. The one call of the
evaluator."
  (let ((value (problem-objective-value (scorer-problem scorer) point)))
    (cond ((null value) 0)
          ((eq (scorer-sense scorer) :maximize) (- value))
          (t value))))

(defun point-score (scorer point)
  "The score of POINT, which names every variable of the problem of SCORER in
declaration order. Looks at POINT: PROBLEM-OBJECTIVE-VALUE is called once,
also for a point that breaks a row."
  (make-score (point-broken scorer point) (point-cost scorer point)))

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
