(in-package #:optimize-backend-local-search/tests)

;;; optimize-backend-local-search: rows are searched through, not walled off.
;;; A point is scored by what it breaks, the sum over the rows of the amount
;;; each is broken by, then by its objective. Only a point that breaks
;;; nothing is an incumbent; while there is none, the least-violating point
;;; so far is the nearest. A problem without a point ends as :BUDGET.

(defun slope-problem (watch)
  "need: x + y >= 6 over integers X and Y in [0, 10]; minimise x + 2y, a
black box watched by WATCH."
  (make-problem :variables '((x :kind :integer :lower 0 :upper 10)
                             (y :kind :integer :lower 0 :upper 10))
                :constraints '((:constraint need (>= (+ x y) 6)))
                :objective `(:minimize (:function ,(watched-objective
                                                    watch (lambda (x y) (+ x (* 2 y))))
                                                  (x y)))))

(deftest what-a-point-breaks-comes-before-its-objective
  (let* ((watch (make-watch '((:set x 4) (:set x 1) (:set y 3) (:set y 1) (:set x 10)
                              (:moves (:set x 6) (:set y 0)))))
         (trail '())
         (run (scripted-run watch (slope-problem watch)
                            :options '(:patience nil)
                            :on-improve (lambda (solution)
                                          (push (solution-objective solution) trail)))))
    ;; step 1: the start, (0 0), breaks need by 6. It is no answer: the
    ;; nearest point
    (ok (eq (reason-of run :budget 1) :budget))
    (ok (eq (solution-status (run-solution run)) :budget))
    (ok (equal (multiple-value-list (run-nearest run)) '(((x . 0) (y . 0)) (need))))
    ;; step 2: (4 0) breaks it by 2. Its objective, 4, is worse than 0: it
    ;; is taken all the same, and is the nearest
    (ok (eq (reason-of run :budget 1) :budget))
    (ok (equal (multiple-value-list (run-nearest run)) '(((x . 4) (y . 0)) (need))))
    ;; step 3: (1 0) breaks it by 5. Its objective, 1, is better: not taken
    (ok (eq (reason-of run :budget 1) :budget))
    (ok (equal (multiple-value-list (run-nearest run)) '(((x . 4) (y . 0)) (need))))
    (ok (equal (asked watch) '((0 0) (4 0))))
    (ok (null trail))
    (ok (eql (run-improvements run) 0))
    ;; step 4: (4 3) is a point: the incumbent, worth 10; no nearest any more
    (ok (eq (reason-of run :budget 1) :budget))
    (ok (equal (multiple-value-list (run-nearest run)) '(nil nil)))
    (ok (eql (objective-of run) 10))
    ;; then (4 1), worth 6 but short of need by 1: not taken; (10 3), a point
    ;; worth 16: worse; (6 0), a point worth 6
    (ok (eq (reason-of run :budget 100) :finished))
    (ok (equal (asked watch) '((0 0) (4 0) (4 0) (4 3) (4 3) (4 3) (6 0))))
    ;; the protocol evaluates the two incumbents; a point that is not one is
    ;; evaluated by the backend alone
    (ok (equal (seen watch)
               '((0 0) (4 0) (1 0) (4 3) (4 3) (4 1) (10 3) (6 0) (6 0))))
    (ok (equal (reverse trail) '(10 6)))
    (ok (equal (point (run-solution run)) '(6 0)))
    (ok (equal (statistics run) '(:steps 7 :accepted 3 :improvements 2 :restarts 0)))))

(defun walls-problem ()
  "a: x >= 5 and b: y >= 5 over integers in [0, 10], no objective."
  (make-problem :variables '((x :kind :integer :lower 0 :upper 10)
                             (y :kind :integer :lower 0 :upper 10))
                :constraints '((:constraint a (>= x 5))
                               (:constraint b (>= y 5)))))

(defun ledger-problem ()
  "e: 2x + y = 7 and u: 3x <= 6 over integers in [0, 10], no objective."
  (make-problem :variables '((x :kind :integer :lower 0 :upper 10)
                             (y :kind :integer :lower 0 :upper 10))
                :constraints '((:constraint e (= (+ (* 2 x) y) 7))
                               (:constraint u (<= (* 3 x) 6)))))

(deftest-parametrize what-is-broken-is-summed-over-the-rows
    ((problem from to taken)
     ;; a by 5, against a by 1 and b by 1: one row broken is not better than
     ;; two
     ((walls-problem) '(0 5) '(4 4) t)
     ;; a by 3, against a by 2 and b by 2: the worst row is not the measure
     ((walls-problem) '(2 5) '(3 3) nil)
     ;; 2 against 2: as good
     ((walls-problem) '(4 4) '(3 5) t)
     ;; e by |0 - 7| = 7, against e by |8 - 7| = 1 and u by 12 - 6 = 6: as
     ;; good; the amounts are the row's own, not scaled
     ((ledger-problem) '(0 0) '(4 0) t)
     ;; e by 1 and u by 3, against e by 3
     ((ledger-problem) '(3 0) '(2 0) t)
     ((ledger-problem) '(2 0) '(3 0) nil)
     ;; 7 against e by 3 and u by 9
     ((ledger-problem) '(0 0) '(5 0) nil)
     ;; an equality is broken from above as from below: e by 2 against e by 2
     ((ledger-problem) '(0 5) '(0 9) t)
     ((ledger-problem) '(0 5) '(0 10) nil))
  (let* ((watch (make-watch (list `(:moves (:set x ,(first to)) (:set y ,(second to))))))
         (run (scripted-run watch problem
                            :options '(:patience nil)
                            :hint `((x . ,(first from)) (y . ,(second from))))))
    (ok (eq (reason-of run :budget 10) :finished))
    ;; where it stood when it asked: at the start, then at the candidate or
    ;; still at the start
    (ok (equal (asked watch) (list from (if taken to from))))
    (ok (eq (solution-status (run-solution run)) :budget))))

(deftest a-problem-without-a-point-ends-as-budget
  ;; from 0 the search reaches 3 first, where lo is broken by 2; 4 and 5
  ;; break as much and are not nearer, so 3 stays the nearest
  (dolist (strategy (strategies))
    (dolist (seed '(0 1 2))
      (let ((run (make-run (conflict-problem) :backend (backend :strategy strategy) :seed seed)))
        (multiple-value-bind (solution reason) (advance run :budget 200)
          (ok (eq reason :budget))
          (ok (eq (solution-status solution) :budget))
          (ok (null (solution-values solution)))
          (ng (solution-proven-p solution)))
        (ok (eql (run-steps run) 200))
        (ok (eql (run-improvements run) 0))
        (ok (equal (multiple-value-list (run-nearest run)) '(((x . 3)) (lo))))))))

(deftest a-hint-that-is-no-point-is-searched-from
  ;; all four items weigh 8, over the cap of 5 by 3
  (dolist (strategy (strategies))
    (let ((run (make-run (knapsack-problem)
                         :backend (backend :strategy strategy)
                         :hint '((a . 1) (b . 1) (c . 1) (d . 1)))))
      (ok (eq (reason-of run :budget 1) :budget))
      (ok (eq (solution-status (run-solution run)) :budget))
      (ok (equal (multiple-value-list (run-nearest run))
                 '(((a . 1) (b . 1) (c . 1) (d . 1)) (cap))))
      (advance run :budget 100)
      (ok (eq (solution-status (run-solution run)) :feasible))
      (ok (problem-satisfied-p (knapsack-problem) (solution-values (run-solution run))))
      (ok (equal (multiple-value-list (run-nearest run)) '(nil nil))))))

(deftest without-an-objective-the-first-point-ends-the-run
  (let ((problem (make-problem :variables '((x :kind :integer :lower 0 :upper 9))
                               :constraints '((:constraint c (>= x 2))))))
    (dolist (strategy (strategies))
      (dolist (seed '(0 1 2))
        (let ((run (make-run problem :backend (backend :strategy strategy) :seed seed)))
          ;; 0 and 1 break c; 2 is the first point there is on the way
          (ok (eq (reason-of run :budget 200) :finished))
          (ok (equal (solution-values (run-solution run)) '((x . 2))))
          (ok (eql (run-improvements run) 1))
          (ok (<= 3 (run-steps run) 199))))))
  ;; a start that is a point: one step, and the next advance finds nothing
  ;; more to do
  (let ((run (make-run (make-problem :variables '((x :kind :integer :lower 0 :upper 9)))
                       :backend (backend))))
    (ok (eq (reason-of run :budget 1) :budget))
    (ok (eq (reason-of run :budget 1) :finished))
    (ok (eql (run-steps run) 1))
    (ok (equal (solution-values (run-solution run)) '((x . 0))))))
