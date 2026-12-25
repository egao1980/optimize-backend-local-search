(in-package #:optimize-backend-local-search/tests)

;;; optimize-backend-local-search: every objective the protocol evaluates.
;;; The backend has one evaluator, PROBLEM-OBJECTIVE-VALUE, so a formula that
;;; is not convex and a Lisp function are searched as a linear one is; values
;;; are exact rationals, a float of a function included.

(deftest a-formula-that-is-not-convex
  (let ((problem (hump-problem)))
    (ok (equal (problem-requirements problem) '(:linear :integer :quadratic :nonconvex)))
    ;; the exact backend is refused it
    (ok (signals (setf *sink* (solve problem :backend (simplex))) 'optimize-non-convex))
    ;; this one is not: from 0, a hill 5 wide to cross, the top at 10
    (dolist (seed '(0 1 2))
      (multiple-value-bind (trail reason run)
          (trail-of problem :backend (backend) :seed seed :budget 400)
        (declare (ignore reason))
        (ok (equal (first trail) '(1 . 0)))
        (ok (eql (objective-of run) 40))
        (ok (equal (solution-values (run-solution run)) '((x . 10))))
        (ok (eq (solution-status (run-solution run)) :feasible))))
    ;; it is crossed by restarts: without them the search stays at 0
    (dolist (options '((:patience nil) (:strategy :annealing) (:strategy :late-acceptance)))
      (ok (eql (objective-of (nth-value 2 (trail-of problem :backend (apply #'backend options)
                                                            :seed 0 :budget 400)))
               0)))))

(deftest a-quadratic-formula-over-reals
  ;; minimise (x - 1)^2 + (y + 1/2)^2, as a formula, over [-2, 2]: convex,
  ;; 0 at (1 -1/2), which the nudges reach exactly
  (let ((problem (make-problem
                  :variables '((x :lower -2 :upper 2) (y :lower -2 :upper 2))
                  :objective '(:minimize (+ (* x x) (* -2 x) (* y y) y 5/4)))))
    (dolist (strategy (strategies))
      (let ((run (make-run problem :backend (backend :strategy strategy) :seed 1)))
        (multiple-value-bind (solution reason)
            (advance run :budget 5000
                         :until (acceptance-test :facts '((:at-most :objective 0 1/1000))))
          (ok (eq reason :accepted))
          (ok (<= 0 (solution-objective solution) 1/1000))
          (ok (every #'rationalp (point solution))))))))

(deftest a-black-box-that-gives-floats
  ;; the protocol reads a float as the rational it is: the same search as on
  ;; the integers
  (dolist (options '((:patience 10) (:strategy :annealing) (:strategy :late-acceptance)))
    (dolist (seed '(0 1))
      (multiple-value-bind (floats reason run)
          (trail-of (line-problem (lambda (x) (float (line-cost x) 1d0)))
                    :backend (apply #'backend options) :seed seed
                    :hint '((x . 0)) :budget 300)
        (declare (ignore reason))
        (ok (equal floats
                   (trail-of (line-problem) :backend (apply #'backend options) :seed seed
                                            :hint '((x . 0)) :budget 300)))
        (ok (every #'rationalp (mapcar #'cdr floats)))
        (ok (rationalp (objective-of run)))))))

(deftest maximising-is-minimising-the-negative
  (dolist (strategy (strategies))
    (dolist (seed '(0 1))
      (let ((up (trail-of (make-problem
                           :variables '((x :kind :integer :lower 0 :upper 10))
                           :objective `(:maximize (:function ,(lambda (x) (- (line-cost x)))
                                                             (x))))
                          :backend (backend :strategy strategy :patience 10) :seed seed
                          :hint '((x . 0)) :budget 300))
            (down (trail-of (line-problem)
                            :backend (backend :strategy strategy :patience 10) :seed seed
                            :hint '((x . 0)) :budget 300)))
        (ok (equal up (loop for (steps . objective) in down
                            collect (cons steps (- objective)))))))))

(deftest a-black-box-of-some-of-the-variables
  ;; the function is of Y alone; X is searched all the same
  (let* ((calls '())
         (problem (make-problem
                   :variables '((x :kind :integer :lower 0 :upper 5)
                                (y :kind :integer :lower 0 :upper 5))
                   :constraints '((:constraint c (>= (+ x y) 4)))
                   :objective `(:minimize (:function ,(lambda (y) (push y calls) (* y y))
                                                     (y)))))
         (run (make-run problem :backend (backend) :seed 0)))
    (advance run :budget 200)
    (ok (eql (objective-of run) 0))
    (ok (eql (solution-value (run-solution run) 'y) 0))
    (ok (<= 4 (solution-value (run-solution run) 'x) 5))
    ;; one call a step, and one more for each incumbent
    (ok (eql (length calls) (+ 200 (run-improvements run))))))
