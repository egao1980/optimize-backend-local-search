(in-package #:optimize-backend-local-search/tests)

;;; optimize-backend-local-search: the laws of a run on this backend. The
;;; whole state of a search is in its run, and every random choice comes from
;;; its seed: stopping and going on changes nothing, and the same seed gives
;;; the same run. Then the ends of an advance (a budget, a clock, UNTIL,
;;; STOP-RUN), the conditions, and the statistics.

(defun cases ()
  "((name problem . keys) ...): problems of every kind the backend takes,
with the keys of MAKE-RUN each needs."
  (list (list :knapsack (knapsack-problem))
        (list :cargo (cargo-problem))
        (list :roster (roster-problem))
        (list :line (line-problem) :hint '((x . 0)))
        (list :dunes (dunes-problem))
        (list :hump (hump-problem))
        (list :tour (tour-problem) :moves '(:swap)
              :hint '((p1 . 1) (p2 . 2) (p3 . 3) (p4 . 4) (p5 . 5) (p6 . 6)))
        (list :conflict (conflict-problem))))

(defun shown (problem budgets &rest keys)
  "Everything a run of PROBLEM shows from outside after one advance per
budget of BUDGETS."
  (multiple-value-bind (trail reasons run) (apply #'trail-in problem budgets keys)
    (list trail
          (first (last reasons))
          (statistics run)
          (solution-status (run-solution run))
          (solution-values (run-solution run))
          (multiple-value-list (run-nearest run)))))

;;; Stopping and going on

(deftest going-on-is-one-longer-advance
  ;; a small patience, so that restarts fall inside the 150 steps
  (dolist (options '((:strategy :hill-climbing :patience 7)
                     (:strategy :annealing)
                     (:strategy :late-acceptance)))
    (loop for (name problem . keys) in (cases)
          do (dolist (seed '(0 3))
               (let ((whole (apply #'shown problem '(150)
                                   :backend (apply #'backend options) :seed seed keys)))
                 (dolist (budgets '((1 149) (0 2 0 148) (75 75) (1 1 1 1 1 1 1 143)
                                    (149 1) (10 20 30 40 50)))
                   (ok (equal (apply #'shown problem budgets
                                     :backend (apply #'backend options) :seed seed keys)
                              whole)
                       (format nil "~(~S~) ~(~S~), seed ~D, ~S"
                               (getf options :strategy) name seed budgets))))))))

(deftest a-backend-serves-any-number-of-runs
  ;; nothing of a search is in the backend: two runs advanced in turns are
  ;; two runs advanced alone
  (dolist (strategy (strategies))
    (let* ((backend (backend :strategy strategy :patience 7))
           (problem (cargo-problem))
           (alone-one (shown problem '(120) :backend backend :seed 1))
           (alone-two (shown problem '(120) :backend backend :seed 2))
           (one (make-run problem :backend backend :seed 1))
           (two (make-run problem :backend backend :seed 2)))
      (dotimes (turn 12)
        (advance one :budget 10)
        (advance two :budget 10))
      (ok (equal (statistics one) (third alone-one)))
      (ok (equal (statistics two) (third alone-two)))
      (ok (equal (solution-values (run-solution one)) (fifth alone-one)))
      (ok (equal (solution-values (run-solution two)) (fifth alone-two))))))

;;; Seeds

(deftest the-seed-names-the-run
  (dolist (strategy (strategies))
    (let ((trails (loop for seed from 0 to 5
                        collect (shown (cargo-problem) '(200)
                                       :backend (backend :strategy strategy) :seed seed))))
      ;; the same seed, the same run
      (loop for seed from 0 to 5
            for trail in trails
            do (ok (equal (shown (cargo-problem) '(200)
                                 :backend (backend :strategy strategy) :seed seed)
                          trail)))
      ;; another seed, another run: the six are six
      (ok (eql (length (remove-duplicates trails :test #'equal)) 6))
      ;; no seed is the seed 0
      (ok (equal (shown (cargo-problem) '(200) :backend (backend :strategy strategy))
                 (first trails))))))

;;; The ends of an advance

(deftest stop-run-stops-and-the-run-goes-on
  (dolist (strategy (strategies))
    (let* ((whole (shown (cargo-problem) '(300) :backend (backend :strategy strategy) :seed 4))
           (trail '())
           (run nil))
      (setf run (make-run (cargo-problem)
                          :backend (backend :strategy strategy) :seed 4
                          :on-improve (lambda (solution)
                                        (push (cons (run-steps run)
                                                    (solution-objective solution))
                                              trail)
                                        ;; stop at every incumbent worth 20 or more
                                        (when (>= (solution-objective solution) 20)
                                          (stop-run)))))
      (let ((reasons (loop while (< (run-steps run) 300)
                           collect (reason-of run :budget (- 300 (run-steps run))))))
        (ok (member :stopped reasons))
        (ok (eq (first (last reasons)) :budget))
        ;; stopped after any step and gone on: the run of one advance
        (ok (equal (reverse trail) (first whole)))
        (ok (equal (statistics run) (third whole)))))))

(deftest until-stops-at-the-first-answer-that-will-do
  ;; DUNES is 0 at its two bottoms; a purpose of 1/100 is met on the way
  (dolist (strategy (strategies))
    (dolist (seed '(0 1 2))
      (let* ((run (make-run (dunes-problem) :backend (backend :strategy strategy) :seed seed))
             (near (acceptance-test :facts '((:at-most :objective 0 1/100)))))
        (multiple-value-bind (solution reason) (advance run :budget 5000 :until near)
          (ok (eq reason :accepted))
          (ok (eq (solution-status solution) :feasible))
          (ok (<= 0 (solution-objective solution) 1/100))
          (ok (rationalp (solution-objective solution)))
          ;; the objective is the function at the answer
          (ok (eql (solution-objective solution)
                   (apply #'dunes (point solution))))
          (ok (< (run-steps run) 5000)))
        ;; it stopped at the first such incumbent: the one before would not do
        (let ((steps (run-steps run)))
          (ok (eq (reason-of run :budget 5000 :until near) :accepted))
          (ok (eql (run-steps run) steps)))))))

(deftest-parametrize a-stricter-purpose-is-met-by-going-on
    ((strategy)
     (:hill-climbing) (:late-acceptance))
  (dolist (seed '(0 1 2))
    (let ((run (make-run (dunes-problem) :backend (backend :strategy strategy) :seed seed)))
      (advance run :budget 5000 :until (acceptance-test :facts '((:at-most :objective 0 1/100))))
      (let ((before (run-steps run)))
        (multiple-value-bind (solution reason)
            (advance run :budget 5000
                         :until (acceptance-test :facts '((:at-most :objective 0 0))))
          (ok (eq reason :accepted))
          (ok (eql (solution-objective solution) 0))
          (ok (member (point solution) '((1 1/2) (-1 1/2)) :test #'equal))
          (ok (< before (run-steps run))))))))

(deftest advance-until-accepted-on-a-black-box
  (let ((run (make-run (dunes-problem) :backend (backend) :seed 1)))
    (multiple-value-bind (solution judgement reason)
        (advance-until-accepted run :facts '((:at-most :objective 0 1/100)) :budget 5000)
      (ok (eq reason :accepted))
      (ok (judgement-accepted-p judgement))
      (ok (<= (solution-objective solution) 1/100)))
    ;; a purpose nothing can meet: the budget ends it, and the judgement
    ;; says what was missing
    (multiple-value-bind (solution judgement reason)
        (advance-until-accepted run :facts '((:at-most :objective 0 -1)) :budget 300)
      (ok (eq reason :budget))
      (ok (eq (solution-status solution) :feasible))
      (ng (judgement-accepted-p judgement))
      (ok (search "(:at-most :objective 0 -1)" (judgement-explanation judgement))))))

(deftest the-clock-ends-an-advance
  ;; a clock that ticks once a reading: read at the start (1), then before
  ;; each step (2, 3, 4): with a timeout of 3 the third reading, 4, is the
  ;; deadline, after two steps
  (dolist (strategy (strategies))
    (let* ((ticks 0)
           (*run-clock* (lambda () (incf ticks)))
           (run (make-run (knapsack-problem) :backend (backend :strategy strategy) :seed 2)))
      (ok (eq (reason-of run :timeout 3) :timeout))
      (ok (eql (run-steps run) 2))
      (ok (eql ticks 4))
      ;; a timeout of 0: no step, and the clock is not read
      (ok (eq (reason-of run :timeout 0) :timeout))
      (ok (eql (run-steps run) 2))
      (ok (eql ticks 4))
      ;; the budget comes before the clock in a step: a budget of 1 and time
      ;; to spare is one step and two readings
      (ok (eq (reason-of run :budget 1 :timeout 100) :budget))
      (ok (eql (run-steps run) 3))
      (ok (eql ticks 6))
      ;; the run went on where it was
      (advance run :budget 57)
      (ok (equal (statistics run)
                 (statistics (nth-value 2 (trail-of (knapsack-problem)
                                                    :backend (backend :strategy strategy)
                                                    :seed 2 :budget 60))))))))

(deftest the-budget-is-the-steps-and-store-value-extends-it
  (dolist (strategy (strategies))
    (let* ((run (make-run (cargo-problem) :backend (backend :strategy strategy)))
           (asked '())
           (reason (handler-bind ((optimize-budget-exceeded
                                    (lambda (condition)
                                      (push (optimize-budget-exceeded-budget condition) asked)
                                      (when (null (rest asked))
                                        (store-value 5 condition)))))
                     (reason-of run :budget 4))))
      (ok (eq reason :budget))
      ;; asked at the 5th step and, after the 5 more, at the 10th: each
      ;; time with the budget of the advance
      (ok (equal asked '(4 4)))
      (ok (eql (run-steps run) 9))
      (ok (eql (getf (statistics run) :steps) 9)))))

(deftest an-advance-without-an-end-is-refused
  (let ((run (make-run (knapsack-problem) :backend (backend))))
    (ok (signals (setf *sink* (advance run)) 'optimize-unlimited-run))
    (ok (eql (run-steps run) 0))
    ;; STORE-VALUE gives it a budget
    (let* ((named nil)
           (reason (handler-bind ((optimize-unlimited-run
                                    (lambda (condition)
                                      (setf named (optimize-unlimited-run-run condition))
                                      (store-value 5 condition))))
                     (reason-of run))))
      (ok (eq named run))
      (ok (eq reason :budget))
      (ok (eql (run-steps run) 5))))
  ;; SOLVE is one advance
  (ok (signals (setf *sink* (solve (knapsack-problem) :backend (backend)))
          'optimize-unlimited-run)))

(deftest solve-is-one-advance-of-a-run
  (dolist (strategy (strategies))
    (let* ((problem (cargo-problem))
           (solution (solve problem :backend (backend :strategy strategy) :seed 3 :budget 200))
           (run (make-run problem :backend (backend :strategy strategy) :seed 3)))
      (advance run :budget 200)
      (ok (eq (solution-status solution) :feasible))
      (ok (equal (solution-values solution) (solution-values (run-solution run))))
      (ok (eql (solution-objective solution) (objective-of run)))
      (ok (problem-satisfied-p problem (solution-values solution)))
      (ok (check-certificate problem (solution-certificate solution))))))

;;; Conditions of a black box

(define-condition lost (error) ())

(deftest a-black-box-that-gives-no-number
  ;; from 0: 1 is a number, 2 is not
  (let* ((watch (make-watch '((:step x 1) (:step x 1) (:step x 1))))
         (function (lambda (x) (if (= x 2) :nothing (- 10 x))))
         (run (scripted-run watch (line-problem function) :hint '((x . 0))))
         (condition (handler-case (advance run :budget 10)
                      (optimize-black-box-error (condition) condition))))
    (ok (typep condition 'optimize-black-box-error))
    (ok (eq (optimize-black-box-error-value condition) :nothing))
    (ok (equal (optimize-black-box-error-form condition) `(:function ,function (x))))
    ;; the answer is as it stood
    (ok (equal (solution-values (run-solution run)) '((x . 1))))
    (ok (eql (objective-of run) 9))))

(deftest a-condition-of-the-function-passes-through
  (let ((run (make-run (line-problem (lambda (x) (if (= x 1) (error 'lost) x)))
                       :backend (backend) :hint '((x . 0))
                       :moves (list (constantly '(:step x 1))))))
    (ok (signals (setf *sink* (advance run :budget 10)) 'lost))
    (ok (equal (solution-values (run-solution run)) '((x . 0)))))
  ;; a symbol that names no function
  (let ((run (make-run (line-problem 'a-function-nobody-defined) :backend (backend))))
    (ok (signals (setf *sink* (advance run :budget 10)) 'undefined-function))
    (ok (eq (solution-status (run-solution run)) :budget))))

;;; Statistics

(deftest statistics-are-the-run-s
  (dolist (strategy (strategies))
    (let* ((seen '())
           (run nil))
      (setf run (make-run (cargo-problem)
                          :backend (backend :strategy strategy :patience 7) :seed 5
                          :on-improve (lambda (solution)
                                        (declare (ignore solution))
                                        ;; complete when an incumbent is told
                                        (push (statistics run) seen))))
      (ok (equal (statistics run) '(:steps 0 :accepted 0 :improvements 0 :restarts 0)))
      (advance run :budget 150)
      (let ((statistics (statistics run)))
        (ok (equal (loop for (key nil) on statistics by #'cddr collect key)
                   '(:steps :accepted :improvements :restarts)))
        (ok (every (lambda (n) (typep n '(integer 0)))
                   (loop for (nil n) on statistics by #'cddr collect n)))
        (ok (eql (getf statistics :steps) 150))
        (ok (eql (getf statistics :steps) (run-steps run)))
        (ok (eql (getf statistics :improvements) (run-improvements run)))
        ;; the first step and the restarts are not moves taken
        (ok (<= (+ 1 (getf statistics :accepted) (getf statistics :restarts)) 150))
        (if (eq strategy :hill-climbing)
            (ok (plusp (getf statistics :restarts)))
            (ok (zerop (getf statistics :restarts))))
        ;; a fresh list
        (ng (eq (statistics run) (statistics run))))
      ;; told with each incumbent: the improvements count it, the steps are
      ;; those taken
      (ok (equal (mapcar (lambda (statistics) (getf statistics :improvements))
                         (reverse seen))
                 (loop for i from 1 to (length seen) collect i)))
      (ok (apply #'< (mapcar (lambda (statistics) (getf statistics :steps))
                             (reverse seen)))))))

(deftest-parametrize statistics-of-something-else
    ((thing)
     (nil)
     ("a run")
     ((backend))
     ;; the one-shot run of another backend
     ((make-run (knapsack-problem) :backend (simplex))))
  (ok (signals (setf *sink* (local-search-statistics thing)) 'type-error)))
