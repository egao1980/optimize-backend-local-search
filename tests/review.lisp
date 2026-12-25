(in-package #:optimize-backend-local-search/tests)

;;; optimize-backend-local-search: what the independent review of 0.1.0 found.
;;; F1: a refused REINITIALIZE-INSTANCE leaves the backend as it was. F2: after
;;; a condition that leaves a report before the protocol recorded the point, the
;;; run and the protocol agree on what was reported, and the search goes on.

;;; F1

(defun refused-p (backend &rest options)
  "True when REINITIALIZE-INSTANCE of BACKEND with OPTIONS is a TYPE-ERROR."
  (handler-case (progn (apply #'reinitialize-instance backend options) nil)
    (type-error () t)))

(deftest-parametrize a-refused-option-is-not-kept
    ((key value)
     (:strategy :tabu)
     (:patience 0)
     (:kick 0)
     (:temperature 1.5)
     (:half-life 0)
     (:history 0))
  (let* ((options '(:strategy :annealing :patience 7 :kick 2 :temperature 3/2
                    :half-life 9 :history 5))
         (backend (apply #'backend options))
         (before (options-of backend)))
    (ok (refused-p backend key value))
    (ok (equal (options-of backend) before))
    ;; nor is a good one given with it
    (ok (refused-p backend key value :kick 11 :history 12))
    (ok (equal (options-of backend) before))))

(deftest a-backend-that-was-refused-an-option-searches-as-before
  (let ((backend (backend :patience 5)))
    (refused-p backend :patience 0)
    (ok (same-run-p (cargo-problem) 1 backend (backend :patience 5)))))

(deftest store-value-replaces-an-option-before-it-is-kept
  (flet ((reinitialize (backend &rest options)
           (handler-bind ((type-error (lambda (c)
                                        (when (eql (type-error-datum c) 0)
                                          (store-value 7 c)))))
             (apply #'reinitialize-instance backend options))))
    ;; the first is replaced, the second is refused: neither is kept
    (let ((backend (backend)))
      (handler-case (reinitialize backend :kick 0 :temperature 1.5)
        (type-error () nil))
      (ok (equal (options-of backend) (options-of (backend)))))
    (let ((backend (backend)))
      (reinitialize backend :kick 0 :temperature 2)
      (ok (equal (options-of backend)
                 (options-of (backend :kick 7 :temperature 2)))))))

;;; F2

(define-condition flaky-objective (error) ())

(defun failing-at (call function)
  "FUNCTION as a black box that signals FLAKY-OBJECTIVE at its call number CALL,
counted from 1, and at no other."
  (let ((calls 0))
    (lambda (&rest numbers)
      (when (= (incf calls) call)
        (error 'flaky-objective))
      (apply function numbers))))

(defun flaky-p (run &rest keys)
  "True when ADVANCE of RUN with KEYS signals FLAKY-OBJECTIVE."
  (handler-case (progn (apply #'advance run keys) nil)
    (flaky-objective () t)))

(deftest a-run-answers-after-its-first-incumbent-was-lost
  ;; call 1 is the backend's for the start, call 2 the protocol's for the report
  (let* ((problem (make-problem
                   :variables '((x :lower -2 :upper 2)
                                (n :kind :integer :lower -5 :upper 5))
                   :objective `(:minimize
                                (:function ,(failing-at 2 (lambda (x n)
                                                            (+ (expt (- x 1/3) 2)
                                                               (abs (- n 2)))))
                                           (x n)))))
         (run (make-run problem :backend (backend) :seed 1
                                :hint '((x . 1/3) (n . 2)))))
    (ok (flaky-p run :budget 1))
    (ok (eql (run-improvements run) 0))
    ;; every point of the problem is feasible
    (ok (eq (solution-status (advance run :budget 200)) :feasible))
    (ok (plusp (run-improvements run)))))

(deftest a-lost-incumbent-hides-no-later-one
  ;; the start 9 is calls 1 and 2, the point 5 calls 3 and 4
  (let* ((watch (make-watch '((:set x 5) (:set x 7) (:set x 6) (:set x 8))))
         (trail '())
         (run (scripted-run watch (line-problem (failing-at 4 #'identity))
                            :hint '((x . 9))
                            :on-improve (lambda (solution)
                                          (push (solution-objective solution) trail)))))
    (ok (flaky-p run :budget 100))
    (ok (eql (objective-of run) 9))
    (ok (eq (reason-of run :budget 100) :finished))
    ;; 7 and 6 are better than 9, the best the protocol has; 8 is not news
    (ok (equal (reverse trail) '(9 7 6)))
    (ok (equal (statistics run)
               '(:steps 5 :accepted 1 :improvements 3 :restarts 0)))))

(deftest a-report-outside-an-advance-costs-no-answer
  (testing "an incumbent"
    (let ((run (scripted-run (make-watch '((:set x 5))) (line-problem #'identity)
                             :hint '((x . 5)))))
      (ok (signals (run-advance run :budget 1) 'optimize-error))
      (ok (eq (solution-status (advance run :budget 1)) :feasible))
      (ok (eql (objective-of run) 5))))
  (testing "the nearest"
    (let ((run (scripted-run (make-watch '((:set x 4))) (conflict-problem)
                             :hint '((x . 4)))))
      (ok (signals (run-advance run :budget 1) 'optimize-error))
      (advance run :budget 1)
      (ok (equal (run-nearest run) '((x . 4)))))))

(deftest an-observer-that-leaves-loses-no-incumbent
  ;; the other side of the rule: the protocol recorded the point before it
  ;; called the observer, so a point as good is not news
  (let* ((trail '())
         (run (scripted-run (make-watch '((:set x 5) (:set x 5) (:set x 7) (:set x 4)))
                            (line-problem #'identity)
                            :hint '((x . 9))
                            :on-improve (lambda (solution)
                                          (push (solution-objective solution) trail)
                                          (error 'flaky-objective)))))
    (ok (flaky-p run :budget 100))
    (ok (flaky-p run :budget 100))
    (ok (eql (objective-of run) 5))
    (ok (flaky-p run :budget 100))
    (ok (eq (reason-of run :budget 100) :finished))
    (ok (equal (reverse trail) '(9 5 4)))))

(deftest a-refuted-bound-that-leaves-loses-no-incumbent
  (let ((run (scripted-run (make-watch '((:set x 5) (:set x 5) (:set x 4)))
                           (line-problem #'identity)
                           :hint '((x . 9)) :bound 6)))
    (ok (signals (advance run :budget 100) 'optimize-refuted-bound))
    (ok (eql (objective-of run) 5))
    (ok (eq (reason-of run :budget 100) :finished))
    (ok (eql (run-improvements run) 3))
    (ok (eql (objective-of run) 4))))
