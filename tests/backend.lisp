(in-package #:optimize-backend-local-search/tests)

;;; optimize-backend-local-search: the backend object. Its options and their
;;; defaults, what it declares, what it is refused by name, and that it is
;;; never the default backend.

(defun options-of (backend)
  (list (local-search-strategy backend)
        (local-search-patience backend)
        (local-search-kick backend)
        (local-search-temperature backend)
        (local-search-half-life backend)
        (local-search-history backend)))

;;; Options

(deftest the-options-and-their-defaults
  (ok (typep (make-local-search-backend) 'local-search-backend))
  (ok (equal (options-of (make-local-search-backend))
             '(:hill-climbing 50 4 1 100 20)))
  (ok (equal (options-of (make-instance 'local-search-backend))
             '(:hill-climbing 50 4 1 100 20)))
  ;; every option is kept as given, those of another strategy included
  (ok (equal (options-of (make-local-search-backend
                          :strategy :annealing :patience nil :kick 7
                          :temperature 5/2 :half-life 30 :history 3))
             '(:annealing nil 7 5/2 30 3)))
  (ok (equal (options-of (make-instance 'local-search-backend
                                        :strategy :late-acceptance :patience 9 :kick 1
                                        :temperature 1/1000 :half-life 1 :history 1))
             '(:late-acceptance 9 1 1/1000 1 1)))
  ;; a backend is made fresh
  (ng (eq (make-local-search-backend) (make-local-search-backend))))

(deftest-parametrize an-option-outside-its-type-is-a-type-error
    ((key value)
     (:strategy :tabu)
     (:strategy nil)
     (:strategy "annealing")
     (:patience 0)
     (:patience -3)
     (:patience 3/2)
     (:patience t)
     (:kick 0)
     (:kick nil)
     (:kick 2.0)
     ;; no float is an option: the temperature is a rational
     (:temperature 1.5)
     (:temperature 1.5d0)
     (:temperature 0)
     (:temperature -1/2)
     (:temperature nil)
     (:half-life 0)
     (:half-life 1/2)
     (:half-life nil)
     (:history 0)
     (:history 2.0)
     (:history nil))
  (ok (signals (setf *sink* (make-local-search-backend key value)) 'type-error))
  (ok (signals (setf *sink* (make-instance 'local-search-backend key value)) 'type-error)))

;;; Capabilities

(deftest capabilities
  (dolist (strategy (strategies))
    (let ((backend (backend :strategy strategy)))
      (ok (equal (backend-capabilities backend)
                 '(:linear :integer :quadratic :nonconvex
                   :black-box :anytime :moves :heuristic)))
      ;; a fresh list each time
      (ng (eq (backend-capabilities backend) (backend-capabilities backend))))))

(deftest it-declares-no-proof
  (ng (intersection (backend-capabilities (backend))
                    '(:exact :duals :certificate :core :bounds :project
                      :strengths :lex :sessions))))

(deftest loading-the-system-names-no-default-backend
  ;; the default backend is one that proves its answers; this one is named
  (ng (typep *optimize-backend* 'local-search-backend))
  (let ((solution (solve (knapsack-problem) :backend (backend) :budget 30)))
    (ok (eq (solution-status solution) :feasible))
    (ng (solution-proven-p solution))
    (ok (solution-exact-p solution))))

;;; Refused by name, with USE-BACKEND

(defun refusal (thunk)
  "Call THUNK, which is to be refused: (values missing backend value), what
OPTIMIZE-UNSUPPORTED named as missing, the backend it named and what THUNK
returned once the restart USE-BACKEND was given a simplex backend. MISSING
is NIL when nothing was refused."
  (let* ((missing nil)
         (named nil)
         (value (handler-bind ((optimize-unsupported
                                 (lambda (condition)
                                   (setf missing (optimize-unsupported-missing condition)
                                         named (optimize-unsupported-backend condition))
                                   (use-backend (simplex) condition))))
                  (funcall thunk))))
    (values missing named value)))

(deftest soft-rows-are-refused-by-name
  ;; an :ANYTIME backend gets no stages
  (let ((backend (backend))
        (problem (make-problem
                  :variables '((x :lower 0 :upper 3))
                  :constraints '((:constraint wish (= x 1) :strength :weak)))))
    (multiple-value-bind (missing named solution)
        (refusal (lambda () (solve problem :backend backend :budget 5)))
      (ok (equal missing '(:strengths)))
      (ok (eq named backend))
      (ok (eq (solution-status solution) :optimal))
      (ok (eql (solution-value solution 'x) 1)))
    (ok (signals (setf *sink* (make-run problem :backend backend))
            'optimize-unsupported))))

(deftest lex-objectives-are-refused-by-name
  (let ((backend (backend :strategy :annealing))
        (problem (make-problem
                  :variables '((x :lower 0 :upper 3) (y :lower 0 :upper 3))
                  :objective '(:lex (:maximize x) (:minimize y)))))
    (multiple-value-bind (missing named solution)
        (refusal (lambda () (solve problem :backend backend :budget 5)))
      (ok (equal missing '(:lex)))
      (ok (eq named backend))
      (ok (equal (solution-values solution) '((x . 3) (y . 0)))))
    (ok (signals (setf *sink* (make-run problem :backend backend))
            'optimize-unsupported))))

(deftest-parametrize a-proof-is-asked-of-a-prover
    ((operation expected)
     ((lambda (problem backend)
        (multiple-value-list (implied-bounds problem 'x :backend backend)))
      '(0 3 :bounds))
     ((lambda (problem backend)
        (entails-p problem '(<= x 4) :backend backend))
      t)
     ((lambda (problem backend)
        (problem-form (project problem '(x) :backend backend)))
      '(:problem :variables ((x :lower 0 :upper 3)) :constraints nil :objective nil)))
  (let ((backend (backend))
        (problem (make-problem :variables '((x :lower 0 :upper 3) (y :lower 0 :upper 5))
                               :constraints '((:constraint c (<= (+ x y) 6))))))
    (multiple-value-bind (missing named value)
        (refusal (lambda () (funcall operation problem backend)))
      (ok (member :exact missing))
      (ok (eq named backend))
      ;; the simplex backend the restart gave answers
      (ok (equal value expected)))))
