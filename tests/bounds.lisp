(in-package #:optimize-backend-local-search/tests)

;;; optimize-backend-local-search: an answer judged against an exact bound.
;;; The backend has no tolerance and no gap of its own: it searches and says
;;; what it found. The exact optimum comes from optimize-backend-simplex
;;; (branch and bound) and is given to the run as :BOUND; whether the answer
;;; will do is the caller's purpose, a fact for *BOUNDED-CRITERIA*, and that
;;; test is what stops the run.

(defun exact-optimum (problem)
  "The optimum of PROBLEM, proven by the simplex backend."
  (let ((solution (solve problem :backend (simplex))))
    (assert (eq (solution-status solution) :optimal))
    (solution-objective solution)))

(defun within (gap)
  "The purpose: the answer is within GAP of the bound, relative to itself."
  `((:at-most :relative-gap 0 ,gap)))

(deftest-parametrize cargo-within-a-tenth-of-the-optimum
    ((strategy seed steps objective)
     ;; the first incumbent within 1/10 is worth 25 or more: 2/25 will do,
     ;; 3/24 will not
     (:hill-climbing 0 61 26)
     (:hill-climbing 1 1330 25)
     (:hill-climbing 2 180 25)
     (:annealing 0 20 25)
     (:annealing 1 97 25)
     (:annealing 2 53 25)
     (:late-acceptance 1 25 25))
  (let* ((problem (cargo-problem))
         (run (make-run problem :backend (backend :strategy strategy) :seed seed
                                :bound (exact-optimum problem))))
    (multiple-value-bind (solution judgement reason)
        (advance-until-accepted run :criteria *bounded-criteria* :facts (within 1/10)
                                    :budget 3000)
      (ok (eq reason :accepted))
      (ok (judgement-accepted-p judgement))
      (ok (eq (solution-status solution) :feasible))
      (ng (solution-proven-p solution))
      (ok (eql (solution-bound solution) 27))
      (ok (eql (solution-objective solution) objective))
      (ok (eql (solution-gap solution) (- 27 objective)))
      ;; the run stopped there
      (ok (eql (run-steps run) steps)))))

(deftest-parametrize late-acceptance-says-when-it-is-not-good-enough
    ((seed)
     ;; the history fills with the valley's own score and nothing worse is
     ;; taken any more: 24, which is 3/24 from 27
     (0) (2))
  (let* ((problem (cargo-problem))
         (run (make-run problem :backend (backend :strategy :late-acceptance) :seed seed
                                :bound 27)))
    (multiple-value-bind (solution judgement reason)
        (advance-until-accepted run :criteria *bounded-criteria* :facts (within 1/10)
                                    :budget 3000)
      (ok (eq reason :budget))
      (ok (eql (run-steps run) 3000))
      (ok (eql (solution-objective solution) 24))
      (ng (judgement-accepted-p judgement))
      (ok (equal (judgement-explanation judgement)
                 (lines "not accepted: status :feasible, accuracy 0"
                        "  held (:answered)"
                        "  failed (not (:contradicted))"
                        "    (:at-most :relative-gap 0 1/10)"
                        "    (:measured :relative-gap 0 1/8 1/8)"
                        "  held (not (:unsure))"
                        "  held (not (:coarse))"
                        "  held (:bounded)"))))))

(deftest a-stricter-purpose-refuses-the-answer-and-the-run-goes-on
  (let* ((problem (cargo-problem))
         (run (make-run problem :backend (backend) :seed 0 :bound 27)))
    (multiple-value-bind (solution judgement reason)
        (advance-until-accepted run :criteria *bounded-criteria* :facts (within 1/10)
                                    :budget 3000)
      (declare (ignore reason))
      (ok (equal (judgement-explanation judgement)
                 (lines "accepted: status :feasible, accuracy 0"
                        "  held (:answered)"
                        "  held (not (:contradicted))"
                        "  held (not (:unsure))"
                        "  held (not (:coarse))"
                        "  held (:bounded)")))
      ;; 26 is 1/26 from 27: within a tenth, not within a fiftieth
      (let ((strict (judge solution :criteria *bounded-criteria* :facts (within 1/50))))
        (ng (judgement-accepted-p strict))
        (ok (equal (judgement-explanation strict)
                   (lines "not accepted: status :feasible, accuracy 0"
                          "  held (:answered)"
                          "  failed (not (:contradicted))"
                          "    (:at-most :relative-gap 0 1/50)"
                          "    (:measured :relative-gap 0 1/26 1/26)"
                          "  held (not (:unsure))"
                          "  held (not (:coarse))"
                          "  held (:bounded)")))))
    ;; the same run, the stricter purpose: it goes on to the optimum itself
    (multiple-value-bind (solution judgement reason)
        (advance-until-accepted run :criteria *bounded-criteria* :facts (within 1/50)
                                    :budget 3000)
      (ok (eq reason :accepted))
      (ok (judgement-accepted-p judgement))
      (ok (eql (solution-objective solution) 27))
      (ok (eql (solution-gap solution) 0))
      (ok (eql (run-steps run) 1093))
      ;; equal to the proven optimum, and still not proven
      (ok (eq (solution-status solution) :feasible)))))

(deftest without-a-bound-nothing-says-how-near
  (let* ((solution (solve (cargo-problem) :backend (backend) :seed 0 :budget 100))
         (judgement (judge solution :criteria *bounded-criteria* :facts (within 1/10))))
    (ok (null (solution-bound solution)))
    (ng (judgement-accepted-p judgement))
    (ok (equal (judgement-explanation judgement)
               (lines "not accepted: status :feasible, accuracy 0"
                      "  held (:answered)"
                      "  held (not (:contradicted))"
                      "  held (not (:unsure))"
                      "  held (not (:coarse))"
                      "  failed (:bounded)"
                      "    no (:measured :gap 0 ?lo ?hi)"
                      ;; optimize-protocol 0.7.1: a proven optimum is bounded too
                      "    no (:status :optimal)")))
    ;; the backend reports no bound of its own
    (let ((run (make-run (cargo-problem) :backend (backend))))
      (advance run :budget 100)
      (ok (null (run-bound run))))))

(deftest-parametrize the-roster-to-the-optimum
    ((strategy)
     (:hill-climbing) (:annealing) (:late-acceptance))
  ;; six equalities: the start, all zeros, is no point, and the search goes
  ;; through points that break rows to get from one roster to another
  (let* ((problem (roster-problem))
         (optimum (exact-optimum problem)))
    (ok (eql optimum 12))
    (dolist (seed '(0 1 2))
      (let ((run (make-run problem :backend (backend :strategy strategy) :seed seed
                                   :bound optimum)))
        (multiple-value-bind (solution judgement reason)
            (advance-until-accepted run :criteria *bounded-criteria* :facts (within 0)
                                        :budget 500)
          (ok (eq reason :accepted))
          (ok (judgement-accepted-p judgement))
          (ok (eql (solution-objective solution) optimum))
          (ok (problem-satisfied-p problem (solution-values solution)))
          (ok (eql (solution-gap solution) 0)))))))
