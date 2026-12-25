(in-package #:optimize-backend-local-search/tests)

;;; optimize-backend-local-search: the three strategies, each rule on moves
;;; the test scripts, so that every expectation is worked out by hand; then
;;; runs on the built-in sources pinned by seed, and landscapes on which the
;;; strategies really differ.
;;;
;;; The line (LINE-COST): 6 4 3 3 5 6 2 1 0 1 2 at 0..10.

(defun line-run (watch &rest keys)
  "A scripted run on the line, watched by WATCH."
  (apply #'scripted-run watch (line-problem (watched-objective watch 'line-cost)) keys))

;;; Hill climbing

(deftest hill-climbing-takes-what-is-not-worse
  ;; ONE-STEP-IS-ONE-POINT walks the same script; here what it took
  (let* ((watch (make-watch '((:step x 1) (:step x 1) (:step x 1) (:step x 1)
                              (:step x -1) (:set x 8) (:step x 5))))
         (run (line-run watch :options '(:patience nil) :hint '((x . 0)))))
    (ok (eq (reason-of run :budget 100) :finished))
    ;; 1 and 2 are better, 3 is as good, 4 is worse, 2 is as good, 8 is
    ;; better, 10 is worse
    (ok (equal (xs (asked watch)) '(0 1 2 3 3 2 8 8)))
    (ok (eql (getf (statistics run) :accepted) 5))))

(deftest hill-climbing-restarts-when-patience-runs-out
  ;; patience 2, kick 3. From 2 (3): 3 is as good (one step that made nothing
  ;; better), 4 is worse (two): the next step is a restart, three moves in a
  ;; row from 3 without a look, 4, 5, 4, and the search stands at 4 (5),
  ;; worse than where it was. Then 5 is worse (one), 3 is better (none), 4 is
  ;; worse (one), 9 is better.
  (let* ((watch (make-watch '((:step x 1) (:step x 1)
                              (:step x 1) (:step x 1) (:step x -1)
                              (:step x 1) (:step x -1) (:step x 1) (:set x 9))))
         (run (line-run watch :options '(:patience 2 :kick 3) :hint '((x . 2)))))
    (ok (eq (reason-of run :budget 100) :finished))
    ;; the restart is one step and one look: 3, 4 and 5 on its way are not
    ;; looked at
    (ok (equal (xs (seen watch)) '(2 2 3 4 4 5 3 4 9 9)))
    ;; but each of its moves is asked at the point the one before led to
    (ok (equal (xs (asked watch)) '(2 3 3 4 5 4 4 3 3 9)))
    (ok (equal (statistics run) '(:steps 8 :accepted 3 :improvements 2 :restarts 1)))
    (ok (eql (objective-of run) 1))))

(deftest-parametrize patience-and-kick-are-the-backend-s
    ((options seen)
     ;; the script, from 2 (3): +1 +1 +1 +1 -1 +1 -1 +1.
     ;; No restarts, every move a step: 3 is as good, 4 is worse three times,
     ;; then 2, 3, 2, 3, each as good
     ('(:patience nil :kick 3) '(2 2 3 4 4 4 2 3 2 3))
     ;; patience 3: 3 (one), 4 (two), 4 (three); the restart walks 4, 3, 4
     ;; and stands at 4 (5); then 3 is better and 4 is worse
     ('(:patience 3 :kick 3) '(2 2 3 4 4 4 3 4))
     ;; patience 2, a kick of one move: 3 (one), 4 (two); restart to 4; 5 is
     ;; worse (one), 3 is better (none), 4 is worse (one), 2 is as good (two);
     ;; restart to 3
     ('(:patience 2 :kick 1) '(2 2 3 4 4 5 3 4 2 3))
     ;; a kick of five: 4, 5, 4, 5, 4, and one move is left: 5, worse
     ('(:patience 2 :kick 5) '(2 2 3 4 4 5)))
  (let* ((watch (make-watch '((:step x 1) (:step x 1)
                              (:step x 1) (:step x 1) (:step x -1)
                              (:step x 1) (:step x -1) (:step x 1))))
         (run (line-run watch :options options :hint '((x . 2)))))
    (ok (eq (reason-of run :budget 100) :finished))
    (ok (equal (xs (seen watch)) seen))))

;;; Annealing

(defun annealed (seed trials &rest options)
  "Where an annealing run stood after each of TRIALS worse moves: from 3
(3) a move to 4 (5, worse by 2), then a move to 3 again, which is never
worse. The j-th worse move, from 0, is move step 2j."
  (let* ((watch (make-watch (loop repeat trials append '((:set x 4) (:set x 3)))))
         (run (apply #'line-run watch
                     :options (list* :strategy :annealing options)
                     :seed seed :hint '((x . 3)) '())))
    (advance run :budget 1000)
    (let ((asked (xs (asked watch))))
      (loop for j below trials
            collect (nth (1+ (* 2 j)) asked)))))

(defun chances (seed trials temperature half-life worse-by)
  "What ANNEALED must show, from the generator alone: each move step draws
one word for the source; a worse candidate draws one more, the fraction u,
and is taken exactly when u < T / (T + WORSE-BY), T being TEMPERATURE times
HALF-LIFE / (HALF-LIFE + k) at move step k."
  (let ((mirror (make-random-source seed)))
    (loop for j below trials
          for now = (/ (* temperature half-life) (+ half-life (* 2 j)))
          collect (progn
                    (random-integer mirror 1)
                    (let ((u (random-fraction mirror)))
                      (random-integer mirror 1)
                      (if (< u (/ now (+ now worse-by))) 4 3))))))

(deftest-parametrize annealing-takes-a-worse-point-by-an-exact-chance
    ((seed temperature half-life)
     (0 2 4)
     (2 2 4)
     (7 2 4)
     (7 1/2 1)
     (7 50 100)
     (3 3 1000)
     (11 1/3 7))
  (ok (equal (annealed seed 12 :temperature temperature :half-life half-life)
             (chances seed 12 temperature half-life 2))))

(deftest annealing-by-the-number
  ;; seed 7, temperature 2, half-life 4: the chances are 2/(j + 4), that is
  ;; 1/2 2/5 1/3 2/7 1/4 2/9 1/5 2/11, and the fractions drawn are about
  ;; .017 .452 .328 .104 .871 .880 .757 .344
  (ok (equal (annealed 7 8 :temperature 2 :half-life 4) '(4 3 4 4 3 3 3 3)))
  (ok (equal (chances 7 8 2 4 2) '(4 3 4 4 3 3 3 3)))
  ;; the first fraction of seed 7, exactly: the second word over 2^64
  (let ((mirror (make-random-source 7)))
    (random-integer mirror 1)
    (ok (eql (random-fraction mirror) 309689372594955804/18446744073709551616))))

(deftest annealing-measures-worse-by-what-is-broken-first
  ;; cap: x <= 3; the objective is -100 x. From 3 a move to 5 breaks cap by 2
  ;; and is better by 200 in the objective: it is worse by 2, the amount
  ;; broken, and its chance is the chance of the line's move of the same seed
  (dolist (seed '(0 2 7))
    (let* ((watch (make-watch (loop repeat 12 append '((:set x 5) (:set x 3)))))
           (problem (make-problem
                     :variables '((x :kind :integer :lower 0 :upper 10))
                     :constraints '((:constraint cap (<= x 3)))
                     :objective `(:minimize (:function ,(lambda (x) (* -100 x)) (x)))))
           (run (scripted-run watch problem
                              :options '(:strategy :annealing :temperature 2 :half-life 4)
                              :seed seed :hint '((x . 3)))))
      (advance run :budget 1000)
      (ok (equal (loop with asked = (xs (asked watch))
                       for j below 12
                       collect (nth (1+ (* 2 j)) asked))
                 (substitute 5 4 (chances seed 12 2 4 2))))
      ;; and the answer is the point of the problem
      (ok (equal (point (run-solution run)) '(3))))))

(deftest annealing-draws-no-fraction-for-a-point-that-is-not-worse
  ;; a script of moves that are never worse: one word a step, so the source
  ;; of a second kind is picked as the mirror says
  (let* ((log '())
         (source (lambda (label move)
                   (lambda (problem values random)
                     (declare (ignore problem values random))
                     (push label log)
                     move)))
         (run (make-run (far-problem)
                        :backend (backend :strategy :annealing)
                        :seed 4
                        :moves (list (funcall source :up '(:step x 1))
                                     (funcall source :stay '(:step x 0)))))
         (mirror (make-random-source 4)))
    (advance run :budget 21)
    (ok (equal (reverse log)
               (loop repeat 20
                     collect (if (zerop (random-integer mirror 2)) :up :stay))))))

;;; Late acceptance

(deftest late-acceptance-compares-with-the-history
  ;; a history of 3, all 6 after the start at 0 (6). Move step k compares
  ;; with slot k mod 3, then writes there what the search stands at:
  ;;  k slot candidate   stands at  slot was  taken  history after
  ;;  0  0   2 (3)       0 (6)      6         yes    3 6 6
  ;;  1  1   4 (5)       2 (3)      6         late   3 5 6
  ;;  2  2   5 (6)       4 (5)      6         late   3 5 6
  ;;  3  0   4 (5)       5 (6)      3         yes    5 5 6
  ;;  4  1   0 (6)       4 (5)      5         no     5 5 6
  ;;  5  2   0 (6)       4 (5)      6         late   5 5 6
  ;;  6  0   6 (2)       0 (6)      5         yes    2 5 6
  ;;  7  1   2 (3)       6 (2)      5         late   2 3 6
  ;;  8  2   4 (5)       2 (3)      6         late   2 3 5
  ;;  9  0   2 (3)       4 (5)      2         yes    3 3 5
  ;; 10  1   4 (5)       2 (3)      3         no     3 3 5
  (let* ((watch (make-watch '((:set x 2) (:set x 4) (:set x 5) (:set x 4) (:set x 0)
                              (:set x 0) (:set x 6) (:set x 2) (:set x 4) (:set x 2)
                              (:set x 4))))
         (run (line-run watch :options '(:strategy :late-acceptance :history 3)
                              :hint '((x . 0)))))
    (ok (eq (reason-of run :budget 100) :finished))
    (ok (equal (xs (asked watch)) '(0 2 4 5 4 4 0 6 2 4 2 2)))
    (ok (equal (statistics run) '(:steps 12 :accepted 9 :improvements 3 :restarts 0)))
    (ok (eql (objective-of run) 2))))

(deftest-parametrize the-length-of-the-history-is-the-backend-s
    ((history asked)
     ;; a history of 1 is the point the search stands at: nothing worse is
     ;; taken
     (1 '(0 2 2 2 2 2 2 6 6 6 6 6))
     (2 '(0 2 4 4 4 4 4 6 2 2 2 2))
     ;; the default, 20: every slot is still the start's 6
     (20 '(0 2 4 5 4 0 0 6 2 4 2 4)))
  (let* ((watch (make-watch '((:set x 2) (:set x 4) (:set x 5) (:set x 4) (:set x 0)
                              (:set x 0) (:set x 6) (:set x 2) (:set x 4) (:set x 2)
                              (:set x 4))))
         (run (line-run watch :options (list :strategy :late-acceptance :history history)
                              :hint '((x . 0)))))
    (advance run :budget 100)
    (ok (equal (xs (asked watch)) asked))))

(defun same-run-p (problem seed one other)
  "True when the backends ONE and OTHER give the same trail and the same
statistics on PROBLEM with SEED in 200 steps."
  (flet ((shown (backend)
           (multiple-value-bind (trail reason run)
               (trail-of problem :seed seed :budget 200 :backend backend)
             (list trail reason (statistics run) (point (run-solution run))))))
    (equal (shown one) (shown other))))

(deftest a-history-of-one-is-hill-climbing-without-restarts
  (dolist (seed '(0 1 2))
    (dolist (problem (list (knapsack-problem) (cargo-problem) (line-problem)))
      (ok (same-run-p problem seed
                      (backend :strategy :late-acceptance :history 1)
                      (backend :patience nil))
          (format nil "seed ~D" seed)))))

(deftest an-option-of-another-strategy-has-no-effect
  (dolist (seed '(0 1))
    (dolist (problem (list (knapsack-problem) (line-problem)))
      (ok (same-run-p problem seed
                      (backend)
                      (backend :temperature 9 :half-life 3 :history 2)))
      (ok (same-run-p problem seed
                      (backend :strategy :annealing)
                      (backend :strategy :annealing :patience 2 :kick 9 :history 2)))
      (ok (same-run-p problem seed
                      (backend :strategy :late-acceptance)
                      (backend :strategy :late-acceptance :patience 2 :kick 9
                                                         :temperature 9 :half-life 3))))))

(deftest an-option-of-the-strategy-has-an-effect
  ;; on the knapsack and on the line, with the built-in sources
  (flet ((differ-p (one other)
           (loop for seed in '(0 1 2)
                 thereis (or (not (same-run-p (knapsack-problem) seed one other))
                             (not (same-run-p (line-problem) seed one other))))))
    (ok (differ-p (backend) (backend :patience 5)))
    (ok (differ-p (backend :patience 5) (backend :patience 5 :kick 1)))
    (ok (differ-p (backend :strategy :annealing) (backend :strategy :annealing :temperature 5)))
    (ok (differ-p (backend :strategy :annealing) (backend :strategy :annealing :half-life 3)))
    (ok (differ-p (backend :strategy :late-acceptance)
                  (backend :strategy :late-acceptance :history 3)))
    (ok (differ-p (backend) (backend :strategy :annealing)))
    (ok (differ-p (backend) (backend :strategy :late-acceptance)))
    (ok (differ-p (backend :strategy :annealing) (backend :strategy :late-acceptance)))))

;;; Pinned by seed: the knapsack on the default source, :FLIP, in 60 steps.
;;; Each trail is ((steps . objective) ...), the incumbents as they came.

(deftest-parametrize the-knapsack-by-seed
    ((strategy seed trail statistics)
     ;; hill climbing: seed 0 is stuck at 6 from step 3, restarts at step 54
     ;; (50 steps that made nothing better) and lands on a point worth 7
     (:hill-climbing 0 '((1 . 0) (2 . 4) (3 . 6) (54 . 7) (59 . 10))
                     '(:steps 60 :accepted 3 :improvements 5 :restarts 1))
     (:hill-climbing 1 '((1 . 0) (2 . 3) (3 . 7))
                     '(:steps 60 :accepted 2 :improvements 3 :restarts 1))
     (:hill-climbing 2 '((1 . 0) (2 . 3) (3 . 5) (9 . 10))
                     '(:steps 60 :accepted 3 :improvements 4 :restarts 1))
     (:annealing 0 '((1 . 0) (2 . 4) (3 . 6) (5 . 7) (7 . 10))
                 '(:steps 60 :accepted 31 :improvements 5 :restarts 0))
     (:annealing 1 '((1 . 0) (2 . 3) (3 . 7) (21 . 10))
                 '(:steps 60 :accepted 31 :improvements 4 :restarts 0))
     (:annealing 2 '((1 . 0) (2 . 3) (3 . 5) (8 . 7) (10 . 8) (11 . 10))
                 '(:steps 60 :accepted 23 :improvements 6 :restarts 0))
     (:late-acceptance 0 '((1 . 0) (2 . 4) (3 . 6) (13 . 7) (25 . 9) (49 . 10))
                       '(:steps 60 :accepted 40 :improvements 6 :restarts 0))
     (:late-acceptance 1 '((1 . 0) (2 . 3) (3 . 7) (25 . 10))
                       '(:steps 60 :accepted 30 :improvements 4 :restarts 0))
     (:late-acceptance 2 '((1 . 0) (2 . 3) (3 . 5) (9 . 10))
                       '(:steps 60 :accepted 32 :improvements 4 :restarts 0)))
  (multiple-value-bind (shown reason run)
      (trail-of (knapsack-problem) :backend (backend :strategy strategy) :seed seed :budget 60)
    (ok (equal shown trail))
    (ok (eq reason :budget))
    (ok (equal (statistics run) statistics))
    (ok (eql (objective-of run) (cdr (first (last trail)))))))

;;; Strategies that differ: the line from 0, on the default source, :STEP, in
;;; 300 steps. The plateau at 2 and 3 (3) is a valley: the bottom, 0 at 8, is
;;; behind a ridge of 5 and 6.

(deftest-parametrize the-line-by-seed
    ((options seed trail)
     ;; first improvement alone stays in the valley
     ('(:patience nil) 0 '((1 . 6) (2 . 4) (3 . 3)))
     ;; restarts leave it
     ('(:patience 10) 0 '((1 . 6) (2 . 4) (3 . 3) (57 . 1) (59 . 0)))
     ;; annealing climbs the ridge
     ('(:strategy :annealing) 0 '((1 . 6) (2 . 4) (3 . 3) (161 . 2) (162 . 1) (163 . 0)))
     ;; late acceptance crosses it while its history remembers the start
     ('(:strategy :late-acceptance) 0 '((1 . 6) (2 . 4) (3 . 3) (20 . 2) (23 . 1) (24 . 0)))
     ;; and seed 1 does not: an honest answer of 3
     ('(:strategy :late-acceptance) 1 '((1 . 6) (4 . 4) (9 . 3))))
  (ok (equal (trail-of (line-problem) :backend (apply #'backend options)
                                      :seed seed :hint '((x . 0)) :budget 300)
             trail)))

(deftest-parametrize who-leaves-the-valley
    ((options bottoms)
     ;; the objective after 300 steps, for the seeds 0 to 4
     ('(:patience nil) '(3 3 3 3 3))
     ('(:patience 10) '(0 0 0 0 0))
     ('(:strategy :annealing) '(0 0 0 0 0))
     ;; a cold annealing takes next to nothing worse: it stays
     ('(:strategy :annealing :temperature 1/100) '(3 3 3 3 3))
     ('(:strategy :late-acceptance) '(0 3 1 0 3))
     ('(:strategy :late-acceptance :history 1) '(3 3 3 3 3)))
  (ok (equal (loop for seed from 0 to 4
                   collect (objective-of
                            (nth-value 2 (trail-of (line-problem)
                                                   :backend (apply #'backend options)
                                                   :seed seed :hint '((x . 0))
                                                   :budget 300))))
             bottoms)))
