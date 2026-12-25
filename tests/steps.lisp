(in-package #:optimize-backend-local-search/tests)

;;; optimize-backend-local-search: what a step is. One step looks at one
;;; point: the backend calls the objective once, and the protocol once more
;;; for a point reported as the incumbent. The first step looks at the start:
;;; the hint, a variable it does not name at 0, put inside the bounds. A point
;;; a move leads to is put inside the bounds before it is looked at.

(deftest a-run-is-made-without-a-step
  (let* ((watch (make-watch '((:step x 1))))
         (run (scripted-run watch (line-problem (watched-objective watch 'line-cost))
                            :hint '((x . 4)))))
    (ok (typep run 'local-search-run))
    (ok (typep run 'anytime-run))
    (ok (eql (run-steps run) 0))
    (ok (null (seen watch)))
    (ok (null (asked watch)))
    (ok (equal (statistics run) '(:steps 0 :accepted 0 :improvements 0 :restarts 0)))
    ;; a budget of 0 takes no step either
    (ok (eq (reason-of run :budget 0) :budget))
    (ok (eql (run-steps run) 0))
    (ok (null (seen watch)))
    (ok (eq (solution-status (run-solution run)) :budget))))

(deftest-parametrize the-first-step-looks-at-the-start
    ((hint start)
     ;; no hint: every variable at the value nearest 0 inside its bounds, an
     ;; integer one at an integer (U starts at 5/2 or more: 3)
     ('() '(0 3 -2 1/2 0 3))
     ;; a partial hint: the rest as above; a value outside is put on the bound
     ('((n . 20) (s . 7/3)) '(0 9 -2 1/2 7/3 3))
     ;; an integer variable takes the nearest integer, a half the even one:
     ;; 9/2 gives 4, -11/2 gives -6, 7/2 gives 4
     ('((a . 1) (n . 9/2) (m . -11/2) (r . 9) (u . 7/2)) '(1 4 -6 4 0 4))
     ;; 3/4 gives 1, -5/2 gives -2; a free variable and one without an upper
     ;; bound keep what they were given
     ('((a . 3/4) (n . 7/2) (m . -5/2) (r . 0) (s . -40) (u . 100)) '(1 4 -2 1/2 -40 100)))
  (let* ((watch (make-watch '((:step s 1))))
         (run (scripted-run watch (mixed-problem (watched-objective watch (constantly 0)))
                            :hint hint)))
    (ok (eq (reason-of run :budget 1) :budget))
    (ok (eql (run-steps run) 1))
    ;; the backend looked at it, and the protocol when it became the incumbent
    (ok (equal (seen watch) (list start start)))
    ;; no move was asked for
    (ok (null (asked watch)))
    (ok (equal (point (run-solution run)) start))
    (ok (equal (statistics run) '(:steps 1 :accepted 0 :improvements 1 :restarts 0)))))

(deftest a-solution-is-a-hint
  (let* ((problem (knapsack-problem))
         (hint (make-solution problem :feasible
                                      :values '((a . 1) (b . 0) (c . 1) (d . 1)))))
    (dolist (strategy (strategies))
      (ok (equal (trail-of problem :backend (backend :strategy strategy) :hint hint :budget 1)
                 '((1 . 10)))))))

(deftest one-step-is-one-point
  ;; hill climbing without restarts on the line, every move the test's own:
  ;; from 0 (6): to 1 (4), to 2 (3), to 3 (3, as good), to 4 (5, worse:
  ;; stays at 3), back to 2 (3, as good), to 8 (0), to 13, which is 10 inside
  ;; the bounds (2, worse)
  (let* ((watch (make-watch '((:step x 1) (:step x 1) (:step x 1) (:step x 1)
                              (:step x -1) (:set x 8) (:step x 5))))
         (run (scripted-run watch (line-problem (watched-objective watch 'line-cost))
                            :options '(:patience nil) :hint '((x . 0)))))
    (ok (eq (reason-of run :budget 3) :budget))
    (ok (eql (run-steps run) 3))
    ;; three points, each an incumbent, so each looked at twice
    (ok (equal (xs (seen watch)) '(0 0 1 1 2 2)))
    (ok (equal (xs (asked watch)) '(0 1)))
    (ok (eql (objective-of run) 3))
    ;; the script runs out: no source has a move, the run is finished
    (ok (eq (reason-of run :budget 100) :finished))
    (ok (eql (run-steps run) 8))
    (ok (equal (xs (seen watch)) '(0 0 1 1 2 2 3 4 2 8 8 10)))
    ;; the point the search stood at each time it asked; the last asking got
    ;; no move
    (ok (equal (xs (asked watch)) '(0 1 2 3 3 2 8 8)))
    (ok (equal (statistics run) '(:steps 8 :accepted 5 :improvements 4 :restarts 0)))
    (ok (equal (point (run-solution run)) '(8)))
    (ok (eql (objective-of run) 0))
    ;; a finished run takes no step and asks nothing
    (ok (eq (reason-of run :budget 100) :finished))
    (ok (eql (run-steps run) 8))
    (ok (eql (length (asked watch)) 8))))

(deftest a-point-is-reported-only-when-it-is-better
  ;; the protocol evaluates a reported point once: a point as good as the
  ;; incumbent is looked at once, by the backend alone
  (let* ((watch (make-watch '((:set x 3) (:set x 2) (:set x 3) (:set x 6) (:set x 6))))
         (run (scripted-run watch (line-problem (watched-objective watch 'line-cost))
                            :options '(:patience nil) :hint '((x . 2)))))
    (ok (eq (reason-of run :budget 100) :finished))
    (ok (equal (xs (seen watch)) '(2 2 3 2 3 6 6 6)))
    (ok (eql (run-improvements run) 2))))

(deftest a-move-is-kept-inside-the-bounds
  ;; a constant objective: every candidate is as good, so the search moves
  ;; to each
  (let* ((watch (make-watch '((:set n 11/2)          ; a half: the even integer, 6
                              (:set n 13/2)          ; 6 again
                              (:step r 100)          ; the upper bound, 4
                              (:step r -100)         ; the lower bound, 1/2
                              (:set u -4)            ; the least integer from 5/2: 3
                              (:set a 7)             ; a Boolean: 1
                              (:moves (:step m 50) (:step s 1/3))
                              (:step m -50)
                              (:set s 1000000)       ; free
                              (:step n 1/3))))       ; 19/3: 6
         (run (scripted-run watch (mixed-problem (watched-objective watch (constantly 0)))
                            :hint '((n . 5) (r . 1) (u . 4)))))
    (ok (eq (reason-of run :budget 100) :finished))
    (ok (equal (seen watch)
               '((0 5 -2 1 0 4) (0 5 -2 1 0 4)
                 (0 6 -2 1 0 4)
                 (0 6 -2 1 0 4)
                 (0 6 -2 4 0 4)
                 (0 6 -2 1/2 0 4)
                 (0 6 -2 1/2 0 3)
                 (1 6 -2 1/2 0 3)
                 (1 6 -2 1/2 1/3 3)
                 (1 6 -9 1/2 1/3 3)
                 (1 6 -9 1/2 1000000 3)
                 (1 6 -9 1/2 1000000 3))))
    (ok (equal (statistics run) '(:steps 11 :accepted 10 :improvements 1 :restarts 0)))))

(deftest an-integer-range-without-an-integer
  ;; Q is an integer in [1/3, 2/3]: put inside, it is 0, which breaks its
  ;; lower bound; the problem has no point
  (let* ((problem (make-problem :variables '((q :kind :integer :lower 1/3 :upper 2/3))))
         (run (make-run problem :backend (backend))))
    (ok (eq (reason-of run :budget 20) :budget))
    (ok (eq (solution-status (run-solution run)) :budget))
    (ok (equal (multiple-value-list (run-nearest run))
               '(((q . 0)) ((:lower q)))))))

(deftest a-problem-without-variables
  (let* ((problem (make-problem :variables '()))
         (run (make-run problem :backend (backend))))
    (ok (eq (reason-of run :budget 20) :finished))
    (ok (eql (run-steps run) 1))
    (ok (eq (solution-status (run-solution run)) :feasible))
    (ok (null (solution-values (run-solution run))))))
