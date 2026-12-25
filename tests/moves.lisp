(in-package #:optimize-backend-local-search/tests)

;;; optimize-backend-local-search: where candidates come from. The sources of
;;; the run (:MOVES, else DEFAULT-MOVES); one draw below their number picks
;;; the one asked first; one with no move passes to the next in the list,
;;; round to the first, without a draw; when none has a move the run is
;;; finished, and that asking was no step.

(defun labelled-source (label move note)
  "A source that calls NOTE with LABEL each time it is asked and gives
MOVE, which may be NIL or a function of no arguments that gives the move."
  (lambda (problem values random)
    (declare (ignore problem values random))
    (funcall note label)
    (if (functionp move) (funcall move) move)))

(defun sources-asked (seed budget)
  "The labels of the sources a hill climber asked in BUDGET steps on
FAR-PROBLEM, whose sources are :A, which never has a move, :B, a step up,
and :C, a step down."
  (let* ((log '())
         (note (lambda (label) (push label log)))
         (run (make-run (far-problem)
                        :backend (backend :patience nil) :seed seed
                        :moves (list (labelled-source :a nil note)
                                     (labelled-source :b '(:step x 1) note)
                                     (labelled-source :c '(:step x -1) note)))))
    (advance run :budget budget)
    (values (reverse log) run)))

(deftest-parametrize a-source-is-drawn-from-the-generator
    ((seed)
     (0) (1) (5) (12345))
  ;; one draw below 3 a move step, and nothing else is drawn: 0 asks :A,
  ;; which has no move, then :B; 1 asks :B; 2 asks :C
  (let ((mirror (make-random-source seed)))
    (multiple-value-bind (asked run) (sources-asked seed 31)
      (ok (equal asked
                 (loop repeat 30
                       append (ecase (random-integer mirror 3)
                                (0 '(:a :b))
                                (1 '(:b))
                                (2 '(:c))))))
      ;; a source without a move costs no step
      (ok (eql (run-steps run) 31)))))

(deftest sources-by-the-number
  ;; seed 5: the draws below 3 are 1 2 0 0 0 1 2 1
  (ok (equal (sources-asked 5 9) '(:b :c :a :b :a :b :a :b :b :c :b)))
  (let ((mirror (make-random-source 5)))
    (ok (equal (loop repeat 8 collect (random-integer mirror 3))
               '(1 2 0 0 0 1 2 1)))))

(deftest the-next-source-is-asked-round-the-list
  ;; :C alone has a move: whichever source the draw picks, the others are
  ;; asked in the order of the list, round to the first, until :C answers
  (let* ((log '())
         (note (lambda (label) (push label log)))
         (run (make-run (far-problem)
                        :backend (backend :patience nil) :seed 3
                        :moves (list (labelled-source :a nil note)
                                     (labelled-source :b nil note)
                                     (labelled-source :c '(:step x 1) note))))
         (mirror (make-random-source 3)))
    (advance run :budget 13)
    (ok (equal (reverse log)
               (loop repeat 12
                     append (ecase (random-integer mirror 3)
                              (0 '(:a :b :c))
                              (1 '(:b :c))
                              (2 '(:c))))))))

(deftest when-no-source-has-a-move-the-run-is-finished
  ;; four moves in all, then every source is dry: the fifth asking goes
  ;; round all three and ends the run
  (let* ((log '())
         (left 4)
         (note (lambda (label) (push label log)))
         (give (lambda (move)
                 (lambda ()
                   (when (plusp left)
                     (decf left)
                     move))))
         (run (make-run (far-problem)
                        :backend (backend :patience nil) :seed 5
                        :moves (list (labelled-source :a nil note)
                                     (labelled-source :b (funcall give '(:step x 1)) note)
                                     (labelled-source :c (funcall give '(:step x -1)) note)))))
    (ok (eq (reason-of run :budget 20) :finished))
    ;; the start and four moves
    (ok (eql (run-steps run) 5))
    ;; seed 5 draws 1 2 0 0, then 0: :A, :B, :C, none with a move
    (ok (equal (reverse log) '(:b :c :a :b :a :b :a :b :c)))
    ;; finished is for good: nothing is asked again
    (ok (eq (reason-of run :budget 20) :finished))
    (ok (eql (length log) 9))
    (ok (eql (run-steps run) 5))
    (ok (eq (solution-status (run-solution run)) :budget))))

(deftest sources-that-never-have-a-move
  (let* ((asked 0)
         (dry (lambda (problem values random)
                (declare (ignore problem values random))
                (incf asked)
                nil))
         (run (make-run (line-problem) :backend (backend) :hint '((x . 5))
                                       :moves (list dry dry))))
    ;; the start is looked at; then both are asked once
    (ok (eq (reason-of run :budget 9) :finished))
    (ok (eql (run-steps run) 1))
    (ok (eql asked 2))
    (ok (eql (objective-of run) 6))))

(deftest built-in-sources-with-nothing-to-move
  ;; the knapsack has Booleans only: :STEP and :NUDGE have no move and draw
  ;; nothing, and the one draw for the source is one word whatever the
  ;; number of sources, so the run is the run on :FLIP alone, the default
  (flet ((shown (&rest keys)
           (multiple-value-bind (trail reason run)
               (apply #'trail-of (knapsack-problem) :backend (backend) :seed 0 :budget 60 keys)
             (list trail reason (statistics run)))))
    (let ((default (shown)))
      (ok (equal default
                 '(((1 . 0) (2 . 4) (3 . 6) (54 . 7) (59 . 10)) :budget
                   (:steps 60 :accepted 3 :improvements 5 :restarts 1))))
      (ok (equal (shown :moves '(:flip)) default))
      (ok (equal (shown :moves '(:step :flip :nudge)) default))
      (ok (equal (shown :moves '(:nudge :step :flip)) default)))
    ;; with nothing but those two there is no move at all
    (ok (equal (shown :moves '(:step :nudge))
               '(((1 . 0)) :finished (:steps 1 :accepted 0 :improvements 1 :restarts 0))))))

(deftest what-is-no-source-and-what-is-no-move
  ;; the protocol's conditions pass through, from the advance that asks
  (let ((run (make-run (knapsack-problem) :backend (backend) :moves '(:hop))))
    (ok (eql (run-steps run) 0))
    (let ((condition (handler-case (advance run :budget 5)
                       (optimize-syntax-error (condition) condition))))
      (ok (typep condition 'optimize-syntax-error))
      (ok (eq (optimize-syntax-error-form condition) :hop))))
  (let* ((run (make-run (knapsack-problem) :backend (backend)
                                           :moves (list (constantly '(:set zz 1)))))
         (condition (handler-case (advance run :budget 5)
                      (optimize-syntax-error (condition) condition))))
    (ok (typep condition 'optimize-syntax-error))
    (ok (equal (optimize-syntax-error-form condition) '(:set zz 1)))))

(deftest a-source-is-asked-with-the-problem-a-whole-point-and-the-generator
  (let* ((given '())
         (problem (cargo-problem))
         (source (lambda (problem values random)
                   (push (list problem values random) given)
                   (propose-move :flip problem values random)))
         (run (make-run problem :backend (backend) :seed 9 :moves (list source))))
    (advance run :budget 40)
    (ok (eql (length given) 39))
    (ok (loop for (asked-of values random) in given
              always (and (eq asked-of problem)
                          (equal (mapcar #'car values) '(a b c d e f g h))
                          (every #'rationalp (mapcar #'cdr values))
                          (typep random 'random-source))))
    ;; one generator for the whole run
    (ok (loop for (nil nil random) in given
              always (eq random (third (first given)))))
    ;; a function that asks :FLIP is the source :FLIP
    (ok (equal (trail-of problem :backend (backend) :seed 9 :budget 40 :moves (list source))
               (trail-of problem :backend (backend) :seed 9 :budget 40)))))

;;; A permutation by :SWAP moves

(deftest a-round-trip-by-swaps
  ;; the shortest of the 720 orders, by trying them all
  (let ((shortest (loop for order in (permutations '(1 2 3 4 5 6))
                        minimize (apply #'tour-length order)))
        (identity '((p1 . 1) (p2 . 2) (p3 . 3) (p4 . 4) (p5 . 5) (p6 . 6))))
    (ok (eql shortest 26))
    ;; 6 + 7 + 6 + 7 + 6 + 10
    (ok (eql (tour-length 1 2 3 4 5 6) 42))
    (dolist (strategy (strategies))
      (dolist (seed '(0 1 2))
        (let* ((orders '())
               (run (make-run (tour-problem)
                              :backend (backend :strategy strategy :patience 20)
                              :seed seed :hint identity :moves '(:swap)
                              :on-improve (lambda (solution)
                                            (push (point solution) orders)))))
          (advance run :budget 600)
          ;; the hint is the first incumbent
          (ok (equal (first (last orders)) '(1 2 3 4 5 6)))
          ;; a swap keeps a permutation, a restart is swaps too: every
          ;; incumbent is a round trip
          (ok (loop for order in orders
                    always (equal (sort (copy-list order) #'<) '(1 2 3 4 5 6))))
          (ok (eql (objective-of run) shortest)
              (format nil "~(~S~), seed ~D: ~A" strategy seed (objective-of run)))
          (when (eq strategy :hill-climbing)
            (ok (plusp (getf (statistics run) :restarts)))))))))
