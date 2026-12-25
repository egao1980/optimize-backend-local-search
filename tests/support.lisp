(in-package #:optimize-backend-local-search/tests)

;;; optimize-backend-local-search: what the tests share. Only exported
;;; symbols of the backend, of optimize-protocol and of its acceptance and
;;; conformance systems are used.
;;;
;;; How a search is seen from outside, with the public interface only:
;;; - a black-box objective is a function, so one that notes its arguments
;;;   shows every point the search looked at, in order (one step, one call);
;;; - a source of moves is a function of (problem values random), so one that
;;;   notes VALUES shows the point the search stood at each time it asked;
;;; - a source that answers from a script makes every candidate the test's
;;;   own, and ends the run (:FINISHED) when the script is used up.

(defun run-tests ()
  "Run the tests of this package, then the heuristic conformance suite of
optimize-protocol on a LOCAL-SEARCH-BACKEND of each strategy, with the
suite's own relative gap and budget. True only when all of that passed. The
test-op of optimize-backend-local-search/tests calls this: ROVE:RUN-SUITE
returns NIL on failure and does not signal."
  (let* ((own (rove:run-suite '#:optimize-backend-local-search/tests))
         (suites (loop for strategy in (strategies)
                       collect (run-conformance
                                (make-instance 'local-search-backend :strategy strategy)
                                :suite :heuristic))))
    (format t "~&own tests: ~:[FAILED~;passed~]~%" own)
    (loop for strategy in (strategies)
          for passed in suites
          do (format t "heuristic suite, ~(~S~): ~:[FAILED~;passed~]~%" strategy passed))
    (and own (every #'identity suites) t)))

(defun strategies ()
  '(:hill-climbing :annealing :late-acceptance))

(defun backend (&rest options)
  "A fresh backend under test."
  (apply #'make-local-search-backend options))

(defun simplex ()
  "A fresh simplex backend: the exact answers the heuristic ones are judged
against."
  (make-instance 'simplex-backend))

(defun point (solution-or-values)
  "The numbers of a solution, or of ((name . number) ...), in order."
  (mapcar #'cdr (if (listp solution-or-values)
                    solution-or-values
                    (solution-values solution-or-values))))

(defvar *sink* nil
  "Where a test puts a value it has no use for, so that the call that made
it cannot be deleted by the compiler.")

(defun xs (points)
  "The first number of each of POINTS."
  (mapcar #'first points))

(defun statistics (run)
  (local-search-statistics run))

(defun objective-of (run)
  "The objective of the answer of RUN as it stands."
  (solution-objective (run-solution run)))

(defun reason-of (run &rest keys)
  "ADVANCE RUN with KEYS: the reason."
  (nth-value 1 (apply #'advance run keys)))

(defun without-keys (keys &rest names)
  "The plist KEYS without the keys NAMES."
  (loop for (key value) on keys by #'cddr
        unless (member key names)
          append (list key value)))

(defun lines (&rest lines)
  "LINES as one text, a newline between each two."
  (format nil "~{~A~^~%~}" lines))

;;; Watching a search

(defstruct (watch (:constructor make-watch (&optional script)))
  "What a watched search showed: SEEN, the argument lists of the objective,
and ASKED, the points at which a move was asked for, both newest first;
SCRIPT, the moves still to give."
  (seen '())
  (asked '())
  (script '()))

(defun seen (watch)
  "The points the objective was called with, oldest first."
  (reverse (watch-seen watch)))

(defun asked (watch)
  "The points at which the source was asked for a move, oldest first."
  (reverse (watch-asked watch)))

(defun watched-objective (watch function)
  "FUNCTION as a black-box objective that notes its arguments in WATCH."
  (lambda (&rest arguments)
    (push arguments (watch-seen watch))
    (apply function arguments)))

(defun scripted-source (watch)
  "A source of moves that notes the point it is asked at in WATCH and gives
the next move of the script of WATCH, NIL when there is none left. It draws
nothing."
  (lambda (problem values random)
    (declare (ignore problem random))
    (push (point values) (watch-asked watch))
    (pop (watch-script watch))))

(defun scripted-run (watch problem &rest keys &key options &allow-other-keys)
  "A run of PROBLEM on a backend made with OPTIONS whose one source of moves
is the script of WATCH. The other KEYS are MAKE-RUN's."
  (declare (ignore options))
  (apply #'make-run problem
         :backend (apply #'backend (getf keys :options))
         :moves (list (scripted-source watch))
         (without-keys keys :options)))

(defun trail-in (problem budgets &rest keys &key backend &allow-other-keys)
  "A run of PROBLEM on BACKEND advanced once per budget of BUDGETS: (values
trail reasons run), the trail as TRAIL-OF gives it."
  (declare (ignore backend))
  (let* ((trail '())
         (run nil))
    (setf run (apply #'make-run problem
                     :on-improve (lambda (solution)
                                   (push (cons (run-steps run) (solution-objective solution))
                                         trail))
                     keys))
    (let ((reasons (loop for budget in budgets
                         collect (reason-of run :budget budget))))
      (values (reverse trail) reasons run))))

(defun trail-of (problem &rest keys &key backend (budget 1000) &allow-other-keys)
  "A run of PROBLEM on BACKEND advanced once with BUDGET: (values trail
reason run), the trail being ((steps . objective) ...) for each incumbent
ON-IMPROVE saw, oldest first, with the steps the run had taken then."
  (declare (ignore backend))
  (multiple-value-bind (trail reasons run)
      (apply #'trail-in problem (list budget) (without-keys keys :budget))
    (values trail (first reasons) run)))

;;; Problems

(defun line-cost (x)
  "A landscape over 0..10 with two valleys: a plateau of 3 at 2 and 3, a
ridge of 5 and 6 at 4 and 5, and the bottom, 0, at 8."
  (aref #(6 4 3 3 5 6 2 1 0 1 2) x))

(defun line-problem (&optional (function 'line-cost))
  "Minimise FUNCTION, a black box, over one integer X in [0, 10]."
  (make-problem :variables '((x :kind :integer :lower 0 :upper 10))
                :objective `(:minimize (:function ,function (x)))))

(defun knapsack-problem ()
  "Maximise 5a + 4b + 3c + 2d over Booleans on cap: 2a + 3b + c + 2d <= 5.
The optimum is 10 at (1 0 1 1); (1 1 0 0), worth 9, is the best point with
B in it, and no single flip of it is a better point."
  (make-problem :variables '((a :kind :boolean) (b :kind :boolean)
                             (c :kind :boolean) (d :kind :boolean))
                :constraints '((:constraint cap (<= (+ (* 2 a) (* 3 b) c (* 2 d)) 5)))
                :objective '(:maximize (+ (* 5 a) (* 4 b) (* 3 c) (* 2 d)))))

(defun conflict-problem ()
  "lo: x >= 5 against hi: x <= 3 over an integer X in [0, 9]: no point. X
breaks the two rows by 5 - x at 3 and below, by 2 at 3, 4 and 5."
  (make-problem :variables '((x :kind :integer :lower 0 :upper 9))
                :constraints '((:constraint lo (>= x 5))
                               (:constraint hi (<= x 3)))))

(defun cargo-problem ()
  "A knapsack of eight items on hold: the weights are at most 13. The exact
optimum, by branch and bound, is 27."
  (make-problem :variables (loop for name in '(a b c d e f g h)
                                 collect (list name :kind :boolean))
                :constraints '((:constraint hold
                                            (<= (+ (* 6 a) (* 5 b) (* 5 c) (* 4 d)
                                                   (* 4 e) (* 3 f) (* 2 g) (* 2 h))
                                                13)))
                :objective '(:maximize (+ (* 12 a) (* 11 b) (* 9 c) (* 8 d)
                                          (* 7 e) (* 5 f) (* 4 g) (* 3 h)))))

(defun roster-problem ()
  "An assignment of three people to three shifts, each person one shift and
each shift one person: nine Booleans under six equalities, so the point of
all zeros is not a point. The exact optimum is 12."
  (make-problem :variables (loop for name in '(a1 a2 a3 b1 b2 b3 c1 c2 c3)
                                 collect (list name :kind :boolean))
                :constraints '((:constraint a (= (+ a1 a2 a3) 1))
                               (:constraint b (= (+ b1 b2 b3) 1))
                               (:constraint c (= (+ c1 c2 c3) 1))
                               (:constraint one (= (+ a1 b1 c1) 1))
                               (:constraint two (= (+ a2 b2 c2) 1))
                               (:constraint three (= (+ a3 b3 c3) 1)))
                :objective '(:minimize (+ (* 4 a1) (* 2 a2) (* 8 a3)
                                          (* 4 b1) (* 3 b2) (* 7 b3)
                                          (* 3 c1) (* 1 c2) (* 6 c3)))))

(defun dunes (x y)
  "(x^2 - 1)^2 + (y - 1/2)^2: not convex; 0 at (1 1/2) and (-1 1/2) and
nowhere else."
  (+ (expt (- (* x x) 1) 2) (expt (- y 1/2) 2)))

(defun dunes-problem ()
  "Minimise DUNES, a black box, over reals X and Y in [-2, 2]."
  (make-problem :variables '((x :lower -2 :upper 2) (y :lower -2 :upper 2))
                :objective '(:minimize (:function dunes (x y)))))

(defun hump-problem ()
  "Maximise x^2 - 6x, a formula that is not convex to maximise, over an
integer X in [0, 10]: 0 at 0, below 0 up to 5, 0 at 6 and 40, the most, at
10."
  (make-problem :variables '((x :kind :integer :lower 0 :upper 10))
                :objective '(:maximize (+ (* x x) (* -6 x)))))

(defparameter *towns* '((0 . 0) (5 . 1) (1 . 4) (6 . 5) (2 . 2) (4 . 6))
  "Six towns on a grid, numbered from 1.")

(defun tour-length (&rest order)
  "The length of the round trip through the towns in ORDER, by streets
(the sum of |dx| + |dy|)."
  (loop for (from to) on (append order (list (first order)))
        while to
        sum (destructuring-bind (x1 . y1) (nth (1- from) *towns*)
              (destructuring-bind (x2 . y2) (nth (1- to) *towns*)
                (+ (abs (- x1 x2)) (abs (- y1 y2)))))))

(defun tour-problem ()
  "Minimise TOUR-LENGTH, a black box, over six integers in [1, 6]: a round
trip when they are a permutation, which :SWAP moves keep."
  (make-problem :variables (loop for name in '(p1 p2 p3 p4 p5 p6)
                                 collect (list name :kind :integer :lower 1 :upper 6))
                :objective '(:minimize (:function tour-length (p1 p2 p3 p4 p5 p6)))))

(defun permutations (items)
  (if (null items)
      '(())
      (loop for item in items
            append (mapcar (lambda (rest) (cons item rest))
                           (permutations (remove item items))))))

(defun mixed-problem (function)
  "Minimise FUNCTION, a black box, over a Boolean A, an integer N in
[3, 9], an integer M in [-9, -2], a real R in [1/2, 4], a free real S and
an integer U from 5/2 up: every kind of bound, and no row."
  (make-problem :variables '((a :kind :boolean)
                             (n :kind :integer :lower 3 :upper 9)
                             (m :kind :integer :lower -9 :upper -2)
                             (r :lower 1/2 :upper 4)
                             (s)
                             (u :kind :integer :lower 5/2))
                :objective `(:minimize (:function ,function (a n m r s u)))))

(defun far-problem ()
  "far: x >= 20 over an integer X in [0, 10], no objective: no point, and
X breaks far by 20 - x."
  (make-problem :variables '((x :kind :integer :lower 0 :upper 10))
                :constraints '((:constraint far (>= x 20)))))
