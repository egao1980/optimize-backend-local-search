(in-package #:optimize-backend-local-search)

;;; Finding a move, and walking along moves.
;;;
;;; Rules of this file.
;;; - Moves come from the sources the run was given, through PROPOSE-MOVE,
;;;   and are applied with APPLY-MOVE: there is no private table of moves.
;;; - The draws, in order: one (random-integer random n) below the number N
;;;   of sources, also when N is 1, picks the source asked first; then that
;;;   source's own draws. A source that answers NIL passes to the next in the
;;;   list, round to the first, without another draw of ours. No source: no
;;;   draw.
;;; - NIL from every source is NIL here: the caller finishes the run.
;;; - Nothing here evaluates an objective: the points of a walk are not
;;;   looked at.
;;; - Conditions of PROPOSE-MOVE and APPLY-MOVE pass through.

(defun find-move (sources problem point random)
  "A move at POINT from the simple vector SOURCES, or NIL when none has one."
  (let ((count (length sources)))
    (unless (zerop count)
      (loop with first = (random-integer random count)
            for offset below count
            for source = (svref sources (mod (+ first offset) count))
            for move = (propose-move source problem point random)
            when move return move))))

(defun walk (sources problem point moves random)
  "The point MOVES moves in a row lead to from POINT, each found at the point
the one before led to and put inside the bounds, and T; NIL and NIL when no
source had a move on the way."
  (dotimes (i moves (values point t))
    (let ((move (find-move sources problem point random)))
      (unless move
        (return (values nil nil)))
      (setf point (inside-bounds problem (apply-move problem point move))))))
