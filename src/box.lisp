(in-package #:optimize-backend-local-search)

;;; Points inside the bounds, and the start of a search.
;;;
;;; Rules of this file.
;;; - A point is the protocol's ((name . number) ...) with every variable, in
;;;   declaration order. These functions return fresh lists and change none.
;;; - Bounds are kept, rows are searched through: every point the search looks
;;;   at went through INSIDE-BOUNDS first. An :INTEGER or :BOOLEAN value is
;;;   rounded with CL:ROUND (a half to the even one), raised to
;;;   (ceiling lower), then lowered to (floor upper); a real value is raised
;;;   to its lower bound, then lowered to its upper bound. An absent bound
;;;   does nothing. The order matters for a range without an integer: the
;;;   value ends at (floor upper), where the lower bound's row is broken.
;;; - Nothing here draws or evaluates.

(defun inside-value (variable value)
  "VALUE put inside the bounds of VARIABLE."
  (let ((lower (variable-lower variable))
        (upper (variable-upper variable)))
    (if (eq (variable-kind variable) :real)
        (progn
          (when (and lower (< value lower)) (setf value lower))
          (when (and upper (> value upper)) (setf value upper))
          value)
        (let ((value (round value)))
          (when (and lower (< value (ceiling lower))) (setf value (ceiling lower)))
          (when (and upper (> value (floor upper))) (setf value (floor upper)))
          value))))

(defun inside-bounds (problem point)
  "POINT, which names every variable of PROBLEM in order, with each value put
inside the bounds of its variable."
  (loop for variable in (problem-variables problem)
        for (name . value) in point
        collect (cons name (inside-value variable value))))

(defun start-point (problem hint)
  "Where a search of PROBLEM starts: per variable the number HINT gives it,
else 0, put inside the bounds. HINT is NIL or ((name . rational) ...)."
  (loop for variable in (problem-variables problem)
        for name = (variable-name variable)
        for pair = (assoc name hint)
        collect (cons name (inside-value variable (if pair (cdr pair) 0)))))
