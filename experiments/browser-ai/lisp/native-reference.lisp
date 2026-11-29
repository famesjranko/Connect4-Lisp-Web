;; Read the original files and run only the sequential entry point.
(load "../../../src/connect-4.lisp")
(load "../../../src/heuristic.lisp")
(defpackage :lparallel (:export :future :force))
(with-open-file (source "../../../src/minimax.lisp")
  (loop for form = (read source nil nil)
        while form
        unless (and (eq (car form) 'defun)
                    (eq (second form) 'minimax-a-b-parallel))
          do (eval form)))

(defun reference-board (moves)
  (let ((board (make-empty-board))
        (turn 'x))
    (dolist (column moves (values board turn))
      (setq board (make-move board turn column)
            turn (opposite turn)))))

;; Input is a Lisp list of (fixture-name move-list) pairs. A double-float
;; conversion exposes the single-float value without rounding its printed digits.
(loop for (name moves) in (read *standard-input*)
      do (multiple-value-bind (board turn) (reference-board moves)
           (format t "~a evaluate x=~,17F o=~,17F~%"
                   name (coerce (static board 'x) 'double-float)
                   (coerce (static board 'o) 'double-float))
           (dolist (depth '(2 4 6))
             (let ((*max-depth* depth)
                   (*static-evaluations* 0))
               (multiple-value-bind (next column score) (minimax-a-b board 0 turn)
                 (format t "~a depth=~d column=~a score=~,17F evaluations=~d~%"
                         name depth column (coerce score 'double-float)
                         *static-evaluations*))))))
