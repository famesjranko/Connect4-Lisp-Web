(defun replay-history (moves)
  (let ((board (make-empty-board))
        (turn 'x))
    (dotimes (index (length moves))
      (when (won? board (opposite turn))
        (return-from replay-history (values nil :game-over)))
      (let ((next (make-move board turn (aref moves index))))
        (unless next
          (return-from replay-history (values nil :column-full)))
        (setq board next
              turn (opposite turn))))
    (values board turn)))

(defun browser-search (moves depth)
  (multiple-value-bind (board turn) (replay-history moves)
    (if board
        (let ((*max-depth* depth)
              (*static-evaluations* 0))
          (multiple-value-bind (next column score) (minimax-a-b board 0 turn)
            (vector column score *static-evaluations*)))
        turn)))

(defun browser-evaluate (moves player)
  (multiple-value-bind (board turn) (replay-history moves)
    (if board (static board player) turn)))
