;; Run the project's AI search directly, without HTTP, Redis, or game policy.
(require :asdf)
(asdf:load-system :lparallel)

(let ((root (merge-pathnames "../../../" (uiop:pathname-directory-pathname *load-truename*))))
  (dolist (file '("src/connect-4.lisp" "src/heuristic.lisp" "src/minimax.lisp"))
    (load (merge-pathnames file root))))

(defparameter *fixtures*
  '(("empty" ())
    ("opening" (3 2 3 4))
    ("midgame" (3 2 4 3 2 4 1 5))
    ("win" (0 6 1 6 2 5))
    ("block" (6 0 6 1 5 2))))

(defun exhaustive-negamax (board player remaining)
  (if (or (zerop remaining) (won? board 'x) (won? board 'o) (drawn? board))
      (progn
        (incf *static-evaluations*)
        (values nil nil (static board player)))
      (let ((column nil)
            (score -99999))
        (dolist (move (movegen board player))
          (let ((value (- (nth-value 2
                             (exhaustive-negamax (make-move board player move)
                                                 (opposite player) (1- remaining))))))
            (when (> value score)
              (setf column move score value))))
        (values nil column score))))

(defun search-history (moves depth mode)
  (let* ((start (get-internal-real-time))
         (board (make-empty-board))
         (player 'x)
         (*max-depth* depth)
         (*static-evaluations* 0)
         (*tt* (unless (eq mode :oracle) (make-array +tt-size+ :initial-element nil))))
    (dolist (move moves)
      (setf board (make-move board player move)
            player (opposite player)))
    (multiple-value-bind (next column score)
        (ecase mode
          (:project (if (>= depth 4)
                        (minimax-a-b-parallel board player)
                        (minimax-a-b board 0 player)))
          (:serial (minimax-a-b board 0 player))
          (:oracle (exhaustive-negamax board player depth)))
      (declare (ignore next))
      (values column score *static-evaluations*
              (/ (* 1000d0 (- (get-internal-real-time) start))
                 internal-time-units-per-second)))))

(defun median (samples)
  (let* ((sorted (sort samples #'<))
         (count (length sorted))
         (middle (floor count 2)))
    (if (oddp count)
        (elt sorted middle)
        (/ (+ (elt sorted (1- middle)) (elt sorted middle)) 2))))

(destructuring-bind (&optional (rounds-arg "5") (workers-arg "4") (mode-arg "project"))
    (uiop:command-line-arguments)
  (let ((rounds (parse-integer rounds-arg))
        (workers (parse-integer workers-arg))
        (mode (find mode-arg '(:project :serial :oracle) :test #'string-equal)))
    (assert (<= 1 rounds 20))
    (assert (>= workers 2))
    (assert mode () "Expected project, serial, or oracle")
    (let ((lparallel:*kernel* (lparallel:make-kernel workers)))
      (unwind-protect
          (progn
            (format t "fixture,depth,column,score,evaluations,medianMs~%")
            (loop for (name moves) in *fixtures* do
              (loop for depth in '(2 4 6) do
                (multiple-value-bind (column score evaluations) (search-history moves depth mode)
                  (let ((times (loop repeat rounds
                                     collect (nth-value 3 (search-history moves depth mode)))))
                    ;; Use a double only for printing the exact single-float result.
                    (format t "~A,~D,~D,~,15F,~D,~,6F~%"
                            name depth column (coerce score 'double-float) evaluations
                            (median times)))))))
        (lparallel:end-kernel :wait t)))))
