;; Run from the repository root with SBCL --script.
;; Only the sequential entry point is tested. These symbols let the reader load
;; the unused parallel function without installing the server dependencies.
(defpackage :lparallel (:use :cl) (:export :future :force))
(load "src/connect-4.lisp")
(load "src/heuristic.lisp")
(load "src/minimax.lisp")

(defparameter *fixtures*
  '(("empty" ()) ("opening" (3 2 3 4))
    ("midgame" (3 2 4 3 2 4 1 5))
    ("win" (0 6 1 6 2 5)) ("block" (6 0 6 1 5 2))))

(defparameter *depths* (if (second sb-ext:*posix-argv*) '(2 4) '(2 4 6)))
(defparameter *repeats* 5)
(when (second sb-ext:*posix-argv*) (load (second sb-ext:*posix-argv*)))

(format t "[")
(let ((first t))
  (dolist (fixture *fixtures*)
    (let ((board (make-empty-board)) (player 'x))
      (dolist (col (second fixture))
        (setf board (make-move board player col) player (opposite player)))
      (dolist (depth *depths*)
        (let ((*max-depth* depth) (*static-evaluations* 0))
          (minimax-a-b board 0 player)
          (let ((times nil) (column nil) (score nil) (evaluations nil))
            (dotimes (i *repeats*)
              (setf *static-evaluations* 0)
              (let ((start (get-internal-real-time)))
                (multiple-value-bind (next col value) (minimax-a-b board 0 player)
                  (declare (ignore next))
                  (setf column col score value evaluations *static-evaluations*))
                (push (* 1000.0d0 (/ (- (get-internal-real-time) start)
                                    internal-time-units-per-second)) times)))
            (unless first (format t ",~%"))
            (setf first nil)
            (format t "{\"fixture\":~s,\"depth\":~d,\"column\":~a,\"score\":~,8f,\"evaluations\":~d,\"heuristicX\":~,8f,\"heuristicO\":~,8f,\"samplesMs\":[~{~,3f~^,~}]}"
                    (first fixture) depth (or column "null") score evaluations
                    (heuristic board 'x) (heuristic board 'o) (reverse times))))))))
(format t "]~%")
