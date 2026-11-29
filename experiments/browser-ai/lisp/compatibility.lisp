;; JSCL LOGXOR uses JS bitwise integers. Pack two 26-bit lanes into
;; one exact JS number so the original TT can still compare and index hashes.
(defconstant +hash-lane-size+ 67108864)

(defun browser-zobrist-keys ()
  (let ((keys (make-array '(7 6 2)))
        (state 1))
    (flet ((next-lane ()
             (setq state (mod (* state 48271) 2147483647))
             (mod state +hash-lane-size+)))
      (dotimes (col 7)
        (dotimes (row 6)
          (dotimes (piece 2)
            (setf (aref keys col row piece)
                  (+ (* (next-lane) +hash-lane-size+) (next-lane)))))))
    keys))

(defun xor-board-hash (a b)
  (+ (* +hash-lane-size+
        (logxor (floor a +hash-lane-size+) (floor b +hash-lane-size+)))
     (logxor (mod a +hash-lane-size+) (mod b +hash-lane-size+))))

;; Match the native single-float operations in HEURISTIC.
(defparameter *round-single* (jscl:oget jscl::*root* "Math" "fround"))
