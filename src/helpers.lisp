(in-package #:clos-sweeper)

(defun total-mine-count (grid)
  (let ((n (grid-size grid)))
    (floor (/ (* n n) 4))))

(defun flagged-cell-p (box)
  (member (state box) '(:flagged-mine :flagged-empty)))

(defun remaining-mine-count (&optional (grid (grid *model*)))
  (when grid
    (- (total-mine-count grid)
       (count-if #'flagged-cell-p (children grid)))))
