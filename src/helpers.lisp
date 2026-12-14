(in-package #:clos-sweeper)

(defun total-mine-count (grid)
  (let ((n (grid-size grid)))
    (floor (/ (* n n) 4))))

(defun flagged-cell-p (box)
  (or (flagged-mine-p box)
      (flagged-empty-p box)))

(defun remaining-mine-count (&optional (grid (grid *model*)))
  (when grid
    (- (total-mine-count grid)
       (count-if #'flagged-cell-p (children grid)))))

(defun summarize-grid-states (&optional (grid (grid *model*)))
  "Return (values covered-mines exploded-mines unrevealed-safe) for GRID."
  (let ((covered-mines 0)
        (exploded-mines 0)
        (unrevealed-safe 0))
    (when grid
      (dolist (c (children grid))
        (cond
          ((covered-mine-p c)              (incf covered-mines))
          ((exploded-p c)                  (incf exploded-mines))
          ((or (covered-empty-p c)
               (flagged-empty-p c))        (incf unrevealed-safe)))))
    (values covered-mines exploded-mines unrevealed-safe)))
