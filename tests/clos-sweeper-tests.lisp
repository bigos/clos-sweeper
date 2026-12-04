;; https://lispcookbook.github.io/cl-cookbook/testing.html

(in-package #:clos-sweeper-test)

(setf fiveam:*on-error* (if T
                            :backtrace
                            :debug)) ; for debugging

(def-suite clos-sweeper-suite
  :description "suite to hold other suites and tests")

(in-suite clos-sweeper-suite)

(test grid-building
  "test building grid with default and explicit sizes"
  (init-model)
  (let ((b (build-grid)))
    (is (not (null b)))
    (is (typep b 'grid))
    (is (= (* 8 8) (length (children b)))))
  (let ((b (build-grid 8)))
    (is (not (null b)))
    (is (typep b 'grid))
    (is (= (* 8 8) (length (children b)))))

  (signals error (build-grid 15))

  (let ((b (build-grid 16)))
    (is (not (null b)))
    (is (typep b 'grid))
    (is (= (* 16 16) (length (children b)))))

  (signals error (build-grid 17))

  (let ((b (build-grid 32)))
    (is (not (null b)))
    (is (typep b 'grid))
    (is (= (* 32 32) (length (children b))))))

(defun cleanup-simulated-drawings ()
  (let ((pattern (merge-pathnames "cairo-simulate-drawing*.png"
                                  (uiop:temporary-directory))))
    (dolist (path (directory pattern))
      (ignore-errors (delete-file path)))))

(test grid-clicking
  "test uncovering empty cells (including flood-fill), flagging mines, winning, and drawing"
  (init-model)
  (de-resize 400 415)

  (let ((b (build-grid)))
    (is (not (null b)))
    (is (typep b 'grid))
    (is (= (* 8 8) (length (children b)))))

  (de-enter 0 0)
  (is (equalp (selection *model*) "start uncovering mines"))

  (let ((lmb 1)
        (rmb 3)
        (empty-ones   (serapeum:filter (lambda (c) (null (state c))) (children (grid *model*))))
        (hidden-mines (serapeum:filter (lambda (c) (eq (state c) :covered-mine)) (children (grid *model*)))))
    (is (= 64 (+ (length empty-ones) (length hidden-mines))))
    (is (= 16 (length hidden-mines)))

    ;; Click first empty cell; flood-fill may also uncover adjacent empty cells
    (apply #'de-motion (middle (first empty-ones)))
    (apply #'de-pressed  (cons lmb (middle (first empty-ones))))
    (apply #'de-released (cons lmb (middle (first empty-ones))))
    (is (eq (state (first empty-ones)) :empty))

    ;; Flag first hidden mine
    (apply #'de-motion (middle (first hidden-mines)))
    (apply #'de-pressed  (cons rmb (middle (first hidden-mines))))
    (apply #'de-released (cons rmb (middle (first hidden-mines))))
    (is (eq (state (first hidden-mines)) :flagged-mine))
    (is (equalp (selection *model*) "Uncover 15 mines more"))

    ;; Uncover any remaining unrevealed empty cells
    (loop for c in (rest empty-ones) do
      (when (null (state c))
        (apply #'de-motion (middle c))
        (apply #'de-pressed  (cons lmb (middle c)))
        (apply #'de-released (cons lmb (middle c))))
      (is (eq (state c) :empty)))

    ;; Flag remaining hidden mines
    (loop for c in (rest hidden-mines) do
      (apply #'de-motion (middle c))
      (apply #'de-pressed  (cons rmb (middle c)))
      (apply #'de-released (cons rmb (middle c)))
      (is (eq (state c) :flagged-mine)))

    (is (equalp (selection *model*) "You won!!!")))

  (simulate-draw-func (width *model*) (height *model*))
  (cleanup-simulated-drawings))

(test mine-explosion
  "test uncovering a mine sets state to :exploded-mine and status to You lost!!!"
  (init-model)
  (let ((mine (find-if (lambda (c) (eq (state c) :covered-mine))
                       (children (grid *model*)))))
    (is (not (null mine)))
    (apply #'de-motion (middle mine))
    (apply #'de-pressed (cons 1 (middle mine)))
    (apply #'de-released (cons 1 (middle mine)))
    (is (eq :exploded-mine (state mine)))
    (is (equalp "You lost!!!" (selection *model*)))))

(test flag-toggling
  "test toggling flags on and off for empty and mine cells"
  (init-model)
  (let ((empty-cell (find-if (lambda (c) (null (state c)))
                             (children (grid *model*))))
        (mine-cell  (find-if (lambda (c) (eq (state c) :covered-mine))
                             (children (grid *model*)))))
    (is (not (null empty-cell)))
    (is (not (null mine-cell)))

    ;; Empty cell: nil -> :flagged-empty -> nil
    (apply #'de-motion (middle empty-cell))
    (apply #'de-pressed (cons 3 (middle empty-cell)))
    (is (eq :flagged-empty (state empty-cell)))
    (apply #'de-pressed (cons 3 (middle empty-cell)))
    (is (null (state empty-cell)))

    ;; Mine cell: :covered-mine -> :flagged-mine -> :covered-mine
    (apply #'de-motion (middle mine-cell))
    (apply #'de-pressed (cons 3 (middle mine-cell)))
    (is (eq :flagged-mine (state mine-cell)))
    (apply #'de-pressed (cons 3 (middle mine-cell)))
    (is (eq :covered-mine (state mine-cell)))))

(test resize-and-mouse-leave
  "test resizing model/grid and clearing mouse coordinates on leave"
  (init-model 400 420 8)
  (de-enter 120 140)
  (is (= 120 (mouse-x *model*)))
  (is (= 140 (mouse-y *model*)))

  (de-leave)
  (is (null (mouse-x *model*)))
  (is (null (mouse-y *model*)))

  (de-resize 640 480)
  (is (= 640 (width *model*)))
  (is (= 480 (height *model*)))
  (is (= 8 (grid-size (grid *model*)))))

(test menu-actions
  "test dark-mode bool menu and new-game-size radio menu"
  (init-model)
  (is (null (dark-mode *model*)))

  (de-menu-bool "dark-mode" 1)
  (is (eq T (dark-mode *model*)))

  (de-menu-bool "dark-mode" 0)
  (is (null (dark-mode *model*)))

  (de-menu-radio "new-game-size" "MEDIUM")
  (is (= 16 (grid-size (grid *model*))))
  (is (= (* 16 16) (length (children (grid *model*)))))

  (de-menu-radio "new-game-size" "LARGE")
  (is (= 32 (grid-size (grid *model*))))
  (is (= (* 32 32) (length (children (grid *model*)))))

  (de-menu-radio "new-game-size" "SMALL")
  (is (= 8 (grid-size (grid *model*))))
  (is (= (* 8 8) (length (children (grid *model*))))))

(test remaining-mines
  "test remaining mine counter across flagging, unflagging, over-flagging, and grid sizes"
  (init-model 400 420 8)
  (is (= 16 (remaining-mine-count)))

  (let ((empty-cell (find-if (lambda (c) (null (state c)))
                             (children (grid *model*))))
        (mine-cell  (find-if (lambda (c) (eq (state c) :covered-mine))
                             (children (grid *model*)))))
    (apply #'de-motion (middle empty-cell))
    (apply #'de-pressed (cons 3 (middle empty-cell)))
    (is (= 15 (remaining-mine-count)))

    (apply #'de-motion (middle mine-cell))
    (apply #'de-pressed (cons 3 (middle mine-cell)))
    (is (= 14 (remaining-mine-count)))

    ;; Unflag empty cell -> back to 15
    (apply #'de-motion (middle empty-cell))
    (apply #'de-pressed (cons 3 (middle empty-cell)))
    (is (= 15 (remaining-mine-count))))

  ;; Over-flagging 17 cells on an 8x8 board drops counter to -1
  (loop for cell in (subseq (children (grid *model*)) 0 17) do
    (unless (flagged-cell-p cell)
      (apply #'de-motion (middle cell))
      (apply #'de-pressed (cons 3 (middle cell)))))
  (is (= -1 (remaining-mine-count)))

  (de-menu-radio "new-game-size" "MEDIUM")
  (is (= 64 (remaining-mine-count)))

  (de-menu-radio "new-game-size" "LARGE")
  (is (= 256 (remaining-mine-count))))
