(in-package #:clos-sweeper)

;;; ====================== classes =============================================
(defclass/std model (set-unbound-slots-mixin)
  ((selection :type string)
   (width     :type (or null integer)
              :documentation "Canvas width")
   (height    :type (or null integer)
              :documentation "Canvas height")
   (mouse-x   :type (or null integer))
   (mouse-y   :type (or null integer))
   (button-1  :type (or null T))
   (button-2  :type (or null T))
   (button-3  :type (or null T))
   (grid      :type grid
              :documentation "the grid with boxes that may contain mines"
              :std (build-grid))
   (dark-mode :type (or null T)))
  (:metaclass checked-class))

(defun init-model (&optional (width 400) (height 420) (grid-size 8))
  (setf *model* (make-instance 'model
                               :selection "start uncovering mines"
                               :width width
                               :height height
                               :grid (build-grid grid-size)))
  *model*)

(defclass/std box (rel)
  ((top-left-x)
   (top-left-y)
   (bottom-right-x)
   (bottom-right-y)
   (state))) ; covered-empty=nil, covered-mine, empty, flagged-mine, exploded-mine

(defclass/std grid (box)
  ((grid-size)
   (cell-index :std (make-hash-table :test #'equal))))

(defun build-box (class id x y w h)
  (make-instance class
                 :id id
                 :top-left-x x
                 :top-left-y y
                 :bottom-right-x (+ x w)
                 :bottom-right-y (+ y h)))

(defclass/std rel ()
  ((id)
   (parent)
   (children)))

(defun model-dimension (reader &optional (default 20))
  (or (and *model* (funcall reader *model*)) default))

(defun box-row (box)
  (second (id box)))

(defun box-col (box)
  (third (id box)))

(defun cell-key (row col)
  (cons row col))

(defun box-at (grid row col)
  (gethash (cell-key row col) (cell-index grid)))

(defun sync-grid-bounds (grid)
  (let* ((max-idx (1- (grid-size grid)))
         (tl (box-at grid 0 0))
         (br (box-at grid max-idx max-idx)))
    (when (and tl br)
      (setf (top-left-x grid) (top-left-x tl)
            (top-left-y grid) (top-left-y tl)
            (bottom-right-x grid) (bottom-right-x br)
            (bottom-right-y grid) (bottom-right-y br)))
    grid))

(defun build-grid (&optional (size 8))
  (let* ((offset-x 50)
         (offset-y 54)
         (grid-size (if (member size '(8 16 32))
                        size
                        (error "Unexpected size ~S" size)))
         (dist (* 0.8 (min (model-dimension #'width)
                           (model-dimension #'height))))
         (tile-size (* 0.70 dist))
         (mines-count (floor (/ (expt grid-size 2) 4)))
         (parent (make-instance 'grid
                                :id :GRID
                                :top-left-x offset-x
                                :top-left-y offset-y
                                :bottom-right-x (+ offset-x (* (1- grid-size) dist) tile-size)
                                :bottom-right-y (+ offset-y (* (1- grid-size) dist) tile-size)
                                :grid-size grid-size)))
    (loop for r from 0 below grid-size do
      (loop for c from 0 below grid-size do
        (let* ((k (list :id r c))
               (x (+ offset-x (* c dist)))
               (y (+ offset-y (* r dist)))
               (box (build-box 'box k x y tile-size tile-size)))
          (add-child parent box)
          (setf (gethash (cell-key r c) (cell-index parent)) box))))

    (let ((*random-state* (make-random-state T)))
      (loop for b in (subseq (alexandria:shuffle (copy-list (children parent))) 0 mines-count)
            do (setf (state b) :covered-mine)))
    (sync-grid-bounds parent)))

;;; ----------------- hash relations -------------------------------------------
(defclass/std hrel ()
  ((id)
   (parent)
   (children :std (make-hash-table))))

(defmethod add-child ((parent hrel) (child hrel))
  (setf (parent child) parent
        (gethash (id child) (children parent)) child))

;;; ======================== methods ===========================================
(defmethod set-mouse ((model model) args)
  (setf (mouse-x model) (when (first args) (values (round (first args))))
        (mouse-y model) (when (first args) (values (round (second args))))))

(defmethod mouse-over-p ((box box))
  (coordinates-within-p box
                        (mouse-x *model*)
                        (mouse-y *model*)))

(defmethod coordinates-within-p ((box box) x y)
  (and x
       y
       (<= (top-left-x box) x (bottom-right-x box))
       (<= (top-left-y box) y (bottom-right-y box))))

(defmethod width ((box box))
  (- (bottom-right-x box) (top-left-x box)))

(defmethod height ((box box))
  (- (bottom-right-y box) (top-left-y box)))

;;; for testing
(defmethod middle ((box box))
  (list
   (+ (top-left-x box)
      (/ (width box) 2))
   (+ (top-left-y box)
      (/ (height box) 2))))

(defmethod %rectangle ((box box))
  (cairo:rectangle (top-left-x box)
                   (top-left-y box)
                   (width box)
                   (height box)))

(defun fill-and-stroke-box (box)
  (%rectangle box)
  (cairo:stroke-preserve)
  (cairo:fill-path))

(defun covered-empty-p (box)
  "True when BOX is an unrevealed cell without a mine."
  (null (state box)))

(defun covered-mine-p (box)
  "True when BOX contains an unrevealed, unflagged mine."
  (eq :covered-mine (state box)))

(defun uncovered-p (box)
  "True when BOX has already been revealed as empty/safe."
  (eq :empty (state box)))

(defun exploded-p (box)
  "True when BOX contains a detonated mine."
  (eq :exploded-mine (state box)))

(defun flagged-mine-p (box)
  "True when BOX is flagged and actually contains a mine."
  (eq :flagged-mine (state box)))

(defun flagged-empty-p (box)
  "True when BOX is flagged but does not contain a mine."
  (eq :flagged-empty (state box)))

(defun mine-p (box)
  "True when BOX contains a mine in any state."
  (member (state box) '(:covered-mine :flagged-mine :exploded-mine)))

(defmethod neighbours ((box box))
  (let* ((grid (parent box))
         (r (box-row box))
         (c (box-col box))
         (result '()))
    (when grid
      (dolist (dr '(-1 0 1))
        (dolist (dc '(-1 0 1))
          (unless (and (zerop dr) (zerop dc))
            (let ((nb (box-at grid (+ r dr) (+ c dc))))
              (when nb
                (push nb result)))))))
    (nreverse result)))

(defun adjacent-mine-count (box)
  (count-if #'mine-p (neighbours box)))

(defmethod render ((box box))
  ;; https://drafts.csswg.org/css-color/#named-colors
  (set-rgba
   (if (null (state box))
       "olive"
       (ecase (state box)
         (:empty         "green")
         (:covered-mine  "olive")
         (:flagged-mine  "pink")
         (:flagged-empty "purple")
         (:exploded-mine "orangered"))))
  (fill-and-stroke-box box)

  (let ((cnt (format nil "~A" (adjacent-mine-count box))))
    (when (and (eq (state box) :empty)
               (not (string= cnt "0")))
      (cairo:select-font-face "Ubuntu Mono" :normal :bold)
      (cairo:set-font-size (height box))
      (multiple-value-bind (xb yb width height)
          (cairo:text-extents cnt)
        (declare (ignore xb yb width height)))
      (cairo:set-source-rgb 0 0 0)
      (cairo:move-to (1+ (top-left-x box)) (1- (bottom-right-y box)))
      (cairo:show-text cnt)))

  (when (mouse-over-p box)
    (%rectangle box)
    (set-rgba (if (button-1 *model*)
                  "blue"
                  (if (member (state box) '(nil :empty :covered-mine))
                      "orange"
                      "green")))
    (cairo:stroke))

  (loop for c in (children box) do (render c)))

(defmethod render ((box grid))
  (set-rgba
   (if (dark-mode *model*)
       (if (mouse-over-p box)
           (if (button-1 *model*) "#111" "black")
           "#222")
       (if (mouse-over-p box)
           (if (button-1 *model*) "#eee" "white")
           "#ddd")))
  (fill-and-stroke-box box)
  (loop for c in (children box) do (render c)))

(defmethod resize-grid ((grid grid))
  (let* ((w (float (model-dimension #'width) 1.0d0))
         (h (float (model-dimension #'height) 1.0d0))
         (n (grid-size grid))
         (offset-y 54.0d0)
         (bottom-margin 28.0d0)
         (avail-h (max 1.0d0 (- h offset-y bottom-margin)))
         (minsize (min w avail-h))
         (dist (* 0.90 (/ minsize n)))
         (tile-size (* 0.75 dist))
         (horizontal-center (/ w 2.0d0))
         (offset-x (- horizontal-center (* (/ n 2.0d0) dist))))
    (loop for r from 0 below n do
      (loop for c from 0 below n do
        (let ((box (box-at grid r c))
              (tx (+ offset-x (* c dist)))
              (ty (+ offset-y (* r dist))))
          (when box
            (setf (top-left-x box) tx
                  (top-left-y box) ty
                  (bottom-right-x box) (+ tx tile-size)
                  (bottom-right-y box) (+ ty tile-size))))))
    (sync-grid-bounds grid)))

(defmethod add-child ((parent rel) (child rel))
  (setf (parent child) parent
        (children parent) (cons child (children parent)))
  child)
