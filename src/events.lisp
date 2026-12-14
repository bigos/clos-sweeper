(in-package #:clos-sweeper)

;;; ================================= All GUI Events ===========================

;;; these functions are for REPL convenience to play with handling the events
(defun de-menu-simple (action-name)           (process-event :menu-simple action-name))
(defun de-menu-bool   (action-name bool01)    (process-event :menu-bool   action-name bool01))
(defun de-menu-radio  (action-name radiostr)  (process-event :menu-radio  action-name radiostr))
(defun de-motion      (x y)                   (process-event :motion  x y))
(defun de-enter       (x y)                   (process-event :enter   x y))
(defun de-leave       ()                      (process-event :leave))
(defun de-pressed     (button x y)            (process-event :pressed   button x y))
(defun de-released    (button x y)            (process-event :released  button x y))
(defun de-scroll      (dx dy)                 (process-event :scroll    dx dy))
(defun de-key-pressed (letter name code mods) (process-event :key-pressed  letter name code mods))
(defun de-resize      (width height)          (process-event :resize width height))
(defun de-timeout     ()                      (process-event :timeout))

;;; ======================= state transitions & stats ============================

(defun mark-exploded (box)
  (setf (state box) :exploded-mine))

(defun toggle-box-flag (box)
  "Toggle flag state on BOX while preserving whether a mine is underneath."
  (setf (state box)
        (cond
          ((covered-empty-p box) :flagged-empty)
          ((covered-mine-p box)  :flagged-mine)
          ((flagged-empty-p box) nil)
          ((flagged-mine-p box)  :covered-mine)
          (t                     (state box)))))

(defun reveal-empty-box (box)
  (when (and box (covered-empty-p box))
    (let ((stack (list box)))
      (loop while stack do
        (let ((current (pop stack)))
          (when (covered-empty-p current)
            (setf (state current) :empty)
            (when (zerop (adjacent-mine-count current))
              (dolist (n (neighbours current))
                (when (covered-empty-p n)
                  (push n stack))))))))))

(defun uncover-box (box)
  (when box
    (cond
      ((covered-empty-p box) (reveal-empty-box box))
      ((covered-mine-p box)  (mark-exploded box)))))

(defun mine-stats ()
  (multiple-value-bind (covered-mines exploded-mines unrevealed-safe)
      (summarize-grid-states)
    (setf (selection *model*)
          (cond
            ((plusp exploded-mines) "You lost!!!")
            ((and (zerop covered-mines) (zerop unrevealed-safe)) "You won!!!")
            (t (format nil "Uncover ~A mines more" covered-mines))))))

;;; ======================= update and view ====================================

(let ((motion-count 0))
  (defun process-event (event &rest args)
    (if (eq event :motion)
        (incf motion-count)
        (setf motion-count 0))

    ;; like in Elm runtime calling the update
    (ecase event

      (:menu-simple (progn
                      (setf (selection *model*) (format nil "~S" args))
                      (cond
                        ((string= (first args) "about")
                         (present-about-dialog))
                        ((string= (first args) "quit")
                         (close-all-windows-and-quit)))))
      (:menu-bool (progn
                    (setf (selection *model*) (format nil "~S" args))
                    (cond
                      ((string= (first args) "dark-mode")
                       (setf (dark-mode *model*) (eq (cadr args) 1))
                       (warn "set dark mode to ~A" (dark-mode *model*))))))
      (:menu-radio (progn
                     (setf (selection *model*) (format nil "~S" args))
                     (cond
                       ((string= (first args) "new-game-size")
                        (setf
                         (grid *model*)
                         (build-grid
                          (cond ((string= (cadr args) "SMALL")  8)
                                ((string= (cadr args) "MEDIUM") 16)
                                ((string= (cadr args) "LARGE")  32)
                                (T
                                 (warn "Unexpected size ~A, defaulting to SMALL"
                                       (cadr args))
                                 8))))

                        (process-event :resize (width *model*) (height *model*))))))
      (:motion (set-mouse *model* args))
      (:enter  (set-mouse *model* args))
      (:leave  (clear-mouse *model*))
      (:pressed (ecase (first args)
                  (1 (progn
                       (setf (button-1 *model*) T)
                       (process-pressed-1)))
                  (2 (setf (button-2 *model*) T))
                  (3 (progn
                       (setf (button-3 *model*) T)
                       (process-pressed-3)))))
      (:released (ecase (first args)
                   (1 (setf (button-1 *model*) nil))
                   (2 (setf (button-2 *model*) nil))
                   (3 (setf (button-3 *model*) nil))))
      (:scroll )
      (:key-pressed )
      (:resize (progn
                 (setf (width  *model*) (first args)
                       (height *model*) (second args))
                 (resize-grid (grid *model*))))
      (:timeout))

    ;; like in Elm runtime calling the view
    (if *canvas*
        (gtk4:widget-queue-draw *canvas*)
        (simulate-draw-func (or (width *model*) 800)
                            (or (height *model*) 600)))))

(defun box-under-mouse ()
  (find-if #'mouse-over-p (children (grid *model*))))

(defun clear-mouse (model)
  (setf (mouse-x model) nil
        (mouse-y model) nil))

(defun process-pressed-1 ()
  (let ((box (box-under-mouse)))
    (when box
      (uncover-box box)))
  (mine-stats))

(defun process-pressed-3 ()
  (let ((box (box-under-mouse)))
    (when box
      (toggle-box-flag box)))
  (mine-stats))
