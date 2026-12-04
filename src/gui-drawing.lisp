(in-package #:clos-sweeper)

;;; drawing callback ===========================================================
(cffi:defcallback %draw-func :void ((area :pointer)
                                    (cr :pointer)
                                    (width :int)
                                    (height :int)
                                    (data :pointer))
  (declare (ignore area data))

  (setf cairo:*context* (make-instance 'cairo:context
                                       :pointer cr
                                       :width width
                                       :height height
                                       :pixel-based-p nil))
  ;; call actual drawing
  (draw-objects (coerce (the (signed-byte 32) width)  'single-float)
                (coerce (the (signed-byte 32) height) 'single-float)))

(defun simulate-draw-func (w h)
  (let* ((surface (cairo:create-image-surface :argb32 w h)))
    (let* ((ctx (cairo:create-context surface)))
      (setf cairo:*context* ctx)
      ;; call actual drawing
      (draw-objects w h))

    ;; put drawn surface to a file
    (cairo:surface-write-to-png surface
                                (format nil "~Acairo-simulate-drawing~A.png"
                                        (uiop:temporary-directory)
                                        (get-internal-run-time)))))

(defun draw-mono-text (text x y font-size &key (rgb '(0 0 0)))
  (cairo:select-font-face "Ubuntu Mono" :normal :bold)
  (cairo:set-font-size font-size)
  (apply #'cairo:set-source-rgb rgb)
  (cairo:move-to x y)
  (cairo:show-text text))

;;; ============================ view ==========================================
(defun draw-objects (w h)               ; view
  (let* ((status-text (format nil "~A" (selection *model*)))
         (mines-text (format nil "mines left: ~D" (remaining-mine-count)))
         (bottom-text (format nil "mouse: ~Sx~S, canvas: ~Ax~A"
                              (mouse-x *model*) (mouse-y *model*) w h))
         (fg-rgb (if (dark-mode *model*) '(1 1 1) '(0 0 0))))
    (if (dark-mode *model*)
        (cairo:set-source-rgb 0.1 0.1 0.1)
        (cairo:set-source-rgb 1 1 1))
    (cairo:paint)

    (render (grid *model*))

    (draw-mono-text status-text 6 15 20 :rgb fg-rgb)
    (draw-mono-text mines-text 6 38 20 :rgb fg-rgb)

    (cairo:select-font-face "Ubuntu Mono" :normal :bold)
    (cairo:set-font-size 20)
    (multiple-value-bind (xp yp width height)
        (cairo:text-extents bottom-text)
      (declare (ignore xp yp))
      (apply #'cairo:set-source-rgb fg-rgb)
      (cairo:move-to (- w (* 1.01 width))
                     (- h (* 0.3 height)))
      (cairo:show-text bottom-text))

    ;; circle at mouse coordinates
    (when (and (null *canvas*)
               (mouse-x *model*)
               (mouse-y *model*))
      (cairo:arc (mouse-x *model*)
                 (mouse-y *model*)
                 10.0 0 (* 2.0 pi))
      (cairo:set-source-rgba 1 1 0.2 0.4)
      (cairo:fill-preserve)
      (gui-color:set-rgba "green")
      (cairo:set-line-width 0.5)
      (cairo:stroke))))
