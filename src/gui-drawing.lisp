(in-package #:clos-sweeper)

;;; !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
(cffi:defcstruct gdk-rgba
  (red   :float)
  (green :float)
  (blue  :float)
  (alpha :float))

(defun color-to-rgba (color)
  (cffi:with-foreign-object (rgba '(:struct gdk-rgba))
    (let ((pointer (make-instance 'gir::struct-instance
                                  :class (gir:nget gdk::*ns* "RGBA")
                                  :this rgba)))
      (let ((valid-color (gdk:rgba-parse pointer color)))
        (cffi:with-foreign-slots ((red green blue alpha) rgba (:struct gdk-rgba))
          (list valid-color red green blue alpha))))))

(defun set-rgba (color)
  (let ((parsed-color (color-to-rgba color)))
    (if (first parsed-color)
        (apply 'cairo:set-source-rgba (rest parsed-color))
        (error "~S is not a valid color" color))))
;;; !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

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
  ;; ###########################################################################

  ;; call actual drawing
  (draw-objects (coerce (the (signed-byte 32) width)  'single-float)
                (coerce (the (signed-byte 32) height) 'single-float)))

(defun simulate-draw-func (w h)
  (let* ((surface (cairo:create-image-surface :argb32 w h)))
    (let* ((ctx (cairo:create-context surface)))
      (setf cairo:*context* ctx)
      ;; #######################################################################

      ;; call actual drawing
      (draw-objects w h))

    ;; put drawn surface to a file
    (cairo:surface-write-to-png surface
                                (format nil "~Acairo-simulate-drawing~A.png"
                                        (uiop:temporary-directory)
                                        (get-internal-run-time)))))

;;; ============================ view ==========================================
(defun draw-objects (w h)               ; view
  (let ((status-text (format nil "~A" (selection *model*)))
        (bottom-text (format nil "mouse: ~Sx~S, canvas: ~Ax~A"
                             (mouse-x *model*) (mouse-y *model*) w h)))
    (if (dark-mode *model*)
        (cairo:set-source-rgb 0.1 0.1 0.1)
        (cairo:set-source-rgb 1 1 1))
    (cairo:paint)

    (render (grid *model*))

    (cairo:select-font-face "Ubuntu Mono" :normal :bold)
    (cairo:set-font-size 20)
    (if (dark-mode *model*)
        (cairo:set-source-rgb 1 1 1)
        (cairo:set-source-rgb 0 0 0))
    (cairo:move-to 6 15)
    (cairo:show-text status-text)

    (multiple-value-bind (xp yp width height)
        (cairo:text-extents bottom-text)
      (declare (ignore xp yp))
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
      (set-rgba "green")
      (cairo:set-line-width 0.5)
      (cairo:stroke))))
