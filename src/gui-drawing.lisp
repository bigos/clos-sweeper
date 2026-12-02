(in-package #:clos-sweeper)

(defun %parse-hex-byte (str start)
  (let ((val (parse-integer str :start start :end (+ start 2) :radix 16 :junk-allowed nil)))
    (/ (float val 1.0f0) 255.0f0)))

(defun parse-color-rgba (color)
  "Return (values red green blue alpha) as single-floats in [0.0, 1.0], or NIL if invalid."
  (when (stringp color)
    (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) color)))
      (cond
        ((string-equal trimmed "green")   (values 0.0f0 0.5f0 0.0f0 1.0f0))
        ((string-equal trimmed "red")     (values 1.0f0 0.0f0 0.0f0 1.0f0))
        ((string-equal trimmed "blue")    (values 0.0f0 0.0f0 1.0f0 1.0f0))
        ((string-equal trimmed "white")   (values 1.0f0 1.0f0 1.0f0 1.0f0))
        ((string-equal trimmed "black")   (values 0.0f0 0.0f0 0.0f0 1.0f0))
        ((string-equal trimmed "yellow")  (values 1.0f0 1.0f0 0.0f0 1.0f0))
        ((string-equal trimmed "orange")  (values 1.0f0 0.65f0 0.0f0 1.0f0))
        ((string-equal trimmed "gray")    (values 0.5f0 0.5f0 0.5f0 1.0f0))
        ((string-equal trimmed "grey")    (values 0.5f0 0.5f0 0.5f0 1.0f0))
        ((and (> (length trimmed) 0) (char= (char trimmed 0) #\#))
         (let ((hex (subseq trimmed 1)))
           (handler-case
               (case (length hex)
                 (3 (let ((r (/ (float (parse-integer hex :start 0 :end 1 :radix 16) 1.0f0) 15.0f0))
                          (g (/ (float (parse-integer hex :start 1 :end 2 :radix 16) 1.0f0) 15.0f0))
                          (b (/ (float (parse-integer hex :start 2 :end 3 :radix 16) 1.0f0) 15.0f0)))
                      (values r g b 1.0f0)))
                 (6 (values (%parse-hex-byte hex 0)
                            (%parse-hex-byte hex 2)
                            (%parse-hex-byte hex 4)
                            1.0f0))
                 (8 (values (%parse-hex-byte hex 0)
                            (%parse-hex-byte hex 2)
                            (%parse-hex-byte hex 4)
                            (%parse-hex-byte hex 6)))
                 (t nil))
             (parse-error () nil))))
        (t nil)))))

(defun color-to-rgba (color)
  "Return a list (valid-p red green blue alpha) for COLOR."
  (multiple-value-bind (r g b a) (parse-color-rgba color)
    (if r
        (list t r g b a)
        (list nil 0.0f0 0.0f0 0.0f0 0.0f0))))

(defun set-rgba (color)
  (let ((parsed-color (color-to-rgba color)))
    (if (first parsed-color)
        (apply #'cairo:set-source-rgba (rest parsed-color))
        (error "~S is not a valid color" color))))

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
