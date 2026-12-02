(in-package #:clos-sweeper)

(defparameter *css-named-colors*
  '(("aliceblue" . #xf0f8ff) ("antiquewhite" . #xfaebd7) ("aqua" . #x00ffff)
    ("aquamarine" . #x7fffd4) ("azure" . #xf0ffff) ("beige" . #xf5f5dc)
    ("bisque" . #xffe4c4) ("black" . #x000000) ("blanchedalmond" . #xffebcd)
    ("blue" . #x0000ff) ("blueviolet" . #x8a2be2) ("brown" . #xa52a2a)
    ("burlywood" . #xdeb887) ("cadetblue" . #x5f9ea0) ("chartreuse" . #x7fff00)
    ("chocolate" . #xd2691e) ("coral" . #xff7f50) ("cornflowerblue" . #x6495ed)
    ("cornsilk" . #xfff8dc) ("crimson" . #xdc143c) ("cyan" . #x00ffff)
    ("darkblue" . #x00008b) ("darkcyan" . #x008b8b) ("darkgoldenrod" . #xb8860b)
    ("darkgray" . #xa9a9a9) ("darkgreen" . #x006400) ("darkgrey" . #xa9a9a9)
    ("darkkhaki" . #xbdb76b) ("darkmagenta" . #x8b008b) ("darkolivegreen" . #x556b2f)
    ("darkorange" . #xff8c00) ("darkorchid" . #x9932cc) ("darkred" . #x8b0000)
    ("darksalmon" . #xe9967a) ("darkseagreen" . #x8fbc8f) ("darkslateblue" . #x483d8b)
    ("darkslategray" . #x2f4f4f) ("darkslategrey" . #x2f4f4f) ("darkturquoise" . #x00ced1)
    ("darkviolet" . #x9400d3) ("deeppink" . #xff1493) ("deepskyblue" . #x00bfff)
    ("dimgray" . #x696969) ("dimgrey" . #x696969) ("dodgerblue" . #x1e90ff)
    ("firebrick" . #xb22222) ("floralwhite" . #xfffaf0) ("forestgreen" . #x228b22)
    ("fuchsia" . #xff00ff) ("gainsboro" . #xdcdcdc) ("ghostwhite" . #xf8f8ff)
    ("gold" . #xffd700) ("goldenrod" . #xdaa520) ("gray" . #x808080)
    ("green" . #x008000) ("greenyellow" . #xadff2f) ("grey" . #x808080)
    ("honeydew" . #xf0fff0) ("hotpink" . #xff69b4) ("indianred" . #xcd5c5c)
    ("indigo" . #x4b0082) ("ivory" . #xfffff0) ("khaki" . #xf0e68c)
    ("lavender" . #xe6e6fa) ("lavenderblush" . #xfff0f5) ("lawngreen" . #x7cfc00)
    ("lemonchiffon" . #xfffacd) ("lightblue" . #xadd8e6) ("lightcoral" . #xf08080)
    ("lightcyan" . #xe0ffff) ("lightgoldenrodyellow" . #xfafad2) ("lightgray" . #xd3d3d3)
    ("lightgreen" . #x90ee90) ("lightgrey" . #xd3d3d3) ("lightpink" . #xffb6c1)
    ("lightsalmon" . #xffa07a) ("lightseagreen" . #x20b2aa) ("lightskyblue" . #x87cefa)
    ("lightslategray" . #x778899) ("lightslategrey" . #x778899) ("lightsteelblue" . #xb0c4de)
    ("lightyellow" . #xffffe0) ("lime" . #x00ff00) ("limegreen" . #x32cd32)
    ("linen" . #xfaf0e6) ("magenta" . #xff00ff) ("maroon" . #x800000)
    ("mediumaquamarine" . #x66cdaa) ("mediumblue" . #x0000cd) ("mediumorchid" . #xba55d3)
    ("mediumpurple" . #x9370db) ("mediumseagreen" . #x3cb371) ("mediumslateblue" . #x7b68ee)
    ("mediumspringgreen" . #x00fa9a) ("mediumturquoise" . #x48d1cc) ("mediumvioletred" . #xc71585)
    ("midnightblue" . #x191970) ("mintcream" . #xf5fffa) ("mistyrose" . #xffe4e1)
    ("moccasin" . #xffe4b5) ("navajowhite" . #xffdead) ("navy" . #x000080)
    ("oldlace" . #xfdf5e6) ("olive" . #x808000) ("olivedrab" . #x6b8e23)
    ("orange" . #xffa500) ("orangered" . #xff4500) ("orchid" . #xda70d6)
    ("palegoldenrod" . #xeee8aa) ("palegreen" . #x98fb98) ("paleturquoise" . #xafeeee)
    ("palevioletred" . #xdb7093) ("papayawhip" . #xffefd5) ("peachpuff" . #xffdab9)
    ("peru" . #xcd853f) ("pink" . #xffc0cb) ("plum" . #xdda0dd)
    ("powderblue" . #xb0e0e6) ("purple" . #x800080) ("rebeccapurple" . #x663399)
    ("red" . #xff0000) ("rosybrown" . #xbc8f8f) ("royalblue" . #x4169e1)
    ("saddlebrown" . #x8b4513) ("salmon" . #xfa8072) ("sandybrown" . #xf4a460)
    ("seagreen" . #x2e8b57) ("seashell" . #xfff5ee) ("sienna" . #xa0522d)
    ("silver" . #xc0c0c0) ("skyblue" . #x87ceeb) ("slateblue" . #x6a5acd)
    ("slategray" . #x708090) ("slategrey" . #x708090) ("snow" . #xfffafa)
    ("springgreen" . #x00ff7f) ("steelblue" . #x4682b4) ("tan" . #xd2b48c)
    ("teal" . #x008080) ("thistle" . #xd8bfd8) ("tomato" . #xff6347)
    ("turquoise" . #x40e0d0) ("violet" . #xee82ee) ("wheat" . #xf5deb3)
    ("white" . #xffffff) ("whitesmoke" . #xf5f5f5) ("yellow" . #xffff00)
    ("yellowgreen" . #x9acd32)))

(defun %rgb24->rgba-values (rgb24)
  (let ((r (/ (float (ldb (byte 8 16) rgb24) 1.0f0) 255.0f0))
        (g (/ (float (ldb (byte 8 8)  rgb24) 1.0f0) 255.0f0))
        (b (/ (float (ldb (byte 8 0)  rgb24) 1.0f0) 255.0f0)))
    (values r g b 1.0f0)))

(defun %parse-hex-byte (str start)
  (let ((val (parse-integer str :start start :end (+ start 2) :radix 16 :junk-allowed nil)))
    (/ (float val 1.0f0) 255.0f0)))

(defun parse-color-rgba (color)
  "Return (values red green blue alpha) as single-floats in [0.0, 1.0], or NIL if invalid."
  (when (stringp color)
    (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) color)))
      (let ((named (cdr (assoc trimmed *css-named-colors* :test #'string-equal))))
        (cond
          (named (%rgb24->rgba-values named))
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
          (t nil))))))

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
