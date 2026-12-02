(declaim (optimize (speed 0) (safety 3) (debug 3)))

(in-package #:gui-color)

(cffi:defcfun ("gdk_rgba_parse" %gdk-rgba-parse) :bool
  (rgba :pointer)
  (spec :string))

(defparameter *fallback-named-colors*
  '(("green" . #x008000)
    ("olive" . #x808000)))

(defparameter *rgba-cache* (make-hash-table :test #'equal))

(defun clear-rgba-cache ()
  (clrhash *rgba-cache*))

(defun %rgb24->rgba-values (rgb24)
  (let ((r (/ (float (ldb (byte 8 16) rgb24) 1.0f0) 255.0f0))
        (g (/ (float (ldb (byte 8 8)  rgb24) 1.0f0) 255.0f0))
        (b (/ (float (ldb (byte 8 0)  rgb24) 1.0f0) 255.0f0)))
    (values r g b 1.0f0)))

(defun %parse-fallback-named-rgba (trimmed)
  (let ((entry (assoc trimmed *fallback-named-colors* :test #'string-equal)))
    (when entry
      (%rgb24->rgba-values (cdr entry)))))

(defun %parse-hex-byte (str start)
  (let ((val (parse-integer str :start start :end (+ start 2) :radix 16 :junk-allowed nil)))
    (/ (float val 1.0f0) 255.0f0)))

(defun %parse-hex-rgba (trimmed)
  (when (and (> (length trimmed) 0) (char= (char trimmed 0) #\#))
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
        (parse-error () nil)))))

(defun %parse-gdk-rgba (trimmed)
  (handler-case
      (cffi:with-foreign-object (rgba :float 4)
        (when (%gdk-rgba-parse rgba trimmed)
          (values (cffi:mem-aref rgba :float 0)
                  (cffi:mem-aref rgba :float 1)
                  (cffi:mem-aref rgba :float 2)
                  (cffi:mem-aref rgba :float 3))))
    (error ()
      nil)))

(defun %parse-color-rgba (color)
  "Return (values red green blue alpha) as single-floats in [0.0, 1.0], or NIL if invalid."
  (when (stringp color)
    (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) color)))
      (when (> (length trimmed) 0)
        (or (%parse-gdk-rgba trimmed)
            (%parse-fallback-named-rgba trimmed)
            (%parse-hex-rgba trimmed))))))

(defun color-to-rgba (color)
  "Return a list (valid-p red green blue alpha) for COLOR."
  (multiple-value-bind (r g b a) (%parse-color-rgba color)
    (if r
        (list t r g b a)
        (list nil 0.0f0 0.0f0 0.0f0 0.0f0))))

(defun rgba-for-color (color)
  (multiple-value-bind (cached presentp)
      (gethash color *rgba-cache*)
    (if presentp
        cached
        (let ((parsed (color-to-rgba color)))
          (unless (first parsed)
            (error "~S is not a valid color" color))
          (let ((rgba-values (rest parsed)))
            (setf (gethash color *rgba-cache*) rgba-values)
            rgba-values)))))

(defun set-rgba (color)
  (apply #'cairo:set-source-rgba (rgba-for-color color)))
