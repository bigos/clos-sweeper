(declaim (optimize (speed 0) (safety 3) (debug 3)))

(in-package #:gui-color)

(cffi:defcstruct gdk-rgba
  (red   :float)
  (green :float)
  (blue  :float)
  (alpha :float))

(defparameter *rgba-cache* (make-hash-table :test #'equal))

(defun clear-rgba-cache ()
  (clrhash *rgba-cache*))

(defun color-to-rgba (color)
  (cffi:with-foreign-object (rgba '(:struct gdk-rgba))
    (let ((pointer (make-instance 'gir::struct-instance
                                  :class (gir:nget gdk::*ns* "RGBA")
                                  :this rgba)))
      (let ((valid-color (gdk:rgba-parse pointer color)))
        (warn "valid color ~s for ~s" valid-color color)
        (cffi:with-foreign-slots ((red green blue alpha) rgba (:struct gdk-rgba))
          (list valid-color red green blue alpha))))))

(defun rgba-for-color (color)
  ;; TODO color must be a string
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
