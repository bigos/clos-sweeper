;;;; package.lisp

(defpackage #:clos-sweeper
  (:use #:cl)
  (:import-from :defclass-std :defclass/std)
  (:export :main))

(defpackage #:gui-color
  (:use #:cl)
  (:export
   clear-rgba-cache
   rgba-for-color
   set-rgba
   ))
