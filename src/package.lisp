;;;; package.lisp

(defpackage #:clos-sweeper
  (:use #:cl)
  (:import-from :defclass-std :defclass/std)
  (:export :main))

(defpackage #:gui-color
  (:use #:cl #:cffi #:cairo)
  (:export
   *rgba-cache*
   clear-rgba-cache
   rgba-for-color
   set-rgba))
