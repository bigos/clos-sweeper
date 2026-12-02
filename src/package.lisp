;;;; package.lisp

(defpackage #:clos-sweeper
  (:use #:cl)
  (:import-from :defclass-std :defclass/std)
  (:export
   #:init-model
   #:main))

(defpackage #:gui-color
  (:use #:cl #:cffi #:cairo)
  (:export
   #:rgba-for-color
   #:set-rgba))
