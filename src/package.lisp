;;;; package.lisp

(defpackage #:gui-color
  (:use #:cl #:cffi #:cairo)
  (:export
   #:rgba-for-color
   #:set-rgba))

(defpackage #:clos-sweeper
  (:use #:cl)
  (:import-from :defclass-std :defclass/std)
  (:import-from :gui-color :set-rgba)
  (:export
   ;; public entry point
   #:main
   ;; model / grid construction
   #:init-model
   #:build-grid
   ;; classes (for typep / method dispatch in tests)
   #:grid
   #:box
   #:model
   ;; accessors used by tests
   #:state
   #:children
   #:parent
   #:id
   #:width
   #:height
   #:selection
   #:grid
   #:dark-mode
   #:mouse-x
   #:mouse-y
   #:grid-size
   ;; event dispatch (REPL/debug API)
   #:de-menu-simple
   #:de-menu-bool
   #:de-menu-radio
   #:de-motion
   #:de-enter
   #:de-leave
   #:de-pressed
   #:de-released
   #:de-scroll
   #:de-key-pressed
   #:de-resize
   #:de-timeout
   #:process-event
   ;; mine stats / helpers
   #:remaining-mine-count
   #:total-mine-count
   #:flagged-cell-p
   ;; test helpers
   #:middle
   #:neighbours
   #:simulate-draw-func
   ;; globals
   #:*model*
   #:*canvas*
   #:*app*))
