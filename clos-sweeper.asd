;;;; clos-sweeper.asd

(asdf:defsystem #:clos-sweeper
  :description "Clos-sweeper is a simple mine sweeper game"
  :author "ruby.object@googlemail.com"
  :homepage "https://github.com/bigos/clos-sweeper"
  :license "Public Domain"
  :version "0.0.1"
  :depends-on (#:alexandria
               #:serapeum
               #:defclass-std
               #:cl-gtk4
               #:cl-gdk4
               #:cl-glib
               #:cl-cairo2)
  :build-operation program-op
  :build-pathname "clos-sweeper"
  :entry-point "clos-sweeper:main"
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "globals")
               (:file "type-checking")
               (:file "classes")
               (:file "events")
               (:file "gui-drawing")
               (:file "menu")
               (:file "gtk4")
               (:file "clos-sweeper")))

(asdf:defsystem #:clos-sweeper/tests
  :depends-on (#:clos-sweeper
               #:fiveam)
  :pathname "tests/"
  :components ((:file "package")
               (:file "clos-sweeper-tests"))
  :perform (test-op (o c)
             (uiop:symbol-call :fiveam :run!
                              (uiop:find-symbol*
                               :clos-sweeper-suite
                               :clos-sweeper-test))))
