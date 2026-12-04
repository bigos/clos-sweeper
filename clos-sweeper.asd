;;;; clos-sweeper.asd

(asdf:defsystem "clos-sweeper"
  :description "Clos-sweeper is a simple mine sweeper game"
  :author "ruby.object@googlemail.com"
  :homepage "https://github.com/bigos/clos-sweeper"
  :license "Unlicense"
  :version "0.0.1"
  :depends-on ("alexandria"
               "defclass-std"
               "cffi"
               "cl-gtk4"
               "cl-gdk4"
               "cl-glib"
               "cl-cairo2")
  :build-operation program-op
  :build-pathname "clos-sweeper"
  :entry-point "clos-sweeper:main"
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "globals")
               (:file "type-checking")
               (:file "helpers")
               (:file "classes")
               (:file "events")
               (:file "gui-color")
               (:file "gui-drawing")
               (:file "menu")
               (:file "gtk4")
               (:file "clos-sweeper"))
  :in-order-to ((test-op (test-op "clos-sweeper/tests"))))

(asdf:defsystem "clos-sweeper/tests"
  :depends-on ("clos-sweeper"
               "fiveam"
               "serapeum")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "clos-sweeper-tests"))
  :perform (test-op (o c)
                    (unless (uiop:symbol-call :fiveam :run!
                                              (uiop:find-symbol* :clos-sweeper-suite
                                                                 :clos-sweeper-test))
                      (error "clos-sweeper tests failed"))))
