;;; run it in the terminal with:
;;; sbcl --load  ~/Programming/Lisp/clos-sweeper/testing.lisp

(defun testing ()
  (format t "running testing~%")
  (when (uiop:os-windows-p)
    (push #p"c:/Users/jacek/Programming/Lisp/clos-sweeper/" asdf:*central-registry*))
  (ql:quickload :clos-sweeper)
  (ql:quickload :clos-sweeper/tests)
  (handler-case
      (progn (asdf:test-system :clos-sweeper)
             (format t "~&tests passed~%")
             (sb-ext:exit :code 0))
    (error (e)
      (format t "~&tests failed: ~A~%" e)
      (sb-ext:exit :code 1))))

(testing)
