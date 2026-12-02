;;; run it in the terminal with:
;;; sbcl --load  ~/Programming/Lisp/clos-sweeper/testing.lisp


(defun testing ()
  (format t "running testing~%")

  (when (uiop:os-windows-p)
    (push #p"c:/Users/jacek/Programming/Lisp/clos-sweeper/" asdf:*central-registry*))
  (ql:quickload :clos-sweeper)
  (ql:quickload :clos-sweeper/tests)

  (let ((result (asdf:test-system :clos-sweeper)))
    (format t "~&test-system result: ~S~%" result)
    (sb-ext:exit :code (if (fiveam:results-status result) 0 1))))

(testing)
