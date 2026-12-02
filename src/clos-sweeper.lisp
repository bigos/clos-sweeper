;;;; clos-sweeper.lisp

(in-package #:clos-sweeper)

(defparameter *mingw64-bin* #p "c:/msys64/mingw64/bin/")

(defun window ()
  (let ((app (gtk:make-application :application-id "org.bigos.gtk4-example.better-menu"
                                   :flags gio:+application-flags-flags-none+)))
    (window-activation app)
    (setf *app* app)

    (let ((status (gtk:application-run app nil)))
      (setf *canvas* nil
            *app*    nil)

      (gobj:object-unref app)
      status)))

(defun main ()
  (when (eq :os-windows (uiop/os:detect-os))
    (examine-windows-system))
  (init-model)
  (window))

(defun examine-library (path label)
  (if (uiop/filesystem:file-exists-p path)
      (format t "~A library found~%" label)
      (warn "could not find the expected ~A library" label)))

(defun mingw64-library-path (filename)
  (merge-pathnames filename *mingw64-bin*))

;;; that is useless because the system fails before the checks are made when we do not have the mingw64/bin in the PATH
(defun examine-windows-system ()
  (format t "~&~%~%running launcher on ~A~%" (uiop/os:detect-os))

  (unless (eq :os-windows (uiop/os:detect-os))
    (warn "Expected Windows but found ~A" (uiop/os:detect-os))
    (return-from examine-windows-system))

  (format t "OS check OK~%")
  (let ((path-env (or (uiop/os:getenv "PATH") "")))
    (if (or (search "mingw64/bin"  path-env :test #'equalp)
            (search "mingw64\\bin" path-env :test #'equalp))
        (progn
          (format t "MSYS2 bin is found in environmet variable PATH~%")
          (if (uiop/filesystem:directory-exists-p *mingw64-bin*)
              (progn
                (format t "MSYS2 bin folder check OK~%~%")
                (dolist (lib '(("libgtk-4-1.dll"        "gtk")
                               ("libcairo-2.dll"       "cairo")
                               ("libglib-2.0-0.dll"      "glib")
                               ("libgio-2.0-0.dll"       "gio")
                               ("libgirepository-1.0-1.dll" "girrepository")
                               ("libgobject-2.0-0.dll"   "gobject")))
                  (examine-library (mingw64-library-path (first lib)) (second lib))))
              (warn "directory not found ~A" (uiop/native-namestring *mingw64-bin*))))
        (warn "MSYS2 bin path not found in the PATH environmental variable"))))
