(in-package #:clos-sweeper)

;; =========================== dialogs =========================================
(defun present-about-dialog ()
  (let ((dialog (about-dialog)))
    (setf (gtk4:window-modal-p dialog) t
          (gtk4:window-transient-for dialog) (gtk4:application-active-window *app*))
    (gtk4:window-present dialog)))

(defun about-dialog ()
  (let ((dialog (gtk4:make-about-dialog))
        (system (asdf:find-system :clos-sweeper)))
    (setf (gtk4:about-dialog-authors      dialog)   (list "Jacek Podkanski")
          (gtk4:about-dialog-website      dialog)   (asdf/system:system-homepage system)
          (gtk4:about-dialog-program-name dialog)   "CLOS Sweeper"
          (gtk4:about-dialog-comments     dialog)   "A sample GUI app written in Lisp"
          (gtk4:about-dialog-license      dialog)   "Public Domain"
          (gtk4:about-dialog-system-information dialog) (format nil "~A" (uiop/os:implementation-identifier))
          (gtk4:about-dialog-logo-icon-name dialog) "application-x-addon")
    (values dialog)))

;; =========================== closing everything ==============================
(defun close-all-windows-and-quit ()
  (loop for aw = (gtk4:application-active-window *app*)
        until (null aw)
        do (gtk4:window-close aw)))

;; ============================= key event translation =========================
(cffi:defcfun ("gdk_keyval_to_unicode" %gdk-keyval-to-unicode) :uint32
  (keyval :uint))

(cffi:defcfun ("gdk_keyval_name" %gdk-keyval-name) :string
  (keyval :uint))

(defparameter +gdk-key-backspace+ #xff08)
(defparameter +gdk-key-escape+    #xff1b)
(defparameter +gdk-key-delete+    #xffff)

(defun translate-key-args (args)
  (destructuring-bind (keyval keycode keymods) args
    (list
     (format nil "~A"
             (let ((unicode (%gdk-keyval-to-unicode keyval)))
               (if (or (zerop unicode)
                       (member keyval
                               (list +gdk-key-escape+
                                     +gdk-key-backspace+
                                     +gdk-key-delete+)))
                   ""
                   (code-char unicode))))
     (or (%gdk-keyval-name keyval) "")
     keycode
     (remove-if (lambda (m) (member m '(:num-lock)))
                (loop
                  for modname in '(:shift :caps-lock :ctrl :alt
                                   :num-lock :k6 :win :alt-gr)
                  for x = 0 then (1+ x)
                  for modcode = (mask-field (byte 1 x) keymods)
                  unless (zerop modcode)
                    collect modname)))))

;; ============================ events =========================================
(defun connect-controller (widget controller signal-handlers)
  (gtk4:widget-add-controller widget controller)
  (dolist (handler signal-handlers)
    (gtk4:connect controller (car handler) (cdr handler))))

(defun window-events (window)
  (connect-controller window
                      (gtk4:make-event-controller-key)
                      (list (cons "key-pressed"
                                  (lambda (e &rest args)
                                    (declare (ignore e))
                                    (apply #'de-key-pressed (funcall #'translate-key-args args))))))

  (glib:timeout-add 1000
                    (lambda (&rest args)
                      (declare (ignore args))
                      (funcall #'de-timeout)
                      glib:+source-continue+))

  (gtk4:connect window "destroy" (lambda (widget &rest args)
                                   (declare (ignore widget args))
                                   (warn "implement function to handle window destruction")
                                   glib:+source-continue+)))

(defun canvas-events (canvas)
  (connect-controller canvas
                      (gtk4:make-event-controller-motion)
                      (list (cons "motion" (lambda (e &rest args) (declare (ignore e)) (apply #'de-motion args)))
                            (cons "enter"  (lambda (e &rest args) (declare (ignore e)) (apply #'de-enter args)))
                            (cons "leave"  (lambda (e &rest args) (declare (ignore e)) (apply #'de-leave args)))))

  (connect-controller canvas
                      (gtk4:make-event-controller-scroll :flags gtk4:+event-controller-scroll-flags-vertical+)
                      (list (cons "scroll" (lambda (e &rest args) (declare (ignore e)) (apply #'de-scroll args)))))

  (let ((gesture-click-controller (gtk4:make-gesture-click))
        (click-fn (lambda (event args click-de-fn)
                    (let ((current-button (gtk4:gesture-single-current-button event)))
                      (apply click-de-fn (list current-button
                                                (nth 1 args)
                                                (nth 2 args)))))))
    ;; make gesture click listen to other mouse buttons as well
    (setf (gtk4:gesture-single-button gesture-click-controller) 0)
    (connect-controller canvas
                        gesture-click-controller
                        (list (cons "pressed"  (lambda (event &rest args) (apply click-fn (list event args #'de-pressed))))
                              (cons "released" (lambda (event &rest args) (apply click-fn (list event args #'de-released)))))))

  ;; for some reason resize signal does not work without notify
  (gtk4:connect canvas "notify" (lambda (widget &rest args)
                                  (format t "~&>>>>>>>>>>>>>>>>>>>>>>>> notifying ~S ~S~%" widget args)))

  (gtk4:connect canvas "resize" (lambda (widget &rest args)
                                  (declare (ignore widget))
                                  (de-resize (nth 0 args) (nth 1 args)))))

;; =============================================================================
(defun window-activation (app)
  (gtk4:connect app "activate"
                (lambda (app)
                  (let ((window (gtk4:make-application-window :application app)))
                    (setf (gtk4:window-handle-menubar-accel-p window) nil
                          (gtk4:application-menubar app) (menu-bar-menu app)
                          (gtk4:application-window-show-menubar-p window) T
                          (gtk4:window-title window) "CLOS Sweeper"
                          (gtk4:window-default-size window) (list 400 400))

                    (let ((box (gtk4:make-box :orientation gtk4:+orientation-vertical+
                                              :spacing 0)))
                      (let ((canvas (gtk4:make-drawing-area)))
                        (setf *canvas* canvas
                              (gtk4:widget-vexpand-p canvas) T
                              (gtk4:drawing-area-draw-func canvas) (list (cffi:callback %draw-func)
                                                                         (cffi:null-pointer)
                                                                         (cffi:null-pointer)))
                        (canvas-events canvas)
                        (gtk4:box-append box canvas))
                      (setf (gtk4:window-child window) box))

                    (window-events window)

                    (format t "actions defined for app ~A~%"  (gio:action-group-list-actions app))

                    (gtk4:window-present window)))))
