(in-package #:clos-sweeper)

;; ================================= MENU ======================================
;; https://docs.gtk.org/gio/ctor.MenuItem.new_section.html ; ===================

(defun app-action-name (action-name)
  (format nil "app.~A" action-name))

(defun register-menu-action (app action disabled connect-fn)
  (when disabled (setf (gio:simple-action-enabled-p action) nil))
  (gio:action-map-add-action app action)
  (funcall connect-fn action)
  (gobj:object-unref action))

(defun prepare-radio-action (app action-name default)
  (let ((action
          (gio:make-stateful-simple-action :name action-name
                                           :parameter-type (glib:make-variant-type
                                                            :type-string "s")
                                           :state (glib:make-string-variant
                                                   :string default))))
    (register-menu-action
     app action nil
     (lambda (act)
       (gtk4:connect act "activate"
                     (lambda (event parameter)
                       (declare (ignore event))
                       (gio:action-change-state act parameter)
                       (de-menu-radio action-name
                                      (glib:variant-string
                                       (gio:action-state act)))))))))

(defun prepare-item-radio (app menu label action-name string)
  (declare (ignore app))

  (format t "preparing radio item ~S~%" (list label action-name string))

  (let ((detailed (app-action-name action-name))
        (item (gio:make-menu-item :model menu
                                  :label label
                                  :detailed-action (app-action-name action-name))))
    (setf (gio:menu-item-action-and-target-value item)
          (list detailed (glib:make-string-variant :string string)))
    item))

(defun prepare-item-bool (app menu label action-name default &key (disabled nil))
  (let ((action (gio:make-stateful-simple-action :name action-name
                                                 :parameter-type nil
                                                 :state (glib:make-boolean-variant
                                                         :value default))))
    (register-menu-action
     app action disabled
     (lambda (act)
       (gtk4:connect act "activate"
                     (lambda (event parameter)
                       (declare (ignore event parameter))
                       (let* ((current-bool (not (zerop (glib:variant-hash (gio:action-state act)))))
                              (next-bool (not current-bool))
                              (next-int (if next-bool 1 0)))
                         (gio:action-change-state act
                                                  (glib:make-boolean-variant
                                                   :value next-bool))
                         (de-menu-bool action-name next-int))))))

    (gio:make-menu-item :model menu
                        :label label
                        :detailed-action (app-action-name action-name))))

(defun prepare-item-simple (app menu label action-name &key (disabled nil))
  (let ((action (gio:make-simple-action :name action-name
                                        :parameter-type nil)))
    (register-menu-action
     app action disabled
     (lambda (act)
       (gtk4:connect act "activate"
                     (lambda (event parameter)
                       (declare (ignore event parameter))
                       (de-menu-simple action-name)))))

    (gio:make-menu-item :model menu
                        :label label
                        :detailed-action (app-action-name action-name))))

(defun prepare-section (label section)
  (gio:make-section-menu-item
   :label label
   :section section))

(defun prepare-submenu (label &rest submenu-items)
  (list :submenu label
        (apply 'build-items submenu-items)))

(defun build-items (&rest items)
  (let ((submenu (gio:make-menu)))
    (apply 'build-menu submenu items)
    submenu))

(defun build-menu (submenu &rest items)
  (loop for i in items
        for item-class-string = (when (typep i 'gir::object-instance)
                                  (format nil "~A"
                                          (gir:gir-class-of i)))
        do (cond
             ((equalp item-class-string "#O<MenuItem>")
              (gio:menu-append-item submenu i))
             ((and (null item-class-string)
                   (consp i)
                   (eq :submenu (first i)))
              (gio:menu-append-submenu submenu (second i) (third i)))
             (T (error "unexpected item-class-string or option ~S" item-class-string)))))

;; ================================= MENU code ends here =======================

(defun menu-bar-menu (app)
  (let ((menu (gio:make-menu)))
    (build-menu
     menu
     (prepare-submenu
      "Game"
      (prepare-section
       nil
       (build-items
        (prepare-item-bool app menu "Dark mode" "dark-mode" nil)))
      (prepare-submenu
       "New Game"
       (prepare-section
        nil
        (progn
          (prepare-radio-action app "new-game-size" "SMALL")
          (build-items
           (prepare-item-radio app menu "Small 8x8"    "new-game-size" "SMALL")
           (prepare-item-radio app menu "Medium 16x16" "new-game-size" "MEDIUM")
           (prepare-item-radio app menu "Large 32x32"  "new-game-size" "LARGE")))))
      (prepare-section
       nil
       (build-items
        (prepare-item-simple app menu "Quit" "quit"))))
     (prepare-submenu
      "Help"
      (prepare-section
       nil
       (build-items
        (prepare-item-simple app menu "About" "about")))))

    (values menu)))
