;;; pinus5.lisp
;;;
;;; Adding a preference dialog

(defpackage :pinus5
  (:use :common-lisp)
  (:export #:pinus))

(in-package :pinus5)

;;; ----------------------------------------------------------------------------

;; Implementation of the PREFS subclass

(gobject:define-gobject-subclass "Pinus5Prefs" prefs
  (:superclass gtk:window
   :export t
   :interfaces ())
  ((settings
    prefs-settings
    "settings" "GObject" t t)
   (font
    prefs-font
    "font" "GObject" t t)
   (transition
    prefs-transition
    "transition" "GObject" t t)))

(defmethod gobject:object-class-init :after
           ((subclass (eql (find-class 'prefs))) cclass data)
  (let ((path "/com/crategus/pinus/prefs5.ui"))
    (gtk:widget-class-set-template-from-resource cclass path)
    (gtk:widget-class-bind-template-child cclass "fontbutton")
    (gtk:widget-class-bind-template-child cclass "dropdown")))

(defmethod gobject:object-instance-init :after
           ((subclass (eql (find-class 'prefs))) instance data)
  (gtk:widget-init-template instance))

(defun string-to-font-desc (gvalue variant)
  (let* ((str (g:variant-string variant))
         (desc (pango:font-description-from-string str)))
    (setf (g:value-boxed gvalue) desc)
    t))

(defun font-desc-to-string (gvalue vtype)
  (declare (ignore vtype))
  (let* ((desc (g:value-boxed gvalue))
         (str (pango:font-description-to-string desc)))
    (g:variant-new-string str)))

(defun transition-to-pos (gvalue variant)
  (let ((str (string-downcase (g:variant-string variant))))
    (cond ((string= "crossfade" str)
           (g:value-set gvalue 1 "guint"))
          ((string= "slide-left-right" str)
           (g:value-set gvalue 2 "guint"))
          (t
           (g:value-set gvalue 0 "guint")))
    t))

(defun pos-to-transition (gvalue vtype)
  (declare (ignore vtype))
  (let ((value (g:value-get gvalue "guint")))
    (cond ((= 1 value)
           (g:variant-new-string "crossfade"))
          ((= 2 value)
           (g:variant-new-string "slide-left-right"))
          (t
           (g:variant-new-string "none")))))

(defun prefs-new (win)
  (let* ((prefs (g:object-new "Pinus5Prefs" :transient-for win))
         (settings (g:settings-new "com.crategus.pinus"))
         (font (gtk:widget-template-child prefs "Pinus5Prefs" "fontbutton"))
         (transition (gtk:widget-template-child prefs "Pinus5Prefs" "dropdown")))
    ;; Store settings
    (setf (prefs-settings prefs) settings)
    ;; Store widget from template
    (setf (prefs-font prefs) font)
    (setf (prefs-transition prefs) transition)
    ;; Set bindings
    (g:settings-bind-with-mapping settings "font"
                                  font "font-desc"
                                  :default
                                  #'string-to-font-desc
                                  #'font-desc-to-string)
    (g:settings-bind-with-mapping settings "transition"
                                  transition "selected"
                                  :default
                                  #'transition-to-pos
                                  #'pos-to-transition)
    prefs))

;;; ----------------------------------------------------------------------------

;; Implementation of the WINDOW subclass

(gobject:define-gobject-subclass "Pinus5Window" window
  (:superclass gtk:application-window
   :export t
   :interfaces ())
  ((stack
    window-stack
    "stack" "GObject" t t)
   (gearmenu
    window-gearmenu
    "gearmenu" "GObject" t t)
   (settings
    window-settings
    "settings" "GObject" t t)))

(defmethod gobject:object-class-init :after
           ((subclass (eql (find-class 'window))) cclass data)
  (let ((path "/com/crategus/pinus/window5.ui"))
    (gtk:widget-class-set-template-from-resource cclass path)
    (gtk:widget-class-bind-template-child cclass "stack")
    (gtk:widget-class-bind-template-child cclass "gearmenu")))

(defmethod gobject:object-instance-init :after
           ((subclass (eql (find-class 'window))) instance data)
  (gtk:widget-init-template instance))

(defun window-new (app)
  (let* ((path "/com/crategus/pinus/gearmenu.ui")
         (builder (gtk:builder-new-from-resource path))
         (menu (gtk:builder-object builder "menu"))
         (window (g:object-new "Pinus5Window" :application app))
         (stack (gtk:widget-template-child window "Pinus5Window" "stack"))
         (gearmenu (gtk:widget-template-child window "Pinus5Window" "gearmenu"))
         (settings (g:settings-new "com.crategus.pinus")))
    ;; Store widgets from template
    (setf (window-stack window) stack
          (window-gearmenu window) gearmenu)
    ;; Set gear menu model
    (setf (gtk:menu-button-menu-model gearmenu) menu)
    ;; Store settings
    (setf (window-settings window) settings)
    ;; Set bindings
    (g:settings-bind settings "transition"
                     stack "transition-type"
                     :default)
    window))

(defun window-open (win filename)
  (let* ((view (g:object-new "GtkTextView"
                             :editable nil
                             :cursor-visible nil))
         (buffer (gtk:text-view-buffer view))
         (scrolled (g:object-new "GtkScrolledWindow"
                                 :child view
                                 :hexpand t
                                 :vexpand t))
         (title (file-namestring filename)))
    ;; Load file into BUFFER and add SCROLLED to STACK
    (when (and filename (probe-file filename))
      (gtk:text-buffer-load-file buffer filename)
      (let* ((tag (gtk:text-buffer-create-tag buffer "font"))
             (start (gtk:text-buffer-start-iter buffer))
             (end (gtk:text-buffer-end-iter buffer)))
        (g:settings-bind (window-settings win) "font"
                         tag "font"
                         :default)
        (gtk:text-buffer-apply-tag buffer tag start end))
      (gtk:stack-add-titled (window-stack win) scrolled title title))))

;;; ----------------------------------------------------------------------------

;; Implementation of the APPLICATION subclass

(gobject:define-gobject-subclass "Pinus5Application" application
  (:superclass gtk:application
   :export t
   :interfaces ())
  nil)

(defmethod gobject:object-class-init :after
           ((subclass (eql (find-class 'application))) cclass data)
)

(defmethod gobject:object-instance-init :after
           ((subclass (eql (find-class 'application))) instance data)
)

(defun application-new ()
  (g:object-new "Pinus5Application"
                :application-id "com.crategus.pinus5"
                :flags :handles-open))

;; Override virtual functions for the APPLICATION subclass

(gobject:define-vtable ("Pinus5Application" application)
  ;; Parent class
  (:skip parent-instance (:struct gobject:object-class))
  ;; Virtual functions
  (startup (:void (application (g:object application))) :chained :after)
  (activate (:void (application (g:object application))) :chained :before)
  (open (:void (app (g:object application))
               (files :pointer)
               (nfiles :int)
               (hint :string)) :chained :before)
  (:skip command-line :pointer))

(defun application-activate (app)
  (let ((filename (glib-sys:sys-path "pinus5.lisp"))
        (window (window-new app)))
    (window-open window filename)
    (gtk:window-present window)))

(defmethod application-activate-impl ((app application))
  (application-activate app))

(defun application-open (app files nfiles hint)
  (declare (ignore hint))
  (let ((window (gtk:application-active-window app)))
    (unless window
      (setf window (window-new app)))
    (dotimes (i nfiles)
      (let* ((file (cffi:mem-aref files '(g:object g:file) i))
             (filename (g:file-get-parse-name file)))
        (window-open window filename)))
    (gtk:window-present window)))

(defmethod application-open-impl ((app application) files nfiles hint)
  (application-open app files nfiles hint))

(defun preferences-activated (action parameter application)
  (declare (ignore action parameter))
  (let* ((window (gtk:application-active-window application))
         (prefs (prefs-new window)))
    (gtk:window-present prefs)))

(defun quit-activated (action parameter application)
  (declare (ignore action parameter))
  (let ((windows (gtk:application-windows application)))
    (dolist (window windows)
      (gtk:window-destroy window))))

(defun application-startup (app)
  (let ((entries (list (list "preferences"
                             (lambda (action parameter)
                               (preferences-activated action parameter app)))
                       (list "quit"
                             (lambda (action parameter)
                               (quit-activated action parameter app))))))
    ;; Add action entries and accelerators to the application
    (g:action-map-add-action-entries app entries)
    (setf (gtk:application-accels-for-action app "app.quit") "<Control>q")))

(defmethod application-startup-impl ((app application))
  (application-startup app))

;;; ----------------------------------------------------------------------------

(defun pinus (&rest argv)
  (gio:with-resources ((resource (glib-sys:check-and-create-resources
                                         "pinus.gresource.xml"
                                         :sourcedir "resource/"
                                         :package "pinus"
                                         :verbose t)))
    (let ((argv (cons "Pinus 6" (or argv (uiop:command-line-arguments))))
          (app (application-new)))
      (g:application-run app argv))))

;;; --- End of file pinus5.lisp ------------------------------------------------
