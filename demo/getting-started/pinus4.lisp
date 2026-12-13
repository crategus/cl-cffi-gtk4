;;; pinus4.lisp
;;;
;;; Adding a gear menu with actions

(defpackage :pinus4
  (:use :common-lisp)
  (:export #:pinus))

(in-package :pinus4)

;;; ----------------------------------------------------------------------------

;; Implementation of the WINDOW subclass

(gobject:define-gobject-subclass "Pinus4Window" window
  (:superclass gtk:application-window
   :export t
   :interfaces ())
  ((stack
    window-stack
    "stack" "GObject" t t)
   (gearmenu
    window-gearmenu
    "gearmenu" "GObject" t t)))

(defmethod gobject:object-class-init :after
           ((subclass (eql (find-class 'window))) cclass data)
  (let ((path "/com/crategus/pinus/window4.ui"))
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
         (window (g:object-new "Pinus4Window" :application app))
         (stack (gtk:widget-template-child window "Pinus4Window" "stack"))
         (gearmenu (gtk:widget-template-child window "Pinus4Window" "gearmenu")))
    ;; Store widgets from template
    (setf (window-stack window) stack
          (window-gearmenu window) gearmenu)
    ;; Set gear menu model
    (setf (gtk:menu-button-menu-model gearmenu) menu)
    window))

(defun window-open (win filename)
  (let* ((view (g:object-new "GtkTextView"
                             :editable nil
                             :cursor-visible nil))
         (scrolled (g:object-new "GtkScrolledWindow"
                                 :child view
                                 :hexpand t
                                 :vexpand t))
         (title (file-namestring filename)))
    ;; Load file into BUFFER and add SCROLLED to STACK
    (when (and filename (probe-file filename))
      (let ((buffer (gtk:text-view-buffer view)))
        (gtk:text-buffer-load-file buffer filename)
        (gtk:stack-add-titled (window-stack win) scrolled title title)))))

;;; ----------------------------------------------------------------------------

;; Implementation of the APPLICATION subclass

(gobject:define-gobject-subclass "Pinus4Application" application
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
  (g:object-new "Pinus4Application"
                :application-id "com.crategus.pinus4"
                :flags :handles-open))

;; Override virtual functions for the APPLICATION subclass

(gobject:define-vtable ("Pinus4Application" application)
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
  (let ((filename (glib-sys:sys-path "pinus4.lisp"))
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
  (declare (ignore action parameter application))
)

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
    (let ((argv (cons "Pinus 4" (or argv (uiop:command-line-arguments))))
          (app (application-new)))
      (g:application-run app argv))))

;;; --- End of file pinus4.lisp ------------------------------------------------
