;;; pinus6.lisp
;;;
;;; Adding a search bar

(defpackage :pinus6
  (:use :common-lisp)
  (:export #:pinus
           #:search-text-changed
           #:visible-child-changed))

(in-package :pinus6)

;;; ----------------------------------------------------------------------------

;; Implementation of the PREFS subclass

(gobject:define-gobject-subclass "Pinus6Prefs" prefs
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
  (let ((path "/com/crategus/pinus/prefs6.ui"))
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
  (let* ((prefs (g:object-new "Pinus6Prefs" :transient-for win))
         (settings (g:settings-new "com.crategus.pinus"))
         (font (gtk:widget-template-child prefs "Pinus6Prefs" "fontbutton"))
         (transition (gtk:widget-template-child prefs "Pinus6Prefs" "dropdown")))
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

(gobject:define-gobject-subclass "Pinus6Window" window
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
    "settings" "GObject" t t)
   (searchbutton
    window-searchbutton
    "searchbutton" "GObject" t t)
   (searchbar
    window-searchbar
    "searchbar" "GObject" t t)))

(defmethod gobject:object-class-init :after
           ((subclass (eql (find-class 'window))) cclass data)
  (let ((path "/com/crategus/pinus/window6.ui"))
    (gtk:widget-class-set-template-from-resource cclass path)
    ;; Set builder scope
    (gtk:widget-class-set-template-scope cclass
                                         (g:object-new "GtkBuilderClScope"))
    ;; Bind objects from the template
    (gtk:widget-class-bind-template-child cclass "stack")
    (gtk:widget-class-bind-template-child cclass "gearmenu")
    (gtk:widget-class-bind-template-child cclass "searchbutton")
    (gtk:widget-class-bind-template-child cclass "searchbar")))

(defmethod gobject:object-instance-init :after
           ((subclass (eql (find-class 'window))) instance data)
  (gtk:widget-init-template instance))

(defun window-new (app)
  (let* ((path "/com/crategus/pinus/gearmenu.ui")
         (builder (gtk:builder-new-from-resource path))
         (menu (gtk:builder-object builder "menu"))
         (window (g:object-new "Pinus6Window" :application app))
         (stack (gtk:widget-template-child window "Pinus6Window" "stack"))
         (gearmenu (gtk:widget-template-child window "Pinus6Window" "gearmenu"))
         (searchbutton (gtk:widget-template-child window "Pinus6Window" "searchbutton"))
         (searchbar (gtk:widget-template-child window "Pinus6Window" "searchbar"))
         (settings (g:settings-new "com.crategus.pinus")))
    ;; Store widgets from template
    (setf (window-stack window) stack)
    (setf (window-gearmenu window) gearmenu)
    (setf (window-searchbutton window) searchbutton)
    (setf (window-searchbar window) searchbar)
    ;; Set gear menu model
    (setf (gtk:menu-button-menu-model gearmenu) menu)
    ;; Store settings
    (setf (window-settings window) settings)
    ;; Set bindings
    (g:settings-bind settings "transition"
                     stack "transition-type"
                     :default)
    (g:object-bind-property searchbutton "active"
                            searchbar "search-mode-enabled"
                            :bidirectional)
    window))

(defun search-text-changed (entry)
  (let ((text (gtk:editable-text entry)))
    (unless (> 0 (length text))
      (let* ((window (gtk:widget-ancestor entry "Pinus6Window"))
             (tab (gtk:stack-visible-child (window-stack window)))
             (view (gtk:scrolled-window-child tab))
             (buffer (gtk:text-view-buffer view))
             (start1 (gtk:text-buffer-start-iter buffer)))
        (multiple-value-bind (start end)
            (gtk:text-iter-search start1 text :flags :case-insensitive)
          (when (and start end)
            (gtk:text-buffer-select-range buffer start end)
            (gtk:text-view-scroll-to-iter view start)))))))

(defun visible-child-changed (stack pspec)
  (declare (ignore pspec))
  (unless (gtk:widget-in-destruction stack)
    (let ((window (gtk:widget-ancestor stack "Pinus6Window")))
      (setf (gtk:search-bar-search-mode-enabled (window-searchbar window)) nil))))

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
    (gtk:stack-add-titled (window-stack win) scrolled title title)
    ;; Load file into buffer
    (when (and filename (probe-file filename))
      (gtk:text-buffer-load-file buffer filename)
      (let* ((tag (gtk:text-buffer-create-tag buffer "font"))
             (start (gtk:text-buffer-start-iter buffer))
             (end (gtk:text-buffer-end-iter buffer)))
        (g:settings-bind (window-settings win) "font"
                         tag "font"
                         :default)
        (gtk:text-buffer-apply-tag buffer tag start end))
        ;; Make search button sensitive
        (setf (gtk:widget-sensitive (window-searchbutton win)) t))))

;;; ----------------------------------------------------------------------------

;; Implementation of the APPLICATION subclass

(gobject:define-gobject-subclass "Pinus6Application" application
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
  (g:object-new "Pinus6Application"
                :application-id "com.crategus.pinus6"
                :flags :handles-open))

;; Override virtual functions for the APPLICATION subclass

(gobject:define-vtable ("Pinus6Application" application)
  ;; Parent class
  (:skip parent-instance (:struct gobject:object-class))
  ;; Signals
  (startup (:void (application (g:object application))) :chained :after)
  (activate (:void (application (g:object application))) :chained :before)
  (open (:void (app (g:object application))
               (files :pointer)
               (nfiles :int)
               (hint :string)) :chained :before)
  (:skip command-line :pointer))

(defun application-activate (app)
  (let ((filename (glib-sys:sys-path "pinus6.lisp"))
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
    ;; Add actions entries for the application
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
    (let ((argv (cons "Pinus 7" (or argv (uiop:command-line-arguments))))
          (app (application-new)))
      (g:application-run app argv))))

;;; --- End of file pinus6.lisp ------------------------------------------------
