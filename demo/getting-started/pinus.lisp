;;; pinus.lisp
;;;
;;; Properties

(defpackage :pinus
  (:use :common-lisp)
  (:export #:pinus
           #:search-text-changed
           #:visible-child-changed))

(in-package :pinus)

;;; ----------------------------------------------------------------------------

;; Implementation of the PREFS subclass

(gobject:define-gobject-subclass "PinusPrefs" prefs
  (:superclass gtk:window
   :export t
   :interfaces ())
  ((settings
    prefs-settings
    "settings" "GObject" t t)
   (font
    prefs-font
    "font" "GtkWidget" t t)
   (transition
    prefs-transition
    "transition" "GtkWidget" t t)))

(defmethod gobject:object-class-init :after
           ((subclass (eql (find-class 'prefs))) cclass data)
  (let ((path "/com/crategus/pinus/prefs.ui"))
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
  (let* ((prefs (g:object-new "PinusPrefs" :transient-for win))
         (settings (g:settings-new "com.crategus.pinus"))
         (font (gtk:widget-template-child prefs "PinusPrefs" "fontbutton"))
         (transition (gtk:widget-template-child prefs "PinusPrefs" "dropdown")))
    ;; Store settings
    (setf (prefs-settings prefs) settings)
    ;; Store widgets from template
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

(gobject:define-gobject-subclass "PinusWindow" window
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
    "search" "GObject" t t)
   (searchbar
    window-searchbar
    "searchbar" "GObject" t t)
   (searchentry
    window-searchentry
    "searchentry" "GObject" t t)
   (sidebar
    window-sidebar
    "sidebar" "GObject" t t)
   (words
    window-words
    "words" "GObject" t t)
   (lines
    window-lines
    "lines" "GObject" t t)
   (lineslabel
    window-lineslabel
    "lines-label" "GObject" t t)))

(defmethod gobject:object-class-init :after
           ((subclass (eql (find-class 'window))) cclass data)
  (let ((path "/com/crategus/pinus/window.ui"))
    (gtk:widget-class-set-template-from-resource cclass path)
    ;; Set builder scope
    (gtk:widget-class-set-template-scope cclass
                                         (g:object-new "GtkBuilderClScope"))
    ;; Bind objects from the template
    (gtk:widget-class-bind-template-child cclass "stack")
    (gtk:widget-class-bind-template-child cclass "gearmenu")
    (gtk:widget-class-bind-template-child cclass "searchbutton")
    (gtk:widget-class-bind-template-child cclass "searchbar")
    (gtk:widget-class-bind-template-child cclass "searchentry")
    (gtk:widget-class-bind-template-child cclass "sidebar")
    (gtk:widget-class-bind-template-child cclass "listbox")
    (gtk:widget-class-bind-template-child cclass "lineslabel")
    (gtk:widget-class-bind-template-child cclass "lines")))

(defmethod gobject:object-instance-init :after
           ((subclass (eql (find-class 'window))) instance data)
  (gtk:widget-init-template instance))

(defun window-new (app)
  (let* ((path "/com/crategus/pinus/gearmenu.ui")
         (builder (gtk:builder-new-from-resource path))
         (menu (gtk:builder-object builder "menu"))
         (window (g:object-new "PinusWindow" :application app))
         (stack (gtk:widget-template-child window "PinusWindow" "stack"))
         (gearmenu (gtk:widget-template-child window "PinusWindow" "gearmenu"))
         (searchbutton (gtk:widget-template-child window "PinusWindow" "searchbutton"))
         (searchbar (gtk:widget-template-child window "PinusWindow" "searchbar"))
         (searchentry (gtk:widget-template-child window "PinusWindow" "searchentry"))
         (sidebar (gtk:widget-template-child window "PinusWindow" "sidebar"))
         (words (gtk:widget-template-child window "PinusWindow" "listbox"))
         (lineslabel (gtk:widget-template-child window "PinusWindow" "lineslabel"))
         (lines (gtk:widget-template-child window "PinusWindow" "lines"))
         (settings (g:settings-new "com.crategus.pinus")))
    ;; Store widgets from template
    (setf (window-stack window) stack)
    (setf (window-gearmenu window) gearmenu)
    (setf (window-searchbutton window) searchbutton)
    (setf (window-searchbar window) searchbar)
    (setf (window-searchentry window) searchentry)
    (setf (window-sidebar window) sidebar)
    (setf (window-words window) words)
    (setf (window-lines window) lines)
    (setf (window-lineslabel window) lineslabel)
    ;; Set gear menu model
    (setf (gtk:menu-button-menu-model gearmenu) menu)
    ;; Store settings
    (setf (window-settings window) settings)
    ;; Set bindings
    (g:settings-bind settings "transition"
                     stack "transition-type"
                     :default)
    (g:settings-bind settings "show-words"
                     sidebar "reveal-child"
                     :default)
    (g:object-bind-property searchbutton "active"
                            searchbar "search-mode-enabled"
                            :bidirectional)
    (g:signal-connect sidebar "notify::reveal-child"
                      (lambda (sidebar pspec)
                        (declare (ignore sidebar pspec))
                        (update-words window)))
    ;; Create and set actions
    (let ((action (g:settings-create-action settings "show-words")))
      (g:action-map-add-action window action))
    (let ((action (g:property-action-new "show-lines" lines "visible")))
      (g:action-map-add-action window action)
      (g:object-bind-property lines "visible"
                              lineslabel "visible"
                              :default))
    ;; Return initialized window
    window))

(defun search-text-changed (entry)
  (let ((text (gtk:editable-text entry)))
    (unless (> 0 (length text))
      (let* ((window (gtk:widget-ancestor entry "PinusWindow"))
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
    (let ((window (gtk:widget-ancestor stack "PinusWindow")))
      (setf (gtk:search-bar-search-mode-enabled (window-searchbar window)) nil)
      (update-words window)
      (update-lines window))))

(defun find-word (button)
  (let ((window (gtk:widget-ancestor button "PinusWindow"))
        (word (gtk:button-label button)))
    (setf (gtk:editable-text (window-searchentry window)) word)))

(defun update-words (win)
  (let ((tab (gtk:stack-visible-child (window-stack win))))
    (when tab
      (let ((words (g:settings-strv (window-settings win) "words")))
        (gtk:list-box-remove-all (window-words win))
        (dolist (word words)
          (let* ((label (format nil "~a" (string-downcase word)))
                 (row (gtk:button-new-with-label label)))
            (gtk:widget-add-css-class row "flat")
            (gtk:widget-add-css-class row "monospace")
            (g:signal-connect row "clicked" #'find-word)
            (gtk:list-box-append (window-words win) row)))))))

(defun update-lines (win)
  (let ((tab (gtk:stack-visible-child (window-stack win))))
    (when tab
      (let* ((view (gtk:scrolled-window-child tab))
             (buffer (gtk:text-view-buffer view))
             (cnt (gtk:text-buffer-line-count buffer)))
        (setf (gtk:label-text (window-lines win)) (format nil "~a" cnt))))))

(defun window-open (win filename)
  (let* ((view (g:object-new "GtkTextView"
                             :editable nil
                             :margin-top 6
                             :margin-bottom 6
                             :margin-start 6
                             :margin-end 6
                             :cursor-visible nil))
         (buffer (gtk:text-view-buffer view))
         (scrolled (g:object-new "GtkScrolledWindow"
                                 :child view
                                 :hexpand t
                                 :vexpand t))
         (file (file-namestring filename)))
    (gtk:stack-add-titled (window-stack win) scrolled file file)
    ;; Load the file into the buffer
    (when (and filename (probe-file filename))
      (gtk:text-buffer-load-file buffer filename))
    (let* ((tag (gtk:text-buffer-create-tag buffer "font"))
           (start (gtk:text-buffer-start-iter buffer))
           (end (gtk:text-buffer-end-iter buffer)))
      (g:settings-bind (window-settings win) "font"
                       tag "font"
                       :default)
      (gtk:text-buffer-apply-tag buffer tag start end))
    ;; Make search button sensitive
    (setf (gtk:widget-sensitive (window-searchbutton win)) t)
    (update-words win)
    (update-lines win)))

;;; ----------------------------------------------------------------------------

;; Implementation of the APPLICATION subclass

(gobject:define-gobject-subclass "PinusApplication" application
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
  (g:object-new "PinusApplication"
                :application-id "com.crategus.pinus"
                :flags :handles-open))

;; Override virtual functions for the APPLICATION subclass

(gobject:define-vtable ("PinusApplication" application)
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
  (let ((filename (glib-sys:sys-path "pinus.lisp"))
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
                                         :system "pinus"
                                         :verbose t)))
    (let ((argv (cons "Pinus" (or argv (uiop:command-line-arguments))))
          (app (application-new)))
      (g:application-run app argv))))

;;; --- End of file pinus.lisp -------------------------------------------------
