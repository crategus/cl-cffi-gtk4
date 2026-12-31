(in-package :gtk-test)

(def-suite gtk-password-entry :in gtk-data-entry)
(in-suite gtk-password-entry)

;;; --- Types and Values -------------------------------------------------------

;;;     GtkPasswordEntryBuffer                             Since 4.4

(test gtk-password-entry-buffer-class
  ;; Check type
  (is (g:type-is-object "GtkPasswordEntryBuffer"))
  ;; Check registered name
  (is (eq 'gtk:password-entry-buffer
          (glib:symbol-for-gtype "GtkPasswordEntryBuffer")))
  ;; Check type initializer
  (is (eq (g:gtype "GtkPasswordEntryBuffer")
          (g:gtype (cffi:foreign-funcall "gtk_password_entry_buffer_get_type"
                                         :size))))
  ;; Check parent
  (is (eq (g:gtype "GtkEntryBuffer")
          (g:type-parent "GtkPasswordEntryBuffer")))
  ;; Check children
  (is (equal '()
             (glib-test:list-children "GtkPasswordEntryBuffer")))
  ;; Check interfaces
  (is (equal '()
             (glib-test:list-interfaces "GtkPasswordEntryBuffer")))
  ;; Check properties
  (is (equal '()
             (glib-test:list-properties "GtkPasswordEntryBuffer")))
  ;; Check signals
  (is (equal '()
             (glib-test:list-signals "GtkPasswordEntryBuffer")))
  ;; Check class definition
  (is (equal '(GOBJECT:DEFINE-GOBJECT "GtkPasswordEntryBuffer"
                                      GTK:PASSWORD-ENTRY-BUFFER
                      (:SUPERCLASS GTK:ENTRY-BUFFER
                       :EXPORT T
                       :INTERFACES NIL
                       :TYPE-INITIALIZER "gtk_password_entry_buffer_get_type")
                      NIL)
             (gobject:get-gtype-definition "GtkPasswordEntryBuffer"))))

;;;     gtk_password_entry_buffer_new                      Since 4.4

(test gtk-password-entry-buffer-new
  (glib-test:with-check-memory (buffer)
    (is (typep (setf buffer
                     (gtk:password-entry-buffer-new)) 'gtk:password-entry-buffer))))

;;;     GtkPasswordEntry

(test gtk-password-entry-class
  ;; Check type
  (is (g:type-is-object "GtkPasswordEntry"))
  ;; Check registered name
  (is (eq 'gtk:password-entry
          (glib:symbol-for-gtype "GtkPasswordEntry")))
  ;; Check type initializer
  (is (eq (g:gtype "GtkPasswordEntry")
          (g:gtype (cffi:foreign-funcall "gtk_password_entry_get_type" :size))))
  ;; Check parent
  (is (eq (g:gtype "GtkWidget")
          (g:type-parent "GtkPasswordEntry")))
  ;; Check children
  (is (equal '()
             (glib-test:list-children "GtkPasswordEntry")))
  ;; Check interfaces
  (is (equal '("GtkAccessible" "GtkBuildable" "GtkConstraintTarget"
               "GtkEditable")
             (glib-test:list-interfaces "GtkPasswordEntry")))
  ;; Check properties
  #+gtk-4-24
  (is (equal '("activates-default" "complete-text" "cursor-position" "editable"
               "enable-undo" "extra-menu" "input-interceptor" "max-width-chars"
               "placeholder-text" "selection-bound" "show-peek-icon" "text"
               "width-chars" "xalign")
             (glib-test:list-properties "GtkPasswordEntry")))
  #-gtk-4-24
  (is (equal '("activates-default" "cursor-position" "editable" "enable-undo"
               "extra-menu" "max-width-chars" "placeholder-text"
               "selection-bound" "show-peek-icon" "text" "width-chars" "xalign")
             (glib-test:list-properties "GtkPasswordEntry")))
  ;; Check signals
  (is (equal '("activate")
             (glib-test:list-signals "GtkPasswordEntry")))
  ;; Check CSS name
  (is (string= "entry"
               (gtk:widget-class-css-name "GtkPasswordEntry")))
  ;; Check accessible role
  (is (eq :TEXT-BOX (gtk:widget-class-accessible-role "GtkPasswordEntry")))
  ;; Check class definition
  (is (equal '(GOBJECT:DEFINE-GOBJECT "GtkPasswordEntry" GTK:PASSWORD-ENTRY
                      (:SUPERCLASS GTK:WIDGET
                       :EXPORT T
                       :INTERFACES
                       ("GtkAccessible" "GtkBuildable" "GtkConstraintTarget"
                        "GtkEditable")
                       :TYPE-INITIALIZER "gtk_password_entry_get_type")
                      ((ACTIVATES-DEFAULT PASSWORD-ENTRY-ACTIVATES-DEFAULT
                        "activates-default" "gboolean" T T)
                       (EXTRA-MENU PASSWORD-ENTRY-EXTRA-MENU
                        "extra-menu" "GMenuModel" T T)
                       (PLACEHOLDER-TEXT PASSWORD-ENTRY-PLACEHOLDER-TEXT
                        "placeholder-text" "gchararray" T T)
                       (SHOW-PEEK-ICON PASSWORD-ENTRY-SHOW-PEEK-ICON
                        "show-peek-icon" "gboolean" T T)))
             (gobject:get-gtype-definition "GtkPasswordEntry"))))

;;; --- Signals ----------------------------------------------------------------

(test gtk-password-entry-activate-signal
  (let* ((name "activate")
         (gtype (g:gtype "GtkPasswordEntry"))
         (query (g:signal-query (g:signal-lookup name gtype))))
    ;; Retrieve name and gtype
    (is (string= name (g:signal-query-signal-name query)))
    (is (eq gtype (g:signal-query-owner-type query)))
    ;; Check flags
    (is (equal '(:ACTION :RUN-LAST)
               (sort (g:signal-query-signal-flags query) #'string<)))
    ;; Check return type
    (is (eq (g:gtype "void") (g:signal-query-return-type query)))
    ;; Check parameter types
    (is (equal '()
               (mapcar #'g:type-name (g:signal-query-param-types query))))))

;;; --- Properties -------------------------------------------------------------

(test gtk-password-entry-properties
  (glib-test:with-check-memory ((entry (g:object-new "GtkPasswordEntry")))
    (is-false (gtk:password-entry-activates-default entry))
    (is-false (gtk:password-entry-extra-menu entry))
    (is-false (gtk:password-entry-placeholder-text entry))
    (is-false (gtk:password-entry-show-peek-icon entry))))

;;; --- Functions --------------------------------------------------------------

;;;     gtk_password_entry_buffer_new

(test gtk-password-entry-buffer-new
  (glib-test:with-check-memory (buffer)
    (is (typep (setf buffer
                     (gtk:password-entry-buffer-new)) 'gtk:password-entry-buffer))))

;;;     gtk_password_entry_new

(test gtk-password-entry-new
  (glib-test:with-check-memory (entry)
    (is (typep (setf entry
                     (gtk:password-entry-new)) 'gtk:password-entry))))

;;; 2026-12-30
