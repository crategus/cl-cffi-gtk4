(in-package :gtk-test)

(def-suite gtk-font-chooser-widget :in gtk-deprecated)
(in-suite gtk-font-chooser-widget)

;;; --- Types and Values -------------------------------------------------------

;;;     GtkFontChooserWidget

(test gtk-font-chooser-widget-class
  ;; Check type
  (is (g:type-is-object "GtkFontChooserWidget"))
  ;; Check registered name
  (is (eq 'gtk:font-chooser-widget
          (glib:symbol-for-gtype "GtkFontChooserWidget")))
  ;; Check type initializer
  (is (eq (g:gtype "GtkFontChooserWidget")
          (g:gtype (cffi:foreign-funcall "gtk_font_chooser_widget_get_type"
                                         :size))))
  ;; Check parent
  (is (eq (g:gtype "GtkWidget")
          (g:type-parent "GtkFontChooserWidget")))
  ;; Check children
  (is (equal '()
             (glib-test:list-children "GtkFontChooserWidget")))
  ;; Check interfaces
  (is (equal '("GtkAccessible" "GtkBuildable" "GtkConstraintTarget"
               "GtkFontChooser")
             (glib-test:list-interfaces "GtkFontChooserWidget")))
  ;; Check properties
  (is (equal '("font" "font-desc" "font-features" "language" "level"
               "preview-text" "show-preview-entry" "tweak-action")
             (glib-test:list-properties "GtkFontChooserWidget")))
  ;; Check signals
  (is (equal '()
             (glib-test:list-signals "GtkFontChooserWidget")))
  ;; Check CSS name
  (is (string= "fontchooser"
               (gtk:widget-class-css-name "GtkFontChooserWidget")))
  ;; Check accessible role
  (is (eq :widget (gtk:widget-class-accessible-role "GtkFontChooserWidget")))
  ;; Check class definition
  (is (equal '(GOBJECT:DEFINE-GOBJECT "GtkFontChooserWidget" GTK:FONT-CHOOSER-WIDGET
                      (:SUPERCLASS GTK:WIDGET
                       :EXPORT T
                       :INTERFACES
                       ("GtkAccessible" "GtkBuildable" "GtkConstraintTarget"
                        "GtkFontChooser")
                       :TYPE-INITIALIZER "gtk_font_chooser_widget_get_type")
                      ((TWEAK-ACTION FONT-CHOOSER-WIDGET-TWEAK-ACTION
                        "tweak-action" "GAction" T NIL)))
             (gobject:get-gtype-definition "GtkFontChooserWidget"))))

;;; --- Properties -------------------------------------------------------------

;; On Linux we have one more reference for the font chooser widget.
;; What's going on here?

#-windows
(test gtk-font-chooser-widget-properties
  (let ((glib-sys:*warn-deprecated* nil))
    (glib-test:with-check-memory ((widget :ref 2) :strong 2)
      (is (typep (setf widget
                       (make-instance 'gtk:font-chooser-widget))
                 'gtk:font-chooser-widget))
      (is (typep (gtk:font-chooser-widget-tweak-action widget) 'g:action)))))

;; a strong reference for the g:action object

#+windows
(test gtk-font-chooser-widget-properties
  (let ((glib-sys:*warn-deprecated* nil))
    (glib-test:with-check-memory (widget :strong 1)
      (is (typep (setf widget
                       (make-instance 'gtk:font-chooser-widget))
                 'gtk:font-chooser-widget))
      (is (typep (gtk:font-chooser-widget-tweak-action widget) 'g:action)))))

;;; --- Functions --------------------------------------------------------------

;;;     gtk_font_chooser_widget_new

;; On Linux we have one more reference for the font chooser widget.
;; What's going on here?

#-windows
(test gtk-font-chooser-widget-new
  (let ((glib-sys:*warn-deprecated* nil))
    (glib-test:with-check-memory ((widget :ref 2) :strong 1)
      (is (typep (setf widget
                       (gtk:font-chooser-widget-new)) 'gtk:font-chooser-widget)))))
#+windows
(test gtk-font-chooser-widget-new
  (let ((glib-sys:*warn-deprecated* nil))
    (glib-test:with-check-memory (widget)
      (is (typep (setf widget
                       (gtk:font-chooser-widget-new)) 'gtk:font-chooser-widget)))))

;;; 2026-07-14
