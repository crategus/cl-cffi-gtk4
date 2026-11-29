(in-package :gtk-test)

(def-suite gtk-svg-widget :in gtk-media-support)
(in-suite gtk-svg-widget)

;;; --- Types and Values -------------------------------------------------------

;;;     GtkSvgWidget

(test svg-widget-class
  ;; Check type
  (is (g:type-is-object "GtkSvgWidget"))
  ;; Check registered name
  (is (eq 'gtk:svg-widget
          (glib:symbol-for-gtype "GtkSvgWidget")))
  ;; Check type initializer
  (is (eq (g:gtype "GtkSvgWidget")
          (g:gtype (cffi:foreign-funcall "gtk_svg_widget_get_type" :size))))
  ;; Check parent
  (is (eq (g:gtype "GtkWidget")
          (g:type-parent "GtkSvgWidget")))
  ;; Check children
  (is (equal '()
             (glib-test:list-children "GtkSvgWidget")))
  ;; Check interfaces
  (is (equal '("GtkAccessible" "GtkBuildable" "GtkConstraintTarget")
             (glib-test:list-interfaces "GtkSvgWidget")))
  ;; Check properties
  (is (equal '("resource" "state" "stylesheet" "svg")
             (glib-test:list-properties "GtkSvgWidget")))
  ;; Check signals
  (is (equal '("activate" "error")
             (glib-test:list-signals "GtkSvgWidget")))
  ;; Check CSS name
  (is (string= "svg"
               (gtk:widget-class-css-name "GtkSvgWidget")))
  ;; Check accessible role
  (is (eq :widget
          (gtk:widget-class-accessible-role "GtkSvgWidget")))
  ;; Check class definition
  (is (equal '(GOBJECT:DEFINE-GOBJECT "GtkSvgWidget" GTK:SVG-WIDGET
                      (:SUPERCLASS GTK:WIDGET
                       :EXPORT T
                       :INTERFACES
                       ("GtkAccessible" "GtkBuildable" "GtkConstraintTarget")
                       :TYPE-INITIALIZER "gtk_svg_widget_get_type")
                      ((RESOURCE SVG-WIDGET-RESOURCE "resource" "gchararray" T T)
                       (STATE SVG-WIDGET-STATE "state" "guint" T T)
                       (STYLESHEET SVG-WIDGET-STYLESHEET "stylesheet" "GBytes" T T)
                       (SVG SVG-WIDGET-SVG "svg" "GtkSvg" T NIL)))
             (gobject:get-gtype-definition "GtkSvgWidget"))))

;;; --- Signals ----------------------------------------------------------------

;;;     activate
;;;     error

;;; ---- Properties ------------------------------------------------------------

;;;     resource
;;;     state
;;;     stylesheet
;;;     svg

;;; --- Functions --------------------------------------------------------------

;;;     gtk_svg_widget_new
;;;     gtk_svg_widget_load_from_bytes

;;; 2026-10-28
