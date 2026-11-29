(in-package :gtk-test)

(def-suite gtk-accessible-hyperlink :in gtk-accessibility)
(in-suite gtk-accessible-hyperlink)

;;; --- Types and Values -------------------------------------------------------

;;;     GtkAccessibleHyperlink

(test gtk-accessble-hyperlink-class
  ;; Check type
  (is (g:type-is-object "GtkAccessibleHyperlink"))
  ;; Check registered name
  (is (eq 'gtk:accessible-hyperlink
          (glib:symbol-for-gtype "GtkAccessibleHyperlink")))
  ;; Check type initializer
  (is (eq (g:gtype "GtkAccessibleHyperlink")
          (g:gtype (cffi:foreign-funcall "gtk_accessible_hyperlink_get_type" :size))))
  ;; Check parent
  (is (eq (g:gtype "GObject")
          (g:type-parent "GtkAccessibleHyperlink")))
  ;; Check children
  (is (equal '()
             (glib-test:list-children "GtkAccessibleHyperlink")))
  ;; Check interfaces
  (is (equal '("GtkAccessible")
             (glib-test:list-interfaces "GtkAccessibleHyperlink")))
  ;; Check properties
  (is (equal '("accessible-role")
             (glib-test:list-properties "GtkAccessibleHyperlink")))
  ;; Check signals
  (is (equal '()
             (glib-test:list-signals "GtkAccessibleHyperlink")))
  ;; Check class definition
  (is (equal '(GOBJECT:DEFINE-GOBJECT "GtkAccessibleHyperlink"
                                      GTK:ACCESSIBLE-HYPERLINK
                      (:SUPERCLASS GOBJECT:OBJECT
                       :EXPORT T
                       :INTERFACES ("GtkAccessible")
                       :TYPE-INITIALIZER "gtk_accessible_hyperlink_get_type")
                      NIL)
             (gobject:get-gtype-definition "GtkAccessibleHyperlink"))))

;;; --- Functions --------------------------------------------------------------

;;;     gtk_accessible_hyperlink_new

(test gtk-accessible-hyperlink-new
  (glib-test:with-check-memory ((label (gtk:label-new "label")) accessible)
    (is (typep (setf accessible
                     (gtk:accessible-hyperlink-new label 0 "http://gtk.org"))
               'gtk:accessible-hyperlink))))

;;;     gtk_accessible_hyperlink_set_platform_state

(test gtk-accessible-hyperlink-set-platform-state
  (glib-test:with-check-memory ((label (gtk:label-new "label"))
                                (accessible (gtk:accessible-hyperlink-new label 0 "http://gtk.org")))
    (is-false (gtk:accessible-platform-state accessible :focusable))
    (is-false (gtk:accessible-hyperlink-set-platform-state accessible :focusable t))
    (is-true (gtk:accessible-platform-state accessible :focusable))))

;;; 2026-11-18
