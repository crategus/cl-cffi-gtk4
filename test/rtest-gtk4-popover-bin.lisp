(in-package :gtk-test)

(def-suite gtk-popover-bin :in gtk-popover-widgets)
(in-suite gtk-popover-bin)

;;; --- Types and Values -------------------------------------------------------

;;;     GtkPopoverBin

(test gtk-popover-bin-class
  ;; Check type
  (is (g:type-is-object "GtkPopoverBin"))
  ;; Check registered name
  (is (eq 'gtk:popover-bin
          (glib:symbol-for-gtype "GtkPopoverBin")))
  ;; Check type initializer
  (is (eq (g:gtype "GtkPopoverBin")
          (g:gtype (cffi:foreign-funcall "gtk_popover_bin_get_type" :size))))
  ;; Check parent
  (is (eq (g:gtype "GtkWidget")
          (g:type-parent "GtkPopoverBin")))
  ;; Check children
  (is (equal '()
             (glib-test:list-children "GtkPopoverBin")))
  ;; Check interfaces
  (is (equal '("GtkAccessible" "GtkBuildable" "GtkConstraintTarget")
             (glib-test:list-interfaces "GtkPopoverBin")))
  ;; Check properties
  (is (equal '("child" "handle-input" "menu-model" "popover")
             (glib-test:list-properties "GtkPopoverBin")))
  ;; Check signals
  (is (equal '()
             (glib-test:list-signals "GtkPopoverBin")))
  ;; Check CSS name
  (is (string= "popoverbin"
               (gtk:widget-class-css-name "GtkPopoverBin")))
  ;; Check accessible role
  (is (eq :widget
          (gtk:widget-class-accessible-role "GtkPopoverBin")))
  ;; Check class definition
  (is (equal '(GOBJECT:DEFINE-GOBJECT "GtkPopoverBin" GTK:POPOVER-BIN
                      (:SUPERCLASS GTK:WIDGET
                       :EXPORT T
                       :INTERFACES
                       ("GtkAccessible" "GtkBuildable" "GtkConstraintTarget")
                       :TYPE-INITIALIZER "gtk_popover_bin_get_type")
                      ((CHILD POPOVER-BIN-CHILD "child" "GtkWidget" T T)
                       (HANDLE-INPUT POPOVER-BIN-HANDLE-INPUT "handle-input"
                        "gboolean" T T)
                       (MENU-MODEL POPOVER-BIN-MENU-MODEL "menu-model"
                        "GMenuModel" T T)
                       (POPOVER POPOVER-BIN-POPOVER "popover" "GtkPopover" T T)))
             (gobject:get-gtype-definition "GtkPopoverBin"))))

;;; --- Properties -------------------------------------------------------------

(test gtk-popover-bin-properties
  (glib-test:with-check-memory ((popover (g:object-new "GtkPopoverBin")))
    (is-false (gtk:popover-bin-child popover))
    (is-false (gtk:popover-bin-handle-input popover))
    (is-false (gtk:popover-bin-menu-model popover))
    (is-false (gtk:popover-bin-popover popover))))

;;; --- Functions --------------------------------------------------------------

;;;     gtk_popover_bin_new

(test gtk-popover-bin-new
  (glib-test:with-check-memory (popover)
    (is (typep (setf popover (gtk:popover-bin-new)) 'gtk:popover-bin))))

;;;     gtk_popover_bin_popup
;;;     gtk_popover_bin_popdown

;;; 2026-12-25
