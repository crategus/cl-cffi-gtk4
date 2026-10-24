(in-package :gtk-test)

(def-suite gtk-color-dialog-button :in gtk-selector-widgets)
(in-suite gtk-color-dialog-button)

;;; --- Types and Values -------------------------------------------------------

;;;     GtkColorDialogButton

(test gtk-color-dialog-button-class
  ;; Check type
  (is (g:type-is-object "GtkColorDialogButton"))
  ;; Check registered name
  (is (eq 'gtk:color-dialog-button
          (glib:symbol-for-gtype "GtkColorDialogButton")))
  ;; Check type initializer
  (is (eq (g:gtype "GtkColorDialogButton")
          (g:gtype (cffi:foreign-funcall "gtk_color_dialog_button_get_type"
                                         :size))))
  ;; Check parent
  (is (eq (g:gtype "GtkWidget")
          (g:type-parent "GtkColorDialogButton")))
  ;; Check children
  (is (equal '()
             (glib-test:list-children "GtkColorDialogButton")))
  ;; Check interfaces
  (is (equal '("GtkAccessible" "GtkBuildable" "GtkConstraintTarget")
             (glib-test:list-interfaces "GtkColorDialogButton")))
  ;; Check properties
  (is (equal '("dialog" "rgba")
             (glib-test:list-properties "GtkColorDialogButton")))
  ;; Check signals
  (is (equal '("activate")
             (glib-test:list-signals "GtkColorDialogButton")))
  ;; Check class definition
  (is (equal '(GOBJECT:DEFINE-GOBJECT "GtkColorDialogButton" GTK:COLOR-DIALOG-BUTTON
                      (:SUPERCLASS GTK:WIDGET
                       :EXPORT T
                       :INTERFACES
                       ("GtkAccessible" "GtkBuildable" "GtkConstraintTarget")
                       :TYPE-INITIALIZER "gtk_color_dialog_button_get_type")
                      ((DIALOG COLOR-DIALOG-BUTTON-DIALOG
                        "dialog" "GtkColorDialog" T T)
                       (RGBA COLOR-DIALOG-BUTTON-RGBA "rgba" "GdkRGBA" T T)))
             (gobject:get-gtype-definition "GtkColorDialogButton"))))

;;; --- Signals ----------------------------------------------------------------

;;;     activate

(test gtk-color-dialog-button-activate-signal
  (let* ((name "activate")
         (gtype (g:gtype "GtkColorDialogButton"))
         (query (g:signal-query (g:signal-lookup name gtype))))
    ;; Retrieve name and gtype
    (is (string= name (g:signal-query-signal-name query)))
    (is (eq gtype (g:signal-query-owner-type query)))
    ;; Check flags
    (is (equal '(:ACTION :RUN-FIRST)
               (sort (g:signal-query-signal-flags query) #'string<)))
    ;; Check return type
    (is (eq (g:gtype "void") (g:signal-query-return-type query)))
    ;; Check parameter types
    (is (equal '()
               (mapcar #'g:type-name (g:signal-query-param-types query))))))

;;; --- Properties -------------------------------------------------------------

;;;     dialog
;;;     rgba

(test gtk-color-dialog-button-properties
  (glib-test:with-check-memory (button)
    (setf button (make-instance 'gtk:color-dialog-button))
    (is-false (gtk:color-dialog-button-dialog button))
    (is (typep (gtk:color-dialog-button-rgba button) 'gdk:rgba))))

;;; --- Functions --------------------------------------------------------------

;;;     gtk_color_dialog_button_new

(test gtk-color-dialog-button-new
  (glib-test:with-check-memory (dialog button)
    (is (typep (setf button
                     (gtk:color-dialog-button-new)) 'gtk:color-dialog-button))
    (setf dialog (make-instance 'gtk:color-dialog))
    (is (typep (setf button
                     (gtk:color-dialog-button-new dialog))
               'gtk:color-dialog-button))
    (is-false (setf (gtk:color-dialog-button-dialog button) nil))))

;;; 2026-10-11
