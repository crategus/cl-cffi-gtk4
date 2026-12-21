(in-package :gtk-test)

(def-suite gtk-toggle-button :in gtk-buttons-and-toggles)
(in-suite gtk-toggle-button)

;;; --- Types and Values -------------------------------------------------------

;;;     GtkToggleButton

(test toggle-button-class
  ;; Check type
  (is (g:type-is-object "GtkToggleButton"))
  ;; Check registered name
  (is (eq 'gtk:toggle-button
          (glib:symbol-for-gtype "GtkToggleButton")))
  ;; Check type initializer
  (is (eq (g:gtype "GtkToggleButton")
          (g:gtype (cffi:foreign-funcall "gtk_toggle_button_get_type" :size))))
  ;; Check parent
  (is (eq (g:gtype "GtkButton")
          (g:type-parent "GtkToggleButton")))
  ;; Check children
  (is (equal '()
             (glib-test:list-children "GtkToggleButton")))
  ;; Check interfaces
  (is (equal '("GtkAccessible" "GtkBuildable" "GtkConstraintTarget"
               "GtkActionable")
             (glib-test:list-interfaces "GtkToggleButton")))
  ;; Check properties
  (is (equal '("active" "group")
             (glib-test:list-properties "GtkToggleButton")))
  ;; Check signals
  (is (equal '("toggled")
             (glib-test:list-signals "GtkToggleButton")))
  ;; Check CSS name
  (is (string= "button"
               (gtk:widget-class-css-name "GtkToggleButton")))
  ;; Check accessible role
  (is (eq :toggle-button (gtk:widget-class-accessible-role "GtkToggleButton")))
  ;; Check class definition
  (is (equal '(GOBJECT:DEFINE-GOBJECT "GtkToggleButton" GTK:TOGGLE-BUTTON
                      (:SUPERCLASS GTK:BUTTON
                       :EXPORT T
                       :INTERFACES
                       ("GtkAccessible" "GtkActionable" "GtkBuildable"
                        "GtkConstraintTarget")
                       :TYPE-INITIALIZER "gtk_toggle_button_get_type")
                      ((ACTIVE TOGGLE-BUTTON-ACTIVE "active" "gboolean" T T)
                       (GROUP TOGGLE-BUTTON-GROUP
                        "group" "GtkToggleButton" NIL T)))
             (gobject:get-gtype-definition "GtkToggleButton"))))

;;; --- Properties -------------------------------------------------------------

(test gtk-toggle-button-properties
  (glib-test:with-check-memory ((button (g:object-new "GtkToggleButton")))
    (is-false (gtk:toggle-button-active button))
    ;; GROUP is not readable
    (signals (error) (gtk:toggle-button-group button))
    (is (typep (setf (gtk:toggle-button-group button)
                     (make-instance 'gtk:toggle-button))
               'gtk:toggle-button))))

;;; --- Signals ----------------------------------------------------------------

(test gtk-toggle-button-toggled-signal
  (let* ((name "toggled")
         (gtype (g:gtype "GtkToggleButton"))
         (query (g:signal-query (g:signal-lookup name gtype))))
    ;; Retrieve name and gtype
    (is (string= name (g:signal-query-signal-name query)))
    (is (eq gtype (g:signal-query-owner-type query)))
    ;; Check flags
    (is (equal '(:RUN-FIRST)
               (sort (g:signal-query-signal-flags query) #'string<)))
    ;; Check return type
    (is (eq (g:gtype "void") (g:signal-query-return-type query)))
    ;; Check parameter types
    (is (equal '()
               (mapcar #'g:type-name (g:signal-query-param-types query))))))

;;; --- Functions --------------------------------------------------------------

;;;     gtk_toggle_button_new
;;;     gtk_toggle_button_new_with_label
;;;     gtk_toggle_button_new_with_mnemonic

(test gtk-toggle-button-new
  (glib-test:with-check-memory (button)
    (is (typep (setf button
                     (gtk:toggle-button-new)) 'gtk:toggle-button))
    (is-false (gtk:button-label button))
    (is-false (gtk:toggle-button-active button))

    (is (typep (setf button
                     (gtk:toggle-button-new-with-label "label"))
               'gtk:toggle-button))
    (is (string= "label"(gtk:button-label button)))
    (is-false (gtk:toggle-button-active button))

    (is (typep (setf button
                     (gtk:toggle-button-new-with-mnemonic "_label"))
               'gtk:toggle-button))
    (is (string= "_label" (gtk:button-label button)))
    (is-false (gtk:toggle-button-active button))))

;;;     gtk_toggle_button_toggled

(test gtk-toggle-button-toggled
  (let ((glib-sys:*warn-deprecated* nil))
    (glib-test:with-check-memory ((button (gtk:toggle-button-new)))
      (let (msg)
        (g:signal-connect button "toggled"
                          (lambda (toggle)
                            (is (eq (g:gtype "GtkToggleButton")
                                    (g:type-from-instance toggle)))
                            (setf msg "Button TOGGLED")
                            gdk:+event-stop+))
        (is-false (gtk:toggle-button-active button))
        (is-false (gtk:toggle-button-toggled button))
        (is (string= "Button TOGGLED" msg))))))

;;; 2026-12-19
