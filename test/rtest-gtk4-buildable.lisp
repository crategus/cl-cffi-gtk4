(in-package :gtk-test)

(def-suite gtk-buildable :in gtk-interface-builder)
(in-suite gtk-buildable)

;;; --- Types and Values -------------------------------------------------------

;;;     GtkBuildable

(test gtk-buildable-interface
  ;; Check type
  (is (g:type-is-interface "GtkBuildable"))
  ;; Check registered name
  (is (eq 'gtk:buildable
          (glib:symbol-for-gtype "GtkBuildable")))
  ;; Check type initializer
  (is (eq (g:gtype "GtkBuildable")
          (g:gtype (cffi:foreign-funcall "gtk_buildable_get_type" :size))))
  ;; Check interface prerequisites
  (is (equal '("GObject")
             (glib-test:list-interface-prerequisites "GtkBuildable")))
  ;; Check interface properties
  (is (equal '()
             (glib-test:list-interface-properties "GtkBuildable")))
  ;; Check signals
  (is (equal '()
             (glib-test:list-signals "GtkBuildable")))
  ;; Check interface definition
  (is (equal '(GOBJECT:DEFINE-GINTERFACE "GtkBuildable" GTK:BUILDABLE
                      (:EXPORT T
                       :TYPE-INITIALIZER "gtk_buildable_get_type"))
             (gobject:get-gtype-definition "GtkBuildable"))))

;;; --- Functions --------------------------------------------------------------

;;;     gtk_buildable_get_buildable_id

;; This test adds strong references for the objects we retrieve

(test gtk-buildable-buildable-id
  (when *first-run-testsuite*
    (glib-test:with-check-memory (builder :strong 4)
      (let ((path (glib-sys:sys-path "test/resource/buildable.ui")))
        (is (typep (setf builder
                         (gtk:builder-new-from-file path)) 'gtk:builder))
        (let ((stack (gtk:builder-object builder "stack"))
              (image (gtk:builder-object builder "image"))
              (button (gtk:builder-object builder "button"))
              (spinner (gtk:builder-object builder "spinner")))
        ;; Get ID from object
        (is (string= "stack" (gtk:buildable-buildable-id stack)))
        (is (string= "image" (gtk:buildable-buildable-id image)))
        (is (string= "button" (gtk:buildable-buildable-id button)))
        (is (string= "spinner" (gtk:buildable-buildable-id spinner)))
        ;; Remove references
        (is-false (setf (gtk:builder-scope builder) nil)))))))

;;; 2026-09-28
