(in-package :gtk-test)

(def-suite gtk-builder-scope :in gtk-interface-builder)
(in-suite gtk-builder-scope)

(defvar *verbose-gtk-builder-scope* nil)

;;; --- Types and Values -------------------------------------------------------

;;;     GtkBuilderClosureFlags                              not exported

;;;     GtkBuilderScope

(test gtk-builder-scope-interface
  ;; Check type
  (is (g:type-is-interface "GtkBuilderScope"))
  ;; Check registered name
  (is (eq 'gtk:builder-scope
          (glib:symbol-for-gtype "GtkBuilderScope")))
  ;; Check type initializer
  (is (eq (g:gtype "GtkBuilderScope")
          (g:gtype (cffi:foreign-funcall "gtk_builder_scope_get_type" :size))))
  ;; Check interface prerequisites
  (is (equal '("GObject")
             (glib-test:list-interface-prerequisites "GtkBuilderScope")))
  ;; Check interface properties
  (is (equal '()
             (glib-test:list-interface-properties "GtkBuilderScope")))
  ;; Check interface signals
  (is (equal '()
             (glib-test:list-signals "GtkBuilderScope")))
  ;; Get interface definition
  (is (equal '(GOBJECT:DEFINE-GINTERFACE "GtkBuilderScope" GTK:BUILDER-SCOPE
                      (:EXPORT T
                       :TYPE-INITIALIZER "gtk_builder_scope_get_type"))
             (gobject:get-gtype-definition "GtkBuilderScope"))))

;;;     GtkClBuilderScope

(test gtk-builder-cl-scope-class
  ;; Check type
  (is (g:type-is-object "GtkBuilderClScope"))
  ;; Check registered name
  (is (eq 'gtk:builder-cl-scope
          (glib:symbol-for-gtype "GtkBuilderClScope")))
  ;; No type initializer for subclassed object
  #+nil
  (is (eq (g:gtype "GObject")
          (g:gtype (cffi:foreign-funcall "g_object_get_type" :size))))
  ;; Check parent
  (is (eq (g:gtype "GObject")
          (g:type-parent "GtkBuilderClScope")))
  ;; Check children
  (is (equal '()
             (glib-test:list-children "GtkBuilderClScope")))
  ;; Check interfaces
  (is (equal '("GtkBuilderScope")
             (glib-test:list-interfaces "GtkBuilderClScope")))
  ;; Check properties
  (is (equal '()
             (glib-test:list-properties "GtkBuilderClScope")))
  ;; Check signals
  (is (equal '()
             (glib-test:list-signals "GtkBuilderClScope")))
  ;; Check class definition
  (is (equal '(GOBJECT:DEFINE-GOBJECT "GtkBuilderClScope" GTK:BUILDER-CL-SCOPE
                      (:SUPERCLASS GOBJECT:OBJECT
                       :EXPORT T
                       :INTERFACES ("GtkBuilderScope"))
                      NIL)
             (gobject:get-gtype-definition "GtkBuilderClScope"))))

;;; ----------------------------------------------------------------------------

(defvar *gtk-builder-scope-msg* nil)

;; Callback function for the signal handler
(defun ok-button-clicked (button)
  (when *verbose-gtk-builder-scope*
    (format t "~& in OK-BUTTON-CLICKED for ~a~%" button))
  (setf *gtk-builder-scope-msg* "OK-BUTTON-CLICKED"))

(test gtk-builder-cl-scope-test
  (when *first-run-testsuite*
    (glib-test:with-check-memory (builder scope :strong 1)
      (is (typep (setf builder (gtk:builder-new)) 'gtk:builder))
      (is (typep (setf scope
                       (make-instance 'gtk:builder-cl-scope)) 'gtk:builder-cl-scope))
      ;; Set BUILDER-CL-SCOPE on BUILDER
      (is (eq scope (setf (gtk:builder-scope builder) scope)))
      (is (eq scope (gtk:builder-scope builder)))
      ;; Load interface into BUILDER
      (let ((path (glib-sys:sys-path "test/resource/builder-scope.ui")))
        (is-true (gtk:builder-add-from-file builder path)))
      (let ((button (gtk:builder-object builder "ok-button")))
        ;; Is the handler installed for object?
        (is (member 'ok-button-clicked
                    (coerce (gobject::get-handlers-for-instance
                                (g:object-pointer button))
                            'list)
                    :test #'eq))
        ;; Emit signal and check invocation
        (setf *gtk-builder-scope-msg* nil)
        (is-false (g:signal-emit button "clicked"))
        (is (string= "OK-BUTTON-CLICKED" *gtk-builder-scope-msg*))
        ;; Remove references
        (is-false (setf (gtk:builder-scope builder) nil))))))

;;; 2026-09-28
