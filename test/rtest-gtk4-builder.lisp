(in-package :gtk-test)

(def-suite gtk-builder :in gtk-interface-builder)
(in-suite gtk-builder)

;;; --- Types and Values -------------------------------------------------------

;;;     GtkBuilder

(test gtk-builder-class
  ;; Check type
  (is (g:type-is-object "GtkBuilder"))
  ;; Check registered name
  (is (eq 'gtk:builder
          (glib:symbol-for-gtype "GtkBuilder")))
  ;; Check type initializer
  (is (eq (g:gtype "GtkBuilder")
          (g:gtype (cffi:foreign-funcall "gtk_builder_get_type" :size))))
  ;; Check parent
  (is (eq (g:gtype "GObject")
          (g:type-parent "GtkBuilder")))
  ;; Check children
  (is (equal '()
             (glib-test:list-children "GtkBuilder")))
  ;; Check interfaces
  (is (equal '()
             (glib-test:list-interfaces "GtkBuilder")))
  ;; Check class properties
  (is (equal '("current-object" "scope" "translation-domain")
             (glib-test:list-properties "GtkBuilder")))
  ;; Check signals
  (is (equal '()
             (glib-test:list-signals "GtkBuilder")))
  ;; Check class definition
  (is (equal '(GOBJECT:DEFINE-GOBJECT "GtkBuilder" GTK:BUILDER
                      (:SUPERCLASS GOBJECT:OBJECT
                       :EXPORT T
                       :INTERFACES NIL
                       :TYPE-INITIALIZER "gtk_builder_get_type")
                      ((CURRENT-OBJECT BUILDER-CURRENT-OBJECT
                        "current-object" "GObject" T T)
                       (SCOPE BUILDER-SCOPE "scope" "GtkBuilderScope" T T)
                       (TRANSLATION-DOMAIN BUILDER-TRANSLATION-DOMAIN
                        "translation-domain" "gchararray" T T)))
             (gobject:get-gtype-definition "GtkBuilder"))))

;;; ---  Properties ------------------------------------------------------------

(test gtk-builder-properties
  (glib-test:with-check-memory (builder)
    (is (typep (setf builder (make-instance 'gtk:builder)) 'gtk:builder))
    (is-false (gtk:builder-current-object builder))
    (is (typep (gtk:builder-scope builder) 'gtk:builder-cl-scope))
    (is-false (gtk:builder-translation-domain builder))
    (is (string= "domain"
                 (setf (gtk:builder-translation-domain builder) "domain")))
    ;; Remove references
    (is-false (setf (gtk:builder-scope builder) nil))))

;;; --- Functions --------------------------------------------------------------

;;;     gtk_builder_new

(test gtk-builder-new
  (glib-test:with-check-memory (builder scope)
    ;; Create with constructor function
    (is (typep (setf builder (gtk:builder-new)) 'gtk:builder))
    (is (typep (setf scope (gtk:builder-scope builder)) 'gtk:builder-cl-scope))
    ;; Check memory management
    (is-false (setf (gtk:builder-scope builder) nil))
    (is (= 1 (g:object-ref-count builder)))
    (is (<= 1 (g:object-ref-count scope)))
    ;; Create with MAKE-INSTANCE
    (is (typep (setf builder (make-instance 'gtk:builder)) 'gtk:builder))
    (is (typep (setf scope (gtk:builder-scope builder)) 'gtk:builder-cl-scope))
    ;; Check memory management
    (is-false (setf (gtk:builder-scope builder) nil))
    (is (= 1 (g:object-ref-count builder)))
    (is (<= 1 (g:object-ref-count scope)))
    ;; Create with G:OBJECT-NEW
    (is (typep (setf builder (g:object-new "GtkBuilder")) 'gtk:builder))
    (is (typep (setf scope (gtk:builder-scope builder)) 'gtk:builder-cl-scope))
    ;; Check memory management
    (is-false (setf (gtk:builder-scope builder) nil))))

;;;     gtk_builder_new_from_file

(test gtk-builder-new-from-file.1
  (glib-test:with-check-memory (builder scope)
    (let ((path (glib-sys:sys-path "test/resource/buildable.ui")))
      (is (typep (setf builder (gtk:builder-new-from-file path)) 'gtk:builder))
      (is (typep (setf scope (gtk:builder-scope builder)) 'gtk:builder-cl-scope))
      ;; Remove references
      (is-false (setf (gtk:builder-scope builder) nil)))))

(test gtk-builder-new-from-file.2
  (glib-test:with-check-memory (builder scope)
    (let (;; Resource file with a signal definition
          (path (glib-sys:sys-path "test/resource/builder-scope.ui")))
      (is (typep (setf builder (gtk:builder-new-from-file path)) 'gtk:builder))
      (is (typep (setf scope (gtk:builder-scope builder)) 'gtk:builder-cl-scope))
      ;; Remove references
      (is-false (setf (gtk:builder-scope builder) nil)))))

;;;     gtk_builder_new_from_resource

(test gtk-builder-new-from-resource.1
  (glib-test:with-check-memory (builder scope)
    (let ((path "/com/crategus/test/buildable.ui"))
      (is (typep (setf builder
                       (gtk:builder-new-from-resource path)) 'gtk:builder))
      (is (typep (setf scope (gtk:builder-scope builder)) 'gtk:builder-cl-scope))
      ;; Remove references
      (is-false (setf (gtk:builder-scope builder) nil)))))

(test gtk-builder-new-from-resource.2
  (glib-test:with-check-memory (builder scope)
    (let ((path "/com/crategus/test/builder-scope.ui"))
      (is (typep (setf builder
                       (gtk:builder-new-from-resource path)) 'gtk:builder))
      (is (typep (setf scope (gtk:builder-scope builder)) 'gtk:builder-cl-scope))
      ;; Remove references
      (is-false (setf (gtk:builder-scope builder) nil)))))

;;;     gtk_builder_new_from_string

(test gtk-builder-new-from-string
  (glib-test:with-check-memory (builder scope)
    (let* ((path (glib-sys:sys-path "test/resource/buildable.ui"))
           (interface (uiop:read-file-string path)))
      (is (typep (setf builder (gtk:builder-new-from-string interface)) 'gtk:builder))
      (is (typep (setf scope (gtk:builder-scope builder)) 'gtk:builder-cl-scope))
      ;; Remove references
      (is-false (setf (gtk:builder-scope builder) nil)))))

;;;     gtk_builder_add_from_file

(test gtk-builder-add-from-file
  (glib-test:with-check-memory (builder)
    (let ((path (glib-sys:sys-path "test/resource/buildable.ui")))
      (is (typep (setf builder (gtk:builder-new)) 'gtk:builder))
      (is-true (gtk:builder-add-from-file builder path))
      ;; Remove references
      (is-false (setf (gtk:builder-scope builder) nil)))))

;;;     gtk_builder_add_from_resource

(test gtk-builder-add-from-resource
  (glib-test:with-check-memory (builder)
    (is (typep (setf builder (gtk:builder-new)) 'gtk:builder))
    (is-true (gtk:builder-add-from-resource builder
                                            "/com/crategus/test/buildable.ui"))
    ;; Remove references
    (is-false (setf (gtk:builder-scope builder) nil))))

;;;     gtk_builder_add_from_string

(test gtk-builder-add-from-string
  (glib-test:with-check-memory (builder)
    (let* ((path (glib-sys:sys-path "test/resource/buildable.ui"))
           (interface (uiop:read-file-string path)))
      (is (typep (setf builder (gtk:builder-new)) 'gtk:builder))
      (is-true (gtk:builder-add-from-string builder interface))
      ;; Remove references
      (is-false (setf (gtk:builder-scope builder) nil)))))

;;;     gtk_builder_add_objects_from_file

(test gtk-builder-add-objects-from-file.1
  (when *first-run-testsuite*
    (glib-test:with-check-memory (builder :strong 10)
      (let ((path (glib-sys:sys-path "test/resource/buildable.ui")))
        (is (typep (setf builder (gtk:builder-new)) 'gtk:builder))
        (is-true (gtk:builder-add-objects-from-file builder path "stack"))
        (is (equal '(GTK:IMAGE GTK:STACK-PAGE GTK:STACK GTK:STACK-PAGE
                     GTK:SPINNER GTK:CHECK-BUTTON GTK:STACK-PAGE)
                   (mapcar 'type-of (gtk:builder-objects builder))))
      ;; Remove references
      (is-false (setf (gtk:builder-scope builder) nil))))))

(test gtk-builder-add-objects-from-file.2
  (when *first-run-testsuite*
    (glib-test:with-check-memory (builder :strong 9)
      (let ((path (glib-sys:sys-path "test/resource/buildable.ui")))
        (is (typep (setf builder (gtk:builder-new)) 'gtk:builder))
        (is-true (gtk:builder-add-objects-from-file builder path "stack" "grid"))
        (is (equal '(GTK:STACK-SWITCHER GTK:GRID GTK:CHECK-BUTTON GTK:STACK-PAGE
                     GTK:STACK-PAGE GTK:IMAGE GTK:SPINNER GTK:STACK GTK:STACK-PAGE)
                   (mapcar 'type-of (gtk:builder-objects builder))))
        ;; Remove references
        (is-false (setf (gtk:builder-scope builder) nil))))))

;;;     gtk_builder_add_objects_from_resource

(test gtk-builder-add-objects-from-resource
  (when *first-run-testsuite*
    (glib-test:with-check-memory (builder :strong 10)
      (is (typep (setf builder (gtk:builder-new)) 'gtk:builder))
      (is-true (gtk:builder-add-objects-from-resource
                       builder
                       "/com/crategus/test/buildable.ui"
                       "grid"))
      (is (equal '(GTK:STACK-SWITCHER GTK:GRID GTK:CHECK-BUTTON GTK:STACK-PAGE
                   GTK:STACK-PAGE GTK:IMAGE GTK:SPINNER GTK:STACK GTK:STACK-PAGE)
                 (mapcar 'type-of (gtk:builder-objects builder))))
    ;; Remove references
      (is-false (setf (gtk:builder-scope builder) nil)))))

;;;     gtk_builder_add_objects_from_string

(test gtk-builder-add-objects-from-string.1
  (when *first-run-testsuite*
    (glib-test:with-check-memory (builder :strong 7)
      (let* ((path (glib-sys:sys-path "test/resource/buildable.ui"))
             (interface (uiop:read-file-string path)))
        (is (typep (setf builder (gtk:builder-new)) 'gtk:builder))
        (is-true (gtk:builder-add-objects-from-string builder interface "stack"))
        (is (equal '(GTK:IMAGE GTK:STACK-PAGE GTK:STACK GTK:STACK-PAGE
                     GTK:SPINNER GTK:CHECK-BUTTON GTK:STACK-PAGE)
                   (mapcar 'type-of (gtk:builder-objects builder))))
        ;; Remove references
        (is-false (setf (gtk:builder-scope builder) nil))))))

(test gtk-builder-add-objects-from-string.2
  (when *first-run-testsuite*
    (glib-test:with-check-memory (builder :strong 7)
      (let* ((path (glib-sys:sys-path "test/resource/buildable.ui"))
             (interface (uiop:read-file-string path)))
        (is (typep (setf builder (gtk:builder-new)) 'gtk:builder))
        (is-true (gtk:builder-add-objects-from-string builder
                                                      interface
                                                      "stack" "image"))
        (is (equal '(GTK:IMAGE GTK:STACK-PAGE GTK:STACK GTK:STACK-PAGE
                     GTK:SPINNER GTK:CHECK-BUTTON GTK:STACK-PAGE)
                   (mapcar 'type-of (gtk:builder-objects builder))))
        ;; Remove references
        (is-false (setf (gtk:builder-scope builder) nil))))))

;;;     gtk_builder_extend_with_template                    not implemented

;;;     gtk_builder_get_object

(test gtk-builder-object
  (when *first-run-testsuite*
    (glib-test:with-check-memory (builder :strong 2)
      (let ((path (glib-sys:sys-path "test/resource/buildable.ui"))
            grid stack)
        (is (typep (setf builder
                         (gtk:builder-new-from-file path)) 'gtk:builder))
        (is (typep (setf grid (gtk:builder-object builder "grid")) 'gtk:grid))
        (is (typep (setf stack (gtk:builder-object builder "stack")) 'gtk:stack))
        (is (string= "grid" (gtk:buildable-buildable-id grid)))
        (is (string= "stack" (gtk:buildable-buildable-id stack)))
        ;; Remove references
        (is-false (setf (gtk:builder-scope builder) nil))))))

;;;     gtk_builder_get_objects

(test gtk-builder-objects
  (when *first-run-testsuite*
    (glib-test:with-check-memory (builder :strong 12)
      (let ((path (glib-sys:sys-path "test/resource/buildable.ui"))
            (menupath (glib-sys:sys-path "test/resource/builder-menu.ui")))
        (is (typep (setf builder (gtk:builder-new)) 'gtk:builder))
        (is (equal '() (gtk:builder-objects builder)))
        (is-true (gtk:builder-add-from-file builder menupath))
        (is (equal '(gio:menu gio:menu)
                   (mapcar 'type-of (gtk:builder-objects builder))))
        (is-true (gtk:builder-add-from-file builder path))
        (is (equal '(GIO:MENU GTK:STACK-SWITCHER GTK:GRID GTK:STACK-PAGE
                     GIO:MENU GTK:CHECK-BUTTON GTK:STACK-PAGE GTK:IMAGE
                     GTK:SPINNER GTK:STACK GTK:STACK-PAGE)
                   (mapcar #'type-of (gtk:builder-objects builder))))
          ;; Remove references
          (is-false (setf (gtk:builder-scope builder) nil))))))

;;;     gtk_builder_expose_object

(test gtk-builder-expose-object
  (when *first-run-testsuite*
    (glib-test:with-check-memory (builder :strong 1)
      (let ((path (glib-sys:sys-path "test/resource/buildable.ui"))
            (image (make-instance 'gtk:image)))
        (is (typep (setf builder
                         (gtk:builder-new-from-file path)) 'gtk:builder))
        (is-false (gtk:builder-expose-object builder "image1" image))
        (is (eq image (gtk:builder-object builder "image1")))
        ;; Remove references
        (is-false (setf (gtk:builder-scope builder) nil))))))

;;;     gtk_builder_create_closure                          not exported
;;;     gtk_builder_get_type_from_name                      not implemented
;;;     gtk_builder_value_from_string                       not implemented
;;;     gtk_builder_value_from_string_type                  not implemented

;;; 2026-10-03
