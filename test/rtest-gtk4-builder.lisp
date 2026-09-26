(in-package :gtk-test)

(def-suite gtk-builder :in gtk-interface-builder)
(in-suite gtk-builder)

(defvar *menus*
  "<interface>
    <menu id='app-menu'>
     <section>
      <item>
       <attribute name='label' translatable='yes'>_New Window</attribute>
       <attribute name='action'>app.new</attribute>
       <attribute name='accel'>&lt;Primary&gt;n</attribute>
      </item>
     </section>
     <section>
      <item>
       <attribute name='label' translatable='yes'>_About Bloatpad</attribute>
       <attribute name='action'>app.about</attribute>
      </item>
     </section>
     <section>
      <item>
       <attribute name='label' translatable='yes'>_Quit</attribute>
       <attribute name='action'>app.quit</attribute>
       <attribute name='accel'>&lt;Primary&gt;q</attribute>
      </item>
     </section>
     </menu>
    <menu id='menubar'>
     <submenu>
      <attribute name='label' translatable='yes'>_Edit</attribute>
      <section>
       <item>
        <attribute name='label' translatable='yes'>_Copy</attribute>
        <attribute name='action'>win.copy</attribute>
        <attribute name='accel'>&lt;Primary&gt;c</attribute>
       </item>
       <item>
        <attribute name='label' translatable='yes'>_Paste</attribute>
        <attribute name='action'>win.paste</attribute>
        <attribute name='accel'>&lt;Primary&gt;v</attribute>
       </item>
      </section>
     </submenu>
     <submenu>
      <attribute name='label' translatable='yes'>_View</attribute>
      <section>
       <item>
        <attribute name='label' translatable='yes'>_Fullscreen</attribute>
        <attribute name='action'>win.fullscreen</attribute>
        <attribute name='accel'>F11</attribute>
       </item>
      </section>
     </submenu>
    </menu>
   </interface>")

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
  (glib-test:with-check-memory (builder (scope 1))
    (is (typep (setf builder (make-instance 'gtk:builder)) 'gtk:builder))
    (is-false (gtk:builder-current-object builder))
    (is (typep (setf scope
                     (gtk:builder-scope builder)) 'gtk:builder-cl-scope))
    (is-false (gtk:builder-translation-domain builder))
    (is (string= "domain"
                 (setf (gtk:builder-translation-domain builder) "domain")))
    ;; Check memory management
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
  (let ((path (glib-sys:sys-path "test/resource/application.ui")))
    (glib-test:with-check-memory (builder scope)
      (is (typep (setf builder (gtk:builder-new-from-file path)) 'gtk:builder))
      (is (typep (setf scope (gtk:builder-scope builder)) 'gtk:builder-cl-scope))
      ;; Remove references
      (is-false (setf (gtk:builder-scope builder) nil)))))

(test gtk-builder-new-from-file.2
  (let (;; Resource file with a signal definition
        (path (glib-sys:sys-path "test/resource/dialog.ui")))
    (glib-test:with-check-memory (builder scope)
      (is (typep (setf builder (gtk:builder-new-from-file path)) 'gtk:builder))
      (is (typep (setf scope (gtk:builder-scope builder)) 'gtk:builder-cl-scope))
      ;; Remove references
      (is-false (setf (gtk:builder-scope builder) nil)))))

;;;     gtk_builder_new_from_resource

(test gtk-builder-new-from-resource.1
  (g:with-resource (resource (glib-sys:sys-path "test/rtest-resource.gresource"))
    (let ((path "/com/crategus/test/stack.ui"))
      (glib-test:with-check-memory (builder scope)
        (is (typep (setf builder
                         (gtk:builder-new-from-resource path)) 'gtk:builder))
        (is (typep (setf scope (gtk:builder-scope builder)) 'gtk:builder-cl-scope))
        ;; Remove references
        (is-false (setf (gtk:builder-scope builder) nil))))))

(test gtk-builder-new-from-resource.2
  (g:with-resource (resource (glib-sys:sys-path "test/rtest-resource.gresource"))
    (let ((path "/com/crategus/test/dialog.ui"))
      (glib-test:with-check-memory (builder scope)
        (is (typep (setf builder
                         (gtk:builder-new-from-resource path)) 'gtk:builder))
        (is (typep (setf scope (gtk:builder-scope builder)) 'gtk:builder-cl-scope))
        ;; Remove references
        (is-false (setf (gtk:builder-scope builder) nil))))))

;;;     gtk_builder_new_from_string

(test gtk-builder-new-from-string
  (glib-test:with-check-memory (builder scope)
    (is (typep (setf builder (gtk:builder-new-from-string *menus*)) 'gtk:builder))
    (is (typep (setf scope (gtk:builder-scope builder)) 'gtk:builder-cl-scope))
    ;; Remove references
    (is-false (setf (gtk:builder-scope builder) nil))))

;;;     gtk_builder_add_from_file

(test gtk-builder-add-from-file
  (let ((path (glib-sys:sys-path "test/resource/application.ui")))
    (glib-test:with-check-memory (builder)
      (is (typep (setf builder (gtk:builder-new)) 'gtk:builder))
      (is-true (gtk:builder-add-from-file builder path))
      ;; Remove references
      (is-false (setf (gtk:builder-scope builder) nil)))))

;;;     gtk_builder_add_from_resource

(test gtk-builder-add-from-resource
  (g:with-resource (resource (glib-sys:sys-path "test/rtest-resource.gresource"))
    (glib-test:with-check-memory (builder)
      (is (typep (setf builder (gtk:builder-new)) 'gtk:builder))
      (is-true (gtk:builder-add-from-resource builder
                                              "/com/crategus/test/stack.ui"))
      ;; Remove references
      (is-false (setf (gtk:builder-scope builder) nil)))))

;;;     gtk_builder_add_from_string

(test gtk-builder-add-from-string
  (glib-test:with-check-memory (builder)
    (is (typep (setf builder (gtk:builder-new)) 'gtk:builder))
    (is-true (gtk:builder-add-from-string builder *menus*))
    ;; Remove references
    (is-false (setf (gtk:builder-scope builder) nil))))

;;;     gtk_builder_add_objects_from_file

(test gtk-builder-add-objects-from-file.1
  (let ((path (glib-sys:sys-path "test/resource/stack.ui")))
    (glib-test:with-check-memory (builder :strong 11)
      (is (typep (setf builder (gtk:builder-new)) 'gtk:builder))
      (is-true (gtk:builder-add-objects-from-file builder path "window1"))
      (is (typep (gtk:builder-object builder "window1") 'gtk:window))
      (is (equal '(GTK:STACK-PAGE GTK:SPINNER GTK:CHECK-BUTTON GTK:STACK-SWITCHER
                   GTK:GRID GTK:IMAGE GTK:WINDOW GTK:STACK-PAGE GTK:STACK
                   GTK:STACK-PAGE)
                 (mapcar 'type-of (gtk:builder-objects builder))))
    ;; Remove references
    (is-false (setf (gtk:builder-scope builder) nil)))))

(test gtk-builder-add-objects-from-file.2
  (let ((path (glib-sys:sys-path "test/resource/stack.ui")))
    (glib-test:with-check-memory (builder :strong 10)
      (is (typep (setf builder (gtk:builder-new)) 'gtk:builder))
      (is-true (gtk:builder-add-objects-from-file builder path "window1" "stack1"))
      (is (typep (gtk:builder-object builder "window1") 'gtk:window))
      (is (equal '(GTK:STACK-PAGE GTK:SPINNER GTK:CHECK-BUTTON GTK:STACK-SWITCHER
                   GTK:GRID GTK:IMAGE GTK:WINDOW GTK:STACK-PAGE GTK:STACK
                   GTK:STACK-PAGE)
                 (mapcar 'type-of (gtk:builder-objects builder))))
      ;; Remove references
      (is-false (setf (gtk:builder-scope builder) nil)))))

;;;     gtk_builder_add_objects_from_resource

(test gtk-builder-add-objects-from-resource
  (g:with-resource (resource (glib-sys:sys-path "test/rtest-resource.gresource"))
    (glib-test:with-check-memory (builder :strong 10)
      (is (typep (setf builder (gtk:builder-new)) 'gtk:builder))
      (is-true (gtk:builder-add-objects-from-resource
                       builder
                       "/com/crategus/test/stack.ui"
                       "window1"))
      (is (typep (gtk:builder-object builder "window1") 'gtk:window))
      (is (equal '(GTK:STACK-PAGE GTK:SPINNER GTK:CHECK-BUTTON
                   GTK:STACK-SWITCHER GTK:GRID GTK:IMAGE GTK:WINDOW
                   GTK:STACK-PAGE GTK:STACK GTK:STACK-PAGE)
                 (mapcar 'type-of (gtk:builder-objects builder))))
    ;; Remove references
    (is-false (setf (gtk:builder-scope builder) nil)))))

;;;     gtk_builder_add_objects_from_string

(test gtk-builder-add-objects-from-string.1
  (glib-test:with-check-memory (builder :strong 7)
    (is (typep (setf builder (gtk:builder-new)) 'gtk:builder))
    (is-true (gtk:builder-add-objects-from-string builder *stack-ui* "stack"))
    (is (typep (gtk:builder-object builder "stack") 'gtk:stack))
    (is (equal '(GTK:IMAGE GTK:CHECK-BUTTON GTK:STACK-PAGE GTK:STACK
                 GTK:SPINNER GTK:STACK-PAGE GTK:STACK-PAGE)
               (mapcar 'type-of (gtk:builder-objects builder))))
    ;; Remove references
    (is-false (setf (gtk:builder-scope builder) nil))))

(test gtk-builder-add-objects-from-string.2
  (glib-test:with-check-memory (builder :strong 7)
    (is (typep (setf builder (gtk:builder-new)) 'gtk:builder))
    (is-true (gtk:builder-add-objects-from-string builder
                                                  *stack-ui*
                                                  "stack" "image"))
    (is (equal '(GTK:IMAGE GTK:CHECK-BUTTON GTK:STACK-PAGE GTK:STACK
                 GTK:SPINNER GTK:STACK-PAGE GTK:STACK-PAGE)
               (mapcar 'type-of (gtk:builder-objects builder))))
    ;; Remove references
    (is-false (setf (gtk:builder-scope builder) nil))))

;;;     gtk_builder_extend_with_template

;;;     gtk_builder_get_object

(test gtk-builder-object
  (glib-test:with-check-memory (builder :strong 2)
    (let (window stack)
      (is (typep (setf builder
                       (gtk:builder-new-from-string *stack-ui*)) 'gtk:builder))
      (is (typep (setf window (gtk:builder-object builder "window1")) 'gtk:window))
      (is (typep (setf stack (gtk:builder-object builder "stack")) 'gtk:stack))
      (is (string= "window1" (gtk:buildable-buildable-id window)))
      (is (string= "stack" (gtk:buildable-buildable-id stack)))
      ;; Remove references
      (is-false (setf (gtk:builder-scope builder) nil)))))

;;;     gtk_builder_get_objects

(test gtk-builder-objects
  (glib-test:with-check-memory (builder :strong 12)
    (is (typep (setf builder (gtk:builder-new)) 'gtk:builder))
    (is (equal '() (gtk:builder-objects builder)))
    (is-true (gtk:builder-add-from-string builder *menus*))
    (is (equal '(gio:menu gio:menu)
               (mapcar 'type-of (gtk:builder-objects builder))))
    (is-true (gtk:builder-add-from-string builder *stack-ui*))
    (is (equal '(GIO:MENU GTK:GRID GTK:CHECK-BUTTON GTK:STACK-PAGE
                 GTK:STACK-SWITCHER GIO:MENU GTK:STACK-PAGE GTK:IMAGE
                 GTK:WINDOW GTK:STACK GTK:STACK-PAGE GTK:SPINNER)
               (mapcar #'type-of (gtk:builder-objects builder))))
      ;; Remove references
      (is-false (setf (gtk:builder-scope builder) nil))))

;;;     gtk_builder_expose_object

(test gtk-builder-expose-object
  (glib-test:with-check-memory (builder :strong 1)
    (let ((image (make-instance 'gtk:image)))
      (is (typep (setf builder
                       (gtk:builder-new-from-string *stack-ui*)) 'gtk:builder))
      (is-false (gtk:builder-expose-object builder "image1" image))
      (is (eq image (gtk:builder-object builder "image1")))
      ;; Remove references
      (is-false (setf (gtk:builder-scope builder) nil)))))

;;;     gtk_builder_create_closure

;;;     gtk_builder_get_type_from_name
;;;     gtk_builder_value_from_string
;;;     gtk_builder_value_from_string_type

;;; 2026-09-27
