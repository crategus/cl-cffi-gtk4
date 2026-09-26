(in-package :gtk-test)

(def-suite gtk-builder-scope :in gtk-interface-builder)
(in-suite gtk-builder-scope)

(defvar *verbose-gtk-builder-scope* nil)

(defparameter +interface+
"<interface>
  <object class='GtkDialog' id='dialog1'>
    <child internal-child='content_area'>
      <object class='GtkBox'>
        <child internal-child='action_area'>
          <object class='GtkBox'>
            <child>
              <object class='GtkButton' id='ok-button'>
                <property name='label' translatable='yes'>_Ok</property>
                <property name='use-underline'>True</property>
                <signal name='clicked'
                        handler='ok-button-clicked'
                        object='ok-button'/>
              </object>
            </child>
          </object>
        </child>
      </object>
    </child>
  </object>
</interface>")

;;; --- Types and Values -------------------------------------------------------

;;;     GtkBuilderClosureFlags                              not exported

#+nil
(test gtk-builder-closure-flags
  ;; Check type
  (is (g:type-is-flags "GtkBuilderClosureFlags"))
  ;; Check registered name
  (is (eq 'gtk:builder-closure-flags
          (glib:symbol-for-gtype "GtkBuilderClosureFlags")))
  ;; Check type initializer
  (is (eq (g:gtype "GtkBuilderClosureFlags")
          (g:gtype (cffi:foreign-funcall "gtk_builder_closure_flags_get_type"
                                         :size))))
  ;; Check names
  (is (equal '("GTK_BUILDER_CLOSURE_SWAPPED")
             (glib-test:list-flags-item-names "GtkBuilderClosureFlags")))
  ;; Check values
  (is (equal '(1)
             (glib-test:list-flags-item-values "GtkBuilderClosureFlags")))
  ;; Check nick names
  (is (equal '("swapped")
             (glib-test:list-flags-item-nicks "GtkBuilderClosureFlags")))
  ;; Check flags definition
  (is (equal '(GOBJECT:DEFINE-GFLAGS "GtkBuilderClosureFlags"
                                     GTK:BUILDER-CLOSURE-FLAGS
                                     (:EXPORT T
                                      :TYPE-INITIALIZER
                                      "gtk_builder_closure_flags_get_type")
                                     (:SWAPPED 1))
             (gobject:get-gtype-definition "GtkBuilderClosureFlags"))))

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

(defun ok-button-clicked (button)
  (when *verbose-gtk-builder-scope*
    (format t "~& in OK-BUTTON-CLICKED for ~a~%" button))
  (setf *gtk-builder-scope-msg* "OK-BUTTON-CLICKED"))

(test gtk-builder-cl-scope-test
  (glib-test:with-check-memory (builder scope (button 3) :strong 1)
    (is (typep (setf builder (gtk:builder-new)) 'gtk:builder))
    (is (typep (setf scope
                     (make-instance 'gtk:builder-cl-scope)) 'gtk:builder-cl-scope))
    ;; Set BUILDER-CL-SCOPE on BUILDER
    (is (eq scope (setf (gtk:builder-scope builder) scope)))
    (is (eq scope (gtk:builder-scope builder)))
    ;; Load interface into BUILDER
    (is-true (gtk:builder-add-from-string builder +interface+))
    ;; GET the BUTTON widget
    (is (typep (setf button
                     (gtk:builder-object builder "ok-button")) 'gtk:button))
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
    (is-false (setf (gtk:builder-scope builder) nil))))

;;; 2026-09-27
