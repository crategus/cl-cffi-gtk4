(defpackage :gtk-test
  (:use :fiveam :iterate :common-lisp)
  (:export                  #:run!
                            #:approx-equal)
  (:import-from :gtk-init)
  (:import-from :glib-test  #:*first-run-testsuite*
                            #:run*
                            #:approx-equal)
  (:import-from :gobject)
  (:import-from :gio)
  (:import-from :gtk)
  (:import-from :gdk))

(in-package :gtk-test)

;; Check which version of the library we are running. The testsuite requires
;; the latest version.
(glib-init:require-library-version "GTK"
                                   4 22
                                   (gtk:major-version)
                                   (gtk:minor-version))

(def-suite gtk-test)
(def-suite gsk-suite :in gtk-test)
(def-suite gdk-suite :in gtk-test)
(def-suite gtk-suite :in gtk-test)

(def-suite gdk-general :in gdk-suite)
(def-suite gdk-hardware :in gdk-suite)
(def-suite gdk-paintables :in gdk-suite)
(def-suite gdk-surfaces :in gdk-suite)
(def-suite gdk-draw-contexts :in gdk-suite)
(def-suite gdk-drag-and-drop :in gdk-suite)
(def-suite gdk-miscellaneous :in gdk-suite)
(def-suite gdk-backends :in gdk-suite)

(defvar gdk-suite
        '(gdk-general
          gdk-hardware
          gdk-paintables
          gdk-surfaces
          gdk-draw-contexts
          gdk-drag-and-drop
          gdk-miscellaneous
          gdk-backends))

(defvar gsk-suite
        '(gsk-enums
          gsk-rounded-rect
          gsk-transform
          gsk-path
          gsk-path-builder
          gsk-renderer
          gsk-render-node))

(def-suite gtk-list-model-support :in gtk-suite)
(def-suite gtk-list-widgets :in gtk-suite)
(def-suite gtk-tree-support :in gtk-suite)
(def-suite gtk-application-support :in gtk-suite)
(def-suite gtk-interface-builder :in gtk-suite)
(def-suite gtk-windows :in gtk-suite)
(def-suite gtk-layout-widgets :in gtk-suite)
(def-suite gtk-layout-managers :in gtk-suite)
(def-suite gtk-display-widgets :in gtk-suite)
(def-suite gtk-media-support :in gtk-suite)
(def-suite gtk-svg-support :in gtk-suite)
(def-suite gtk-buttons-and-toggles :in gtk-suite)
(def-suite gtk-data-entry :in gtk-suite)
(def-suite gtk-multiline-editor :in gtk-suite)
(def-suite gtk-popover-widgets :in gtk-suite)
(def-suite gtk-selector-widgets :in gtk-suite)
(def-suite gtk-custom-drawing :in gtk-suite)
(def-suite gtk-ornaments :in gtk-suite)
(def-suite gtk-scrolling :in gtk-suite)
(def-suite gtk-printing :in gtk-suite)
(def-suite gtk-shortcuts-widgets :in gtk-suite)
(def-suite gtk-accessibility :in gtk-suite)
(def-suite gtk-input-methods :in gtk-suite)
(def-suite gtk-miscellaneous :in gtk-suite)
(def-suite gtk-interfaces :in gtk-suite)
(def-suite gtk-abstract-widgets :in gtk-suite)
(def-suite gtk-recent-manager :in gtk-suite)
(def-suite gtk-event-handling :in gtk-suite)
(def-suite gtk-keyboard-shortcuts :in gtk-suite)
(def-suite gtk-drag-and-drop :in gtk-suite)
(def-suite gtk-core :in gtk-suite)
(def-suite gtk-theming :in gtk-suite)
(def-suite gtk-deprecated :in gtk-suite)

(defvar gtk-suite
        '(gtk-application-support
          gtk-interface-builder
          gtk-windows
          gtk-layout-widgets
          gtk-layout-managers
          gtk-display-widgets
          gtk-buttons-and-toggles
          gtk-data-entry
          gtk-multiline-editor
          gtk-list-model-support
          gtk-list-widgets
          gtk-tree-support
          gtk-accessibility
          gtk-input-methods
          gtk-media-support
          gtk-popover-widgets
          gtk-selector-widgets
          gtk-custom-drawing
          gtk-scrolling
          gtk-printing
          gtk-miscellaneous
          gtk-interfaces
          gtk-abstract-widgets
          gtk-recent-manager
          gtk-event-handling
          gtk-keyboard-shortcuts
          gtk-drag-and-drop
          gtk-core
          gtk-theming
          ;; Deprecated
          gtk-dialog
          gtk-message-dialog
          gtk-assistant
          gtk-info-bar
          gtk-statusbar
          gtk-lock-button
          gtk-volume-button
          gtk-entry-completion
          gtk-tree-model
          gtk-tree-selection
          gtk-tree-view-column
          gtk-tree-view
          gtk-tree-view-dnd

          gtk-cell-layout
          gtk-cell-view
          gtk-icon-view
          gtk-tree-sortable
          gtk-tree-model-sort
          gtk-tree-model-filter
          gtk-cell-area
          gtk-cell-area-box
          gtk-cell-area-context
          gtk-cell-editable
          gtk-cell-renderer
          gtk-cell-renderer-text
          gtk-cell-renderer-accel
          gtk-cell-renderer-combo
          gtk-cell-renderer-pixbuf
          gtk-cell-renderer-progress
          gtk-cell-renderer-spin
          gtk-cell-renderer-toggle
          gtk-cell-renderer-spinner

          gtk-list-store
          gtk-tree-store
          gtk-combo-box
          gtk-combo-box-text
          gtk-app-chooser
          gtk-app-chooser-widget
          gtk-app-chooser-dialog
          gtk-app-chooser-button

          gtk-color-chooser
          gtk-color-chooser-widget
          gtk-color-chooser-dialog
          gtk-color-button
          gtk-file-chooser
          gtk-file-chooser-widget
          gtk-file-chooser-dialog
          gtk-file-chooser-native
          gtk-font-chooser
          gtk-font-chooser-widget
          gtk-font-chooser-dialog
          gtk-font-button

          gtk-style-context

          gtk-shortcuts-window
          gtk-shortcuts-section
          gtk-shortcuts-group
          gtk-shortcuts-shortcut
          gtk-shortcut-label
          ))

(defvar gtk-test '(gsk-suite gdk-suite gtk-suite))

;; push the hostname on *features*
(pushnew (intern (string-upcase (machine-instance)) :keyword) *features*)

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; Set the current package for the testsuite
  (setf (glib-sys:get-current-package) "cl-cffi-gtk4")
  ;; Ensure directory for the output of test results
  (ensure-directories-exist
      (asdf:system-relative-pathname :cl-cffi-gtk4 "test/out/"))
  ;; Set the package and the prefix for this testsuite
  (setf gobject::*lisp-name-package* nil)
  (setf gobject::*strip-prefix* "")
  ;; We set a PRGNAME to avoid side effects when running the tests a second time
  (setf (g:prgname) "gtk-test")
  ;; Check and possibly create the resources
  (glib-sys:check-and-create-resources "test/rtest-resource.xml"
                                       :package "cl-cffi-gtk4"
                                       :sourcedir "test/resource/"
                                       :verbose t)
  ;; Load and register resources for testsuite
  (let* ((path (glib-sys:sys-path "test/rtest-resource.gresource"))
         (resource (g:resource-load path)))
    (g:resources-register resource)))

(defvar *some-text*
        (format nil "One of the important things to remember about text in ~
                     GTK is that it is in the UTF-8 encoding. This means that ~
                     one character can be encoded as multiple bytes. Character ~
                     counts are usually referred to as offsets, while byte ~
                     counts are called indexes. If you confuse these two, ~
                     things will work fine with ASCII, but as soon as your ~
                     buffer contains multibyte characters, bad things will ~
                     happen."))

(defvar *some-lines*
        (format nil
                "One of the important things to remember about text in
GTK is that it is in the UTF-8 encoding. This means that
one character can be encoded as multiple bytes. Character
counts are usually referred to as offsets, while byte
counts are called indexes. If you confuse these two,
things will work fine with ASCII, but as soon as your
buffer contains multibyte characters, bad things will
happen."))

(defvar *lorem-ipsum-short*
        (format nil "Lorem ipsum dolor sit amet, consectetur adipiscing elit. ~
Nunc scelerisque aliquam dui id ullamcorper. Sed placerat felis sed aliquam ~
sodales. Cras et ultricies nulla. Nullam ipsum ante, gravida vel malesuada ac, ~
sollicitudin eu diam. Morbi pellentesque elit et odio hendrerit dignissim. ~
Maecenas sagittis auctor leo a dictum. Sed at auctor."))

(defvar *lorem-ipsum-long*
        (format nil "Lorem ipsum dolor sit amet, consectetur adipiscing elit. ~
Morbi vitae condimentum ligula, vitae bibendum urna. Praesent vitae nisi ~
hendrerit lorem malesuada interdum vitae vitae massa. Integer elementum justo ~
nibh, non euismod odio tincidunt et. Praesent lobortis molestie mi quis ~
rhoncus. Interdum et malesuada fames ac ante ipsum primis in faucibus. ~
Curabitur luctus, tortor vel ornare aliquet, erat nulla tempus orci, ac ~
pulvinar velit turpis ac nulla. Orci varius natoque penatibus et magnis dis ~
parturient montes, nascetur ridiculus mus. Nam efficitur scelerisque erat. ~
Nunc nec viverra magna, eget consequat dui. Vestibulum vitae porttitor quam. ~
Fusce leo enim, molestie non sollicitudin sollicitudin, porta vel libero.

In hac habitasse platea dictumst. In ultricies nulla vel massa varius, eu ~
tempor metus condimentum. Duis nisl tortor, vestibulum ut auctor eu, tristique ~
lobortis libero. Nam congue volutpat leo a hendrerit. In ut purus ac risus ~
aliquet commodo in sit amet ante. Aenean sed tempus dolor. Aliquam a sagittis ~
metus. Donec eget urna eu justo fringilla tincidunt id et diam. Maecenas ~
ultrices pellentesque augue vitae rhoncus. Integer aliquet venenatis elit sed ~
lacinia. Praesent dui libero, aliquet imperdiet blandit ut, sollicitudin id ~
ipsum. Pellentesque venenatis vitae sem non fermentum. Ut orci libero, ~
interdum a pharetra at, mollis a mi.

Integer tempus cursus fringilla. Donec ornare fermentum nulla sed aliquet. ~
Mauris in velit metus. Quisque in diam id diam bibendum eleifend vitae id ~
tortor. Nulla condimentum ultricies ultrices. Nunc tincidunt, justo at blandit ~
condimentum, leo purus mollis orci, sed mollis dui metus eget eros. Mauris ~
quam nibh, laoreet eget arcu in, accumsan lacinia purus. Morbi aliquet nibh id ~
sem venenatis, vitae ultricies arcu laoreet."))

;;; ----------------------------------------------------------------------------

;; Destroy toplevel windows
(defun window-destroy-toplevels ()
  (dolist (window (gtk:window-list-toplevels))
    (gtk:window-destroy window))
  (gtk:window-list-toplevels))

(export 'window-destroy-toplevels)

;; Create and fill a GTK:STRING-LIST for use as a model (used for GTK 4)
(defun create-string-list-for-package (&optional (package "GTK"))
  (let ((store (gtk:string-list-new '())))
    (do-external-symbols (symbol (find-package package))
      (gtk:string-list-append store (string-downcase (format nil "~a" symbol))))
    store))

;; Create a GtkListView with a GtkStringList as model
(defun create-list-view-for-testsuite (&optional (package "GTK"))
  (let* ((factory (gtk:signal-list-item-factory-new))
         (model (create-string-list-for-package package))
         (listview (gtk:list-view-new (gtk:single-selection-new model) factory)))

    (g:signal-connect factory "setup"
        (lambda (factory item)
          (declare (ignore factory))
          (setf (gtk:list-item-child item) (gtk:label-new ""))))

    (g:signal-connect factory "bind"
        (lambda (factory item)
          (declare (ignore factory))
          (setf (gtk:label-label (gtk:list-item-child item))
                (gtk:string-object-string (gtk:list-item-item item)))))
    listview))

;; Create and fill a GTK:LIST-STORE for use as a model (used for GTK 3)
(defun create-list-store-for-package (&optional (package "GTK"))
  (let ((store (make-instance 'gtk:list-store
                                  :column-types
                                  '("gint" "gchararray" "gboolean")))
        (counter 0))
    ;; Fill in external symbols of the given package
    (do-external-symbols (symbol (find-package package))
      ;; Add a new row to the model
      (gtk:list-store-set store
                          (gtk:list-store-append store)
                          (incf counter)
                          (symbol-name symbol)
                          nil))
    ;; Return the new list store
    store))

;;; ----------------------------------------------------------------------------

;; FIXME: The first call generates an internal error message. Can we remove it?
;; [Error] [Frontend] Error in DBus call doListing: Zeitüberschreitung wurde erreicht

;; Get a default printer for printer tests
(let (default-printer)
  (defun get-default-printer (&optional verbose)
    #-windows
    (unless default-printer
      (gtk:enumerate-printers (lambda (printer)
                                ;; Store the first printer as default printer
                                (setf default-printer printer)
                                t)
                              nil)) ; Do not wait
    #-windows
    (when verbose
      (if default-printer
          (format t "~&Default printer for testsuite is \"~a\"~%"
                    (gtk:printer-name default-printer))
          (format t "~&No printer for testsuite available~%")))
    default-printer))

;;; 2026-10-03
