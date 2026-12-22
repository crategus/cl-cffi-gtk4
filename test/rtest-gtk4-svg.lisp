(in-package :gtk-test)

(def-suite gtk-svg :in gtk-svg-support)
(in-suite gtk-svg)

;;; --- Types and Values -------------------------------------------------------

;;;     GtkSvgFeatures

(test gtk-svg-features
  ;; Check type
  (is (g:type-is-flags "GtkSvgFeatures"))
  ;; Check registered name
  (is (eq 'gtk:svg-features
          (glib:symbol-for-gtype "GtkSvgFeatures")))
  ;; Check type initializer
  (is (eq (g:gtype "GtkSvgFeatures")
          (g:gtype (cffi:foreign-funcall "gtk_svg_features_get_type" :size))))
  ;; Check names
  (is (equal '("GTK_SVG_ANIMATIONS"
               "GTK_SVG_SYSTEM_RESOURCES"
               "GTK_SVG_EXTERNAL_RESOURCES"
               "GTK_SVG_EXTENSIONS"
               "GTK_SVG_TRADITIONAL_SYMBOLIC")
             (glib-test:list-flags-item-names "GtkSvgFeatures")))
  ;; Check values
  (is (equal '(1 2 4 8 16)
             (glib-test:list-flags-item-values "GtkSvgFeatures")))
  ;; Check nick names
  (is (equal '("animations" "system-resources" "external-resources"
           "extensions" "traditional-symbolic")
             (glib-test:list-flags-item-nicks "GtkSvgFeatures")))
  ;; Check flags definition
  (is (equal '(GOBJECT:DEFINE-GFLAGS "GtkSvgFeatures" GTK:SVG-FEATURES
                                     (:EXPORT T
                                      :TYPE-INITIALIZER
                      "gtk_svg_features_get_type")
                                     (:ANIMATIONS 1)
                                     (:SYSTEM-RESOURCES 2)
                                     (:EXTERNAL-RESOURCES 4)
                                     (:EXTENSIONS 8)
                                     (:TRADITIONAL-SYMBOLIC 16))
             (gobject:get-gtype-definition "GtkSvgFeatures"))))

;;;     GtkSvg

(test gtk-svg-class
  ;; Check type
  (is (g:type-is-object "GtkSvg"))
  ;; Check registered name
  (is (eq 'gtk:svg
          (glib:symbol-for-gtype "GtkSvg")))
  ;; Check type initializer
  (is (eq (g:gtype "GtkSvg")
          (g:gtype (cffi:foreign-funcall "gtk_svg_get_type" :size))))
  ;; Check parent
  (is (eq (g:gtype "GObject")
          (g:type-parent "GtkSvg")))
  ;; Check children
  (is (equal '()
             (glib-test:list-children "GtkSvg")))
  ;; Check interfaces
  (is (equal '("GdkPaintable" "GtkSymbolicPaintable")
             (glib-test:list-interfaces "GtkSvg")))
  ;; Check properties
  (is (equal '("features" "overflow" "playing" "resource" "state" "stylesheet"
               "weight")
             (glib-test:list-properties "GtkSvg")))
  ;; Check signals
  (is (equal '("error")
             (glib-test:list-signals "GtkSvg")))
  ;; Check class definition
  (is (equal '(GOBJECT:DEFINE-GOBJECT "GtkSvg" GTK:SVG
                      (:SUPERCLASS GOBJECT:OBJECT
                       :EXPORT T
                       :INTERFACES
                       ("GdkPaintable" "GtkSymbolicPaintable")
                       :TYPE-INITIALIZER "gtk_svg_get_type")
                      ((FEATURES SVG-FEATURES "features" "GtkSvgFeatures" T T)
                       (OVERFLOW SVG-OVERFLOW "overflow" "GtkOverflow" T T)
                       (PLAYING SVG-PLAYING "playing" "gboolean" T T)
                       (RESOURCE SVG-RESOURCE "resource" "gchararray" T T)
                       (STATE SVG-STATE "state" "guint" T T)
                       (STYLESHEET SVG-STYLESHEET "stylesheet" "GBytes" T T)
                       (WEIGHT SVG-WEIGHT "weight" "gdouble" T T)))
             (gobject:get-gtype-definition "GtkSvg"))))

;;; --- Signals ----------------------------------------------------------------

;;;     error

(test gtk-svg-error-signal
  (let* ((name "error")
         (gtype (g:gtype "GtkSvg"))
         (query (g:signal-query (g:signal-lookup name gtype))))
    ;; Retrieve name and gtype
    (is (string= name (g:signal-query-signal-name query)))
    (is (eq gtype (g:signal-query-owner-type query)))
    ;; Check flags
    (is (equal '(:RUN-LAST)
               (sort (g:signal-query-signal-flags query) #'string<)))
    ;; Check return type
    (is (eq (g:gtype "void") (g:signal-query-return-type query)))
    ;; Check parameter types
    (is (equal '("GError")
               (mapcar #'g:type-name (g:signal-query-param-types query))))))

;;; --- Properties -------------------------------------------------------------

(test gtk-svg-properties
  (glib-test:with-check-memory (svg)
    (is (typep (setf svg (make-instance 'gtk:svg)) 'gtk:svg))
    ;; Property FEATURES
    (is (equal '(:ANIMATIONS
         :SYSTEM-RESOURCES
                 :EXTERNAL-RESOURCES
         :EXTENSIONS)
           (gtk:svg-features svg)))
    ;; Property OVERFLOW
    (is (eq :hidden (gtk:svg-overflow svg)))
    ;; Property PLAYING
    (is-false (gtk:svg-playing svg))
    ;; Property RESOURCE
    (is-false (gtk:svg-resource svg))
    ;; Property STATE
    (is (= 0 (gtk:svg-state svg)))
    ;; Property STYLESHEET
    (is-false (gtk:svg-stylesheet svg))
    ;; Property WEIGHT
    (is (= -1.0d0 (gtk:svg-weight svg)))))

;;; --- Functions --------------------------------------------------------------

;;;     gtk_svg_new

(test gtk-svg-new
  (glib-test:with-check-memory (svg)
    (is (typep (setf svg (gtk:svg-new)) 'gtk:svg))))

;;;     gtk_svg_new_from_bytes

(test gtk-svg-new-from-bytes
  (glib-test:with-check-memory (svg)
    (let* ((path (glib-sys:sys-path "test/resource/gtk-logo-interactive.svg"))
       (bytes (g:file-load-bytes (g:file-new-for-path path))))
      (is (= 3422 (g:bytes-size bytes)))
      (is (typep (setf svg (gtk:svg-new-from-bytes bytes)) 'gtk:svg)))))

;;;     gtk_svg_new_from_resource

(test gtk-svg-new-from-resource
  (glib-test:with-check-memory (svg)
    (let ((path "/com/crategus/test/gtk-logo-interactive.svg"))
      (is (typep (setf svg (gtk:svg-new-from-resource path)) 'gtk:svg)))))

;;;     gtk_svg_get_state_names

;;;     gtk_svg_load_from_bytes

(test gtk-svg-load-from-bytes
  (glib-test:with-check-memory (svg)
    (is (typep (setf svg (gtk:svg-new)) 'gtk:svg))
    (let* ((path (glib-sys:sys-path "test/resource/gtk-logo-interactive.svg"))
       (bytes (g:file-load-bytes (g:file-new-for-path path))))
      (is (= 3422 (g:bytes-size bytes)))
      (is-false (gtk:svg-load-from-bytes svg bytes)))))

;;;     gtk_svg_load_from_resource

(test gtk-svg-load-from-resource
  (glib-test:with-check-memory (svg)
    (is (typep (setf svg (gtk:svg-new)) 'gtk:svg))
    (let ((path "/com/crategus/test/gtk-logo-interactive.svg"))
      (is-false (gtk:svg-load-from-resource svg path)))))

;;;     gtk_svg_pause
;;;     gtk_svg_play

;;;     gtk_svg_serialize

(test gtk-svg-serialize
  (glib-test:with-check-memory (svg)
    (let ((path "/com/crategus/test/gtk-logo-interactive.svg"))
      (is (typep (setf svg (gtk:svg-new-from-resource path)) 'gtk:svg))
      (is (typep (gtk:svg-serialize svg) 'g:bytes)))))

;;;     gtk_svg_set_frame_clock
;;;     gtk_svg_set_settings

;;;     gtk_svg_write_to_file

(test gtk-svg-write-to-file
  (glib-test:with-check-memory (svg)
    (let ((path "/com/crategus/test/gtk-logo-interactive.svg")
          (filename (glib-sys:sys-path "test/out/seralize.svg")))
      (is (typep (setf svg (gtk:svg-new-from-resource path)) 'gtk:svg))
      (is-true (gtk:svg-write-to-file svg filename)))))

;;; 2026-11-05
