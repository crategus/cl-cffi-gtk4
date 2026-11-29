(in-package :gtk-test)

(def-suite gtk-css-provider :in gtk-theming)
(in-suite gtk-css-provider)

;; Taken from the CSS Accordion example
(defparameter +css-button+
".accordion button {
  background-color: rgb(187,187,187);
  border-bottom-color: rgb(51,51,51);
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-left-color: rgb(51,51,51);
  border-left-style: solid;
  border-left-width: 2px;
  border-right-color: rgb(51,51,51);
  border-right-style: solid;
  border-right-width: 0;
  border-top-color: rgb(51,51,51);
  border-top-style: solid;
  border-top-width: 2px;
  color: rgb(0,0,0);
  padding-bottom: 12px;
  padding-left: 4px;
  padding-right: 4px;
  padding-top: 12px;
}

.accordion button:first-child {
  border-bottom-left-radius: 5px;
  border-bottom-right-radius: 0;
  border-top-left-radius: 5px;
  border-top-right-radius: 0;
}

.accordion button:last-child {
  border-bottom-left-radius: 0;
  border-bottom-right-radius: 5px;
  border-bottom-width: 2px;
  border-left-width: 2px;
  border-right-width: 2px;
  border-top-left-radius: 0;
  border-top-right-radius: 5px;
  border-top-width: 2px;
}

.accordion button:hover {
  background-color: rgb(72,112,188);
  padding-bottom: 12px;
  padding-left: 48px;
  padding-right: 48px;
  padding-top: 12px;
}

.accordion button *:hover {
  color: rgb(255,255,255);
}

.accordion button:active {
  background-color: rgb(153,52,1);
}
")

;;; --- Types and Values -------------------------------------------------------

;;;     GtkInterfaceColorScheme

(test gtk-interface-color-scheme
  ;; Check type
  (is (g:type-is-enum "GtkInterfaceColorScheme"))
  ;; Check type initializer
  (is (eq (g:gtype "GtkInterfaceColorScheme")
          (g:gtype (cffi:foreign-funcall "gtk_interface_color_scheme_get_type"
                                         :size))))
  ;; Check registered name
  (is (eq 'gtk:interface-color-scheme
          (glib:symbol-for-gtype "GtkInterfaceColorScheme")))
  ;; Check names
  (is (equal '("GTK_INTERFACE_COLOR_SCHEME_UNSUPPORTED"
               "GTK_INTERFACE_COLOR_SCHEME_DEFAULT"
               "GTK_INTERFACE_COLOR_SCHEME_DARK"
               "GTK_INTERFACE_COLOR_SCHEME_LIGHT")
             (glib-test:list-enum-item-names "GtkInterfaceColorScheme")))
  ;; Check values
  (is (equal '(0 1 2 3)
             (glib-test:list-enum-item-values "GtkInterfaceColorScheme")))
  ;; Check nick names
  (is (equal '("unsupported" "default" "dark" "light")
             (glib-test:list-enum-item-nicks "GtkInterfaceColorScheme")))
  ;; Check enum definition
  (is (equal '(GOBJECT:DEFINE-GENUM "GtkInterfaceColorScheme"
                                    GTK:INTERFACE-COLOR-SCHEME
                                    (:EXPORT T
                                     :TYPE-INITIALIZER
                                     "gtk_interface_color_scheme_get_type")
                                    (:UNSUPPORTED 0)
                                    (:DEFAULT 1)
                                    (:DARK 2)
                                    (:LIGHT 3))
             (gobject:get-gtype-definition "GtkInterfaceColorScheme"))))

;;;     GtkInterfaceContrast

(test gtk-interface-contrast
  ;; Check type
  (is (g:type-is-enum "GtkInterfaceContrast"))
  ;; Check type initializer
  (is (eq (g:gtype "GtkInterfaceContrast")
          (g:gtype (cffi:foreign-funcall "gtk_interface_contrast_get_type"
                                         :size))))
  ;; Check registered name
  (is (eq 'gtk:interface-contrast
          (glib:symbol-for-gtype "GtkInterfaceContrast")))
  ;; Check names
  (is (equal '("GTK_INTERFACE_CONTRAST_UNSUPPORTED"
               "GTK_INTERFACE_CONTRAST_NO_PREFERENCE"
               "GTK_INTERFACE_CONTRAST_MORE"
               "GTK_INTERFACE_CONTRAST_LESS")
             (glib-test:list-enum-item-names "GtkInterfaceContrast")))
  ;; Check values
  (is (equal '(0 1 2 3)
             (glib-test:list-enum-item-values "GtkInterfaceContrast")))
  ;; Check nick names
  (is (equal '("unsupported" "no-preference" "more" "less")
             (glib-test:list-enum-item-nicks "GtkInterfaceContrast")))
  ;; Check enum definition
  (is (equal '(GOBJECT:DEFINE-GENUM "GtkInterfaceContrast"
                                    GTK:INTERFACE-CONTRAST
                                    (:EXPORT T
                                     :TYPE-INITIALIZER
                                     "gtk_interface_contrast_get_type")
                                    (:UNSUPPORTED 0)
                                    (:NO-PREFERENCE 1)
                                    (:MORE 2)
                                    (:LESS 3))
             (gobject:get-gtype-definition "GtkInterfaceContrast"))))

;;;     GtkReducedMotion

#+(and gtk-4-22 (not windows))
(test gtk-reduce-motion
  ;; Check type
  (is (g:type-is-enum "GtkReducedMotion"))
  ;; Check type initializer
  (is (eq (g:gtype "GtkReducedMotion")
          (g:gtype (cffi:foreign-funcall "gtk_reduced_motion_get_type" :size))))
  ;; Check registered name
  (is (eq 'gtk:reduced-motion
          (glib:symbol-for-gtype "GtkReducedMotion")))
  ;; Check names
  (is (equal '("GTK_REDUCED_MOTION_NO_PREFERENCE" "GTK_REDUCED_MOTION_REDUCE")
             (glib-test:list-enum-item-names "GtkReducedMotion")))
  ;; Check values
  (is (equal '(0 1)
             (glib-test:list-enum-item-values "GtkReducedMotion")))
  ;; Check nick names
  (is (equal '("no-preference" "reduce")
             (glib-test:list-enum-item-nicks "GtkReducedMotion")))
  ;; Check enum definition
  (is (equal '(GOBJECT:DEFINE-GENUM "GtkReducedMotion" GTK:REDUCED-MOTION
                                    (:EXPORT T
                                     :TYPE-INITIALIZER
                                     "gtk_reduced_motion_get_type")
                                    (:NO-PREFERENCE 0)
                                    (:REDUCE 1))
             (gobject:get-gtype-definition "GtkReducedMotion"))))

;;;     GtkCssLocation

(test gtk-css-location-properties
  (cffi:with-foreign-object (location '(:struct gtk:css-location))

    (cffi:with-foreign-slots ((gtk::bytes gtk::chars gtk::lines
                               gtk::line-bytes gtk::line-chars)
                              location
                              (:struct gtk:css-location))
      ;; Clear slots
      (setf gtk::bytes 0
            gtk::chars 0
            gtk::lines 0
            gtk::line-bytes 0
            gtk::line-chars 0))
    ;; Get values from CssLocation structure
    (is (= 0 (gtk:css-location-bytes location)))
    (is (= 0 (gtk:css-location-chars location)))
    (is (= 0 (gtk:css-location-lines location)))
    (is (= 0 (gtk:css-location-line-bytes location)))
    (is (= 0 (gtk:css-location-line-chars location)))))

;;;     GtkCssSection

(test gtk-css-section-boxed
  ;; Check type
  (is (g:type-is-boxed "GtkCssSection"))
  ;; Check type initializer
  (is (eq (g:gtype "GtkCssSection")
          (g:gtype (cffi:foreign-funcall "gtk_css_section_get_type" :size))))
  ;; Check registered name
  (is (eq 'gtk:css-section
          (glib:symbol-for-gtype "GtkCssSection"))))

;;;     gtk_css_section_new

;; TODO: The gtk:css-section-new function creates an g:file object with one
;; reference. The gtk:css-section instance holds a second reference. Is this
;; the correct implementation of the memory management?

(test gtk-css-section-new
  (when *first-run-testsuite*
    (glib-test:with-check-memory (:strong 1)
      (let* ((path (glib-sys:sys-path "test/resource/css-accordion.css"))
             (filename (namestring path))
            section)
        (cffi:with-foreign-objects ((start '(:struct gtk:css-location))
                                    (end '(:struct gtk:css-location)))
          ;; Set start slots
          (cffi:with-foreign-slots ((gtk::bytes gtk::chars gtk::lines
                                     gtk::line-bytes gtk::line-chars)
                                    start
                                    (:struct gtk:css-location))
            (setf gtk::bytes 0
                  gtk::chars 0
                  gtk::lines 0
                  gtk::line-bytes 0
                  gtk::line-chars 0))
          ;; Set end slots
          (cffi:with-foreign-slots ((gtk::bytes gtk::chars gtk::lines
                                     gtk::line-bytes gtk::line-chars)
                                    end
                                    (:struct gtk:css-location))
            (setf gtk::bytes 10
                  gtk::chars 10
                  gtk::lines 5
                  gtk::line-bytes 0
                  gtk::line-chars 0))
          ;; Create section from file
          (is (typep (setf section (gtk:css-section-new filename start end))
                     'gtk:css-section))
          (is (string= "css-accordion.css:1:1-6:1"
                       (gtk:css-section-to-string section)))
          ;; Access section
          (is-false (gtk:css-section-bytes section))
          #-windows
          (is (string= filename (gtk:css-section-file section)))
          (is-false (gtk:css-section-parent section))
          (is (cffi:pointerp (gtk:css-section-start-location section)))
          (is (cffi:pointerp (gtk:css-section-end-location section))))))))

;;;     gtk_css_section_new_with_bytes                      Since 4.16

(test gtk-css-section-new-with-bytes
  (glib-test:with-check-memory ()
    (cffi:with-foreign-objects ((start '(:struct gtk:css-location))
                                (end '(:struct gtk:css-location)))
      ;; Set start slots
      (cffi:with-foreign-slots ((gtk::bytes gtk::chars gtk::lines
                                 gtk::line-bytes gtk::line-chars)
                                start
                                (:struct gtk:css-location))
        (setf gtk::bytes 0
              gtk::chars 0
              gtk::lines 0
              gtk::line-bytes 0
              gtk::line-chars 0))
      ;; Set end slots
      (cffi:with-foreign-slots ((gtk::bytes gtk::chars gtk::lines
                                 gtk::line-bytes gtk::line-chars)
                                end
                                (:struct gtk:css-location))
        (setf gtk::bytes 10
              gtk::chars 10
              gtk::lines 5
              gtk::line-bytes 0
              gtk::line-chars 0))
      (let ((bytes (g:bytes-new-from-string +css-button+))
             section)
        ;; Create section from bytes
        (is (typep (setf section
                         (gtk:css-section-new-with-bytes nil bytes start end))
                   'gtk:css-section))
        (is (string= "<data>:1:1-6:1"
                     (gtk:css-section-to-string section)))
        ;; Access section
        (is (typep (gtk:css-section-bytes section) 'g:bytes))
        (is-false (gtk:css-section-file section))
        (is-false (gtk:css-section-parent section))
        (is (cffi:pointerp (gtk:css-section-start-location section)))
        (is (cffi:pointerp (gtk:css-section-end-location section)))))))

;;;     gtk_css_section_ref                                 not implemented
;;;     gtk_css_section_unref                               not implemented
;;;     gtk_css_section_print                               not implemented

;;; --- Types and Values -------------------------------------------------------

;;;     GtkCssProvider

(test gtk-css-provider-class
  ;; Check type
  (is (g:type-is-object "GtkCssProvider"))
  ;; Check registered name
  (is (eq 'gtk:css-provider
          (glib:symbol-for-gtype "GtkCssProvider")))
  ;; Check type initializer
  (is (eq (g:gtype "GtkCssProvider")
          (g:gtype (cffi:foreign-funcall "gtk_css_provider_get_type" :size))))
  ;; Check parent
  (is (eq (g:gtype "GObject")
          (g:type-parent "GtkCssProvider")))
  ;; Check children
  (is (equal '()
             (glib-test:list-children "GtkCssProvider")))
  ;; Check interfaces
  (is (equal '("GtkStyleProvider")
             (glib-test:list-interfaces "GtkCssProvider")))
  ;; Check properties
  #+gtk-4-22
  (is (equal '("prefers-color-scheme" "prefers-contrast" "prefers-reduced-motion")
             (glib-test:list-properties "GtkCssProvider")))
  #-gtk-4-22
  (is (equal '("prefers-color-scheme" "prefers-contrast")
             (glib-test:list-properties "GtkCssProvider")))
  ;; Check signals
  (is (equal '("parsing-error")
             (glib-test:list-signals "GtkCssProvider")))
  ;; Check class definition
  (is (equal '(GOBJECT:DEFINE-GOBJECT "GtkCssProvider" GTK:CSS-PROVIDER
                      (:SUPERCLASS GOBJECT:OBJECT
                       :EXPORT T
                       :INTERFACES ("GtkStyleProvider")
                       :TYPE-INITIALIZER "gtk_css_provider_get_type")
                      ((PREFERS-COLOR-SCHEME CSS-PROVIDER-PREFERS-COLOR-SCHEME
                        "prefers-color-scheme" "GtkInterfaceColorScheme" T T)
                       (PREFERS-CONTRAST CSS-PROVIDER-PREFERS-CONTRAST
                        "prefers-contrast" "GtkInterfaceContrast" T T)
                       (PREFERS-REDUCED-MOTION CSS-PROVIDER-PREFERS-REDUCED-MOTION
                        "prefers-reduced-motion" "GtkReducedMotion" T T)))
             (gobject:get-gtype-definition "GtkCssProvider"))))

;;; --- Signals ----------------------------------------------------------------

;;;     parsing-error

(test gtk-css-provider-parsing-error-signal
  (let* ((name "parsing-error")
         (gtype (g:gtype "GtkCssProvider"))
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
    (is (equal '("GtkCssSection" "GError")
               (mapcar #'g:type-name (g:signal-query-param-types query))))))

;;; --- Properties -------------------------------------------------------------

(test gtk-css-provider-properties
  (glib-test:with-check-memory (provider)
    ;; Create CSS provider
    (is (typep (setf provider (gtk:css-provider-new)) 'gtk:css-provider))
    ;; Property PREFERS-COLOR-SCHEME since 4.20
    (is (equal '(:READABLE :WRITABLE)
               (glib-test:list-param-flags "GtkCssProvider" "prefers-color-scheme")))
    (is (eq :default (gtk:css-provider-prefers-color-scheme provider)))
    (is (eq :dark (setf (gtk:css-provider-prefers-color-scheme provider) :dark)))
    ;; Property PREFERS-CONTRAST since 4.20
    (is (equal '(:READABLE :WRITABLE)
               (glib-test:list-param-flags "GtkCssProvider" "prefers-contrast")))
    (is (eq :no-preference (gtk:css-provider-prefers-contrast provider)))
    (is (eq :more (setf (gtk:css-provider-prefers-contrast provider) :more)))
    ;; Property PREFERS-REDUCED--MOTION since 4.22
    #+gtk-4-22
    (is (equal '(:READABLE :WRITABLE)
               (glib-test:list-param-flags "GtkCssProvider" "prefers-reduced-motion")))
    #+(and gtk-4-22 (not windows))
    (is (eq :no-preference (gtk:css-provider-prefers-reduced-motion provider)))
    #+(and gtk-4-22 (not windows))
    (is (eq :reduce (setf (gtk:css-provider-prefers-reduced-motion provider) :reduce)))))

;;; --- Functions --------------------------------------------------------------

;;;     gtk_css_provider_new

(test gtk-css-provider-new
  (glib-test:with-check-memory (provider)
    (is (typep (setf provider (gtk:css-provider-new)) 'gtk:css-provider))))

;;;     gtk_css_provider_load_named

#+crategus
(test gtk-css-provider-load-named.1
  (let ((glib-sys:*warn-deprecated* nil))
    (glib-test:with-check-memory (provider)
      (setf provider (gtk:css-provider-new))
      (is-false (gtk:css-provider-load-named provider "Yaru"))
      (is (= 419009 (length (gtk:css-provider-to-string provider)))))))

#+crategus
(test gtk-css-provider-load-named.2
  (let ((glib-sys:*warn-deprecated* nil))
    (glib-test:with-check-memory (provider)
      (setf provider (gtk:css-provider-new))
      (is-false (gtk:css-provider-load-named provider "Yaru" "dark"))
      (is (= 414151 (length (gtk:css-provider-to-string provider)))))))

;;;     gtk_css_provider_load_from_bytes

;; FIXME: Creates a warning, but the result is correct.
;; Gtk-WARNING : Theme parser error: <data>:55:1-2: Expected a valid selector
;; What is the problem?

#+nil
(test gtk-css-provider-load-from-bytes
  (glib-test:with-check-memory (provider)
    (let ((bytes (g:bytes-new-from-string +css-button+)))
      (setf provider (gtk:css-provider-new))
      (is-false (gtk:css-provider-load-from-bytes provider bytes))
      (is (= 1243 (length (gtk:css-provider-to-string provider)))))))

;;;     gtk_css_provider_load_from_data

(test gtk-css-provider-load-from-data
  (let ((glib-sys:*warn-deprecated* nil))
    (glib-test:with-check-memory (provider)
      (setf provider (gtk:css-provider-new))
      (is-false (gtk:css-provider-load-from-data provider +css-button+))
      (is (= 1243 (length (gtk:css-provider-to-string provider)))))))

;;;     gtk_css_provider_load_from_file

;; TODO: Adds a strong reference for the GFile object.
;; This is new since GtK 4.20
#+crategus
(test gtk-css-provider-load-from-file
  (glib-test:with-check-memory (provider :strong 1)
    (let* ((path (glib-sys:sys-path "test/resource/css-accordion.css"))
           (file (g:file-new-for-path path)))
      (setf provider (gtk:css-provider-new))
      (is-false (gtk:css-provider-load-from-file provider file))
      (is (= 2714 (length (gtk:css-provider-to-string provider)))))))

;;;     gtk_css_provider_load_from_path

#+crategus
(test gtk-css-provider-load-from-path
  (glib-test:with-check-memory (provider)
    (let ((path (glib-sys:sys-path "test/resource/css-accordion.css")))
      (setf provider (gtk:css-provider-new))
      (is-false (gtk:css-provider-load-from-path provider path))
      (is (= 2714 (length (gtk:css-provider-to-string provider)))))))

;;;     gtk_css_provider_load_from_resource

#+crategus
(test gtk-css-provider-load-from-resource
  (glib-test:with-check-memory (provider)
    (gio:with-resource (resource (glib-sys:sys-path
                                     "test/rtest-resource.gresource"))
      (let ((path "/com/crategus/test/css-accordion.css"))
        (setf provider (gtk:css-provider-new))
        (is-false (gtk:css-provider-load-from-resource provider path))
        (is (= 2714 (length (gtk:css-provider-to-string provider))))))))

;;;     gtk_css_provider_load_from_string

(test gtk-css-provider-load-from-string
  (glib-test:with-check-memory (provider)
    (setf provider (gtk:css-provider-new))
    (is-false (gtk:css-provider-load-from-string provider +css-button+))
    (is (= 1243 (length (gtk:css-provider-to-string provider))))))

;;;     gtk_css_provider_to_string

(test gtk-css-provider-to-string
  (glib-test:with-check-memory (provider)
    (setf provider (gtk:css-provider-new))
    (is (string= "" (gtk:css-provider-to-string provider)))
    (is-false (gtk:css-provider-load-from-string provider +css-button+))
    (is (string=
".accordion button {
  background-color: rgb(187,187,187);
  border-bottom-color: rgb(51,51,51);
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-left-color: rgb(51,51,51);
  border-left-style: solid;
  border-left-width: 2px;
  border-right-color: rgb(51,51,51);
  border-right-style: solid;
  border-right-width: 0;
  border-top-color: rgb(51,51,51);
  border-top-style: solid;
  border-top-width: 2px;
  color: rgb(0,0,0);
  padding-bottom: 12px;
  padding-left: 4px;
  padding-right: 4px;
  padding-top: 12px;
}

.accordion button:first-child {
  border-bottom-left-radius: 5px;
  border-bottom-right-radius: 0;
  border-top-left-radius: 5px;
  border-top-right-radius: 0;
}

.accordion button:last-child {
  border-bottom-left-radius: 0;
  border-bottom-right-radius: 5px;
  border-bottom-width: 2px;
  border-left-width: 2px;
  border-right-width: 2px;
  border-top-left-radius: 0;
  border-top-right-radius: 5px;
  border-top-width: 2px;
}

.accordion button:hover {
  background-color: rgb(72,112,188);
  padding-bottom: 12px;
  padding-left: 48px;
  padding-right: 48px;
  padding-top: 12px;
}

.accordion button *:hover {
  color: rgb(255,255,255);
}

.accordion button:active {
  background-color: rgb(153,52,1);
}
"
                 (gtk:css-provider-to-string provider)))))

;;; 2026-10-25
