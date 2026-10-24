(in-package :gtk-test)

(def-suite gtk-media-file :in gtk-media-support)
(in-suite gtk-media-file)

;;; --- Types and Values -------------------------------------------------------

;;;     GtkMediaFile

(test gtk-media-file-class
  ;; Check type
  (is (g:type-is-object "GtkMediaFile"))
  ;; Check registered name
  (is (eq 'gtk:media-file
          (glib:symbol-for-gtype "GtkMediaFile")))
  ;; Check type initializer
  (is (eq (g:gtype "GtkMediaFile")
          (g:gtype (cffi:foreign-funcall "gtk_media_file_get_type" :size))))
  ;; Check parent
  (is (eq (g:gtype "GtkMediaStream")
          (g:type-parent "GtkMediaFile")))
  ;; Check children
  (is (or (equal '("GtkGstMediaFileBuiltin" "GtkNoMediaFile")
                 (glib-test:list-children "GtkMediaFile"))
          (equal '()
                 (glib-test:list-children "GtkMediaFile"))))
  ;; Check interfaces
  (is (equal '("GdkPaintable")
             (glib-test:list-interfaces "GtkMediaFile")))
  ;; Check class properties
  (is (equal '("file" "input-stream")
             (glib-test:list-properties "GtkMediaFile")))
  ;; Check signals
  (is (equal '()
             (glib-test:list-signals "GtkMediaFile")))
  ;; Check class definition
  (is (equal '(GOBJECT:DEFINE-GOBJECT "GtkMediaFile" GTK:MEDIA-FILE
                      (:SUPERCLASS GTK:MEDIA-STREAM
                       :EXPORT T
                       :INTERFACES ("GdkPaintable")
                       :TYPE-INITIALIZER "gtk_media_file_get_type")
                      ((FILE MEDIA-FILE-FILE "file" "GFile" T T)
                       (INPUT-STREAM MEDIA-FILE-INPUT-STREAM
                        "input-stream" "GInputStream" T T)))
             (gobject:get-gtype-definition "GtkMediaFile"))))

;;; --- Properties -------------------------------------------------------------

(test gtk-media-file-properties
  (glib-test:with-check-memory (media)
    (is (typep (setf media (gtk:media-file-new)) 'gtk:media-file))
    (is-false (gtk:media-file-file media))
    ;; not implemented
;   (is-false (gtk:media-file-input-stream media))
    (is (= 1 (g:object-ref-count media)))))

;;; --- Functions --------------------------------------------------------------

;;;     gtk_media_file_new

(test gtk-media-file-new
  (glib-test:with-check-memory (media)
    (is (typep (setf media (gtk:media-file-new)) 'gtk:media-file))
    (is-false (gtk:media-stream-error media))
    (is-false (gtk:media-file-file media))))

;;;     gtk_media_file_new_for_file

;; FIXME: Generates critical warnings after the first run. What is wrong?
;;
;; GLib-GObject-CRITICAL: g_object_unref: assertion 'G_IS_OBJECT (object)' failed

#+nil
(test gtk-media-file-new-for-file
  (when *first-run-testsuite*
    (glib-test:with-check-memory (file media)
      (let ((path (glib-sys:sys-path "test/resource/gtk-logo.webm")))
        (is (g:is-object (setf file (g:file-new-for-path path))))
        (is (= 1 (g:object-ref-count file)))
        (is (typep (setf media
                         (gtk:media-file-new-for-file file))
                   'gtk:media-file))
        ;; Check media file
        (is-false (gtk:media-stream-error media))
        (is (eq file (gtk:media-file-file media)))
        ;; Check references
        (is (= 2 (g:object-ref-count file)))
        (is-false (gtk:media-file-clear media))
        (is (= 1 (g:object-ref-count file)))))))

;;;     gtk_media_file_new_for_filename

;; FIXME: Generates critical warnings after the first run. What is wrong?

#+nil
(test gtk-media-file-new-for-filename
  (when *first-run-testsuite*
    (glib-test:with-check-memory (media)
      (let ((path (glib-sys:sys-path "test/resource/gtk-logo.webm")))
        (is (typep (setf media
                         (gtk:media-file-new-for-filename path))
                   'gtk:media-file))
        (is-false (gtk:media-file-clear media))))))

;;;     gtk_media_file_new_for_input_stream

;;;     gtk_media_file_new_for_resource

;; FIXME: Generates critical warnings after the first run. What is wrong?

#+nil
(test gtk-media-file-new-for-resource
  (when *first-run-testsuite*
    (glib-test:with-check-memory (media)
      (let ((path "/com/crategus/test/gtk-logo.webm"))
        (is (typep (setf media
                         (gtk:media-file-new-for-resource path))
                   'gtk:media-file))
        (is-false (gtk:media-file-clear media))))))

;;;     gtk_media_file_clear

;; FIXME: Generates critical warnings after the first run. What is wrong?

#+nil
(test gtk-media-file-clear
  (when *first-run-testsuite*
    (glib-test:with-check-memory (media)
      (let ((path (glib-sys:sys-path "test/resource/gtk-logo.webm")))
        (is (typep (setf media
                         (gtk:media-file-new-for-filename path))
                   'gtk:media-file))
        (is (typep (gtk:media-file-file media) 'g:object))
        (is-false (gtk:media-file-clear media))
        (is-false (gtk:media-file-file media))))))

;;;     gtk_media_file_set_filename

;; FIXME: Generates critical warnings after the first run. What is wrong?

#+nil
(test gtk-media-file-set-filename
  (when *first-run-testsuite*
    (glib-test:with-check-memory (media)
      (let ((path (glib-sys:sys-path "test/resource/gtk-logo.webm")))
        (is (typep (setf media (gtk:media-file-new)) 'gtk:media-file))
        (is-false (gtk:media-file-file media))
        (is-false (gtk:media-file-set-filename media path))
        (is (string= "gtk-logo.webm"
                     (g:file-basename (gtk:media-file-file media))))
        (is-false (gtk:media-file-clear media))))))

;;;     gtk_media_file_set_resource

;; FIXME: Generates critical warnings after the first run. What is wrong?

#+nil
(test gtk-media-file-set-resource
  (when *first-run-testsuite*
    (glib-test:with-check-memory (media)
      (let ((path "/com/crategus/test/gtk-logo.webm"))
        (is (typep (setf media (gtk:media-file-new)) 'gtk:media-file))
        (is-false (gtk:media-file-file media))
        (is-false (gtk:media-file-set-resource media path))
        (is (string= "gtk-logo.webm"
                     (g:file-basename (gtk:media-file-file media))))
        (is-false (gtk:media-file-clear media))))))

;;; 2026-10-11
