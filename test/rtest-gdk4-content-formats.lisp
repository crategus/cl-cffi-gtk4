(in-package :gtk-test)

(def-suite gdk-content-formats :in gdk-drag-and-drop)
(in-suite gdk-content-formats)

;;; --- Types and Values -------------------------------------------------------

;;;     GdkFileList                                         Since 4.6

;;;     GdkContentFormats

(test gdk-content-formats-boxed
  ;; Check type
  (is (g:type-is-boxed "GdkContentFormats"))
  ;; Check type initializer
  (is (eq (g:gtype "GdkContentFormats")
          (g:gtype (cffi:foreign-funcall "gdk_content_formats_get_type" :size))))
  ;; Check registered name
  (is (eq 'gdk:content-formats
          (glib:symbol-for-gtype "GdkContentFormats"))))

;;;     GdkContentFormatsBuilder                            not implemented

;;; --- Functions --------------------------------------------------------------

;;;     gdk_file_list_new_from_list                         Since 4.8
;;;     gdk_file_list_new_from_array                        Since 4.8
;;;     gdk_file_list_get_files                             Since 4.6

;;;     gdk_intern_mime_type

(test gdk-intern-mime-type
  (is (string= "text/plain" (gdk:intern-mime-type "TEXT/PLAIN")))
  (is (string= "text/" (gdk:intern-mime-type "TEXT/")))
  (is-false (gdk:intern-mime-type "TEXT")))

;;;     gdk_content_formats_new

(test gdk-content-formats-new.1
  (is (string= ""
               (gdk:content-formats-to-string
                   (gdk:content-formats-new)))))

(test gdk-content-formats-new.2
  (is (string= "text/plain"
               (gdk:content-formats-to-string
                   (gdk:content-formats-new "text/plain")))))

(test gdk-content-formats-new.3
  (is (string= "image/png text/plain"
               (gdk:content-formats-to-string
                   (gdk:content-formats-new "image/png" "text/plain")))))

;;;     gdk_content_formats_new_for_gtype

(test gdk-content-formats-new-for-gtype
  (is (string= "GtkButton"
               (gdk:content-formats-to-string
                   (gdk:content-formats-new-for-gtype "GtkButton")))))

;;;     gdk_content_formats_ref                             not needed
;;;     gdk_content_formats_unref                           not needed
;;;     gdk_content_formats_print                           not needed

;;;     gdk_content_formats_parse                           Since 4.4

(test gdk-content-formats-parse
  (is (string= "text/plain image/png"
               (gdk:content-formats-to-string
                   (gdk:content-formats-parse "text/plain image/png")))))

;;;     gdk_content_formats_to_string

(test gdk-content-formats-to-string
  (is (string= "text/plain image/png"
               (gdk:content-formats-to-string
                   (gdk:content-formats-new "text/plain" "image/png")))))

;;;     gdk_content_formats_is_empty                        Since 4.18

(test gdk-content-formats-is-empty
  (is-false (gdk:content-formats-is-empty (gdk:content-formats-new "text/plain")))
  (is-true (gdk:content-formats-is-empty (gdk:content-formats-new))))

;;;     gdk_content_formats_get_gtypes

(test gdk-content-formats-gtypes.1
  (let ((formats (gdk:content-formats-new-for-gtype "GtkButton")))
    (is (equal (list (g:gtype "GtkButton"))
               (gdk:content-formats-gtypes formats)))))

(test gdk-content-formats-gtypes.2
  (is-false (gdk:content-formats-gtypes (gdk:content-formats-new))))

;;;     gdk_content_formats_get_mime_types

(test gdk-content-formats-mime-types.1
  (let ((formats (gdk:content-formats-new "text/plain" "image/png")))
    (is (equal '("text/plain" "image/png")
               (gdk:content-formats-mime-types formats)))))

(test gdk-content-formats-mime-types.2
  (is-false (gdk:content-formats-mime-types (gdk:content-formats-new))))

;;;     gdk_content_formats_union

(test gdk-content-formats-union
  (let ((first (gdk:content-formats-new "text/plain"))
        (second (gdk:content-formats-new "image/png")))
    (is (string= "text/plain image/png"
                 (gdk:content-formats-to-string
                     (gdk:content-formats-union first second))))))

;;;     gdk_content_formats_match

(test gdk-content-formats-match
  (let ((first (gdk:content-formats-new "text/plain"))
        (second (gdk:content-formats-new "image/png")))
    (is-false (gdk:content-formats-match first second))
    (is-true (gdk:content-formats-match first
                                        (gdk:content-formats-union first second)))))

;;;     gdk_content_formats_match_gtype

(test gdk-content-formats-match-gtype
  (let ((first (gdk:content-formats-new-for-gtype "GtkButton"))
        (second (gdk:content-formats-new-for-gtype "GtkLabel")))
    (is-false (gdk:content-formats-match-gtype first second))
    (is (eq (g:gtype "GtkButton")
            (gdk:content-formats-match-gtype first first)))
    (is (eq (g:gtype "GtkLabel")
            (gdk:content-formats-match-gtype second second)))))

;;;     gdk_content_formats_match_mime_type

#-windows
(test gdk-content-formats-match-mime-type
  (let* ((first (gdk:content-formats-new "text/plain"))
         (second (gdk:content-formats-new "image/png"))
         (third (gdk:content-formats-union first second)))
    ;; Check FIRST argument
    (is-true (gdk:content-formats-contain-mime-type first "text/plain"))
    (is (equal '("text/plain") (gdk:content-formats-mime-types first)))
    ;; Check SECOND argument
    (is-true (gdk:content-formats-contain-mime-type second "image/png"))
    (is (equal '("image/png") (gdk:content-formats-mime-types second)))
    ;; Check THIRD argument
    (is-true (gdk:content-formats-contain-mime-type third "text/plain"))
    (is-true (gdk:content-formats-contain-mime-type third "image/png"))
    (is (equal '("text/plain" "image/png")
               (gdk:content-formats-mime-types third)))
    ;; Check function
    (is-false (gdk:content-formats-match-mime-type first second))
    (is-false (gdk:content-formats-match-mime-type second first))
    (is (string= "text/plain"
                 (gdk:content-formats-match-mime-type first third)))
    (is (string= "image/png"
                 (gdk:content-formats-match-mime-type second third)))))

;;;     gdk_content_formats_contain_gtype

(test gdk-content-formats-contain-gtype
  (let ((formats (gdk:content-formats-new-for-gtype "GtkButton")))
    (is-true (gdk:content-formats-contain-gtype formats "GtkButton"))
    (is-false (gdk:content-formats-contain-gtype formats "GtkLabel"))))

;;;     gdk_content_formats_contain_mime_type

(test gdk-content-formats-contain-mime-type
  (let ((formats (gdk:content-formats-new "text/plain")))
    (is-true (gdk:content-formats-contain-mime-type formats "text/plain"))
    (is-false (gdk:content-formats-contain-mime-type formats "image/png"))))

;;;     gdk_content_formats_union_serialize_gtypes

(test gdk-content-formats-union-serialize-gtypes
  (let ((formats (gdk:content-formats-new "text/plain" "image/png")))
    (is (or (string= "GdkTexture GdkPixbuf gchararray GskRenderNode text/plain image/png"
                     (gdk:content-formats-to-string
                         (gdk:content-formats-union-serialize-gtypes formats)))
            (string= "GdkTexture GdkPixbuf gchararray GskRenderNode GtkTextBuffer text/plain image/png"
                     (gdk:content-formats-to-string
                         (gdk:content-formats-union-serialize-gtypes formats)))))))

;;;     gdk_content_formats_union_deserialize_gtypes

(test gdk-content-formats-union-deserialize-gtypes
  (let ((formats (gdk:content-formats-new "text/plain" "image/png")))
    (is (or (string= "GdkTexture GdkPixbuf gchararray text/plain image/png"
                     (gdk:content-formats-to-string
                         (gdk:content-formats-union-deserialize-gtypes formats)))
            (string= "GdkTexture GdkPixbuf gchararray GtkTextBuffer text/plain image/png"
                     (gdk:content-formats-to-string
                         (gdk:content-formats-union-deserialize-gtypes formats)))))))

;;;     gdk_content_formats_union_serialize_mime_types


#-windows
(test gdk-content-formats-union-serialize-mime-types
  (let ((formats (gdk:content-formats-new-for-gtype "gchararray")))
    (is (string= "gchararray text/plain;charset=utf-8 text/plain"
                 (gdk:content-formats-to-string
                   (gdk:content-formats-union-serialize-mime-types formats))))))

#+windows
(test gdk-content-formats-union-serialize-mime-types
  (let ((formats (gdk:content-formats-new-for-gtype "gchararray")))

    (is (string= "gchararray text/plain;charset=utf-8 text/plain;charset=CP1252 text/plain"
                 (gdk:content-formats-to-string
                   (gdk:content-formats-union-serialize-mime-types formats))))))

;;;     gdk_content_formats_union_deserialize_mime_types

#-windows
(test gdk-content-formats-union-deserialize-mime-types
  (let ((formats (gdk:content-formats-new-for-gtype "gchararray")))
    (is (string= "gchararray text/plain;charset=utf-8 text/plain"
                 (gdk:content-formats-to-string
                   (gdk:content-formats-union-serialize-mime-types formats))))))

#+windows
(test gdk-content-formats-union-deserialize-mime-types
  (let ((formats (gdk:content-formats-new-for-gtype "gchararray")))
    (is (string= "gchararray text/plain;charset=utf-8 text/plain;charset=CP1252 text/plain"
                 (gdk:content-formats-to-string
                   (gdk:content-formats-union-serialize-mime-types formats))))))

;;; 2026-10-23
