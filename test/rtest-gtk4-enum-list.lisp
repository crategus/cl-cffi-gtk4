(in-package :gtk-test)

(def-suite gtk-enum-list :in gtk-list-model-support)
(in-suite gtk-enum-list)

;;; --- Types and Values -------------------------------------------------------

;;;     GtkEnumListItem

(test gtk-enum-list-item-class
  ;; Check type
  (is (g:type-is-object "GtkEnumListItem"))
  ;; Check registered name
  (is (eq 'gtk:enum-list-item
          (glib:symbol-for-gtype "GtkEnumListItem")))
  ;; Check type initializer
  (is (eq (g:gtype "GtkEnumListItem")
          (g:gtype (cffi:foreign-funcall "gtk_enum_list_item_get_type" :size))))
  ;; Check parent
  (is (eq (g:gtype "GObject")
          (g:type-parent "GtkEnumListItem")))
  ;; Check children
  (is (equal '()
             (glib-test:list-children "GtkEnumListItem")))
  ;; Check interfaces
  (is (equal '()
             (glib-test:list-interfaces "GtkEnumListItem")))
  ;; Check properties
  (is (equal '("name" "nick" "value")
             (glib-test:list-properties "GtkEnumListItem")))
  ;; Check signals
  (is (equal '()
             (glib-test:list-signals "GtkEnumListItem")))
  ;; Check class definition
  (is (equal '(GOBJECT:DEFINE-GOBJECT "GtkEnumListItem" GTK:ENUM-LIST-ITEM
                      (:SUPERCLASS GOBJECT:OBJECT
                       :EXPORT T
                       :INTERFACES NIL
                       :TYPE-INITIALIZER "gtk_enum_list_item_get_type")
                      ((NAME ENUM-LIST-ITEM-NAME "name" "gchararray" T NIL)
                       (NICK ENUM-LIST-ITEM-NICK "nick" "gchararray" T NIL)
                       (VALUE ENUM-LIST-ITEM-VALUE "value" "gint" T NIL)))
             (gobject:get-gtype-definition "GtkEnumListItem"))))

;;; --- Properties -------------------------------------------------------------

(test gtk-enum-list-item-properties
  (glib-test:with-check-memory (item)
    (is (typep (setf item
                     (make-instance 'gtk:enum-list-item)) 'gtk:enum-list-item))
    ;; Property NAME
    (is-false (gtk:enum-list-item-name item))
    ;; Property NICK
    (is-false (gtk:enum-list-item-nick item))
    ;; Property VALUE
    (is (= 0 (gtk:enum-list-item-value item)))))

;;; ----------------------------------------------------------------------------

;;; --- Types and Values -------------------------------------------------------

;;;     GtkEnumList

(test gtk-enum-list-class
  ;; Check type
  (is (g:type-is-object "GtkEnumList"))
  ;; Check registered name
  (is (eq 'gtk:enum-list
          (glib:symbol-for-gtype "GtkEnumList")))
  ;; Check type initializer
  (is (eq (g:gtype "GtkEnumList")
          (g:gtype (cffi:foreign-funcall "gtk_enum_list_get_type" :size))))
  ;; Check parent
  (is (eq (g:gtype "GObject")
          (g:type-parent "GtkEnumList")))
  ;; Check children
  (is (equal '()
             (glib-test:list-children "GtkEnumList")))
  ;; Check interfaces
  (is (equal '("GListModel")
             (glib-test:list-interfaces "GtkEnumList")))
  ;; Check properties
  (is (equal '("enum-type" "item-type" "n-items")
             (glib-test:list-properties "GtkEnumList")))
  ;; Check signals
  (is (equal '()
             (glib-test:list-signals "GtkEnumList")))
  ;; Check class definition
  (is (equal '(GOBJECT:DEFINE-GOBJECT "GtkEnumList" GTK:ENUM-LIST
                      (:SUPERCLASS GOBJECT:OBJECT
                       :EXPORT T
                       :INTERFACES ("GListModel")
                       :TYPE-INITIALIZER "gtk_enum_list_get_type")
                      ((ENUM-TYPE ENUM-LIST-ENUM-TYPE "enum-type" "GType" T NIL)
                       (ITEM-TYPE ENUM-LIST-ITEM-TYPE "item-type" "GType" T NIL)
                       (N-ITEMS ENUM-LIST-N-ITEMS "n-items" "guint" T NIL)))
             (gobject:get-gtype-definition "GtkEnumList"))))

;;; --- Properties -------------------------------------------------------------

(test gtk-enum-list-class
  (glib-test:with-check-memory (enumlist)
    (is (typep (setf enumlist
                     (gtk:enum-list-new "GtkOrientation")) 'gtk:enum-list))
    ;; Property ENUM-TYPE
    (is (eq (g:gtype "GtkOrientation") (gtk:enum-list-enum-type enumlist)))
    ;; Property ITEM-TYPE
    (is (eq (g:gtype "GtkEnumListItem") (gtk:enum-list-item-type enumlist)))
    (is (eq (g:gtype "GtkEnumListItem") (g:list-model-item-type enumlist)))
    ;; Property  N-ITEMS
    (is (= 2 (gtk:enum-list-n-items enumlist)))
    (is (= 2 (g:list-model-n-items enumlist)))))

;;; --- Functions --------------------------------------------------------------

;;;     gtk_enum_list_new
;;;     gtk_enum_list_find

(test gtk-enum-list-new
  (when *first-run-testsuite*
    (glib-test:with-check-memory (enumlist :strong 1)
      (let (item)
        (is (typep (setf enumlist
                         (gtk:enum-list-new "GtkWindowGravity")) 'gtk:enum-list))
        (is (typep (setf item
                         (g:list-model-item enumlist
                                            (gtk:enum-list-find enumlist 1)))
                   'gtk:enum-list-item))
        (is (string= "GTK_WINDOW_GRAVITY_TOP" (gtk:enum-list-item-name item)))
        (is (string= "top" (gtk:enum-list-item-nick item)))
        (is (= 1 (gtk:enum-list-item-value item)))))))

;;; 2026-10-31
