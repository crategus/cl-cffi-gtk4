;;; ----------------------------------------------------------------------------
;;; gtk4.enum-list.lisp
;;;
;;; The documentation in this file is taken from the GTK 4 Reference Manual
;;; version 4.24 and modified to document the Lisp binding to the GTK library,
;;; see <http://www.gtk.org>. The API documentation for the Lisp binding is
;;; available at <http://www.crategus.com/books/cl-cffi-gtk4/>.
;;;
;;; Copyright (C) 2026 Dieter Kaiser
;;;
;;; Permission is hereby granted, free of charge, to any person obtaining a
;;; copy of this software and associated documentation files (the "Software"),
;;; to deal in the Software without restriction, including without limitation
;;; the rights to use, copy, modify, merge, publish, distribute, sublicense,
;;; and/or sell copies of the Software, and to permit persons to whom the
;;; Software is furnished to do so, subject to the following conditions:
;;;
;;; The above copyright notice and this permission notice shall be included in
;;; all copies or substantial portions of the Software.
;;;
;;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
;;; IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
;;; FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL
;;; THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
;;; LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
;;; FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
;;; DEALINGS IN THE SOFTWARE.
;;; ----------------------------------------------------------------------------
;;;
;;; Types and Values
;;;
;;;     GtkEnumListItem
;;;
;;; Accessors
;;;
;;;     gtk_enum_list_item_get_name
;;;     gtk_enum_list_item_get_nick
;;;     gtk_enum_list_item_get_value
;;;
;;; Properties
;;;
;;;     name
;;;     nick
;;;     value
;;; ----------------------------------------------------------------------------
;;;
;;; Types and Values
;;;
;;;     GtkEnumList
;;;
;;; Accessors
;;;
;;;     gtk_enum_list_get_enum_type
;;;
;;; Functions
;;;
;;;     gtk_enum_list_new
;;;     gtk_enum_list_find
;;;
;;; Properties
;;;
;;;     enum-type
;;;     item-type
;;;     n-items
;;;
;;; ----------------------------------------------------------------------------

(in-package :gtk)

;;; ----------------------------------------------------------------------------
;;; GtkEnumListItem
;;; ----------------------------------------------------------------------------

(gobject:define-gobject "GtkEnumListItem" enum-list-item
  (:superclass g:object
   :export t
   :interfaces ()
   :type-initializer "gtk_enum_list_item_get_type")
  ((name
    enum-list-item-name
    "name" "gchararray" t nil)
   (nick
    enum-list-item-nick
    "nick" "gchararray" t nil)
   (value
    enum-list-item-value
    "value" "gint" t nil)))

#+liber-documentation
(setf (documentation 'enum-list-item 'type)
 "@version{2026-10-31}
  @begin{short}
    The @class{gtk:enum-list-item} object is the type of items in a
    @class{gtk:enum-list} object.
  @end{short}

  Since 4.24
  @see-class{gtk:enum-list}")

;;; ----------------------------------------------------------------------------
;;; Property and Accessor Details
;;; ----------------------------------------------------------------------------

;;; --- gtk:enum-list-item-name ------------------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "name" 'enum-list-item) t)
 "The @code{name} property of type @code{:string} (Read) @br{}
  The enum value name.")

#+liber-documentation
(setf (liber:alias-for-function 'enum-list-item-name)
      "Accessor"
      (documentation 'enum-list-item-name 'function)
 "@version{2026-10-31}
  @syntax{(gtk:enum-list-item-name object) => name}
  @argument[object]{a @class{gtk:enum-list-item} object}
  @argument[name]{a string for the enum value name}
  @begin{short}
    The accessor for the @slot[gtk:enum-list-item]{name} slot gets the enum
    value name.
  @end{short}

  Since 4.24
  @see-class{gtk:enum-list-item}")

;;; --- gtk:enum-list-item-nick ------------------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "nick" 'enum-list-item) t)
 "The @code{nick} property of type @code{:string} (Read) @br{}
  The enum value nick.")

#+liber-documentation
(setf (liber:alias-for-function 'enum-list-item-nick)
      "Accessor"
      (documentation 'enum-list-item-nick 'function)
 "@version{2026-10-31}
  @syntax{(gtk:enum-list-item-nick object) => nick}
  @argument[object]{a @class{gtk:enum-list-item} object}
  @argument[nick]{a string for the enum value nick}
  @begin{short}
    The accessor for the @slot[gtk:enum-list-item]{nick} slot gets the enum
    value nick.
  @end{short}

  Since 4.24
  @see-class{gtk:enum-list-item}")

;;; --- gtk:enum-list-item-value -----------------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "value" 'enum-list-item) t)
 "The @code{value} property of type @code{:int} (Read) @br{}
  The enum value. @br{}
  Default value : 0")

#+liber-documentation
(setf (liber:alias-for-function 'enum-list-item-value)
      "Accessor"
      (documentation 'enum-list-item-value 'function)
 "@version{2026-10-31}
  @syntax{(gtk:enum-list-item-value object) => value}
  @argument[object]{a @class{gtk:enum-list-item} object}
  @argument[value]{an integer for the enum value}
  @begin{short}
    The accessor for the @slot[gtk:enum-list-item]{value} slot gets the enum
    value.
  @end{short}

  Since 4.24
  @see-class{gtk:enum-list-item}")

;;; ----------------------------------------------------------------------------
;;; GtkEnumList
;;; ----------------------------------------------------------------------------

(gobject:define-gobject "GtkEnumList" enum-list
  (:superclass g:object
   :export t
   :interfaces ("GListModel")
   :type-initializer "gtk_enum_list_get_type")
  ((enum-type
    enum-list-enum-type
    "enum-type" "GType" t nil)
   (item-type
    enum-list-item-type
    "item-type" "GObject" t nil)
   (n-items
    enum-list-n-items
    "n-items" "guint" t nil)))

#+liber-documentation
(setf (documentation 'enum-list 'type)
 "@version{2026-10-31}
  @begin{short}
    The @class{g:list-model} object representing values of a given enum.
  @end{short}
  The @class{gtk:enum-list} object contains objects of type
  @class{gtk:enum-list-item} object.

  Since 4.24
  @begin[Examples]{dictionary}
    A simple way to use a @class{gtk:enum-list} object is to populate a
    @class{gtk:drop-down} widget using the short name (or nick) of the values
    of an enumeration type:
    @begin{pre}
;; Dropdown using a GtkEnumList
(let* ((model (gtk:enum-list-new \"GtkLicense\"))
       (expr (gtk:property-expression-new \"GtkEnumListItem\" nil \"nick\"))
       (button (gtk:drop-down-new model expr)))
  ... )
    @end{pre}
  @end{dictionary}
  @see-class{gtk:enum-list-item}")

;;; ----------------------------------------------------------------------------
;;; Property and Accessor Details
;;; ----------------------------------------------------------------------------

;;; --- gtk:enum-list-enum-type ------------------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "enum-type" 'enum-list) t)
 "The @code{enum-type} property of type @class{g:gtype} (Read) @br{}
  The type of the enum represented by the model.")

#+liber-documentation
(setf (liber:alias-for-function 'enum-list-enum-type)
      "Accessor"
      (documentation 'enum-list-enum-type 'function)
 "@version{2026-10-31}
  @syntax{(gtk:enum-list-enum-type object) => enum-type}
  @argument[object]{a @class{gtk:enum-list} object}
  @argument[enum-type]{a @class{g:gtype} type ID for the enum type}
  @begin{short}
    The accessor for the @slot[gtk:enum-list]{enum-type} slot gets the type of
    the enum represented by @arg{object}.
  @end{short}

  Since 4.24
  @see-class{gtk:enum-list}
  @see-class{g:gtype}")

;;; --- gtk:enum-list-item-type ------------------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "item-type" 'enum-list) t)
 "The @code{item-type} property of type @class{g:gtype} (Read) @br{}
  The type of the items in the enum list.")

#+liber-documentation
(setf (liber:alias-for-function 'enum-list-item-type)
      "Accessor"
      (documentation 'enum-list-item-type 'function)
 "@version{2026-10-31}
  @syntax{(gtk:enum-list-item-type object) => item-type}
  @argument[object]{a @class{gtk:enum-list} object}
  @argument[item-type]{a @class{g:gtype} type ID for the item type}
  @begin{short}
    The accessor for the @slot[gtk:enum-list]{item-type} slot gets the type of
    the items represented by @arg{object}.
  @end{short}

  Since 4.24
  @see-class{gtk:enum-list}
  @see-class{g:gtype}")

;;; --- gtk:enum-list-n-items --------------------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "n-items" 'enum-list) t)
 "The @code{n-items} property of type @code{:uint} (Read) @br{}
  The number of items in the enum list.")

#+liber-documentation
(setf (liber:alias-for-function 'enum-list-n-items)
      "Accessor"
      (documentation 'enum-list-n-items 'function)
 "@version{2026-10-31}
  @syntax{(gtk:enum-list-n-items object) => n-items}
  @argument[object]{a @class{gtk:enum-list} object}
  @argument[n-items]{an unsigned integer for the number of items}
  @begin{short}
    The accessor for the @slot[gtk:enum-list]{n-items} slot gets the number
    of items in the enum list.
  @end{short}

  Since 4.24
  @see-class{gtk:enum-list}")

;;; ----------------------------------------------------------------------------
;;; gtk_enum_list_new
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gtk_enum_list_new" enum-list-new) (g:object enum-list :return)
 "@version{2026-10-31}
  @argument[enumtype]{a @class{g:gtype} type ID for the type of the enum to
    construct the model from}
  @begin{short}
    Creates a new @class{gtk:enum-list} object for @arg{enumtype}.
  @end{short}

  Since 4.24
  @see-class{gtk:enum-list}
  @see-class{g:gtype}"
  (enumtype g:type-t))

(export 'enum-list-new)

;;; ----------------------------------------------------------------------------
;;; gtk_enum_list_find
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gtk_enum_list_find" enum-list-find) :uint
 "@version{2026-10-31}
  @argument[enumlist]{a @class{gtk:enum-list} object}
  @argument[value]{an integer for the enum value}
  @begin{short}
    Finds the position of a given enum value in @arg{enumlist}.
  @end{short}
  If the value is not found, the @variable{gtk:+invalid-list-position+} value
  is returned.

  Since 4.24
  @see-class{gtk:enum-list}"
  (enumlist (g:object enum-list))
  (value :int))

(export 'enum-list-find)

;;; ----- End of file gtk4.enum-item.lisp --------------------------------------
