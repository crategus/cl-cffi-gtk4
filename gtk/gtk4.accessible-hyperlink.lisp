;;; ----------------------------------------------------------------------------
;;; gtk4.accessible-hyperlink.lisp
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
;;;     GtkAccessibleHyperlink
;;;     GtkAccessibleTextRange                              not exported
;;;
;;; Constructors
;;;
;;;     gtk_accessible_hyperlink_new
;;;
;;; Methods
;;;
;;;     gtk_accessible_hyperlink_set_platform_state
;;;
;;; Implemented Interfaces
;;;
;;;     GtkAccessible
;;; ----------------------------------------------------------------------------

(in-package :gtk)

;;; ----------------------------------------------------------------------------
;;; GtkAccessibleHyperlink
;;; ----------------------------------------------------------------------------

(gobject:define-gobject "GtkAccessibleHyperlink" accessible-hyperlink
  (:superclass g:object
   :export t
   :interfaces ("GtkAccessible")
   :type-initializer "gtk_accessible_hyperlink_get_type")
  nil)

#+liber-documentation
(setf (documentation 'accessible-hyperlink 'type)
 "@version{2026-11-18}
  @begin{short}
    The @class{gtk:accessible-hyperlink} class represents a link, that is
    an URI.
  @end{short}
  A widget that contains one or more links should implement the
  the @class{gtk:accessible-hypertext} interface and return
  @class{gtk:accessible-hyperlink} objects for each of the links.

  Since 4.22
  @see-constructor{gtk:accessible-hyperlink-new}
  @see-class{gtk:accessible-hypertext}")

;;; ----------------------------------------------------------------------------
;;; gtk_accessible_hyperlink_new
;;; ----------------------------------------------------------------------------

;; Only for internal use.
(cffi:defcstruct accessible-text-range
  (start :size)
  (length :size))

(cffi:defcfun ("gtk_accessible_hyperlink_new" %accessible-hyperlink-new)
    (g:object accessible-hyperlink :return)
  (parent (g:object accessible-hypertext))
  (index :uint)
  (uri :string)
  (bounds :pointer))

(defun accessible-hyperlink-new (parent index uri &key (start 0) (length 0))
 "@version{2026-11-18}
  @argument[parent]{a @class{gtk:accessible-hypertext} object for the parent}
  @argument[index]{an unsigned integer for the index of this link in the parent}
  @argument[uri]{a string for the URI}
  @argument[start]{an integer for the start of the range, in characters, the
    default value is 0}
  @argument[end]{an integer for the length of the range, in characters, the
    default value is 0}
  @return{The new @class{gtk:accessible-hyperlink} object.}
  @begin{short}
    Creates an accessible object that represents a hyperlink.
  @end{short}
  This is meant to be used with an implementation of the
  @class{gtk:accessible-hpertext} interface.

  Since 4.22
  @see-class{gtk:accessible-hyperlink}
  @see-class{gtk:accessible-hypertext}"
  (cffi:with-foreign-object (bounds '(:struct accessible-text-range))
    (setf (cffi:foreign-slot-value bounds '(:struct accessible-text-range) 'start)
          start
          (cffi:foreign-slot-value bounds '(:struct accessible-text-range) 'length)
          length)
      (%accessible-hyperlink-new parent index uri bounds)))

(export 'accessible-hyperlink-new)

;;; ----------------------------------------------------------------------------
;;; gtk_accessible_hyperlink_set_platform_state
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gtk_accessible_hyperlink_set_platform_state"
               accessible-hyperlink-set-platform-state) :void
 "@version{2026-11-18}
  @argument[accessible]{a @class{gtk:accessible-hyperlink} object}
  @argument[state]{a @symbol{gtk:accessible-platform-state} value for the
    platform state to change}
  @argument[enbabled]{a boolean for the value for the platform state}
  @begin{short}
    Sets a platform state on the accessible.
  @end{short}

  Since 4.22
  @see-class{gtk:accessible-hyperlink}
  @see-symbol{gtk:accessible-platform-state}"
  (accessible (g:object accessible-hyperlink))
  (state accessible-platform-state)
  (enabled :boolean))

(export 'accessible-hyperlink-set-platform-state)

;;; --- End of file gtk4.accessible-hyperlink.lisp -----------------------------
