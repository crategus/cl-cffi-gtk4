;;; ----------------------------------------------------------------------------
;;; gtk4.svg.lisp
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
;;;     GtkSvgWidget
;;;
;;; Accessors
;;;
;;;     gtk_svg_widget_get_state
;;;     gtk_svg_widget_set_state
;;;     gtk_svg_widget_get_stylesheet
;;;     gtk_svg_widget_set_stylesheet
;;;
;;; Functions
;;;
;;;     gtk_svg_widget_new
;;;     gtk_svg_widget_load_from_bytes
;;;
;;; Properties
;;;
;;;     resource
;;;     state
;;;     stylesheet
;;;     svg
;;;
;;; Signals
;;;
;;;     activate
;;;     error
;;; ----------------------------------------------------------------------------

(in-package :gtk)

;;; ----------------------------------------------------------------------------
;;; GtkSvgWidget
;;; ----------------------------------------------------------------------------

(gobject:define-gobject "GtkSvgWidget" svg-widget
  (:superclass widget
   :export t
   :interfaces ("GtkAccessible" "GtkBuildable" "GtkConstraintTarget")
   :type-initializer "gtk_svg_widget_get_type")
  ((resource
    svg-widget-resource
    "resource" "gchararray" t t)
   (state
    svg-widget-state
    "state" "guint" t t)
   (stylesheet
    svg-widget-stylesheet
    "stylesheet" "GBytes" t t)
   (svg
    svg-widget-svg
    "svg" "GtkSvg" t nil)))

;;; ----------------------------------------------------------------------------
;;; Property and Accessor Details
;;; ----------------------------------------------------------------------------

;;;     resource
;;;     state
;;;     stylesheet
;;;     svg

;;; ----------------------------------------------------------------------------
;;; gtk_svg_widget_new
;;; ----------------------------------------------------------------------------

(declaim (inline svg-widget-new))

(defun svg-widget-new ()
  (make-instance 'svg-widget))

(export 'svg-widget-new)

;;; ----------------------------------------------------------------------------
;;; gtk_svg_widget_load_from_bytes
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gtk_svg_widget_load_from_bytes" svg-widget-load-from-bytes)
    :void
  (widget (g:object svg-widget))
  (bytes (g:boxed g:bytes)))

(export 'svg-widget-load-from-bytes)

;;; ----- End of file gtk4.svg-widget.lisp -------------------------------------
