;;; ----------------------------------------------------------------------------
;;; gtk4.layout-manager.lisp
;;;
;;; The documentation in this file is taken from the GTK 4 Reference Manual
;;; version 4.24 and modified to document the Lisp binding to the GTK library,
;;; see <http://www.gtk.org>. The API documentation for the Lisp binding is
;;; available at <http://www.crategus.com/books/cl-cffi-gtk4/>.
;;;
;;; Copyright (C) 2022 - 2026 Dieter Kaiser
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
;;; GtkLayoutManager
;;;
;;;     Base class for layout manager
;;;
;;; Types and Values
;;;
;;;     GtkLayoutManager
;;;     GtkLayoutManagerClass
;;;
;;; Functions
;;;
;;;     gtk_layout_manager_measure
;;;     gtk_layout_manager_allocate
;;;     gtk_layout_manager_get_request_mode
;;;     gtk_layout_manager_get_widget
;;;     gtk_layout_manager_get_layout_child
;;;     gtk_layout_manager_layout_changed
;;;
;;; Object Hierarchy
;;;
;;;     GObject
;;;     ╰── GtkLayoutManager
;;;         ├── GtkBinLayout
;;;         ├── GtkBoxLayout
;;;         ├── GtkCenterLayout
;;;         ├── GtkConstraintLayout
;;;         ├── GtkFixedLayout
;;;         ├── GtkGridLayout
;;;         ╰── GtkOverlayLayout
;;; ----------------------------------------------------------------------------

(in-package :gtk)

;;; ----------------------------------------------------------------------------
;;; GtkLayoutManagerClass
;;; ----------------------------------------------------------------------------

(cffi:defcstruct layout-manager-class
  ;; Parent class
  (:parent-class (:struct gobject:object-class))
  ;; Virtual methods
  (get-request-mode :pointer)
  (measure :pointer)
  (allocate :pointer)
  (layout-child-type :pointer)
  (create-layout-child :pointer)
  (root :pointer)
  (unroot :pointer))

#+liber-documentation
(setf (liber:alias-for-symbol 'layout-manager-class)
      "CStruct"
      (liber:symbol-documentation 'layout-manager-class)
 "@version{2026-12-26}
  @begin{declaration}
(cffi:defcstruct layout-manager-class
  ;; Parent class
  (:parent-class (:struct gobject:object-class))
  ;; Virtual methods
  (get-request-mode    (gtk:size-request-mode
                        (manager (g:object gtk:layout-manager))
                        (widget (g:object gtk:widget))))
  (measure             (:void
                        (manager (g:object gtk:layout-manager))
                        (widget (g:object gtk:widget))
                        (orientation gtk:orientation)
                        (for-size (:pointer :int))
                        (minimum (:pointer :int))
                        (natural (:pointer :int))
                        (minimum-baseline (:pointer :int))
                        (natural-baseline (:pointer :int))))
  (allocate            (:void
                        (manager (gtk:layout-manager))
                        (widget (g:object gtk:widget))
                        (width :int)
                        (height :int)
                        (baseline :int)))
  (layout-child-type   (g:type-t))
  (create-layout-child ((g:object gtk:layout-child)
                        (manager (g:object gtk:layout-manager))
                        (widget (g:object gtk:widget))
                        (for-child (g:object gtk:widget))))
  (root                 (:void (manager (g:object gtk:layout-manager))))
  (unroot               (:void (manager (g:object gtk:layout-manager))))
  @end{declaration}
  @begin{values}
    @begin[code]{simple-table}
      @entry[get-request-mode]{Used to return the preferred request mode for
        the layout manager, for instance, the
        @val[gtk:size-request-mode]{:width for height} value.}
      @entry[measue]{Used to measure the minimum and preferred sizes of the
        widget using the layout manager for a given orientation.}
      @entry[allocate]{Used to allocate the size of the widget using the layout
        manager.}
      @entry[layout-child-type]{The @class{gtk:layout-child} type used by this
        layout manager.}
      @entry[create-layout-child]{Used to create a @class{gtk:layout-child}
        object for the layout properties.}
      @entry[root]{Called when the widget using the layout manager is attached
        to a @class{gtk:root} widget.}
      @entry[unroot]{Called when the widget using the layout manager is detached
        from a @class{gtk:root} widget.}
    @end{simple-table}
  @end{values}
  @begin{short}
    The class structure for the @class{gtk:layout-manager} class.
  @end{short}
  The main purpose for the Lisp API user is to use the size of the
  @symbol{gtk:layout-manager-class} structure and the documentation to implement
  virtual function tables for subclasses of the @class{gtk:layout-manager}
  class.
  @see-class{gtk:layout-manager}
  @see-class{gtk:layout-child}")

(export 'layout-manager-class)

;;; ----------------------------------------------------------------------------
;;; GtkLayoutManager
;;; ----------------------------------------------------------------------------

(gobject:define-gobject "GtkLayoutManager" layout-manager
  (:superclass g:object
   :export t
   :interfaces ()
   :type-initializer "gtk_layout_manager_get_type")
  nil)

#+liber-documentation
(setf (documentation 'layout-manager 'type)
 "@version{2026-12-26}
  @begin{short}
    Layout managers are delegate classes that handle the preferred size and the
    allocation of a container widget.
  @end{short}
  You typically subclass the @class{gtk:layout-manager} class if you want to
  implement a layout policy for the children of a widget, or if you want to
  determine the size of a widget depending on its contents.

  Each @class{gtk:widget} object can only have one @class{gtk:layout-manager}
  object associated to it at any given time. It is possible, though, to
  replace the layout manager object using the @fun{gtk:widget-layout-manager}
  function.

  @subheading{Layout properties}
  A layout manager can expose properties for controlling the layout of each
  child, by creating an object type derived from the @class{gtk:layout-child}
  class and installing the properties on it as normal @class{g:object}
  properties.

  Each @class{gtk:layout-child} object storing the layout properties for a
  specific child widget is created through the
  @fun{gtk:layout-manager-layout-child} function. A layout manager controls the
  creation of its @class{gtk:layout-child} objects by overriding the
  @code{create-layout-child} virtual method. The typical implementation should
  look like:
  @begin{pre}
(defun my-layout-manager-create-layout-child-impl (manager container child)
  (g:object-new \"MyLayoutChild\"
                :layout-manager manager
                :child-widget child))
  @end{pre}
  The @slot[gtk:layout-child]{layout-manager} and
  @slot[gtk:layout-child]{child-widget} properties on the newly created
  @class{gtk:layout-child} object are mandatory. The @class{gtk:layout-manager}
  object will cache the newly created @class{gtk:layout-child} object until the
  widget is removed from its parent, or the parent removes the layout manager.

  Each @class{gtk:layout-manager} object creating a @class{gtk:layout-child}
  object should use the @fun{gtk:layout-manager-layout-child} function every
  time it needs to query the layout properties. Each @class{gtk:layout-child}
  object should call the @fun{gtk:layout-manager-layout-changed} function
  every time a property is updated, in order to queue a new size measuring and
  allocation.
  @see-class{gtk:layout-child}")

;;; ----------------------------------------------------------------------------
;;; gtk_layout_manager_measure
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gtk_layout_manager_measure" %layout-manager-measure) :void
  (layout (g:object layout-manager))
  (widget (g:object widget))
  (orientation orientation)
  (size :int)
  (minimum (:pointer :int))
  (natural (:pointer :int))
  (minimum-baseline (:pointer :int))
  (natural-baseline (:pointer :int)))

(defun layout-manager-measure (layout widget orientation size)
 #+liber-documentation
 "@version{2026-12-26}
  @syntax{(gtk:layout-manager-measure layout widget orientation size) =>
    min, nat, min-baseline, nat-baseline}
  @argument[layout]{a @class{gtk:layout-manager} object}
  @argument[widget]{a @class{gtk:widget} object using @arg{layout}}
  @argument[orientation]{a @sym{gtk:orientation} value to measure}
  @argument[size]{an integer for the size for the opposite of @arg{orientation}}
  @argument[min]{an integer for the minimum size for the given size and
    orientation}
  @argument[nat]{an integer for the natural, or preferred size for the
    given size and orientation}
  @argument[min-baseline]{an integer for the baseline position for the minimum
    size}
  @argument[nat-baseline]{an integer for the baseline position for the natural
    size}
  @begin{short}
    Measures the size of the widget using @arg{layout}, for the given
    orientation and size.
  @end{short}
  For instance, if the orientation is @val[gtk:orientation]{:horizontal}, this
  is the height of the widget, if the orientation is
  @val[gtk:orientation]{:vertical}, this is the width of the widget, this allows
  to measure the height for the given width, and the width for the given height,
  use -1 if the size is not known. See the @class{gtk:widget} objects geometry
  management section for more details.
  @see-class{gtk:layout-manager}
  @see-class{gtk:widget}
  @see-symbol{gtk:orientation}"
  (cffi:with-foreign-objects ((minimum :int)
                              (natural :int)
                              (minimum-baseline :int)
                              (natural-baseline :int))
    (%layout-manager-measure layout
                             widget
                             orientation
                             size
                             minimum
                             natural
                             minimum-baseline
                             natural-baseline)
    (values (cffi:mem-ref minimum :int)
            (cffi:mem-ref natural :int)
            (cffi:mem-ref minimum-baseline :int)
            (cffi:mem-ref natural-baseline :int))))

(export 'layout-manager-measure)

;;; ----------------------------------------------------------------------------
;;; gtk_layout_manager_allocate
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gtk_layout_manager_allocate" layout-manager-allocate) :void
 #+liber-documentation
 "@version{2026-12-26}
  @argument[layout]{a @class{gtk:layout-manager} object}
  @argument[widget]{a @class{gtk:widget} object using @arg{layout}}
  @argument[width]{an integer for the new width of the widget}
  @argument[height]{an integer for the new height of the widget}
  @argument[baseline]{an integer for the baseline position of the widget,
    or -1}
  @begin{short}
    This function assigns the given @arg{width}, @arg{height}, and
    @arg{baseline} to a widget, and computes the position and sizes of the
    children of the widget using the layout management policy of @arg{layout}.
  @end{short}
  @see-class{gtk:layout-manager}
  @see-class{gtk:widget}"
  (layout (g:object layout-manager))
  (widget (g:object widget))
  (width :int)
  (height :int)
  (baseline :int))

(export 'layout-manager-allocate)

;;; ----------------------------------------------------------------------------
;;; gtk_layout_manager_get_request_mode
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gtk_layout_manager_get_request_mode"
               layout-manager-request-mode) size-request-mode
 #+liber-documentation
 "@version{2026-12-26}
  @argument[layout]{a @class{gtk:layout-manager} object}
  @return{The @sym{gtk:size-request-mode} value for @arg{layout}.}
  @begin{short}
    Retrieves the request mode of the layout manager.
  @end{short}
  @see-class{gtk:layout-manager}
  @see-symbol{gtk:size-request-mode}"
  (layout (g:object layout-manager)))

(export 'layout-manager-request-mode)

;;; ----------------------------------------------------------------------------
;;; gtk_layout_manager_get_widget
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gtk_layout_manager_get_widget" layout-manager-widget)
    (g:object widget)
 #+liber-documentation
 "@version{2026-12-26}
  @argument[layout]{a @class{gtk:layout-manager} object}
  @return{The @class{gtk:widget} object for @arg{layout}.}
  @begin{short}
    Retrieves the widget using the given layout manager.
  @end{short}
  @see-class{gtk:layout-manager}
  @see-class{gtk:widget}"
  (layout (g:object layout-manager)))

(export 'layout-manager-widget)

;;; ----------------------------------------------------------------------------
;;; gtk_layout_manager_get_layout_child
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gtk_layout_manager_get_layout_child"
               layout-manager-layout-child) (g:object layout-child)
 #+liber-documentation
 "@version{2026-12-26}
  @argument[layout]{a @class{gtk:layout-manager} object}
  @argument[child]{a @class{gtk:widget} child widget}
  @return{The @class{gtk:layout-child} object for @arg{layout}.}
  @begin{short}
    Retrieves a @class{gtk:layout-child} object for the
    @class{gtk:layout-manager} object, creating one if necessary.
  @end{short}
  The child widget must be a child of the widget using the layout manager. The
  @class{gtk:layout-child} object is owned by the @class{gtk:layout-manager}
  object, and is guaranteed to exist as long @arg{child} is a child of the
  @class{gtk:widget} object using the given layout manager.
  @see-class{gtk:layout-manager}
  @see-class{gtk:layout-child}
  @see-class{gtk:widget}"
  (layout (g:object layout-manager))
  (child (g:object widget)))

(export 'layout-manager-layout-child)

;;; ----------------------------------------------------------------------------
;;; gtk_layout_manager_layout_changed
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gtk_layout_manager_layout_changed"
               layout-manager-layout-changed) :void
 #+liber-documentation
 "@version{2026-12-26}
  @argument[layout]{a @class{gtk:layout-manager} object}
  @begin{short}
    Queues a resize on the @class{gtk:widget} object using @arg{layout}, if
    any.
  @end{short}
  This function should be called by subclasses of the @class{gtk:layout-manager}
  class in response to changes to their layout management policies.
  @see-class{gtk:layout-manager}
  @see-class{gtk:widget}"
  (layout (g:object layout-manager)))

(export 'layout-manager-layout-changed)

;;; --- End of file gtk4.layout-manager.lisp -----------------------------------
