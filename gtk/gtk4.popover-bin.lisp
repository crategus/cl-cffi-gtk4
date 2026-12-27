;;; ----------------------------------------------------------------------------
;;; gtk4.popover-bin.lisp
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
;;; GtkPopoverBin
;;;
;;;     A single child container with a popover.
;;;
;;; Types and Values
;;;
;;;     GtkPopoverBin
;;;
;;; Accessors
;;;
;;;     gtk_popover_bin_get_child
;;;     gtk_popover_bin_set_child
;;;     gtk_popover_bin_get_handle_input
;;;     gtk_popover_bin_set_handle_input
;;;     gtk_popover_bin_get_menu_model
;;;     gtk_popover_bin_set_menu_model
;;;     gtk_popover_bin_get_popover
;;;     gtk_popover_bin_set_popover
;;;
;;; Functions
;;;
;;;     gtk_popover_bin_new
;;;     gtk_popover_bin_popup
;;;     gtk_popover_bin_popdown
;;;
;;;
;;; Properties
;;;
;;;     child
;;;     handle-input
;;;     menu-model
;;;     popover
;;;
;;; Object Hierarchy
;;;
;;;     GObject
;;;     ╰── GInitiallyUnowned
;;;         ╰── GtkWidget
;;;             ╰── GtkPopoverBin
;;;
;;; Implemented Interfaces
;;;
;;;     GtkAccessible
;;;     GtkBuildable
;;;     GtkConstraintTarget
;;; ----------------------------------------------------------------------------

(in-package :gtk)

;;; ----------------------------------------------------------------------------
;;; GtkPopover
;;; ----------------------------------------------------------------------------

(gobject:define-gobject "GtkPopoverBin" popover-bin
  (:superclass widget
    :export t
    :interfaces ("GtkAccessible"
                 "GtkBuildable"
                 "GtkConstraintTarget")
    :type-initializer "gtk_popover_bin_get_type")
  ((child
    popover-bin-child
    "child" "GtkWidget" t t)
   (handle-input
    popover-bin-handle-input
    "handle-input" "gboolean" t t)
   (menu-model
    popover-bin-menu-model
    "menu-model" "GMenuModel" t t)
   (popover
    popover-bin-popover
    "popover" "GtkPopover" t t)))

#+liber-documentation
(setf (documentation 'popover-bin 'type)
 "@version{2026-12-25}
  @begin{short}
    The @class{gtk:popover-bin} widget is single child container with a popover.
  @end{short}
  You should use the @class{gtk:popover-bin} widget whenever you need to present
  a popover to the user.

  Since 4.22
  @begin[Actions]{dictionary}
    The @class{gtk:popover-bin} implementation defines the @code{menu.popup}
    action, which can be activated to present the popover to the user.
  @end{dictionary}
  @begin[CSS nodes]{dictionary}
    The @class{gtk:popover-bin} implementation has a single CSS node with the
    name @code{popoverbin}.
  @end{dictionary}
  @see-constructor{gtk:popover-bin-new}
  @see-slot{gtk:popover-bin-child}
  @see-slot{gtk:popover-bin-handle-input}
  @see-slot{gtk:popover-bin-menu-model}
  @see-slot{gtk:popover-bin-popover}
  @see-class{gtk:popover}")

;;; ----------------------------------------------------------------------------
;;; Property and Accessor Details
;;; ----------------------------------------------------------------------------

;;; --- gtk:popover-bin-child --------------------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "child" 'popover-bin) t)
 "The @code{child} property of type @class{gtk:widget} (Read / Write) @br{}
  The child widget of the popover bin.")

#+liber-documentation
(setf (liber:alias-for-function 'popover-bin-child)
      "Accessor"
      (documentation 'popover-bin-child 'function)
 "@version{2026-12-25}
  @syntax{(gtk:popover-bin-child object) => child}
  @syntax{(setf (gtk:popover-bin-child object) child)}
  @argument[object]{a @class{gtk:popover-bin} widget}
  @argument[child]{a @class{gtk:widget} child widget}
  @begin{short}
    The accessor for the @slot[gtk:popover-bin]{child} slot gets or sets
    the child widget of the popover bin.
  @end{short}

  Since 4.22
  @see-class{gtk:popover-bin}
  @see-class{gtk:widget}")

;;; --- gtk:popover-bin-handle-input -------------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "handle-input" 'popover-bin) t)
 "The @code{handle-input} property of type @code{:boolean} (Read / Write) @br{}
  Whether the popover bin will handle input to trigger the popup.")

#+liber-documentation
(setf (liber:alias-for-function 'popover-bin-handle-input)
      "Accessor"
      (documentation 'popover-bin-handle-input 'function)
 "@version{2026-12-25}
  @syntax{(gtk:popover-bin-handle-input object) => setting}
  @syntax{(setf (gtk:popover-bin-handle-input object) setting)}
  @argument[object]{a @class{gtk:popover-bin} widget}
  @argument[setting]{a boolean whether to handle input}
  @begin{short}
    The accessor for the @slot[gtk:popover-bin]{handle-input} slot enables or
    disables input handling.
  @end{short}
  If enabled, the popover bin will pop up the popover on right-click or long
  press, as expected for a context menu.

  Since 4.22
  @see-class{gtk:popover-bin}")

;;; --- gtk:popover-bin-menu-model ---------------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "menu-model" 'popover-bin) t)
 "The @code{menu-model} property of type @class{g:menu-model} (Read / Write)
  @br{}
  The menu model from which the popup will be created. See the
  @fun{gtk:popover-bin-menu-model} function for the interaction with the
  @slot[gtk:popover-bin]{popover} property.")

#+liber-documentation
(setf (liber:alias-for-function 'popover-bin-menu-model)
      "Accessor"
      (documentation 'popover-bin-menu-model 'function)
 "@version{2026-12-25}
  @syntax{(gtk:popover-bin-menu-model object) => model}
  @syntax{(setf (gtk:popover-bin-menu-model object) model)}
  @argument[object]{a @class{gtk:popover-bin} widget}
  @argument[model]{a @class{g:menu-model} object for the menu model}
  @begin{short}
    The accessor for the @slot[gtk:popover-bin]{menu-model} slot gets or sets
    the menu model used to create the popover that will be presented when
    calling the @fun{gtk:popover-bin-popup} function.
  @end{short}
  If @arg{model} is @code{nil}, the popover will be unset. The popover will be
  created from the menu model with the @fun{gtk:popover-menu-new-from-model}
  function. Actions will be connected as documented for this function. If the
  @slot[gtk:popover-bin]{popover} property is already set, it will be
  dissociated from the popover bin, and the property is set to @code{nil}.

  Since 4.22
  @see-class{gtk:popover-bin}
  @see-class{gtk:popover}
  @see-class{g:list-model}
  @see-function{gtk:popover-bin-popup}
  @see-function{gtk:popover-bin-popover}
  @see-function{gtk:popover-menu-new-from-model}")

;;; --- gtk:popover-bin-popover ------------------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "popover" 'popover-bin) t)
 "The @code{popover} property of type @class{gtk:popover} (Read / Write) @br{}
  The popover that will be popped up when calling the
  @fun{gtk:popover-bin-popup} function.")

#+liber-documentation
(setf (liber:alias-for-function 'popover-bin-popover)
      "Accessor"
      (documentation 'popover-bin-popover 'function)
 "@version{2026-12-25}
  @syntax{(gtk:popover-bin-popover object) => popover}
  @syntax{(setf (gtk:popover-bin-popover object) popover)}
  @argument[object]{a @class{gtk:popover-bin} widget}
  @argument[popover]{a @class{gtk:popover} widget}
  @begin{short}
    Gets or sets the @class{gtk:popover} widget that will be presented when
    calling the @fun{gtk:popover-bin-popup} function.
  @end{short}
  If @arg{popover} is @code{nil}, the popover will be unset. If the
  @slot[gtk:popover-bin]{menu-model} property is set before calling this
  function, then the menu model property will be unset.

  Since 4.22
  @see-class{gtk:popover-bin}
  @see-class{gtk:popover}
  @see-function{gtk:popover-bin-popup}
  @see-function{gtk:popover-bin-menu-model}")

;;; ----------------------------------------------------------------------------
;;; gtk_popover_bin_new
;;; ----------------------------------------------------------------------------

(declaim (inline popover-bin-new))

(defun popover-bin-new ()
 #+liber-documentation
 "@version{2026-12-25}
  @return{The newly created @class{gtk:popover-bin} widget.}
  @short{Creates a new popover bin widget.}

  Since 4.22
  @see-class{gtk:popover-bin}"
  (make-instance 'popover-bin))

(export 'popover-bin-new)

;;; ----------------------------------------------------------------------------
;;; gtk_popover_bin_popup
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gtk_popover_bin_popup" popover-bin-popup) :void
 #+liber-documentation
 "@version{#2026-12-25}
  @argument[popover]{a @class{gtk:popover-bin} widget}
  @begin{short}
    Presents the popover to the user.
  @end{short}
  Use the @fun{gtk:popover-bin-popover} or @fun{gtk:popover-bin-menu-model}
  function to define the popover.
  @see-class{gtk:popover-bin}
  @see-function{gtk:popover-bin-popover}
  @see-function{gtk:popover-bin-menu-model}"
  (popover (g:object popover-bin)))

(export 'popover-bin-popup)

;;; ----------------------------------------------------------------------------
;;; gtk_popover_bin_popdown
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gtk_popover_bin_popdown" popover-bin-popdown) :void
 #+liber-documentation
 "@version{#2026-12-25}
  @argument[popover]{a @class{gtk:popover-bin} widget}
  @begin{short}
    Hides the popover from the user.
  @end{short}
  @see-class{gtk:popover-bin}
  @see-function{gtk:popover-bin-popup}"
  (popover (g:object popover-bin)))

(export 'popover-bin-popdown)

;;; --- gtk4.popover-bin.lisp --------------------------------------------------
