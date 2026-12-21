;;; ----------------------------------------------------------------------------
;;; gtk4.check-button.lisp
;;;
;;; The documentation in this file is taken from the GTK 4 Reference Manual
;;; version 4.24 and modified to document the Lisp binding to the GTK library,
;;; see <http://www.gtk.org>. The API documentation for the Lisp binding is
;;; available at <http://www.crategus.com/books/cl-cffi-gtk4/>.
;;;
;;; Copyright (C) 2011 - 2026 Dieter Kaiser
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
;;; GtkCheckButton
;;;
;;;     Create widgets with a discrete toggle button
;;;
;;; Types and Values
;;;
;;;     GtkCheckButton
;;;
;;; Accessors
;;;
;;;     gtk_check_button_get_active
;;;     gtk_check_button_set_active
;;;     gtk_check_button_get_child                          Since 4.8
;;;     gtk_check_button_set_child                          Since 4.8
;;;     gtk_check_button_get_inconsistent
;;;     gtk_check_button_set_inconsistent
;;;     gtk_check_button_get_label
;;;     gtk_check_button_set_label
;;;     gtk_check_button_get_use_underline
;;;     gtk_check_button_set_use_underline
;;;
;;; Functions
;;;
;;;     gtk_check_button_new
;;;     gtk_check_button_new_with_label
;;;     gtk_check_button_new_with_mnemonic
;;;     gtk_check_button_set_group
;;;
;;; Properties
;;;
;;;     active
;;;     child                                               Since 4.8
;;;     group
;;;     inconsistent
;;;     label
;;;     use-underline
;;;
;;; Signals
;;;
;;;     activate                                            Since 4.2
;;;     toggled
;;;
;;; Hierarchy
;;;
;;;     GObject
;;;     ╰── GInitiallyUnowned
;;;         ╰── GtkWidget
;;;             ╰── GtkCheckButton
;;;
;;; Implemented Interfaces
;;;
;;;     GtkAccessible
;;;     GtkBuildable
;;;     GtkConstraintTarget
;;;     GtkActionable
;;; ----------------------------------------------------------------------------

(in-package :gtk)

;;; ----------------------------------------------------------------------------
;;; GtkCheckButton
;;; ----------------------------------------------------------------------------

(gobject:define-gobject "GtkCheckButton" check-button
  (:superclass widget
   :export t
   :interfaces ("GtkAccessible"
                "GtkActionable"
                "GtkBuildable"
                "GtkConstraintTarget")
   :type-initializer "gtk_check_button_get_type")
  ((active
    check-button-active
    "active" "gboolean" t t)
   #+gtk-4-8
   (child
   check-button-child
   "child" "GtkWidget" t t)
   (group
    check-button-group
    "group" "GtkCheckButton" nil t)
   (inconsistent
    check-button-inconsistent
    "inconsistent" "gboolean" t t)
   (label
    check-button-label
    "label" "gchararray" t t)
   (use-underline
    check-button-use-underline
    "use-underline" "gboolean" t t)))

#+liber-documentation
(setf (documentation 'check-button 'type)
 "@version{2026-12-19}
  @begin{short}
    The @class{gtk:check-button} widget places a label next to an indicator.
  @end{short}

  @image[check-button]{Figure: GtkCheckButton}

  The @class{gtk:check-button} widget is created by calling either the
  @fun{gtk:check-button-new} or @fun{gtk:check-button-new-with-label} functions.
  The state of a check button can be set specifically using the
  @fun{gtk:check-button-active} function.

  @subheading{Inconsistent state}
  In addition to \"on\" and \"off\", check buttons can be an \"in between\"
  state that is neither on nor off. This can be used, for example, when the
  user has selected a range of items, such as some text or spreadsheet cells,
  that are affected by a check button, and the current values in that range are
  inconsistent. To set a check button to inconsistent state, use the
  @fun{gtk:check-button-inconsistent} function.

  @subheading{Grouping}
  Check buttons can be grouped together, to form mutually exclusive groups.
  Only one of the buttons can be toggled at a time, and toggling another one
  will switch the currently toggled one off. Grouped check buttons use a
  different indicator, and are commonly referred to as radio buttons. To add a
  @class{gtk:check-button} widget to a group, use the
  @fun{gtk:check-button-group} function.
  @begin[Shortcuts and Gestures]{dictionary}
    The @class{gtk:check-button} implementation supports the following keyboard
    shortcuts:
    @begin{itemize}
      @item{@kbd{␣} or @kbd{Enter} activates the button.}
    @end{itemize}
  @end{dictionary}
  @begin[CSS nodes]{dictionary}
    @begin{pre}
checkbutton[.text-button]
├── check
╰── [label]
    @end{pre}
    The @class{gtk:check-button} implementation has a main node with name
    @code{checkbutton}. If the @code{label} property is set, it contains a
    label child. The indicator node is named @code{check} when no group is set,
    and @code{radio} if the check button is grouped together with other check
    buttons.
  @end{dictionary}
  @begin[Accessibility]{dictionary}
    The @class{gtk:check-button} implementation uses the
    @val[gtk:accessible-role]{:checkbox} role.
  @end{dictionary}
  @begin[Examples]{dictionary}
    This example shows check and radio buttons.
    @begin{pre}
(defun do-check-button (&optional application)
  (let* ((grid (make-instance 'gtk:grid
                              :column-spacing 24
                              :row-spacing 12
                              :halign :center
                              :margin-top 12
                              :margin-bottom 12
                              :margin-start 12
                              :margin-end 12))
         (window (make-instance 'gtk:window
                                :title \"Check Buttons\"
                                :child grid
                                :application application
                                :resizable nil))
         (group nil) (button nil))
    ;; Create three radio buttons and put the buttons into the grid
    (setf button (gtk:check-button-new-with-label \"Radio 1\"))
    (setf group button)
    (gtk:grid-attach grid button 0 0 1 1)
    ;; Create and add the second radio button to the group
    (setf button (gtk:check-button-new-with-label \"Radio 2\"))
    (setf (gtk:check-button-group button) group)
    (gtk:grid-attach grid button 0 1 1 1)
    ;; Make second radio button active
    (setf (gtk:check-button-active button) t)
    ;; Create and add the third radio button to the group
    (setf button (gtk:check-button-new-with-label \"Radio 3\"))
    (setf (gtk:check-button-group button) group)
    (gtk:grid-attach grid button 0 2 1 1)
    ;; Create three check buttons and put the buttons into the grid
    (gtk:grid-attach grid
                     (gtk:check-button-new-with-mnemonic \"Check _1\")
                     1 0 1 1)
    (gtk:grid-attach grid
                     (gtk:check-button-new-with-mnemonic \"Check _2\")
                       1 1 1 1)
    (gtk:grid-attach grid
                     (gtk:check-button-new-with-mnemonic \"Check _3\")
                     1 2 1 1)
    ;; Make first check button active
    (setf (gtk:check-button-active (gtk:grid-child-at grid 1 0)) t)
    ;; Present window
    (gtk:window-present window)))
    @end{pre}
  @end{dictionary}
  @begin[Signal Details]{dictionary}
    @begin[check-button::activated]{signal}
      @begin{pre}
lambda (checkbutton)    :action
      @end{pre}
      @begin[code]{simple-table}
        @entry[checkbutton]{The @class{gtk:check-button} widget that received
          the signal.}
      @end{simple-table}
      Emitted when the check button is activated. The signal is an action signal
      and emitting it causes the button to animate press then release.
      Applications should never connect to this signal, but use the
      @sig[gtk:check-button]{toggled} signal. Since 4.2
    @end{signal}
    @begin[check-button::toggled]{signal}
      @begin{pre}
lambda (checkbutton)    :run-first
      @end{pre}
      @begin[code]{simple-table}
        @entry[checkbutton]{The @class{gtk:check-button} widget that received
          the signal.}
      @end{simple-table}
      Emitted when the @slot[gtk:check-button]{active} property of the check
      button changes.
    @end{signal}
  @end{dictionary}
  @see-constructor{gtk:check-button-new}
  @see-constructor{gtk:check-button-new-with-label}
  @see-constructor{gtk:check-button-new-with-mnemonic}
  @see-slot{gtk:check-button-active}
  @see-slot{gtk:check-button-child}
  @see-slot{gtk:check-button-group}
  @see-slot{gtk:check-button-inconsistent}
  @see-slot{gtk:check-button-label}
  @see-slot{gtk:check-button-use-underline}
  @see-class{gtk:button}
  @see-class{gtk:toggle-button}")

;;; ----------------------------------------------------------------------------
;;; Property and Accessor Details
;;; ----------------------------------------------------------------------------

;;; --- gtk:check-button-active ------------------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "active" 'check-button) t)
 "The @code{active} property of type @code{:boolean} (Read / Write) @br{}
  Whether the check button should be pressed in. @br{}
  Default value: @em{false}")

#+liber-documentation
(setf (liber:alias-for-function 'check-button-active)
      "Accessor"
      (documentation 'check-button-active 'function)
 "@version{2026-12-19}
  @syntax{(gtk:check-button-active object) => active}
  @syntax{(setf (gtk:check-button-active object) active)}
  @argument[object]{a @class{gtk:check-button} widget}
  @argument[active]{a boolean whether the check button should be pressed in}
  @begin{short}
    The accessor for the @slot[gtk:check-button]{active} slot gets or sets
    whether the check button should be pressed in.
  @end{short}
  Setting the @slot[gtk:check-button]{active} property to @em{true} will add
  the @val[gtk:state-flags]{:checked} state to both the check button and the
  indicator CSS node.
  @see-class{gtk:check-button}")

;;; --- gtk:check-button-child -------------------------------------------------

#+(and gtk-4-8 liber-documentation)
(setf (documentation (liber:slot-documentation "child" 'check-button) t)
 "The @code{child} property of type @class{gtk:widget} (Read / Write) @br{}
  The child widget. Since 4.8")

#+(and gtk-4-8 liber-documentation)
(setf (liber:alias-for-function 'check-button-child)
      "Accessor"
      (documentation 'check-button-child 'function)
 "@version{2026-12-19}
  @syntax{(gtk:check-button-child object) => child}
  @syntax{(setf (gtk:check-button-child object) child)}
  @argument[object]{a @class{gtk:check-button} widget}
  @argument[child]{a @class{gtk:widget} child widget}
  @begin{short}
    The accessor for the @slot[gtk:check-button]{child} slot gets or sets the
    child widget of the check button.
  @end{short}
  Returns @code{nil} if the @slot[gtk:check-button]{label} property is set.

  Note that by using this API, you take full responsibility for setting up the
  proper accessibility label and description information for the check button.
  Most likely, you will either set the accessibility label or description for
  the check button explicitly, or you will set a labelled-by or described-by
  relations from the child widget to the check button.

  Since 4.8
  @see-class{gtk:check-button}
  @see-function{gtk:check-button-label}")

;;; --- gtk:check-button-group -------------------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "group" 'check-button) t)
 "The @code{group} property of type @class{gtk:check-button} (Write) @br{}
  The check button whose group this widget belongs to.")

#+liber-documentation
(setf (liber:alias-for-function 'check-button-group)
      "Accessor"
      (documentation 'check-button-group 'function)
 "@version{2026-12-19}
  @syntax{(setf (gtk:check-button-group object) group)}
  @argument[object]{a @class{gtk:check-button} widget}
  @argument[group]{a @class{gtk:check-button} widget}
  @begin{short}
    The accessor for the @slot[gtk:check-button]{group} slot adds the check
    button to the group of @arg{group}.
  @end{short}
  In a group of multiple check buttons, only one button can be active at a time.
  Setting the group of a check button also changes the CSS name of the indicator
  widget's CSS node to @code{radio}. The behavior of a check button in a group
  is also commonly known as a \"radio button\".

  Note that the same effect can be achieved via the @class{gtk:actionable} API,
  by using the same action with parameter type and @code{\"s\"} state type for
  all buttons in the group, and giving each button its own target value.
  @see-class{gtk:check-button}
  @see-function{gtk:actionable}")

;;; --- gtk:check-button-inconsistent ------------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "inconsistent" 'check-button) t)
 "The @code{inconsistent} property of type @code{:boolean} (Read / Write) @br{}
  Whether the check button is in an \"in between\" state. @br{}
  Default value: @em{false}")

#+liber-documentation
(setf (liber:alias-for-function 'check-button-inconsistent)
      "Accessor"
      (documentation 'check-button-inconsistent 'function)
 "@version{2026-12-19}
  @syntax{(gtk:check-button-inconsistent object) => inconsistent}
  @syntax{(setf (gtk:check-button-inconsistent object) inconsistent)}
  @argument[object]{a @class{gtk:check-button} widget}
  @argument[inconsistent]{a boolean whether the check button is in an \"in
    between\" state}
  @begin{short}
    The accessor for the @slot[gtk:check-button]{inconsistent} slot gets or
    sets whether the check button is in an \"in between\" state.
  @end{short}
  If the user has selected a range of elements, such as some text or
  spreadsheet cells, that are affected by a check button, and the current
  values in that range are inconsistent, you may want to display the toggle in
  an \"in between\" state. Normally you would turn off the inconsistent state
  again if the user checks the check button. This has to be done manually,
  the @slot[gtk:check-button]{inconsistent} property only affects visual
  appearance, not the semantics of the button.
  @see-class{gtk:check-button}")

;;; --- gtk:check-button-label -------------------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "label" 'check-button) t)
 "The @code{label} property of type @code{:string} (Read / Write) @br{}
  The text of the label widget inside the button, if the button contains a
  label widget. @br{}
  Default value: @code{nil}")

#+liber-documentation
(setf (liber:alias-for-function 'check-button-label)
      "Accessor"
      (documentation 'check-button-label 'function)
 "@version{2026-12-19}
  @syntax{(gtk:check-button-label object) => label}
  @syntax{(setf (gtk:check-button-label object) label)}
  @argument[object]{a @class{gtk:check-button} widget}
  @argument[label]{a string for the text of the label widget inside the button}
  @begin{short}
    The accessor for the @slot[gtk:check-button]{label} slot gets or sets the
    text of the label widget inside the button.
  @end{short}
  Returns @code{nil} if the @slot[gtk:check-button]{child} property is set.
  If the @slot[gtk:check-button]{use-underline} property is @em{true}, an
  underscore in @arg{label} is interpreted as mnemonic indicator, see the
  @fun{gtk:check-button-use-underline} function for details on this behavior.
  @see-class{gtk:check-button}
  @see-function{gtk:check-button-use-underline}")

;;; --- gtk:check-button-use-underline -----------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "use-underline" 'check-button) t)
 "The @code{use-underline} property of type @code{:boolean} (Read / Write) @br{}
  If set, an underline in the text indicates the next character should be used
  for the mnemonic accelerator key. @br{}
  Default value: @em{false}")

#+liber-documentation
(setf (liber:alias-for-function 'check-button-use-underline)
      "Accessor"
      (documentation 'check-button-use-underline 'function)
 "@version{2026-12-19}
  @syntax{(gtk:check-button-use-underline object) => setting}
  @syntax{(setf (gtk:check-button-use-underline object) setting)}
  @argument[object]{a @class{gtk:check-button} widget}
  @argument[setting]{a boolean whether an underline in the text indicates the
    next character should be used for the mnemonic accelerator key}
  @begin{short}
    The accessor for the @slot[gtk:check-button]{use-underline} slot gets or
    sets whether underlines in the label indicate mnemonics.
  @end{short}
  If the setting is @em{true}, an underscore character indicates a mnemonic
  accelerator key. This behavior is similar to the
  @slot[gtk:label]{use-underline} property of the @class{gtk:label} widget.
  @see-class{gtk:check-button}
  @see-function{gtk:label-use-underline}")

;;; ----------------------------------------------------------------------------
;;; gtk_check_button_new
;;; ----------------------------------------------------------------------------

(declaim (inline check-button-new))

(defun check-button-new ()
 #+liber-documentation
 "@version{2026-12-19}
  @return{The new @class{gtk:check-button} widget.}
  @short{Creates a new check button.}
  @see-class{gtk:check-button}
  @see-function{gtk:check-button-new-with-label}
  @see-function{gtk:check-button-new-with-mnemonic}"
  (make-instance 'check-button))

(export 'check-button-new)

;;; ----------------------------------------------------------------------------
;;; gtk_check_button_new_with_label
;;; ----------------------------------------------------------------------------

(declaim (inline check-button-new-with-label))

(defun check-button-new-with-label (label)
 #+liber-documentation
 "@version{2026-12-19}
  @argument[label]{a string for the text for the check button}
  @return{The new @class{gtk:check-button} widget.}
  @begin{short}
    Creates a new check button with a @class{gtk:label} widget to the right
    of it.
  @end{short}
  Signals an error if @arg{label} is not a string.
  @see-class{gtk:check-button}
  @see-class{gtk:label}
  @see-function{gtk:check-button-new}
  @see-function{gtk:check-button-new-with-mnemonic}"
  (make-instance 'check-button
                 :label label))

(export 'check-button-new-with-label)

;;; ----------------------------------------------------------------------------
;;; gtk_check_button_new_with_mnemonic
;;; ----------------------------------------------------------------------------

(declaim (inline check-button-new-with-mnemonic))

(defun check-button-new-with-mnemonic (label)
#+liber-documentation
 "@version{2026-12-19}
  @argument[label]{a string for the text of the button, with an underscore in
    front of the mnemonic character}
  @return{The new @class{gtk:check-button} widget.}
  @begin{short}
    Creates a new check button widget with a @class{gtk:label} widget to the
    right of it.
  @end{short}
  The label will be created using the @fun{gtk:label-new-with-mnemonic}
  function, so underscores in label indicate the mnemonic for the check button.
  Signals an error if @arg{label} is not a string.
  @see-class{gtk:check-button}
  @see-function{gtk:check-button-new}
  @see-function{gtk:check-button-new-with-label}
  @see-function{gtk:label-new-with-mnemonic}"
  (make-instance 'check-button
                 :label label
                 :use-underline t))

(export 'check-button-new-with-mnemonic)

;;; --- End of file gtk4.check-button.lisp -------------------------------------
