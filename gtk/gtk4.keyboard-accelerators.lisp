;;; ----------------------------------------------------------------------------
;;; gtk4.keyboard-accelerators.lisp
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
;;; Keyboard Accelerators
;;;
;;;     Utilities for accelerators
;;;
;;; Functions
;;;
;;;     gtk_accelerator_valid
;;;     gtk_accelerator_parse
;;;     gtk_accelerator_name
;;;     gtk_accelerator_get_label
;;;     gtk_accelerator_get_default_mod_mask
;;;     gtk_accelerator_get_accessible_label               Since 4.22
;;;
;;;     gtk_accelerator_parse_with_keycode                 not implemented
;;;     gtk_accelerator_name_with_keycode                  not implemented
;;;     gtk_accelerator_get_label_with_keycode             not implemented
;;; ----------------------------------------------------------------------------

(in-package :gtk)

;;; ----------------------------------------------------------------------------
;;; gtk_accelerator_valid
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gtk_accelerator_valid" accelerator-valid) :boolean
 #+liber-documentation
 "@version{2025-07-19}
  @argument[keyval]{an unsigned integer for a GDK keyval}
  @argument[mask]{a @sym{gdk:modifier-type} value}
  @return{@em{True} if the accelerator is valid.}
  @begin{short}
    Determines whether a given @arg{keyval} and modifier mask constitute a
    valid keyboard accelerator.
  @end{short}
  For example, the @code{GDK_KEY_a} keyval plus @code{GDK_CONTROL_MASK} is
  valid - this is a @kbd{Ctrl+a} accelerator. But, you cannot, for instance,
  use the @code{GDK_KEY_Control_L} keyval as an accelerator.
  @see-symbol{gdk:modifier-type}"
  (keyval :uint)
  (mask gdk:modifier-type))

(export 'accelerator-valid)

;;; ----------------------------------------------------------------------------
;;; gtk_accelerator_parse
;;; ----------------------------------------------------------------------------

(defun accelerator-parse (accelerator)
 #+liber-documentation
 "@version{2025-07-19}
  @syntax{(gtk:accelerator-parse accelerator) => key, mask}
  @argument[accelerator]{a string representing an accelerator}
  @argument[key]{an unsigned integer for an accelerator keyval}
  @argument[mask]{a @sym{gdk:modifier-type} accelerator modifier mask,
    or @code{nil}}
  @begin{short}
    Parses a string representing an accelerator.
  @end{short}
  The format looks like @kbd{<Control>a} or @kbd{<Shift><Alt>F1} or
  @kbd{<Release>z}. The last one is for key release.

  The parser is fairly liberal and allows lower or upper case, and also
  abbreviations such as @kbd{<Ctl>} and @kbd{<Ctrl>}. Key names are parsed
  using the @fun{gdk:keyval-from-name} function. For character keys the name is
  not the symbol, but the lowercase name, for example, one would use
  @kbd{<Ctrl>minus} instead of @kbd{<Ctrl>-}.

  If the parse fails, the @arg{key} argument will be set to 0.
  @begin[Examples]{dictionary}
    @begin{pre}
(gtk:accelerator-parse \"<Control>a\")
=> 97
=> (:CONTROL-MASK)
(gtk:accelerator-parse \"<Shift><Alt>F1\")
=> 65470
=> (:SHIFT-MASK :ALT-MASK)
(gtk:accelerator-parse \"<Control>minus\")
=> 45
=> (:CONTROL-MASK)
(gtk:accelerator-parse \"not valid\")
=> 0
=> NIL
    @end{pre}
  @end{dictionary}
  @see-symbol{gdk:modifier-type}
  @see-function{gdk:keyval-from-name}"
  (cffi:with-foreign-objects ((key :uint) (mask 'gdk:modifier-type))
    (cffi:foreign-funcall "gtk_accelerator_parse"
                          :string accelerator
                          (:pointer :uint) key
                          (:pointer gdk:modifier-type) mask
                          :void)
    (values (cffi:mem-ref key :uint)
            (cffi:mem-ref mask 'gdk:modifier-type))))

(export 'accelerator-parse)

;;; ----------------------------------------------------------------------------
;;; gtk_accelerator_name
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gtk_accelerator_name" accelerator-name) :string
 #+liber-documentation
 "@version{2025-07-27}
  @argument[key]{an unsigned integer for the accelerator keyval}
  @argument[mask]{a @sym{gdk:modifier-type} value for the accelerator modifier
    mask}
  @return{The string for the accelerator name.}
  @begin{short}
    Converts an accelerator keyval and modifier mask into a string parseable by
    the @fun{gtk:accelerator-parse} function.
  @end{short}
  If you need to display accelerators in the user interface, see the
  @fun{gtk:accelerator-label} function.
  @begin[Examples]{dictionary}
    @begin{pre}
(gtk:accelerator-name 65470 '(:shift-mask :alt-mask))
=> \"<Shift><Alt>F1\"
    @end{pre}
  @end{dictionary}
  @see-symbol{gdk:modifier-type}
  @see-function{gtk:accelerator-parse}
  @see-function{gtk:accelerator-label}"
  (key :uint)
  (mask gdk:modifier-type))

(export 'accelerator-name)

;;; ----------------------------------------------------------------------------
;;; gtk_accelerator_get_label
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gtk_accelerator_get_label" accelerator-label) :string
 #+liber-documentation
 "@version{2025-07-27}
  @argument[key]{an unsigned integer for the accelerator keyval}
  @argument[mask]{a @sym{gdk:modifier-type} value for the accelerator modifier
    mask}
  @return{The string representing the accelerator.}
  @begin{short}
    Converts an accelerator keyval and modifier mask into a string which can be
    used to represent the accelerator to the user.
  @end{short}
  @begin[Examples]{dictionary}
    @begin{pre}
(gtk:accelerator-label 65470 '(:shift-mask :mod1-mask))
=> \"Shift+Alt+F1\"
    @end{pre}
  @end{dictionary}
  @see-symbol{gdk:modifier-type}
  @see-function{gtk:accelerator-parse}
  @see-function{gtk:accelerator-name}"
  (key :uint)
  (mask gdk:modifier-type))

(export 'accelerator-label)

;;; ----------------------------------------------------------------------------
;;; gtk_accelerator_get_default_mod_mask
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gtk_accelerator_get_default_mod_mask"
               accelerator-default-mod-mask) gdk:modifier-type
 #+liber-documentation
 "@version{2025-07-13}
  @return{The @sym{gdk:modifier-type} value for the accelerator modifier mask.}
  @begin{short}
    Gets the default modifier mask.
  @end{short}
  The modifier mask determines which modifiers are considered significant for
  keyboard accelerators. This includes all keyboard modifiers except for
  @val[gdk:modifier-type]{:lock-mask}.
  @see-symbol{gdk:modifier-type}")

(export 'accelerator-default-mod-mask)

;;; ----------------------------------------------------------------------------
;;; gtk_accelerator_get_accessible_label                    Since 4.22
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gtk_accelerator_get_accessible_label"
               accelerator-accessible-label) :string
 "@version{2026-11-20}
  @argument[key]{an unsigned integer for the accelerator modifier mask}
  @argument[mods]{a @symbol{gdk:modifer-type} value for the accelerator
    modifier mask}
  @return{The string representing the accelerator.}
  @begin{short}
    Generates an accessible description of an accelerator.
  @end{short}
  This function is similar to the @fun{gtk:accelerator-label} function but it
  is meant for accessibility layers labels rather than user-facing labels. The
  output of this function is fit for keyboard shortcuts that an author has
  implemented to activate or give focus to an element. For more information,
  see the @url[https://www.w3.org/TR/wai-aria/#aria-keyshortcuts]{WAI-ARIA}
  reference.

  Since 4.22
  @see-symbol{gdk:modifier-type}
  @see-function{gtk:accelerator-label}"
  (key :uint)
  (mods gdk:modifier-type))

(export 'accelerator-accessible-label)

;;; --- End of file gtk4.keyboard-accelerators.lisp ----------------------------
