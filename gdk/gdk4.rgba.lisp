;;; ----------------------------------------------------------------------------
;;; gdk4.rgba.lisp
;;;
;;; The documentation in this file is taken from the GDK 4 Reference Manual
;;; version 4.22 and modified to document the Lisp binding to the GDK library,
;;; see <http://www.gtk.org>. The API documentation for the Lisp binding is
;;; available at <http://www.crategus.com/books/cl-cffi-gtk4/>.
;;;
;;; Copyright (C) 2012 - 2026 Dieter Kaiser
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
;;; RGBA Colors
;;;
;;;     RGBA colors
;;;
;;; Types and Values
;;;
;;;     GdkRGBA
;;;
;;; Functions
;;;
;;;     gdk_rgba_copy
;;;     gdk_rgba_free                                       not implemented
;;;     gdk_rgba_is_clear
;;;     gdk_rgba_is_opaque
;;;     gdk_rgba_parse
;;;     gdk_rgba_hash
;;;     gdk_rgba_equal
;;;     gdk_rgba_to_string
;;;     gdk_rgba_print                                      Since 4.22
;;;
;;; Object Hierarchy
;;;
;;;     GBoxed
;;;     ╰── GdkRGBA
;;; ----------------------------------------------------------------------------

(in-package :gdk)

;;; ----------------------------------------------------------------------------
;;; GdkRGBA
;;; ----------------------------------------------------------------------------

(glib:define-gboxed-cstruct rgba "GdkRGBA"
  (:export t
   :type-initializer "gdk_rgba_get_type")
  (red :float :initform 0.0)
  (green :float :initform 0.0)
  (blue :float :initform 0.0)
  (alpha :float :initform 0.0))

#+liber-documentation
(setf (liber:alias-for-class 'rgba)
      "GBoxed"
      (documentation 'rgba 'type)
 "@version{2026-08-01}
  @begin{declaration}
(glib:define-gboxed-cstruct rgba \"GdkRGBA\"
  (:export t
   :type-initializer \"gdk_rgba_get_type\")
  (red :float :initform 0.0)
  (green :float :initform 0.0)
  (blue :float :initform 0.0)
  (alpha :float :initform 0.0))
  @end{declaration}
  @begin{values}
    @begin[code]{simple-table}
      @entry[red]{The intensity of the red channel from 0.0 to 1.0 inclusive.}
      @entry[green]{The intensity of the green channel from 0.0 to 1.0
        inclusive.}
      @entry[blue]{The intensity of the blue channel from 0.0 to 1.0 inclusive.}
      @entry[alpha]{The opacity of the color from 0.0 for completely translucent
        to 1.0 for opaque.}
    @end{simple-table}
  @end{values}
  @begin{short}
    The @struct{gdk:rgba} structure is used to represent a (possibly
    translucent) color, in a way that is compatible with Cairo's notion of
    color.
  @end{short}
  All values are in the range from 0.0 to 1.0 inclusive. So the color
  @begin{pre}
(gdk:rgba-new :red 0.0 :green 0.0 :blue 0.0 :alpha 0.0)
  @end{pre}
  represents transparent black and
  @begin{pre}
(gdk:rgba-new :red 1.0 :green 1.0 :blue 1.0 :alpha 1.0)
  @end{pre}
  is opaque white. Other values will be clamped to this range when drawing.
  @see-constructor{gdk:rgba-new}
  @see-constructor{gdk:rgba-copy}
  @see-constructor{gdk:rgba-parse}
  @see-slot{gdk:rgba-red}
  @see-slot{gdk:rgba-green}
  @see-slot{gdk:rgba-blue}
  @see-slot{gdk:rgba-alpha}")

;;; ----------------------------------------------------------------------------
;;; Accessors
;;; ----------------------------------------------------------------------------

#+liber-documentation
(setf (liber:alias-for-function 'rgba-red)
      "Accessor"
      (documentation 'rgba-red 'function)
 "@version{2026-08-01}
  @syntax{(gdk:rgba-red instance) => red}
  @syntax{(setf (gdk:rgba-red instance) red)}
  @argument[instance]{a @struct{gdk:rgba} instance}
  @argument[red]{a number coerced to a single float for the intensity of the
    red channel from 0.0 to 1.0}
  @begin{short}
    The accessor for the @code{red} slot gets the red color.
  @end{short}
  @see-struct{gdk:rgba}")

#+liber-documentation
(setf (liber:alias-for-function 'rgba-green)
      "Accessor"
      (documentation 'rgba-green 'function)
 "@version{2026-08-01}
  @syntax{(gdk:rgba-green instance) => green}
  @syntax{(setf (gdk:rgba-green instance) green)}
  @argument[instance]{a @struct{gdk:rgba} instance}
  @argument[green]{a number coerced to a single float for the intensity of the
    green channel from 0.0 to 1.0}
  @begin{short}
    The accessor for the @code{green} slot gets the green color.
  @end{short}
  @see-struct{gdk:rgba}")

#+liber-documentation
(setf (liber:alias-for-function 'rgba-blue)
      "Accessor"
      (documentation 'rgba-blue 'function)
 "@version{2026-08-01}
  @syntax{(gdk:rgba-blue instance) => blue}
  @syntax{(setf (gdk:rgba-blue instance) blue)}
  @argument[instance]{a @struct{gdk:rgba} instance}
  @argument[blue]{a number coerced to a single float for the intensity of the
    blue channel from 0.0 to 1.0}
  @begin{short}
    The accessor for the @code{blue} slot gets the blue color.
  @end{short}
  @see-struct{gdk:rgba}")

#+liber-documentation
(setf (liber:alias-for-function 'rgba-alpha)
      "Accessor"
      (documentation 'rgba-alpha 'function)
 "@version{2026-08-01}
  @syntax{(gdk:rgba-alpha instance) => alpha}
  @syntax{(setf (gdk:rgba-alpha instance) alpha)}
  @argument[instance]{a @struct{gdk:rgba} instance}
  @argument[alpha]{a number coerced to a single float for the opacity
    of the color from 0.0 for completely translucent to 1.0 for opaque}
  @begin{short}
    The accessor for the @code{alpha} slot gets the opacity.
  @end{short}
  @see-struct{gdk:rgba}")

;;; ----------------------------------------------------------------------------
;;; gdk_rgba_new
;;; ----------------------------------------------------------------------------

(defun rgba-new (&key (red 0.0) (green 0.0) (blue 0.0) (alpha 0.0))
 "@version{2026-08-01}
  @argument[red]{a number for the intensity of the red channel from
    0.0 to 1.0 inclusive}
  @argument[green]{a number for the intensity of the green channel from
    0.0 to 1.0 inclusive}
  @argument[blue]{a number for the intensity of the blue channel from
    0.0 to 1.0 inclusive}
  @argument[alpha]{a number for the opacity of the color from 0.0 for
    completely translucent to 1.0 for opaque}
  @return{The newly created @struct{gdk:rgba} instance.}
  @begin{short}
    Creates a @struct{gdk:rgba} instance.
  @end{short}
  @begin[Notes]{dictionary}
    All numbers are coerced to a single float before being passed to the
    foreign C function.
  @end{dictionary}
  @see-struct{gdk:rgba}
  @see-function{gdk:rgba-copy}"
  (make-rgba :red (coerce red 'single-float)
             :green (coerce green 'single-float)
             :blue (coerce blue 'single-float)
             :alpha (coerce alpha 'single-float)))

(export 'rgba-new)

;;; ----------------------------------------------------------------------------
;;; gdk_rgba_copy
;;; ----------------------------------------------------------------------------

(defun rgba-copy (rgba)
 #+liber-documentation
 "@version{2026-08-01}
  @argument[rgba]{a @struct{gdk:rgba} instance}
  @begin{return}
    The newly allocated @struct{gdk:rgba} instance, with the same contents
    as @arg{rgba}.
  @end{return}
  @short{Makes a copy of a @struct{gdk:rgba} instance.}
  @see-struct{gdk:rgba}
  @see-function{gdk:rgba-new}"
  (copy-rgba rgba))

(export 'rgba-copy)

;;; ----------------------------------------------------------------------------
;;; gdk_rgba_free                                           not needed
;;; ----------------------------------------------------------------------------

;;; ----------------------------------------------------------------------------
;;; gdk_rgba_is_clear
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gdk_rgba_is_clear" rgba-is-clear) :boolean
 #+liber-documentation
 "@version{2026-08-01}
  @argument[rgba]{a @struct{gdk:rgba} instance}
  @return{@em{True} if the RGBA color is clear.}
  @begin{short}
    Checks if a RGBA color is transparent.
  @end{short}
    That is, drawing with the color would not produce any change.
  @see-struct{gdk:rgba}"
  (rgba (g:boxed rgba)))

(export 'rgba-is-clear)

;;; ----------------------------------------------------------------------------
;;; gdk_rgba_is_opaque
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gdk_rgba_is_opaque" rgba-is-opaque) :boolean
 #+liber-documentation
 "@version{2026-08-01}
  @argument[rgba]{a @struct{gdk:rgba} instance}
  @return{@em{True} if the RGBA color is opaque.}
  @begin{short}
    Checks if a RGBA color is transparent.
  @end{short}
  That is, drawing with the color will not retain any results from previous
  contents.
  @see-struct{gdk:rgba}"
  (rgba (g:boxed rgba)))

(export 'rgba-is-opaque)

;;; ----------------------------------------------------------------------------
;;; gdk_rgba_parse
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gdk_rgba_parse" %rgba-parse) :boolean
  (rgba (g:boxed rgba :return))
  (str :string))

(defun rgba-parse (str)
 #+liber-documentation
 "@version{2026-08-01}
  @argument[str]{a string specifying the color}
  @begin{return}
    The newly created @struct{gdk:rgba} instance with the filled in values,
    or @code{nil}.
  @end{return}
  @begin{short}
    Parses a textual representation of a color, and returns a RGBA instance
    filling in the @code{red}, @code{green}, @code{blue} and @code{alpha}
    fields.
  @end{short}
  If the given textual representation is not recognized, @code{nil} is returned.
  The string can be either one of:
  @begin{itemize}
    @item{A standard name taken from the CSS specification.}
    @item{A hexadecimal value in the form @code{#rgb}, @code{#rrggbb},
      @code{#rrrgggbbb} or @code{#rrrrggggbbbb}.}
    @item{A hexadecimal value in the form @code{#rgba}, @code{#rrggbbaa}, or
      @code{#rrrrggggbbbbaaaa}.}
    @item{A RGB color in the form @code{rgb(r,g,b)}. In this case the color
      will have full opacity.}
    @item{A RGBA color in the form @code{rgba(r,g,b,a)}.}
    @item{A HSL color in the form @code{hsl(h,s,l}.}
    @item{A HSL color in the form @code{hsl(h,s,l,a}.}
  @end{itemize}
  Where @code{r}, @code{g}, @code{b} and @code{a} are respectively the red,
  green, blue and alpha color values. In the last two cases, @code{r}, @code{g}
  and @code{b} are either integers in the range 0 to 255 or precentage values
  in the range 0% to 100%, and @code{a} is a floating point value in the range
  0.0 to 1.0. The range for @code{h} is 0 to 360, and @code{s}, @code{l} can be
  either numbers in the range 0 to 100 or percentages.
  @begin[Examples]{dictionary}
    @begin{pre}
(gdk:rgba-parse \"LightGreen\")
=> #S(GDK-RGBA :RED 0.5647059
               :GREEN 0.93333334
               :BLUE 0.5647059
               :ALPHA 1.0)
(gdk:rgba-parse \"#90ee90\")
=> #S(GDK-RGBA :RED 0.5647059
               :GREEN 0.93333334
               :BLUE 0.5647059
               :ALPHA 1.0)
(gdk:rgba-parse \"unknown\") => NIL
    @end{pre}
  @end{dictionary}
  @see-struct{gdk:rgba}
  @see-function{gdk:rgba-to-string}"
  (let ((rgba (make-rgba)))
    (when (%rgba-parse rgba str)
      rgba)))

(export 'rgba-parse)

;;; ----------------------------------------------------------------------------
;;; gdk_rgba_hash
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gdk_rgba_hash" rgba-hash) :uint
 #+liber-documentation
 "@version{2026-08-01}
  @argument[color]{a @struct{gdk:rgba} instance}
  @return{The unsigned integer for the hash value for @arg{color}.}
  @begin{short}
    A hash function suitable for using for a hash table that stores
    RGBA colors.
  @end{short}
  @see-struct{gdk:rgba}"
  (color (g:boxed rgba)))

(export 'rgba-hash)

;;; ----------------------------------------------------------------------------
;;; gdk_rgba_equal
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gdk_rgba_equal" rgba-equal) :boolean
 #+liber-documentation
 "@version{2026-08-01}
  @argument[color1]{a @struct{gdk:rgba} instance}
  @argument[color2]{another @struct{gdk:rgba} instance}
  @return{@em{True} if the two colors compare equal.}
  @short{Compares two RGBA colors.}
  @see-struct{gdk:rgba}"
  (color1 (g:boxed rgba))
  (color2 (g:boxed rgba)))

(export 'rgba-equal)

;;; ----------------------------------------------------------------------------
;;; gdk_rgba_to_string
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gdk_rgba_to_string" %rgba-to-string) :string
  (color (g:boxed rgba)))

(defun rgba-to-string (color)
 #+liber-documentation
 "@version{2026-10-17}
  @argument[color]{a @struct{gdk:rgba} instance}
  @return{The string for the textual specification of @arg{color}, or @code{nil}
    if @arg{color} is @code{nil}.}
  @begin{short}
    Returns a textual specification of @arg{color} in the form @code{rgb(r,g,b)}
    or @code{rgba(r,g,b,a)}, where @code{r}, @code{g}, @code{b} and @code{a}
    represent the red, green, blue and alpha values respectively.
  @end{short}
  @code{r}, @code{g}, and @code{b} are represented as integers in the range 0
  to 255, and @code{a} is represented as a floating point value in the range
  0.0 to 1.0.

  These string forms are supported by the CSS3 colors module, and can be parsed
  by the @fun{gdk:rgba-parse} function.

  Note that this string representation may loose some precision, since @code{r},
  @code{g} and @code{b} are represented as 8-bit integers. If this is a concern,
  you should use a different representation.
  @begin[Examples]{dictionary}
    @begin{pre}
(gdk:rgba-to-string (gdk:rgba-new :red 1.0))
=> \"rgba(255,0,0,0)\"
(gdk:rgba-parse *)
=> #S(GDK-RGBA :RED 1.0 :GREEN 0.0 :BLUE 0.0 :ALPHA 0.0)
    @end{pre}
  @end{dictionary}
  @see-struct{gdk:rgba}
  @see-function{gdk:rgba-parse}"
  (when color
    (%rgba-to-string color)))

(export 'rgba-to-string)

;;; ----------------------------------------------------------------------------
;;; gdk_rgba_print                                          Since 4.22
;;; ----------------------------------------------------------------------------

;; not needed, we have gdk:rgba-to-string

;;; --- End of file gdk4.rgba.lisp ---------------------------------------------
