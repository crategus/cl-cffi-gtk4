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
;;;     GtkSvg
;;;     GtkSvgFeatures
;;;
;;; Accessors
;;;
;;;     gtk_svg_get_features
;;;     gtk_svg_set_features
;;;     gtk_svg_get_overflow
;;;     gtk_svg_set_overflow
;;;     gtk_svg_get_state
;;;     gtk_svg_set_state
;;;     gtk_svg_get_stylesheet
;;;     gtk_svg_set_stylesheet
;;;     gtk_svg_get_weight
;;;     gtk_svg_set_weight
;;;
;;; Functions
;;;
;;;     gtk_svg_new
;;;     gtk_svg_new_from_bytes
;;;     gtk_svg_new_from_resource
;;;
;;;     gtk_svg_get_state_names
;;;     gtk_svg_load_from_bytes
;;;     gtk_svg_load_from_resource
;;;     gtk_svg_pause
;;;     gtk_svg_play
;;;     gtk_svg_serialize
;;;     gtk_svg_set_frame_clock
;;;     gtk_svg_set_settings
;;;     gtk_svg_write_to_file
;;;
;;; Properties
;;;
;;;     features
;;;     overflow
;;;     playing
;;;     resource
;;;     state
;;;     stylesheet
;;;     weight
;;;
;;; Signals
;;;
;;;     error
;;; ----------------------------------------------------------------------------

(in-package :gtk)

;;; ----------------------------------------------------------------------------
;;; GtkSvgFeatures
;;; ----------------------------------------------------------------------------

(gobject:define-gflags "GtkSvgFeatures" svg-features
  (:export t
   :type-initializer "gtk_svg_features_get_type")
  (:animations 1)
  (:system-resources 2)
  (:external-resources 4)
  (:extensions 8)
  (:traditional-symbolic 16))

#+liber-documentation
(setf (liber:alias-for-symbol 'svg-features)
      "GEnum"
      (liber:symbol-documentation 'svg-features)
 "@version{2026-11-05}
  @begin{declaration}
(gobject:define-gflags \"GtkSvgFeatures\" svg-features
  (:export t
   :type-initializer \"gtk_svg_features_get_type\")
  (:animations 1)
  (:system-resources 2)
  (:external-resources 4)
  (:extensions 8)
  (:traditional-symbolic 16))
  @end{declaration}
  @begin{values}
    @begin[code]{simple-table}
      @entry[:animations]{Whether to run animations. If disabled, state changes
        are applied without transitions.}
      @entry[:system-resources]{Whether to use system resources, such as fonts.
        If disabled, only embedded fonts are used.}
      @entry[:external-resources]{Whether to load external resources, such as
        images. If disabled, only embedded images are loaded.}
      @entry[:extensions]{Whether to allow gpa extensions, such as states and
        transitions.}
      @entry[:traditional-symbolic]{This feature is meant for compatibility with
        old symbolic icons. If this is enabled, fill and stroke attributes are
        ignored. The used colors are derived from symbolic style classes if
        present, and the default fill color is the symbolic foreground color.}
    @end{simple-table}
  @end{values}
  @begin{short}
    Features of the SVG renderer that can be enabled or disabled.
  @end{short}
  By default, all features except @val[gtk:svg-features]{:traditional-symbolic}
  are enabled.

  Since  4.22
  @see-class{gtk:svg}")

;;; ----------------------------------------------------------------------------
;;; GtkSvg
;;; ----------------------------------------------------------------------------

(gobject:define-gobject "GtkSvg" svg
  (:superclass g:object
   :export t
   :interfaces ("GdkPaintable" "GtkSymbolicPaintable")
   :type-initializer "gtk_svg_get_type")
  ((features
    svg-features
    "features" "GtkSvgFeatures" t t)
   #+gtk-4-24
   (overflow
    svg-overflow
    "overflow" "GtkOverflow" t t)
   (playing
    svg-playing
    "playing" "gboolean" t t)
   (resource
    svg-resource
    "resource" "gchararray" t t)
   (state
    svg-state
    "state" "guint" t t)
   #+gtk-4-24
   (stylesheet
    svg-stylesheet
    "stylesheet" "GBytes" t t)
   (weight
    svg-weight
    "weight" "gdouble" t t)))

#+liber-documentation
(setf (documentation 'svg 'type)
 "@version{2026-11-05}
  @begin{short}
    A paintable implementation that renders SVG, with animations.
  @end{short}
  The @class{gtk:svg} object is created by parsing a subset of SVG, including
  SVG animations.

  The @class{gtk:svg} object fills or strokes paths with symbolic or fixed
  colors. It can have multiple states, and paths can be included in a subset of
  the states. States can have animations, and the transition between different
  states can also be animated.

  To show a static SVG image, it is enough to load the the SVG and use it like
  any other paintable. To play an SVG animation, use the
  @fun{gtk:svg-set-frame-clock} function to connect the paintable to a frame
  clock, and call the @fun{gtk:svg-play} function after loading the SVG. The
  animation can be paused using the @fun{gtk:svg-pause} function. To set the
  current state, use the @fun{gtk:svg-state} function.

  @begin[Signal Details]{dictionary}
    @begin[svg::error]{signal}
      @begin{pre}
lambda (svg error)    :run-last
      @end{pre}
      @begin[code]{simple-table}
        @entry[svg]{The @class{gtk:svg} object that received the signal.}
        @entry[error]{The @class{g:error} instance for the error.}
      @end{simple-table}
      Signals that an error occurred. Errors can occur both during parsing and
      during rendering. The expected error values are in the @code{GtkSvgError}
      enumeration, context information about the location of parsing errors can
      be obtained with the various @code{gtk_svg_error()} functions. Parsing
      errors are never fatal, so the parsing will resume after the error.
      Errors may however cause parts of the given data or even all of it to not
      be parsed at all. So it is a useful idea to check that the parsing
      succeeds by connecting to this signal.
    @end{signal}
  @end{dictionary}
  @see-constructor{gtk:svg-new}
  @see-constructor{gtk:svg-new-from-bytes}
  @see-constructor{gtk:svg-new-from-resource}
  @see-slot{gtk:svg-features}
  @see-slot{gtk:svg-overflow}
  @see-slot{gtk:svg-playing}
  @see-slot{gtk:svg-resource}
  @see-slot{gtk:svg-state}
  @see-slot{gtk:svg-stylesheet}
  @see-slot{gtk:svg-weight}
  @see-class{svg-widget}")

;;; ----------------------------------------------------------------------------
;;; Property and Accessor Details
;;; ----------------------------------------------------------------------------

;;; --- gtk:svg-features -------------------------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "features" 'svg) t)
 "The @code{features} property of type @symbol{gtk:svg-features} (Read / Write)
  @br{}
  Enabled features for this SVG paintable. Note that features have to be set
  before loading SVG data to take effect. @br{}
  Default value: @code{'(:animations
                         :system-resources
                         :external-resources
                         :extensions)}")

#+liber-documentation
(setf (liber:alias-for-function 'svg-features)
      "Accessor"
      (documentation 'svg-features 'function)
 "@version{2026-11-05}
  @syntax{(gtk:svg-features object) => features}
  @syntax{(setf (gtk:svg-features object) features)}
  @argument[object]{a @class{gtk:svg} object}
  @argument[features]{a @symbol{gtk:svg-features} value}
  @begin{short}
    The accessor for the @slot[gtk:svg]{features} slot enables or disables
    features of the SVG paintable.
  @end{short}
  By default, all features are enabled. Note that features have to be set
  before loading SVG data to take effect.
  @see-class{gtk:svg}
  @see-symbol{gtk:svg-features}")

;;; --- gtk:svg-overflow -------------------------------------------------------

#+(and gtk-4-24 liber-documentation)
(setf (documentation (liber:slot-documentation "overflow" 'svg) t)
 "The @code{overflow} property of type @symbol{gtk:overflow} (Read / Write)
  @br{}
  Whether the rendering will be clipped to the bounds. Since 4.24 @br{}
  Default value: @code{:hidden}")

#+(and gtk-4-24 liber-documentation)
(setf (liber:alias-for-function 'svg-overflow)
      "Accessor"
      (documentation 'svg-overflow 'function)
 "@version{2026-11-05}
  @syntax{(gtk:svg-overflow object) => overflow}
  @syntax{(setf (gtk:svg-overflow object) overflow)}
  @argument[object]{a @class{gtk:svg} object}
  @argument[overflow]{a @symbol{gtk:overflow} value}
  @begin{short}
    The accessor for the @slot[gtk:svg]{overflow} slot gets or sets whether the
    rendering will be clipped to the bounds.
  @end{short}
  Clipping is expected for @class{gdk:paintable} semantics, so this property
  should not be changed when using a @class{gtk:svg} object as a paintable.

  Since 4.24
  @see-class{gtk:svg}
  @see-symbol{gtk:overflow}")

;;; --- gtk:svg-playing --------------------------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "playing" 'svg) t)
 "The @code{playing} property of type @symbol{gtk:overflow} (Read / Write) @br{}
  Whether the SVG paintable is currently animating its content. To set this
  property, use the @fun{gtk:svg-play} and @fun{gtk:svg-pause} functions.
  @br{}
  Default value: @em{false}")

#+(and gtk-4-24 liber-documentation)
(setf (liber:alias-for-function 'svg-playing)
      "Accessor"
      (documentation 'svg-playing 'function)
 "@version{2026-11-05}
  @syntax{(gtk:svg-playing object) => playing}
  @syntax{(setf (gtk:svg-playing object) playing)}
  @argument[object]{a @class{gtk:svg} object}
  @argument[playing]{a boolean whether the SVG paintable is currently
    animating its content}
  @begin{short}
    The accessor for the @slot[gtk:svg]{playing} slot gets or sets whether the
    SVG paintable is currently animating its content.
  @end{short}

  Since 4.24
  @see-class{gtk:svg}")

;;; --- gtk:svg-resource -------------------------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "resource" 'svg) t)
 "The @code{resource} property of type @code{:string} (Read / Write) @br{}
  Resource to load SVG data from. This property is meant to create a paintable
  from a resource in UI files. @br{}
  Default value: @code{nil}")

#+(and gtk-4-24 liber-documentation)
(setf (liber:alias-for-function 'svg-resource)
      "Accessor"
      (documentation 'svg-resource 'function)
 "@version{2026-11-05}
  @syntax{(gtk:svg-resource object) => resource}
  @syntax{(setf (gtk:svg-resource object) resource)}
  @argument[object]{a @class{gtk:svg} object}
  @argument[resource]{a string for the resource path}
  @begin{short}
    The accessor for the @slot[gtk:svg]{resource} slot gets or sets the
    resource path.
  @end{short}

  Since 4.24
  @see-class{gtk:svg}")

;;; --- gtk:svg-state ----------------------------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "state" 'svg) t)
 "The @code{state} property of type @code{:uint} (Read / Write) @br{}
  The current state of the renderer. This can be a number between 0 and 63.
  @br{}
  Default value: 0")

#+(and gtk-4-24 liber-documentation)
(setf (liber:alias-for-function 'svg-state)
      "Accessor"
      (documentation 'svg-state 'function)
 "@version{2026-11-05}
  @syntax{(gtk:svg-state object) => state}
  @syntax{(setf (gtk:svg-state object) state)}
  @argument[object]{a @class{gtk:svg} object}
  @argument[state]{an unsigned integer for the state to set, as a value
    between 0 and 63}
  @begin{short}
    The accessor for the @slot[gtk:svg]{state} slot gets or sets the state of
    the SVG paintable.
  @end{short}
  If the SVG paintable is currently playing, the state change will apply
  transitions that are defined in the SVG. If the SVG paintable is not playing,
  the state change will take effect instantaneously.

  Since 4.24
  @see-class{gtk:svg}")

;;; --- gtk:svg-stylesheet -----------------------------------------------------

#+(and gtk-4-24 liber-documentation)
(setf (documentation (liber:slot-documentation "stylesheet" 'svg) t)
 "The @code{stylesheet} property of type @class{g:bytes} (Read / Write) @br{}
  The CSS stylesheet to apply to the SVG. Since 4.24")

#+(and gtk-4-24 liber-documentation)
(setf (liber:alias-for-function 'svg-stylesheet)
      "Accessor"
      (documentation 'svg-stylesheet 'function)
 "@version{2026-11-05}
  @syntax{(gtk:svg-stylesheet object) => stylesheet}
  @syntax{(setf (gtk:svg-stylesheet object) stylesheet)}
  @argument[object]{a @class{gtk:svg} object}
  @argument[stylesheet]{a @class{g:bytes} instance for the CSS data}
  @begin{short}
    The accessor for the @slot[gtk:svg]{stylesheet} slot gets or sets a CSS
    user stylesheet to apply to the SVG paintable.
  @end{short}
  Note that styles are applied at load time, so this function must be called
  before loading SVG.

  Since 4.24
  @see-class{gtk:svg}")

;;; --- gtk:svg-weight ---------------------------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "weight" 'svg) t)
 "The @code{weight} property of type @code{:double} (Read / Write) @br{}
  If not set to -1, this value overrides the weight used when rendering the
  SVG paintable. @br{}
  Default value: -1.0d0")

#+(and gtk-4-24 liber-documentation)
(setf (liber:alias-for-function 'svg-weight)
      "Accessor"
      (documentation 'svg-weight 'function)
 "@version{2026-11-05}
  @syntax{(gtk:svg-weight object) => weight}
  @syntax{(setf (gtk:svg-weight object) weight)}
  @argument[object]{a @class{gtk:svg} object}
  @argument[weight]{a number coerced to a double float for the font weight,
    as a value between -1.0d0 and 1000.0d0}
  @begin{short}
    The accessor for the @slot[gtk:svg]{weight} slot gets or sets the font
    weight that is used when rendering.
  @end{short}
  The font weight affects the effective linewidth when stroking paths. The
  default value of -1 means to use the font weight from CSS.

  Since 4.24
  @see-class{gtk:svg}")

;;; ----------------------------------------------------------------------------
;;; gtk_svg_new
;;; ----------------------------------------------------------------------------

(declaim (inline svg-new))

(defun svg-new ()
 "@version{2026-11-04}
  @return{The new @class{gtk:svg} object.}
  @begin{short}
    Creates a new, empty SVG paintable.
  @end{short}

  Since 4.22
  @see-class{gtk:svg}
  @see-class{gdk:paintable}"
  (make-instance 'svg))

(export 'svg-new)

;;; ----------------------------------------------------------------------------
;;; gtk_svg_new_from_bytes
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gtk_svg_new_from_bytes" svg-new-from-bytes)
    (g:object svg :return)
 "@version{2026-11-04}
  @argument[bytes]{a @class{g:bytes} instance for the data}
  @return{The new @class{gtk:svg} object.}
  @begin{short}
    Parses the SVG data in @arg{bytes} and creates a new SVG paintable.
  @end{short}

  Since 4.22
  @see-class{gtk:svg}
  @see-class{g:bytes}"
  (bytes (g:boxed g:bytes)))

(export 'svg-new-from-bytes)

;;; ----------------------------------------------------------------------------
;;; gtk_svg_new_from_resource
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gtk_svg_new_from_resource" svg-new-from-resource)
    (g:object svg :return)
 "@version{2026-11-05}
  @argument[path]{a pathname or namestring for the resource path}
  @return{The new @class{gtk:svg} object.}
  @begin{short}
    Parses the SVG data in @arg{resource} and creates a new SVG paintable.
  @end{short}

  Since 4.22
  @see-class{gtk:svg}
  @see-class{g:resource}"
  (path :string))

(export 'svg-new-from-resource)

;;; ----------------------------------------------------------------------------
;;; gtk_svg_get_state_names
;;; ----------------------------------------------------------------------------

;; TODO: Implement a Lispy version

(cffi:defcfun ("gtk_svg_get_state_names" svg-state-names) :pointer
  (svg (g:object svg))
  (len :uint))

(export 'svg-state-names)

;;; ----------------------------------------------------------------------------
;;; gtk_svg_load_from_bytes
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gtk_svg_load_from_bytes" svg-load-from-bytes) :void
 "@version{2026-11-05}
  @argument[svg]{a @class{gtk:svg} object}
  @argument[bytes]{a @class{g:bytes} instance for the data to load}
  @begin{short}
    Loads SVG content into an existing SVG paintable.
  @end{short}
  To track errors while loading SVG content, connect to the @sig[gtk:svg]{error}
  signal. This clears any previously loaded content.

  Since 4.22
  @see-class{gtk:svg}
  @see-class{g:bytes}"
  (svg (g:object svg))
  (bytes (g:boxed g:bytes)))

(export 'svg-load-from-bytes)

;;; ----------------------------------------------------------------------------
;;; gtk_svg_load_from_resource
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gtk_svg_load_from_resource" svg-load-from-resource) :void
 "@version{2026-11-05}
  @argument[svg]{a @class{gtk:svg} object}
  @argument[resource]{a pathname or namestring for the resource path}
  @begin{short}
    Loads SVG content into an existing SVG paintable.
  @end{short}
  To track errors while loading SVG content, connect to the @sig[gtk:svg]{error}
  signal. This clears any previously loaded content.

  Since 4.22
  @see-class{gtk:svg}
  @see-class{g:resource}"
  (svg (g:object svg))
  (path :string))

(export 'svg-load-from-resource)

;;; ----------------------------------------------------------------------------
;;; gtk_svg_pause
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gtk_svg_pause" svg-pause) :void
 "@version{#2026-11-05}
  @argument[svg]{a @class{gtk:svg} object}
  @begin{short}
    Stop any playing animations and state transitions.
  @end{short}
  SVG Animations can be paused and started repeatedly.

  Since 4.22
  @see-class{gtk:svg}"
  (svg (g:object svg)))

(export 'svg-pause)

;;; ----------------------------------------------------------------------------
;;; gtk_svg_play
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gtk_svg_play" svg-play) :void
 "@version{#2026-11-05}
  @begin{short}
    Start playing animations and state transitions.
  @end{short}
  SVG animations can be paused and started repeatedly.

  Since 4.22
  @see-class{gtk:svg}"
  (svg (g:object svg)))

(export 'svg-play)

;;; ----------------------------------------------------------------------------
;;; gtk_svg_serialize
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gtk_svg_serialize" svg-serialize) (g:boxed g:bytes)
 "@version{2026-11-05}
  @argument[svg]{a @class{gtk:svg} object}
  @return{The @class{g:bytes} instance for the SVG data.}
  @begin{short}
    Serializes the content of the renderer as SVG.
  @end{short}
  The SVG will be similar to the orignally loaded one, but is not guaranteed to
  be 100% identical.

  This function serializes the DOM, that is, the results of parsing the SVG. It
  does not reflect the effect of applying animations.

  Since 4.22
  @see-class{gtk:svg}"
  (svg (g:object svg)))

(export 'svg-serialize)

;;; ----------------------------------------------------------------------------
;;; gtk_svg_set_frame_clock
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gtk_svg_set_frame_clock" svg-set-frame-clock) :void
 "@version{#2026-11-05}
  @argument[svg]{a @class{gtk:svg} object}
  @argument[clock]{a @class{gdk:frame-clock} object}
  @begin{short}
    Sets a frame clock.
  @end{short}
  Without a frame clock, the @class{gtk:svg} object will not advance animations.

  Since 4.22
  @see-class{gtk:svg}"
  (svg (g:object svg))
  (clock (g:object gdk:frame-clock)))

(export 'svg-set-frame-clock)

;;; ----------------------------------------------------------------------------
;;; gtk_svg_set_settings                                    Since 4.24
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gtk_svg_set_settings" svg-set-settings) :void
 "@version{#2026-11-05}
  @argument[svg]{a @class{gtk:svg} object}
  @argument[settings]{a @class{gtk:settings} object}
  @begin{short}
    Sets a settings object holding settings used when rendering the SVG.
  @end{short}

  Since 4.24
  @see-class{gtk:svg}
  @see-class{gtk:settings}"
  (svg (g:object svg))
  (settings (g:object settings)))

(export 'svg-set-settings)

;;; ----------------------------------------------------------------------------
;;; gtk_svg_write_to_file
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gtk_svg_write_to_file" %svg-write-to-file) :boolean
  (svg (g:object svg))
  (filename :string)
  (err :pointer))

(defun svg-write-to-file (svg filename)
 "@version{2026-11-05}
  @argument[svg]{a @class{gtk:svg} object}
  @argument[path]{a pathname or namestring for the file to save to}
  @return{@em{True}, unless an error occurred}
  @begin{short}
    Serializes the SVG paintable, and saves the result to a file.
  @end{short}

  Since 4.22
  @see-class{gtk:svg}"
  (glib:with-ignore-error (err)
    (%svg-write-to-file svg (namestring filename) err)))

(export 'svg-write-to-file)

;;; ------ End of file gtk4.svg.lisp -------------------------------------------
