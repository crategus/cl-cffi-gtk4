;;; ----------------------------------------------------------------------------
;;; gdk4.frame-timings.lisp
;;;
;;; The documentation in this file is taken from the GDK 4 Reference Manual
;;; version 4.24 and modified to document the Lisp binding to the GDK library,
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
;;; Frame timings
;;;
;;;     Object holding timing information for a single frame
;;;
;;; Types and Values
;;;
;;;     GdkFrameTimings
;;;     GdkFrameResult                                      Since 4.24
;;;
;;; Functions
;;;
;;;     gdk_frame_timings_ref                               not needed
;;;     gdk_frame_timings_unref                             not needed
;;;     gdk_frame_timings_get_frame_counter
;;;     gdk_frame_timings_get_complete
;;;     gdk_frame_timings_get_frame_time
;;;     gdk_frame_timings_get_presentation_time
;;;     gdk_frame_timings_get_refresh_interval
;;;     gdk_frame_timings_get_predicted_presentation_time
;;;     gdk_frame_timings_get_result                        Since 4.24
;;; ----------------------------------------------------------------------------

(in-package :gdk)

;;; ----------------------------------------------------------------------------
;;; GdkFrameResult
;;; ----------------------------------------------------------------------------

#+gtk-4-24
(gobject:define-genum "GdkFrameResult" frame-result
  (:export t
   :type-initializer "gdk_frame_result_get_type")
  (:preparing 0)
  (:skipped 1)
  (:empty 2)
  (:submitted 3)
  (:outstanding 4)
  (:discarded 5)
  (:presented 6))

#+(and gtk-4-24 liber-documentation)
(setf (liber:alias-for-symbol 'frame-result)
      "GEnum"
      (liber:symbol-documentation 'frame-result)
 "@version{2026-10-30}
  @begin{declaration}
(gobject:define-genum \"GdkFrameResult\" frame-result
  (:export t
   :type-initializer \"gdk_frame_result_get_type\")
  (:preparing 0)
  (:skipped 1)
  (:empty 2)
  (:submitted 3)
  (:outstanding 4)
  (:discarded 5)
  (:presented 6))
  @end{declaration}
  @begin{values}
    @begin[code]{simple-table}
      @entry[:preparing]{The frame is currently being prepared and rendered by
        GTK. This is the initial state.}
      @entry[:skipped]{GTK has determined that nothing needs to be rendered
        because there are no visual changes. No rendering will be submitted to
        the display server and because of that no information will be
        forthcoming from the display server. The frame is complete.}
      @entry[:empty]{GTK has determined that nothing needs to be rendered
        because there are no visual changes. This information has been submitted
        to the display server. The presentation time has been updated to reflect
        when this frame would have been displayed. The frame is complete.}
      @entry[:submitted]{A frame has been drawn and submitted to the display
        server, but the display server will not provide any further feedback
        about when or how the frame is going to be displayed. The frame is
        complete.}
      @entry[:outstanding]{The frame has been drawn and submitted to the display
        server, but the display server has not yet replied what is going to
        happen with the rendered image.}
      @entry[:discarded]{The frame has been drawn and submitted to the display
        server, but the display server has not displayed it. No presentation
        time will be available. The frame is complete.}
      @entry[:presented]{The frame has been drawn and submitted to the display
        server, and the display server has rendered it and displayed the result.
        The presentation time is accurately reflecting when that happened. The
        frame is complete.}
    @end{simple-table}
  @end{values}
  @begin{short}
    An enumeration describing the process of rendering a frame.
  @end{short}
  Rendering a frame starts with the frame clock cycle and then follows the
  rendered frame (if there was one) through the display server until it appears
  on screen.

  It is relevant in particular for the @class{gdk:frame-timings} object which
  may still be waiting for values to be filled in.

  Since 4.24
  @see-class{gdk:frame-timings}")

;;; ----------------------------------------------------------------------------
;;; GdkFrameTimings
;;; ----------------------------------------------------------------------------

(glib:define-gboxed-opaque frame-timings "GdkFrameTimings"
  :export t
  :type-initializer "gdk_frame_timings_get_type"
  :alloc (error "GdkFrameTimings cannot be created from the Lisp side."))

#+liber-documentation
(setf (liber:alias-for-class 'frame-timings)
      "GBoxed"
      (documentation 'frame-timings 'type)
 "@version{2025-03-01}
  @begin{declaration}
(glib:define-gboxed-opaque frame-timings \"GdkFrameTimings\"
  :export t
  :type-initializer \"gdk_frame_timings_get_type\"
  :alloc (error \"GdkFrameTimings cannot be created from the Lisp side.\"))
  @end{declaration}
  @begin{short}
    The @class{gdk:frame-timings} structure holds timing information for a
    single frame of the application’s displays.
  @end{short}
  To retrieve a @class{gdk:frame-timings} instance, use the
  @fun{gdk:frame-clock-timings} or @fun{gdk:frame-clock-current-timings}
  functions. The information in the @class{gdk:frame-timings} instance is useful
  for precise synchronization of video with the event or audio streams, and for
  measuring quality metrics for the display of the application, such as latency
  and jitter.
  @see-class{gdk:frame-clock}
  @see-function{gdk:frame-clock-timings}
  @see-function{gdk:frame-clock-current-timings}")

;;; ----------------------------------------------------------------------------
;;; gdk_frame_timings_ref                                   not needed
;;; ----------------------------------------------------------------------------

;;; ----------------------------------------------------------------------------
;;; gdk_frame_timings_unref                                 not needed
;;; ----------------------------------------------------------------------------

;;; ----------------------------------------------------------------------------
;;; gdk_frame_timings_get_frame_counter
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gdk_frame_timings_get_frame_counter"
               frame-timings-frame-counter) :int64
 #+liber-documentation
 "@version{#2025-08-04}
  @argument[timings]{a @class{gdk:frame-timings} instance}
  @return{The integer for the frame counter value for this frame.}
  @begin{short}
    Gets the frame counter value of the frame clock when this frame was drawn.
  @end{short}
  @see-class{gdk:frame-timings}"
  (timings (g:boxed frame-timings)))

(export 'frame-timings-frame-counter)

;;; ----------------------------------------------------------------------------
;;; gdk_frame_timings_get_complete
;;;-----------------------------------------------------------------------------

(cffi:defcfun ("gdk_frame_timings_get_complete" frame-timings-complete) :boolean
 #+liber-documentation
 "@version{#2025-03-01}
  @argument[timings]{a @class{gdk:frame-timings} instance}
  @begin{return}
    @em{True} if all information that will be available for the frame has been
    filled in.
  @end{return}
  @begin{short}
    The timing information in a @class{gdk:frame-timings} instance is filled in
    incrementally as the frame as drawn and passed off to the window system for
    processing and display to the user.
  @end{short}
  The accessor functions for @class{gdk:frame-timings} instances can return 0
  to indicate an unavailable value for two reasons: either because the
  information is not yet available, or because it is not available at all. Once
  the @fun{gdk:frame-timings-complete} function returns @em{true} for a frame,
  you can be certain that no further values will become available and be stored
  in the @class{gdk:frame-timings} instance.
  @see-class{gdk:frame-timings}"
  (timings (g:boxed frame-timings)))

(export 'frame-timings-complete)

;;; ----------------------------------------------------------------------------
;;; gdk_frame_timings_get_frame_time
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gdk_frame_timings_get_frame_time" frame-timings-frame-time)
    :int64
 #+liber-documentation
 "@version{#2025-08-04}
  @argument[timings]{a @class{gdk:frame-timings} instance}
  @return{The integer for the frame time for the frame.}
  @begin{short}
    Returns the frame time for the frame.
  @end{short}
  This is the time value that is typically used to time animations for the
  frame. See the @fun{gdk:frame-clock-frame-time} function.
  @see-class{gdk:frame-timings}
  @see-function{gdk:frame-clock-frame-time}"
  (timings (g:boxed frame-timings)))

(export 'frame-timings-frame-time)

;;; ----------------------------------------------------------------------------
;;; gdk_frame_timings_get_presentation_time
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gdk_frame_timings_get_presentation_time"
               frame-timings-presentation-time) :int64
 #+liber-documentation
 "@version{#2025-08-04}
  @argument[timings]{a @class{gdk:frame-timings} instance}
  @begin{return}
    The integer for the time the frame was displayed to the user, or 0 if no
    presentation time is available. See the @fun{gdk:frame-timings-complete}
    function.
  @end{return}
  @begin{short}
    Returns the presentation time.
  @end{short}
  This is the time at which the frame became visible to the user.
  @see-class{gdk:frame-timings}
  @see-function{gdk:frame-timings-complete}"
  (timings (g:boxed frame-timings)))

(export 'frame-timings-presentation-time)

;;; ----------------------------------------------------------------------------
;;; gdk_frame_timings_get_refresh_interval
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gdk_frame_timings_get_refresh_interval"
               frame-timings-refresh-interval) :int64
 #+liber-documentation
 "@version{#2025-08-04}
  @argument[timings]{a @class{gdk:frame-timings} instance}
  @begin{return}
    The integer for the refresh interval of the display, in microseconds, or 0
    if the refresh interval is not available. See the
    @fun{gdk:frame-timings-complete} function.
  @end{return}
  @begin{short}
    Gets the natural interval between presentation times for the display that
    this frame was displayed on.
  @end{short}
  Frame presentation usually happens during the \"vertical blanking interval\".
  @see-class{gdk:frame-timings}
  @see-function{gdk:frame-timings-complete}"
  (timings (g:boxed frame-timings)))

(export 'frame-timings-refresh-interval)

;;; ----------------------------------------------------------------------------
;;; gdk_frame_timings_get_predicted_presentation_time
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gdk_frame_timings_get_predicted_presentation_time"
               frame-timings-predicted-presentation-time) :int64
 #+liber-documentation
 "@version{#2025-08-04}
  @argument[timings]{a @class{gdk:frame-timings} instance}
  @begin{return}
    The integer for the predicted time at which the frame will be presented,
    or 0 if no predicted presentation time is available.
  @end{return}
  @begin{short}
    Gets the predicted time at which this frame will be displayed.
  @end{short}
  Although no predicted time may be available, if one is available, it will be
  available while the frame is being generated, in contrast to the
  @fun{gdk:frame-timings-presentation-time} function, which is only available
  after the frame has been presented. In general, if you are simply animating,
  you should use the @fun{gdk:frame-clock-frame-time} function rather than this
  function, but this function is useful for applications that want exact control
  over latency. For example, a movie player may want this information for
  Audio/Video synchronization.
  @see-class{gdk:frame-timings}
  @see-function{gdk:frame-clock-frame-time}
  @see-function{gdk:frame-timings-presentation-time}"
  (timings (g:boxed frame-timings)))

(export 'frame-timings-predicted-presentation-time)

;;; ----------------------------------------------------------------------------
;;; gdk_frame_timings_get_result                            Since 4.24
;;; ----------------------------------------------------------------------------

#+gtk-4-24
(cffi:defcfun ("gdk_frame_timings_get_result" frame-timings-result)
     frame-result
 "@version{#2026-10-29}
  @argument[timings]{a @class{gdk:frame-timings} instance}
  @begin{return}
    The @class{gdk:frame-result} value for the result of the frame these
    timings have been recorded for.
  @end{return}
  @begin{short}
    Gets the result of the frame cycle that recorded these timings.
  @end{short}
  The timing information in a @class{gdk:frame-timings} object is filled in
  incrementally as the frame as drawn and passed off to the window system for
  processing and display to the user. This accessor functions can return 0 to
  indicate an unavailable value for two reasons: either because the information
  is not yet available, or because it is not available at all. Looking at the
  result of the timings gives an explanation for why a value is not available.

  Since 4.24
  @see-class{gdk:frame-timings}
  @see-symbol{gdk:frame-result}"
  (timings (g:boxed frame-timings)))

#+gtk-4-24
(export 'frame-timings-result)

;;; --- End of file gdk4.frame-timings.lisp ------------------------------------
