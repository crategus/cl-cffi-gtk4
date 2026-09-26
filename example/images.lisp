;;;; Image Widgets
;;;;
;;;; <tt>GtkImage</tt> is used to display an image. The image can be in a number
;;;; of formats. Typically, you load an image into a GdkPixbuf, then display the
;;;; pixbuf.
;;;;
;;;; This demo code shows some of the more obscure cases, in the simple case a
;;;; call to the <tt>gtk:image-new-from-file</tt> is all you need.
;;;;
;;;; 2026-09-24

(in-package :gtk4-example)

;;; ----------------------------------------------------------------------------

;; Define the subclass for the animated paintable

(gobject:define-gobject-subclass "PixbufPaintable" pixbuf-paintable
  (:superclass g:object
   :export t
   :interfaces ("GdkPaintable"))
  ((resource
    pixbuf-paintable-resource
    "resource" "gchararray" t t)
   (animation
    pixbuf-paintable-animation
    "animation" "GdkPixbufAnimation" t t)
   (iter
    pixbuf-paintable-iter
    "iter" "GdkPixbufAnimationIter" t t)
   (timeout
    pixbuf-paintable-timeout
    "timeout" "guint64" t t)))

(defmethod gdk:paintable-snapshot-impl
           ((paintable pixbuf-paintable) snapshot width height)
  (let* ((glib-sys:*warn-deprecated* nil)
         (iter (pixbuf-paintable-iter paintable)))
      (gdk:pixbuf-animation-iter-advance iter 0)
      (let* ((pixbuf (gdk:pixbuf-animation-iter-pixbuf iter))
             (texture (gdk:texture-new-for-pixbuf pixbuf)))
        (gdk:paintable-snapshot texture snapshot width height))))

(defmethod gdk:paintable-get-flags-impl ((paintable pixbuf-paintable))
  (list :static-size))

(defmethod gdk:paintable-get-intrinsic-width-impl
           ((paintable pixbuf-paintable))
  (let* ((glib-sys:*warn-deprecated* nil)
         (pixbuf (pixbuf-paintable-animation paintable)))
    (gdk:pixbuf-animation-width pixbuf)))

(defmethod gdk:paintable-get-intrinsic-height-impl
           ((paintable pixbuf-paintable))
  (let* ((glib-sys:*warn-deprecated* nil)
         (pixbuf (pixbuf-paintable-animation paintable)))
    (gdk:pixbuf-animation-height pixbuf)))

(defun delay-callback (paintable)
  (let* ((glib-sys:*warn-deprecated* nil)
         (iter (pixbuf-paintable-iter paintable))
         (delay (gdk:pixbuf-animation-iter-delay-time iter))
         (timeout (pixbuf-paintable-timeout paintable)))
    (when timeout
      (g:source-remove timeout))
    (setf (pixbuf-paintable-timeout paintable)
          (g:timeout-add delay (lambda () (delay-callback paintable))))
    (gdk:paintable-invalidate-contents paintable)
    g:+source-remove+))

(defun pixbuf-paintable-new (resource)
  (let* ((glib-sys:*warn-deprecated* nil)
         (paintable (make-instance 'pixbuf-paintable))
         (pixbuf (gdk:pixbuf-animation-new-from-resource resource)))
    (setf (pixbuf-paintable-resource paintable) resource)
    (setf (pixbuf-paintable-animation paintable) pixbuf)
    (setf (pixbuf-paintable-iter paintable)
          (gdk:pixbuf-animation-iter pixbuf 0))
    (let* ((iter (pixbuf-paintable-iter paintable))
           (delay (gdk:pixbuf-animation-iter-delay-time iter)))
      (setf (pixbuf-paintable-timeout paintable)
            (g:timeout-add delay (lambda () (delay-callback paintable))))
      (gdk:paintable-invalidate-contents paintable))
      paintable))

;;; ----------------------------------------------------------------------------

(let (loader stream timeout)

  (defun progressive-timeout (picture)
    (if stream
        (let* ((buffer (make-array 128 :element-type '(unsigned-byte 8)))
               (len (read-sequence buffer stream)))
          (if (= 0 len)
              ;; We have reached the end of the file.
              (progn
                (close stream)
                (setf stream nil)
                (gdk:pixbuf-loader-close loader)
                (setf loader nil)
                (setf timeout nil)
                (return-from progressive-timeout g:+source-remove+))
              ;; Load the buffer into GdkPixbufLoader
              (gdk:pixbuf-loader-write loader buffer 128)))
        (progn
          ;; Create the image stream and the GdkPixbufLoader
          (setf stream
                (open (glib-sys:sys-path "resource/alphatest.png")
                      :element-type '(unsigned-byte 8)))
          (when loader
            (gdk:pixbuf-loader-close loader))
          (setf loader (gdk:pixbuf-loader-new))
          (g:signal-connect loader "area-prepared"
              (lambda (loader)
              (let* ((glib-sys:*warn-deprecated* nil)
                     (pixbuf (gdk:pixbuf-loader-pixbuf loader))
                     (texture (gdk:texture-new-for-pixbuf pixbuf)))
                (setf (gtk:picture-paintable picture) texture))))
          (g:signal-connect loader "area-updated"
              (lambda (loader x y width height)
                (declare (ignore x y width height))
                (let* ((glib-sys:*warn-deprecated* nil)
                       (pixbuf (gdk:pixbuf-loader-pixbuf loader))
                       (texture (gdk:texture-new-for-pixbuf pixbuf)))
                  ;; TODO: We know the pixbuf inside the GtkPicture has changed,
                  ;; but the picture itself does not know this. Setting the
                  ;; paintable and queue the picture for drawing does not help.
                  (setf (gtk:picture-paintable picture) texture)
                  (gtk:widget-queue-draw picture))))))
    ;; Continue the GSource
    g:+source-continue+)

  (defun do-images (&optional application)
    (let* ((vbox (make-instance 'gtk:box
                                :orientation :vertical
                                :valign :start
                                :spacing 6))
           (window (make-instance 'gtk:window
                                  :child vbox
                                  :application application
                                  :title "Various Image Widgets"
                                  :default-width 400
                                  :default-height 700)))
      ;; Image from a filename
      (let* ((label (make-instance 'gtk:label
                                   :margin-top 9
                                   :margin-bottom 6
                                   :use-markup t
                                   :label
                                   "<b>Image from a file</b>"))
             (image (gtk:image-new-from-file
                        (glib-sys:sys-path "resource/gtk-logo.png"))))
        (setf (gtk:image-icon-size image) :large)
        (gtk:box-append vbox label)
        (gtk:box-append vbox image))
      ;; Image new from a symbolic icon
      (let* ((label (make-instance 'gtk:label
                                   :margin-top 9
                                   :margin-bottom 6
                                   :use-markup t
                                   :label
                                   "<b>Symbolic themed icon</b>"))
             (gicon (g:themed-icon-new-with-default-fallbacks
                        "battery-caution-charging-symbolic"))
             (image (gtk:image-new-from-gicon gicon)))
        (setf (gtk:image-icon-size image) :large)
        (gtk:box-append vbox label)
        (gtk:box-append vbox image))
      ;; Animation from a pixbuf
      (let* ((label (make-instance 'gtk:label
                                   :margin-top 9
                                   :margin-bottom 6
                                   :use-markup t
                                   :label
                                   "<b>Animation from a pixbuf</b>"))
             (paintable (pixbuf-paintable-new "/images/floppybuddy.gif"))
             (picture (gtk:picture-new-for-paintable paintable))
             (frame (make-instance 'gtk:frame
                                   :child picture
                                   :halign :center
                                   :valign :center)))
        (g:signal-connect window "close-request"
                          (lambda (widget)
                            (declare (ignore widget))
                            ;; Destroy source for the animation
                            (let ((id (pixbuf-paintable-timeout paintable)))
                              (when id
                                (g:source-remove id))
                              gdk:+event-propagate+)))
        (gtk:box-append vbox label)
        (gtk:box-append vbox frame))
      ;; Progressive loading
      (let* ((label (make-instance 'gtk:label
                                   :margin-top 9
                                   :justify :center
                                   :use-markup t
                                   :label
                                   (format nil
                                           "<b>Progressive image loading</b>~
                                           ~%Click Image to repeat loading")))
             ;; Create an empty image for now. The progressive loader will
             ;; create the pixbuf and fill it in
             (picture (gtk:picture-new))
             (frame (make-instance 'gtk:frame
                                   :child picture
                                   :width-request 340
                                   :height-request 220))
             (gesture (make-instance 'gtk:gesture-click
                                     :propagation-phase :target)))
        ;; An event controller for the frame
        (gtk:widget-add-controller picture gesture)
        (g:signal-connect gesture "pressed"
            (lambda (gesture npress x y)
              (declare (ignore npress))
              (setf (gtk:picture-paintable picture) nil)
              (when timeout
                (g:source-remove timeout))
              (setf timeout
                    (g:timeout-add 25
                                   (lambda () (progressive-timeout picture))))
              (gtk:gesture-set-state gesture :claimed)))
        (g:signal-connect window "close-request"
                          (lambda (widget)
                            (declare (ignore widget))
                            ;; Destroy the timeout source
                            (when timeout
                              (g:source-remove timeout)
                              (setf timeout nil))
                            ;; Close the GdkPixbufLoader object
                            (when loader
                              (gdk:pixbuf-loader-close loader)
                              (setf loader nil))
                            ;; Close input stream
                            (when stream
                              (close stream)
                              (setf stream nil))
                            gdk:+event-propagate+))
        ;; This is obviously totally contrived (we slow down loading on
        ;; purpose to show how incremental loading works). The real purpose
        ;; of incremental loading is the case where you are reading data from
        ;; a slow source such as the network. The timeout simply simulates a
        ;; slow data source by inserting pauses in the reading process.
        (setf timeout
              (g:timeout-add 25 (lambda () (progressive-timeout picture))))
        (gtk:box-append vbox label)
        (gtk:box-append vbox frame))
      ;; Present the window
      (gtk:window-present window))))
