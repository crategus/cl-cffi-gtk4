;;;; Pixbufs
;;;;
;;;; A GdkPixbuf represents an image, normally in RGB or RGBA format.
;;;; Pixbufs are normally used to load files from disk and perform
;;;; image scaling.
;;;;
;;;; This demo is not all that educational, but looks cool. It was written
;;;; by Extreme Pixbuf Hacker Federico Mena Quintero and was translated to Lisp
;;;; by Crategus. It also shows off how to use GtkDrawingArea to do a
;;;  simple animation.
;;;;
;;;; Look at the Image demo for additional pixbuf usage examples.
;;;;
;;;; 2026-09-25

(in-package :gtk4-example)

(defvar *pixbufs* (make-array 9))

(let ((counter 0) (cycle 60))
  (defun pixbufs-timeout (surface area frame)
    (let* ((cr (cairo:create surface))
           (f (* 1.0d0 (/ (mod counter cycle) cycle)))
           (background (aref *pixbufs* 8))
           (width (gdk:pixbuf-width background))
           (height (gdk:pixbuf-height background))
           (rect (gdk:rectangle-new :x 0 :y 0 :width width :height height))
           (xmid (/ width 2.0d0))
           (ymid (/ height 2.0d0))
           (radius (/ (min xmid ymid) 2.0d0)))
      (incf counter 1)
      (gdk:pixbuf-copy-area background 0 0 width height frame 0 0)
      (dotimes (i 8)
        (let* ((ang (* 2.0d0 3.14d0 (- (/ i 8.0d0) f)))
               (iw (gdk:pixbuf-width (aref *pixbufs* i)))
               (ih (gdk:pixbuf-height (aref *pixbufs* i)))
               (r (+ radius (* (/ radius 3.0d0) (sin (* f 2.0d0 3.14d0)))))
               (xpos (floor (+ xmid (* r (cos ang))
                                    (* -1.0d0 (/ iw 2.0d0))
                                    0.5d0)))
               (ypos (floor (+ ymid (* r (sin ang))
                                    (* -1.0d0 (/ ih 2.0d0))
                                    0.5d0)))
               (k (max 0.25d0
                       (* 2.0d0 (expt (if (= i (* 2 (truncate (/ i 2))))
                                          (sin (* f 2.0d0 3.14d0))
                                          (cos (* f 2.0d0 3.14d0)))
                                      2.0d0))))
               (src (gdk:rectangle-new :x xpos
                                       :y ypos
                                       :width (floor (* k iw))
                                       :height (floor (* k ih))))
               (dest (gdk:rectangle-intersect src rect)))
          (gdk:pixbuf-composite (aref *pixbufs* i)
                                frame
                                (gdk:rectangle-x dest)
                                (gdk:rectangle-y dest)
                                (gdk:rectangle-width dest)
                                (gdk:rectangle-height dest)
                                xpos
                                ypos
                                k
                                k
                                255)))
      ;; Replacement for the deprecated gdk:cairo-set-source-pixbuf function
      (let* ((glib-sys:*warn-deprecated* nil) ; for gdk:texture-new-for-pixbuf
             (width (gdk:pixbuf-width frame))
             (height (gdk:pixbuf-height frame))
             (format (if (= 3 (gdk:pixbuf-n-channels frame)) :rgb24 :argb32))
             (target (cairo:surface-create-similar-image
                         surface
                         format
                         width
                         height))
             (texture (gdk:texture-new-for-pixbuf frame)))
        (cairo:surface-flush target)
        (gdk:texture-download texture
                              (cairo:image-surface-data target)
                              (cairo:image-surface-stride target))
        (cairo:surface-mark-dirty target)
        (cairo:set-source-surface cr target 0 0)
        (cairo:surface-destroy target))
      (cairo:paint cr)
      (cairo:destroy cr)
      (gtk:widget-queue-draw area)
      glib:+source-continue+)))

(defun do-pixbufs (&optional application)
  (let* ((files '("resource/apple-red.png"
                  "resource/gnome-applets.png"
                  "resource/gnome-calendar.png"
                  "resource/gnome-foot.png"
                  "resource/gnome-gmush.png"
                  "resource/gnome-gimp.png"
                  "resource/gnome-gsame.png"
                  "resource/gnu-keys.png"
                  "resource/background.jpg"))
         (background (gdk:pixbuf-new-from-file
                         (glib-sys:sys-path "resource/background.jpg")))
         (width (gdk:pixbuf-width background))
         (height (gdk:pixbuf-height background))
         (frame (gdk:pixbuf-new :rgb nil 8 width height))
         (area (make-instance 'gtk:drawing-area
                              :content-width width
                              :content-height height))
         (window (make-instance 'gtk:window
                                :title "Pixbufs"
                                :child area
                                :application application
                                :resizable nil ))
         surface timeout)
      (g:signal-connect window "close-request"
                               (lambda (window)
                                 (declare (ignore window))
                                 (when timeout
                                   (g:source-remove timeout)
                                   (setf timeout nil))
                                 gdk:+event-propagate+))
      (g:signal-connect area "resize"
          (lambda (widget width height)
            (declare (ignore widget))
            (when surface
              (cairo:surface-destroy surface))
            (setf surface
                  (cairo:image-surface-create :rgb24 width height))
            gdk:+event-stop+))
      (gtk:drawing-area-set-draw-func area
          (lambda (widget cr width height)
            (declare (ignore widget width height))
            (when surface
              (cairo:set-source-surface cr surface 0.0d0 0.0d0)
              (cairo:paint cr))
            gdk:+event-stop+))
      ;; Load the images
      (iter (for i from 0)
            (for filename in files)
            (setf (aref *pixbufs* i)
                  (gdk:pixbuf-new-from-file (glib-sys:sys-path filename))))
      ;; Start the timer for the animation
      (setf timeout
            (g:timeout-add 100
                           (lambda ()
                             (pixbufs-timeout surface area frame))))
      ;; Present window
      (gtk:window-present window)))
