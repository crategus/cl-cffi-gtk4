;;;; Aspect Frame
;;;;
;;;; The <b>gtk:aspect-frame</b> widget preserves the aspect ratio of its
;;;; child. The frame can respect the aspect ratio of the child widget, or use
;;;; its own aspect ratio.
;;;;
;;;; In this example, we place a drawing area in an aspect frame. Enlarge and
;;;; shrink the window to see how the ratio of the drawing area is preserved.
;;;;
;;;; 2026-12-27

(in-package :gtk4-example)

(defun do-aspect-frame (&optional application)
  (let* ((area (g:object-new "GtkDrawingArea"))
         (frame (g:object-new "GtkAspectFrame"
                              :child area
                              :xalign 0.5
                              :yalign 0.5
                              :ratio 1.5
                              :obey-child nil))
         (window (g:object-new "GtkWindow"
                               :application application
                               :child frame
                               :title "Aspect Frame"
                               :default-width 300
                               :default-height 300)))
    ;; Set a drawing function
    (gtk:drawing-area-set-draw-func area
            (lambda (widget cr width height)
              (let ((color (gtk:widget-color widget)))
                ;; Paint a red background
                (cairo:set-source-rgb cr 1.0 0.0 0.0)
                (cairo:paint cr)
                ;; Set the color from the current color of the widget
                (gdk:cairo-set-source-rgba cr color)
                ;; Draw and fill a circle on the drawing area
                (cairo:arc cr
                           (/ width 2.0)
                           (/ height 2.0)
                           (- (/ (min width height) 2.0) 12)
                           0.0
                           (* 2.0 pi))
                (cairo:fill cr))))
      (gtk:window-present window)))
