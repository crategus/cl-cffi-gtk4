;;;; Fixed Layout
;;;;
;;;; The <tt>GtkFixed</tt> widget is a container that allows placing and
;;;; transforming widgets manually.
;;;;
;;;; 2026-08-31

(in-package :gtk4-example)

(defparameter *css-fixed-layout*
"frame.front {
  border: 2px solid white;
  background-color: rgba(228, 0, 0, 0.9); }
frame.back {
  border: 2px solid white;
  background-color: rgba(228, 0, 0, 0.9); }
frame.right {
  border: 2px solid white;
  background-color: rgba(127, 231, 25, 0.9); }
frame.left {
  border: 2px solid white;
  background-color: rgba(127, 231, 25, 0.9); }
frame.top {
  border: 2px solid white;
  background-color: rgba(114, 159, 207, 0.9); }
frame.bottom {
  border: 2px solid white;
  background-color: rgba(114, 159, 207, 0.9); }")

(defun create-cube1 (fixed xangle yangle)
  (let* (
;        (fixed (make-instance 'gtk:fixed
;                              :overflow :visible))
         (faces '((RIGHT "right")
                  (TOP "top")
                  (FRONT "front")
                  (BACK "back")
                  (LEFT "left")
                  (BOTTOM "bottom")))
         (size 200)
         (w (/ size 2.0)) (h (/ size 2.0)) (d (/ size 2.0)) (p (* size 3.0)))

;; TODO: We have to store the faces and create a function that transforms the faces.
;; That is, we separate the creation from the transformation.

    (dolist (face faces)
      (let ((transform (gsk:transform-new))
            (frame (make-instance 'gtk:frame
                                  :width-request size
                                  :height-request size)))
        (gtk:widget-add-css-class frame (second face))
        (gtk:fixed-put fixed frame 0 0)
        (graphene:with-objects ((point graphene:point-t w h)
                                (point3d graphene:point3d-t))
          (setf transform (gsk:transform-translate transform point))
          (setf transform (gsk:transform-perspective transform p))
          (setf transform
                (gsk:transform-rotate-3d transform
                                         xangle
                                         (graphene:vec3-x-axis)))
          (setf transform
                (gsk:transform-rotate-3d transform
                                         yangle
                                         (graphene:vec3-y-axis)))
          (setf transform
                (gsk:transform-translate-3d
                    transform
                    (graphene:point3d-init point3d 0 0 (/ size -6.0))))
          (cond ((eq 'front (first face))
                 (setf transform
                       (gsk:transform-rotate-3d transform
                                                0.0
                                                (graphene:vec3-y-axis))))
                ((eq 'back (first face))
                 (setf transform
                       (gsk:transform-rotate-3d transform
                                                -180.0
                                                (graphene:vec3-y-axis))))
                ((eq 'right (first face))
                 (setf transform
                       (gsk:transform-rotate-3d transform
                                                90.0
                                                (graphene:vec3-y-axis))))
                ((eq 'left (first face))
                 (setf transform
                       (gsk:transform-rotate-3d transform
                                                -90.0
                                                (graphene:vec3-y-axis))))
                ((eq 'bottom (first face))
                 (setf transform
                       (gsk:transform-rotate-3d transform
                                                90.0
                                                (graphene:vec3-x-axis))))
                ((eq 'top (first face))
                 (setf transform
                       (gsk:transform-rotate-3d transform
                                                -90.0
                                                (graphene:vec3-x-axis)))))
          (setf transform
                (gsk:transform-translate-3d
                    transform
                    (graphene:point3d-init point3d 0 0 d)))
          (setf transform
                (gsk:transform-translate-3d
                    transform
                    (graphene:point3d-init point3d (- w) (- h) 0)))
          (setf (gtk:fixed-child-transform fixed frame) transform))))

    (gtk:widget-queue-draw fixed)

    fixed))

(defun do-fixed-layout-interactive (&optional application)
  (let* ((xangle -30.0)
         (yangle 135.0)

         (grid (make-instance 'gtk:grid
                              :hexpand t
                              :hexpand-set t
                              :vexpand t
                              :vexpand-set t
                              :halign :fill
                              :valign :fill
                              :height-request 100
                              :width-request 100))

         (hscale (make-instance 'gtk:scale
                                :orientation :horizontal
                                :draw-value t
                                :adjustment
                                (make-instance 'gtk:adjustment
                                               :lower -45.0
                                               :upper  45.0
                                               :value -35.0
                                               :step-increment 1.0)))

         (vscale (make-instance 'gtk:scale
                                :orientation :vertical
                                :draw-value t
                                :adjustment
                                (make-instance 'gtk:adjustment
                                               :lower  90.0
                                               :upper 180.0
                                               :value 135.0
                                               :step-increment 1.0)))

         (fixed (make-instance 'gtk:fixed
                               :halign :center
                               :valign :center
                               :height-request 100
                               :width-request 100
                               :overflow :visible))

         (cube (create-cube fixed xangle yangle))

         (scrolled (make-instance 'gtk:scrolled-window
                                  :child grid))
         (window (make-instance 'gtk:window
                                :child scrolled
                                :title "Fixed Layout"
                                :application application
                                :default-width 480
                                :default-height 480))
         (provider (gtk:css-provider-new)))

    (gtk:grid-attach grid fixed 0 0 10 1)
    (gtk:grid-attach grid vscale 11 0 1 10)
    (gtk:grid-attach grid hscale 0 11 10 1)

    ;; Load and apply CSS
    (gtk:css-provider-load-from-string provider *css-fixed-layout*)
    (gtk:widget-add-provider cube provider)

    (g:signal-connect hscale "value-changed"
                      (lambda (range)
                        (let* ((adjustment (gtk:range-adjustment range))
                               (value (gtk:adjustment-value adjustment)))
                          (format t "hadjustment : ~a~%" value)
                          (setf xangle value)
                          (create-cube fixed xangle yangle))))


    (g:signal-connect vscale "value-changed"
                      (lambda (range)
                        (let* ((adjustment (gtk:range-adjustment range))
                               (value (gtk:adjustment-value adjustment)))
                          (format t "hadjustment : ~a~%" value)
                          (setf yangle value)
                          (create-cube fixed xangle yangle))))

    ;; Put cube in the fixed and present window

    (gtk:fixed-put fixed cube 80 40)
    (gtk:window-present window)))
