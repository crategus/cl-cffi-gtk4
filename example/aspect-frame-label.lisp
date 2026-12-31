;;;; Aspect Frame with Label
;;;;
;;;; The <b>gtk:aspect-frame</b> widget makes sure its child gets a specific
;;;; aspect ratio.
;;;;
;;;; The wrapping label is always given a specific aspect ratio by the aspect
;;;; frame. The specific aspect ratio can be controlled by dragging the slider.
;;;;
;;;; The picture is always given its natural aspect ratio. Try resizing the
;;;; window to see how the two aspect frames react to different available sizes,
;;;; and how the box distributes space between them.
;;;;
;;;; 2026-12-27

(in-package :gtk4-example)

(defun do-aspect-frame-label (&optional application)
  (let* ((vbox (g:object-new "GtkBox" :orientation :vertical))
         (hbox (g:object-new "GtkBox"
                             :orientation :horizontal
                             :vexpand t))
         (path (glib-sys:sys-path "resource/ducky.png"))
         (picture (gtk:picture-new-for-filename path))
         (frame1 (g:object-new "GtkAspectFrame"
                               :child picture
                               :xalign 0.5
                               :yalign 0.5
                               :obey-child t))
         (label (g:object-new "GtkLabel"
                              :wrap t
                              :max-width-chars 50
                              :label
                              (format nil
                                      "This wrapping label is always given ~
                                       a specific aspect ratio by the aspect ~
                                       frame. The specific aspect ratio can ~
                                       be controlled by dragging the slider. ~
                                       The picture is always given its ~
                                       natural aspect ratio. Try resizing ~
                                       the window to see how the two aspect ~
                                       frames react to different available ~
                                       sizes, and how the box distributes ~
                                       space between them.")))
         (frame2 (g:object-new "GtkAspectFrame"
                               :child label
                               :hexpand t
                               :xalign 0.5
                               :yalign 0.5
                               :ratio 1.5
                               :obey-child nil))
         (scale (gtk:scale-new-with-range :horizontal 0.2 5.0 0.1))
         (window (g:object-new "GtkWindow"
                               :title "Aspect frame with Label"
                               :application application
                               :child vbox
                               :default-width 420
                               :default-height 330))
         (display (gtk:widget-display window))
         (provider (gtk:css-provider-new)))
    ;; Load and add CSS for the aspect frames
    (gtk:css-provider-load-from-string provider
                                       ".aspect-frame-demo aspectframe {
                                            margin: 6px;
                                            border: 1px dotted red; }
                                        .aspect-frame-demo aspectframe > * {
                                            border: 1px dotted blue; }")
    (gtk:widget-add-provider window provider)
    (gtk:widget-add-css-class window "aspect-frame-demo")
    ;; Set some values on the scale
    (setf (gtk:scale-draw-value scale) t)
    (setf (gtk:scale-digits scale) 2)
    (setf (gtk:range-value scale) 1.5)
    ;; Bind properties
    (g:object-bind-property (gtk:range-adjustment scale) "value"
                            frame2 "ratio"
                            :default)
    ;; Put widgets in the boxes and present the window
    (gtk:box-append hbox frame1)
    (gtk:box-append hbox frame2)
    (gtk:box-append vbox hbox)
    (gtk:box-append vbox
                    (g:object-new "GtkLabel"
                                  :use-markup t
                                  :margin-top 18
                                  :label
                                  (format nil "<b>Control the aspect ratio ~
                                              of the label</b>")))
    (gtk:box-append vbox scale)
    (gtk:window-present window)))
