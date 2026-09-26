;;;; Path Fill and Stroke
;;;;
;;;; This demo shows how to use GskPath to draw shapes that are (a bit) more
;;;; complex than a rounded rectangle.
;;;;
;;;; It also demonstrates printing to a stream with GtkPrintDialog.
;;;;
;;;; Finally, it shows how to use GtkPopoverBin to add a context menu to a
;;;; widget that does not have one.
;;;;
;;;; 2026-09-04

(in-package :gtk4-example)

(gobject:define-gobject-subclass "LogoPaintable" logo-paintable
  (:superclass g:object
   :export t
   :interfaces ("GdkPaintable"))
  ((width
    logo-paintable-width
    "width" "gint" t t)
   (height
    logo-paintable-height
    "height" "gint" t t)
   (stroke-path
    logo-paintable-stroke-path
    "stroke-path" "GskPath" t t)
   (stroke1
    logo-paintable-stroke1
    "stroke1" "GskStroke" t t)
   (stroke2
    logo-paintable-stroke2
    "stroke2" "GskStroke" t t)
   (stroke-color
    logo-paintable-stroke-color
    "stroke-color" "GdkRGBA" t t)
   (:cl
    path
    :accessor logo-paintable-path
    :initform (make-array 3 :initial-element ""))
   (:cl
    color
    :accessor logo-paintable-color
    :initform (make-array 3 :initial-element (gdk:rgba-new)))))

(defmethod gdk:paintable-snapshot-impl
       ((paintable logo-paintable) snapshot width height)
  (graphene:with-rect (bounds)
    (dotimes (i 3)
      (gtk:snapshot-push-fill snapshot
                              (aref (logo-paintable-path paintable) i)
                              :winding)
      (gtk:snapshot-append-color snapshot
                                 (aref (logo-paintable-color paintable) i)
                                 (graphene:rect-init bounds 0 0 width height))
      (gtk:snapshot-pop snapshot)
    )
    (dotimes (i 3)
      (gtk:snapshot-push-stroke snapshot
                                (logo-paintable-stroke-path paintable)
                                (logo-paintable-stroke1 paintable))
      (gtk:snapshot-append-color snapshot
                                 (logo-paintable-stroke-color paintable)
                                 (graphene:rect-init bounds 0 0 width height))
      (gtk:snapshot-pop snapshot)
    )
    (gtk:snapshot-push-stroke snapshot
                              (logo-paintable-stroke-path paintable)
                              (logo-paintable-stroke2 paintable))
    (gtk:snapshot-append-color snapshot
                               (logo-paintable-stroke-color paintable)
                               (graphene:rect-init bounds 0 0 width height))
    (gtk:snapshot-pop snapshot)
 ))

(defmethod gdk:paintable-get-flags-impl
           ((paintable logo-paintable))
  '(:static-size :static-contents))

(defmethod gdk:paintable-get-intrinsic-width-impl
           ((paintable logo-paintable))
  (logo-paintable-width paintable))

(defmethod gdk:paintable-get-intrinsic-height-impl
           ((paintable logo-paintable))
  (logo-paintable-height paintable))

;;; ----------------------------------------------------------------------------

(defun logo-paintable-new ()
  (let ((path "m50.6,51.3 -47.3,14 z l33,23 z v-50")
        (path0 "m3.12,66.17 -2.06,-51.46 32.93,24.7 v55.58 l-30.87,-28.82 z")
        (path1 "m34,95 49.4,-20.58 4.12,-51.46 -53.52,16.47 v55.58 z")
        (path2 "m1.06,14.71 32.93,24.7 53.52,-16.47 -36.75,-21.88 -49.7,13.65 z")
        (paintable (make-instance 'logo-paintable))
       )

    (setf (aref (logo-paintable-path paintable) 0) (gsk:path-parse path0))
    (setf (aref (logo-paintable-path paintable) 1) (gsk:path-parse path1))
    (setf (aref (logo-paintable-path paintable) 2) (gsk:path-parse path2))

    (setf (aref (logo-paintable-color paintable) 0) (gdk:rgba-parse "#e40000"))
    (setf (aref (logo-paintable-color paintable) 1) (gdk:rgba-parse "#7fe719"))
    (setf (aref (logo-paintable-color paintable) 2) (gdk:rgba-parse "#729fcf"))

    (setf (logo-paintable-stroke-path paintable) (gsk:path-parse path))

    (setf (logo-paintable-stroke1 paintable) (gsk:stroke-new 2.12))
    (setf (logo-paintable-stroke2 paintable) (gsk:stroke-new 1.25))

    (setf (logo-paintable-stroke-color paintable) (gdk:rgba-parse "#ffffff"))

    (graphene:with-rects (bounds bounds2)
      (gsk:path-stroke-bounds (aref (logo-paintable-path paintable) 0)
                              (logo-paintable-stroke1 paintable)
                              bounds)
      (gsk:path-stroke-bounds (aref (logo-paintable-path paintable) 1)
                              (logo-paintable-stroke1 paintable)
                              bounds2)
      (graphene:rect-union bounds bounds2 bounds)
      (gsk:path-stroke-bounds (aref (logo-paintable-path paintable) 2)
                              (logo-paintable-stroke1 paintable)
                              bounds2)
      (graphene:rect-union bounds bounds2 bounds)
      (gsk:path-stroke-bounds (logo-paintable-stroke-path paintable)
                              (logo-paintable-stroke2 paintable)
                              bounds2)
      (graphene:rect-union bounds bounds2 bounds)

      (setf (logo-paintable-width paintable)
            (truncate (+ (graphene:rect-x bounds) (graphene:rect-width bounds))))
      (setf (logo-paintable-height paintable)
            (truncate (+ (graphene:rect-y bounds) (graphene:rect-height bounds))))
      paintable)))

;;; ----------------------------------------------------------------------------

(defun activate-print (action param)
  (declare (ignore param))
  (format t "ACTIVATE-PRINT not implemented for ~a~%" action))

(defun get-menu ()
  (let ((menu (g:menu-new)))
    (g:menu-append-item menu (g:menu-item-new "Print" "widget.print"))
    (g:menu-append-item menu (g:menu-item-new "About" "app.about"))
    menu))

(defun get-actions ()
  (let ((entries (list (list "print" #'activate-print)))
        (group (g:simple-action-group-new)))
    (g:action-map-add-action-entries group entries)
    group))

(defun do-path-fill-and-stroke (&optional application)

  (let* (
;        (path (glib-sys:sys-path "resource/ducky.png"))
;        (paintable (gdk:texture-new-from-filename path))
         (paintable (logo-paintable-new))
         (picture (make-instance 'gtk:picture
                                 :paintable paintable
                                 :content-fit :contain
                                 :can-shrink nil))

         (actions (get-actions))
         (menu (get-menu))

         (bin (make-instance 'gtk:popover-bin
                             :child picture
                             :menu-model menu
                             :handle-input t))
         (button (gtk:button-new-from-icon-name "printer-symbolic"))
         (label (gtk:label-new "Fill and Stroke"))
         (header (make-instance 'gtk:header-bar
                                :title-widget label))
         (window (make-instance 'gtk:window
                                :child bin
                                :application application
                                :resizable nil
                                :default-width 100
                                :default-height 100
                                :title "Fill and Stroke"
                                :titlebar header))
        )

     (gtk:widget-add-css-class label "title")
     (gtk:header-bar-pack-start header button)
     (gtk:widget-insert-action-group bin "widget" actions)

     (gtk:window-present window)
))

