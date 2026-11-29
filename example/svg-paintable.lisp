;;;; SVG Paintable
;;;;
;;;; This demo shows using a <b>gtk:svgy</b> paintable to display an SVG image
;;;; in a GtkPicture that can be scaled by resizing the window.
;;;;
;;;; 2026-10-28

(in-package :gtk4-example)

(defun do-svg-paintable (&optional application)
  (let* ((button (gtk:button-new-with-mnemonic "_Open"))
         (header (make-instance 'gtk:header-bar))
         (path "/svg/org.gtk.gtk4.NodeEditor.Devel.svg")
         (paintable (gtk:svg-new-from-resource path))
         (image (make-instance 'gtk:picture
                               :paintable paintable
                               :width-request 16
                               :height-request 16))
         (window (make-instance 'gtk:window
                                :application application
                                :child image
                                :title "SVG Paintable"
                                :titlebar header
                                :default-width 320
                                :default-height 320)))
    (g:signal-connect button "clicked"
        (lambda (button)
          (let* ((filter (gtk:file-filter-new))
                 (filters (g:list-store-new "GtkFileFilter"))
                 (dialog (make-instance 'gtk:file-dialog
                                        :title "Open SVG image"
                                        :filters filters)))
            ;; Add MIME types
            (gtk:file-filter-add-mime-type filter "image/svg+xml")
            (gtk:file-filter-add-mime-type filter "image/x-gtk-path-animation")
            (gtk:file-filter-add-pattern filter "*.gpa")
            ;; ADD filter to filters
            (g:list-store-append filters filter)
            ;; Create an dopen file dialog
            (gtk:file-dialog-open dialog (gtk:widget-root button) nil
                    (lambda (source result)
                      (let ((file (gtk:file-dialog-open-finish source result)))
                        (when file
                          (let* ((bytes (g:file-load-bytes file nil))
                                 (paintable (gtk:svg-new-from-bytes bytes))
                                 (image (make-instance 'gtk:picture
                                                       :paintable paintable)))
                            (setf (gtk:window-child window) image)))))))))
    ;; Pack header and present window
    (gtk:header-bar-pack-start header button)
    (gtk:window-present window)))
