;;;; SVG Widget
;;;;
;;;; This demo uses a <b>gtk:svg-widget</b> widget to display a scalable,
;;;; animated, interactive SVG image.
;;;;
;;;; Hover over the faces of the cube to see tooltips, click on them to activate
;;;; links. Keyboard navigation with Tab and Enter works as well.
;;;;
;;;; 2026-10-28

(in-package :gtk4-example)

(defun show-file-open (button window)
  (let* ((filter (gtk:file-filter-new))
         (filters (g:list-store-new "GtkFileFilter"))
         (dialog (make-instance 'gtk:file-dialog
                                :title "Open SVG"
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
                  (let ((svg (gtk:window-child window))
                        (bytes (g:file-load-bytes file nil)))
                    (gtk:svg-widget-load-from-bytes svg bytes))))))))

(defun activate-cb (widget id url window)
  (declare (ignore id))
  (when (and url (uiop:string-prefix-p "http://" url))
    (let ((launcher (gtk:uri-launcher-new url)))
      (gtk:uri-launcher-launch launcher window nil
              (lambda (source result)
                (unless (gtk:uri-launcher-launch-finish source result)
                  (let ((dialog (gtk:alert-dialog-new "Opening ~a failed." url)))
                    (gtk:alert-dialog-show dialog window))))))))

(defun do-svg-widget (&optional application)
  (let* ((header (make-instance 'gtk:header-bar))
         (svg (make-instance 'gtk:svg-widget
                             :resource "/svg/gtk-logo-interactive.svg"
                             :has-tooltip t))
         (window (make-instance 'gtk:window
                                :application application
                                :child svg
                                :titlebar header
                                :title "SVG Widget"
                                :default-width 320
                                :default-height 320)))
    ;; Button for dialog file open
    (let ((button (gtk:button-new-with-mnemonic "_Open")))
      (gtk:header-bar-pack-start header button)
      (g:signal-connect button "clicked"
                        (lambda (button)
                          (show-file-open button window))))
    ;; Open a website
    (g:signal-connect svg "activate"
                      (lambda (svg id href)
                        (activate-cb svg id href window)))
    ;; Present window
    (gtk:window-present window)))
