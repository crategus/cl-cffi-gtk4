;;;; Menu button with model
;;;;
;;;; This example shows two menu buttons that use a menu model. The first menu
;;;; button features radio buttons to select a color. The second menu button
;;;; illustrates check buttons and the implementation of a callback function
;;;; for the selected item.
;;;;
;;;; 2026-12-21

(in-package :gtk4-example)

(defun do-menu-button-model (&optional application)
  (let* ((path "/menu-button/menu-button-model.ui")
         (builder (gtk:builder-new-from-resource path))
         (window (gtk:builder-object builder "window1"))
         ;; Define action entries
         (entries `(("color" nil "s" "'red'" nil)
                    ("chocolate" nil nil "true")
                    ("vanilla" nil nil "false")
                    ("sprinkles"
                     ,(lambda (action pspec)
                        (declare (ignore action pspec))
                        (let ((dialog (g:object-new "GtkAlertDialog"
                                                    :message
                                                    "Callback function invoked"
                                                    :detail
                                                    "Add sprinkles selected."
                                                    :modal t)))
                          (gtk:alert-dialog-show dialog window))))))
         (actions (g:simple-action-group-new)))
    ;; Set action entries
    (setf (gtk:window-application window) application)
    (g:action-map-add-action-entries actions entries)
    (gtk:widget-insert-action-group window "win" actions)
    ;; Present window
    (gtk:window-present window)))
