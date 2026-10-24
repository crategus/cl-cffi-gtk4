;;;; Entry
;;;;
;;;; The <b>gtk:entry</b> widget is a single line text entry. A fairly large
;;;; set of key bindings are supported by default. If the entered text is longer
;;;; than the allocation of the widget, the widget will scroll so that the
;;;; cursor position is visible.
;;;;
;;;; When using a text entry for passwords and other sensitive information, it
;;;; can be put into "password mode" using the <b>visibility</b> property. In
;;;; this mode, entered text is displayed using an 'invisible' character.
;;;;
;;;; Additionally, the <b>gtk:entry</b> widget can show icons at either side of
;;;; the text entry. These icons can be activatable by clicking, can be set up
;;;; as drag source and can have tooltips. To add an icon, use the
;;;; <b>primary-icon-name</b> property or one of the various other properties
;;;; that set an icon from an icon name or a paintable. To trigger an action
;;;; when the user clicks an icon, connect to the <b>"icon-press"</b> signal.
;;;; To set a tooltip on the primary icon, use the
;;;; <b>primary-icon-tooltip-text</b> property or the corresponding property
;;;; for markup.
;;;;
;;;; 2026-10-24

(in-package :gtk4-example)

(defun do-entry (&optional application)
  (let* ((vbox (make-instance 'gtk:box
                              :orientation :vertical
                              :spacing 12
                              :margin-top 12
                              :margin-bottom 12
                              :margin-start 12
                              :margin-end 12))
         (window (make-instance 'gtk:window
                                :application application
                                :child vbox
                                :title "Entry Widget"
                                :default-width 250
                                :default-height 120
                                :resizable nil))
         (hbox (make-instance 'gtk:box
                              :orientation :horizontal
                              :spacing 12))
         (buffer (make-instance 'gtk:entry-buffer
                                :text "Hello"))
         (entry (make-instance 'gtk:entry
                               :buffer buffer
                               :secondary-icon-name "edit-clear-symbolic"
                               :secondary-icon-tooltip-text "Clear entry"
                               :max-length 50))
         (pos (gtk:entry-text-length entry))
         handlerid)
   ;; Handler for the "insert-text" signal
   (setf handlerid
         (g:signal-connect entry "insert-text"
                 (lambda (editable text length position)
                   (declare (ignore length))
                   (g:signal-handler-block editable handlerid)
                   (gtk:editable-insert-text editable
                                             (string-upcase text)
                                             (mem-ref position :intptr))
                   (g:signal-stop-emission editable "insert-text")
                   (g:signal-handler-unblock editable handlerid))))
    ;; Insert more text, this emits the "insert-text" signal
    (gtk:editable-insert-text entry " world" pos)
    ;; Handler for the "icon-press" signal
    (g:signal-connect entry "icon-press"
            (lambda (entry pos)
              (when (and (eq pos :secondary)
                         (gtk:editable-editable entry))
                (setf (gtk:entry-buffer-text buffer) ""))))
    ;; Add check button to toggle Editable
    (let ((check (gtk:check-button-new-with-label "Editable")))
      (setf (gtk:check-button-active check) t) ; Initial state is active
      (g:signal-connect check "toggled"
              (lambda (widget)
                (declare (ignore widget))
                (let ((active (gtk:check-button-active check)))
                  (setf (gtk:entry-secondary-icon-sensitive entry) active
                        (gtk:editable-editable entry) active))))
      (gtk:box-append hbox check))
    ;; Add check button to toggle Visible
    (let ((check (gtk:check-button-new-with-label "Visible")))
      (setf (gtk:check-button-active check) t) ; Initial state is active
      (g:signal-connect check "toggled"
              (lambda (widget)
                (declare (ignore widget))
                (setf (gtk:entry-visibility entry)
                      (gtk:check-button-active check))))
      (gtk:box-append hbox check))
    ;; Pack widgets and present window
    (gtk:box-append vbox entry)
    (gtk:box-append vbox hbox)
    (gtk:window-present window)))
