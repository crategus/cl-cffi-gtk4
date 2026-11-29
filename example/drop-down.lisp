;;;; Drop Down
;;;;
;;;; The <tt>gtk:drop-down</tt> widget is a widget that allows the user to
;;;; choose an item from a list of options. The <tt>gtk:drop-down</tt> widget
;;;; displays the selected choice.
;;;;
;;;; The options are given to the <tt>gtk:drop-down</tt> widget in the form of
;;;; a <tt>g:list-model</tt> object, and how the individual options are
;;;; represented is determined by a <tt>gtk:list-item-factory</tt> object. The
;;;; default factory displays simple strings.
;;;;
;;;; The <tt>gtk:drop-down</tt> widget knows how to obtain strings from the
;;;; items in a <tt>gtk:string-list</tt> object. For other models, you have to
;;;; provide an expression to find the strings via the
;;;; <tt>gtk:drop-down-expression</tt> function.
;;;;
;;;; The <tt>gtk:drop-down</tt> widget can optionally allow search in the popup,
;;;; which is useful if the list of options is long. To enable the search entry,
;;;; use the <tt>gtk:drop-down-enable-search</tt> function.
;;;;
;;;; 2026-09-06

(in-package :gtk4-example)

(gobject:define-gobject-subclass "StringHolder" string-holder
  (:superclass g:object
   :export t
   :interfaces nil)
  ((title
    string-holder-title
    "title" "gchararray" t t)
   (icon
    string-holder-icon
    "icon" "gchararray" t t)
   (description
    string-holder-description
    "description" "gchararray" t t)))

(defun string-holder-new (title icon description)
  (make-instance 'string-holder
                 :title title
                 :icon icon
                 :description description))

(defun selected-item-changed (dropdown pspec item)
  (declare (ignore pspec))
  (let ((checkmark (g:object-data item "checkmark")))
    (if (eq (gtk:drop-down-selected-item dropdown) (gtk:list-item-item item))
        (setf (gtk:widget-opacity checkmark) 1.0)
        (setf (gtk:widget-opacity checkmark) 0.0))))

(defun strings-factory-new (dropdown full)
  (let ((factory (gtk:signal-list-item-factory-new)))
    (if full
        ;; STRINGS_SETUP_ITEM_FULL
        (g:signal-connect factory "setup"
            (lambda (factory item)
              (declare (ignore factory))
              (let ((image (make-instance 'gtk:image))
                    (title (make-instance 'gtk:label
                                          :xalign 0.0))
                    (description (make-instance 'gtk:label
                                                :xalign 0.0))
                    (checkmark (gtk:image-new-from-icon-name "object-select-symbolic"))
                    (box (gtk:box-new :horizontal 10))
                    (box2 (gtk:box-new :vertical 2)))
                (gtk:widget-add-css-class description "dim-label")
                (gtk:box-append box image)
                (gtk:box-append box box2)
                (gtk:box-append box2 title)
                (gtk:box-append box2 description)
                (gtk:box-append box checkmark)
                (setf (g:object-data item "title") title)
                (setf (g:object-data item "image") image)
                (setf (g:object-data item "description") description)
                (setf (g:object-data item "checkmark") checkmark)
                (setf (gtk:list-item-child item) box))))
        ;; STRINGS_SETUP_ITEM_SINGLE_LINE
        (g:signal-connect factory "setup"
            (lambda (factory item)
              (declare (ignore factory))
              (let* ((box (make-instance 'gtk:box
                                         :orientation :horizontal
                                         :spacing 10))
                     (image (make-instance 'gtk:image))
                     (title (make-instance 'gtk:label
                                           :label ""
                                           :xalign 0.0))
                     (checkmark (make-instance 'gtk:image
                                               :icon-name
                                               "object-select-symbolic")))
                (gtk:box-append box image)
                (gtk:box-append box title)
                (gtk:box-append box checkmark)
                (setf (g:object-data item "title") title)
                (setf (g:object-data item "image") image)
                (setf (g:object-data item "checkmark") checkmark)
                (setf (gtk:list-item-child item) box)))))
    ;; STRINGS_BIND_ITEM
    (g:signal-connect factory "bind"
        (lambda (factory item)
          (declare (ignore factory))
          (let* ((holder (gtk:list-item-item item))
                 (title (g:object-data item "title"))
                 (image (g:object-data item "image"))
                 (description (g:object-data item "description"))
                 (checkmark (g:object-data item "checkmark")))
            (setf (gtk:label-label title) (string-holder-title holder))
            (when (and image (string-holder-icon holder))
              (gtk:image-set-from-icon-name image (string-holder-icon holder))
              (setf (gtk:widget-visible image) t))
            (when (and description (string-holder-description holder))
              (setf (gtk:label-label description)
                    (string-holder-description holder))
              (setf (gtk:widget-visible description) t))
            (let ((popup (gtk:widget-ancestor title "GtkPopover")))
              (if (and popup (gtk:widget-is-ancestor popup dropdown))
                  (progn
                    (setf (gtk:widget-visible checkmark) t)
                    (setf (g:object-data item "handlerid")
                          (g:signal-connect dropdown "notify::selected-item"
                            (lambda (dropdown pspec)
                              (selected-item-changed dropdown pspec item))))
                    (selected-item-changed dropdown nil item))
                  (setf (gtk:widget-visible checkmark) nil))))))
    ;; STRINGS_UNBIND_ITEM
    ;; TODO: The handler-id is stored on the item. This is a workaround.
    ;; Consider to improve the implementation of signals.
    (g:signal-connect factory "unbind"
        (lambda (factory item)
          (declare (ignore factory))
          (let ((handlerid (g:object-data item "handlerid")))
            (when handlerid
              (g:signal-handler-disconnect dropdown handlerid)))))
    factory))

(defun strings-model-new (titles icons descriptions)
  (let ((store (g:list-store-new "GObject")))
    (iter (for title in titles)
          (for icon = (pop icons))
          (for description = (pop descriptions))
          (g:list-store-append store
                               (make-instance 'string-holder
                                              :title title
                                              :icon icon
                                              :description description)))
    store))

(defun drop-down-new-from-strings (titles icons descriptions)
  (let* ((model (strings-model-new titles icons descriptions))
         (dropdown (make-instance 'gtk:drop-down
                                  :model model))
         (factory (strings-factory-new dropdown nil))
         (list-factory (when (and icons descriptions)
                         (strings-factory-new dropdown t))))
    (setf (gtk:drop-down-factory dropdown) factory)
    (setf (gtk:drop-down-list-factory dropdown) list-factory)
    dropdown))

(defun do-drop-down (&optional application)
  (let* ((times '("1 minute" "2 minutes" "5 minutes" "20 minutes"))
         (minutes '("1 minute" "2 minutes" "5 minutes" "10 minutes" "15 minutes"
                    "20 minutes" "25 minutes" "30 minutes" "35 minutes"
                    "40 minutes" "45 minutes" "50 minutes" "55 minutes"))
         (hours '("1 hour" "2 hours" "3 hours" "5 hours" "6 hours" "7 hours"
                  "8 hours" "9 hours" "10 hours" "11 hours" "12 hours"))
         (titles '("Digital Output" "Headphones" "Digital Output"
                   "Analog Output"))
         (icons '("audio-card-symbolic" "audio-headphones-symbolic"
                  "audio-card-symbolic" "audio-card-symbolic"))
         (descriptions '("Built-in Audio"
                         "Built-in audio"
                         "Thinkpad Tunderbolt 3 Dock USB Audio"
                         "Thinkpad Tunderbolt 3 Dock USB Audio"))
         (hbox (make-instance 'gtk:box
                              :orientation :horizontal
                              :margin-start 20
                              :margin-end 20
                              :margin-top 20
                              :margin-bottom 20
                              :spacing 20))
         (window (make-instance 'gtk:window
                                :application application
                                :child hbox
                                :title "Drop Down Widget"
                                :resizeable nil)))
    ;; Various dropdowns
    (let ((label (make-instance 'gtk:label
                                :label "Drop Downs"))
           (box (make-instance 'gtk:box
                               :orientation :vertical
                               :spacing 10)))
      (gtk:widget-add-css-class label "title-4")
      (gtk:box-append box label)
      (gtk:box-append hbox box)

      ;; Basic dropdown
      (let ((button (drop-down-new-from-strings times nil nil)))
        (gtk:box-append box button))

      ;; Dropdown using a GtkEnumList
      (let ((button (gtk:drop-down-new
                        (gtk:enum-list-new "GtkLicense")
                        (gtk:property-expression-new "GtkEnumListItem"
                                                     nil
                                                     "nick"))))
        (gtk:box-append box button))

      ;; Dropdown using an expression to obtain strings
      (let* ((minutes (gtk:string-list-new minutes))
             (hours (gtk:string-list-new hours))
             (store (g:list-store-new "GListModel"))
             (model (gtk:flatten-list-model-new store))
             (expression (gtk:property-expression-new "GtkStringObject" nil "string"))
             (factory (gtk:signal-list-item-factory-new))
             (button (gtk:drop-down-new model expression)))
        (g:list-store-append store minutes)
        (g:list-store-append store hours)
        (setf (gtk:drop-down-enable-search button) t)
        (setf (gtk:drop-down-header-factory button) factory)
        (g:signal-connect factory "setup"
                (lambda (factory item)
                  (declare (ignore factory))
                  (let ((child (make-instance 'gtk:label
                                              :xalign 0.0
                                              :use-markup t
                                              :margin-top 12
                                              :margin-botton 12)))
                    (setf (gtk:list-header-child item) child))))
        (g:signal-connect factory "bind"
                (lambda (factory item)
                  (declare (ignore factory))
                  (let ((child (gtk:list-header-child item))
                        (item (gtk:list-header-item item)))
                    (if (search "hour" (gtk:string-object-string item))
                        (setf (gtk:label-label child) "<big><b>Hours</b></big>")
                        (setf (gtk:label-label child)
                              "<big><b>Minutes</b></big>")))))
        (gtk:box-append box button))

      ;; Dropdown with a separate list factory
      (let ((button (drop-down-new-from-strings titles icons descriptions)))
        (gtk:box-append box button)))

    ;; Dropdowns with Suggestions
    (let ((label (gtk:label-new "Suggestions"))
          (box (make-instance 'gtk:box
                              :orientation :vertical
                              :spacing 10)))
      (gtk:widget-add-css-class label "title-4")
      (gtk:box-append box label)
      (gtk:box-append hbox (gtk:separator-new :vertical))
      (gtk:box-append hbox box)
      ;; TODO: Implement suggestions
      (gtk:box-append box (gtk:label-new "TODO: Implement suggestions.")))

    (gtk:window-present window)))
