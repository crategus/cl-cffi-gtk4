(in-package :gtk-test)

(def-suite gtk-overlay :in gtk-layout-widgets)
(in-suite gtk-overlay)

;;; --- Types and Values -------------------------------------------------------

;;;     GtkOverlay

(test gtk-overlay-class
  ;; Check type
  (is (g:type-is-object "GtkOverlay"))
  ;; Check registered name
  (is (eq 'gtk:overlay
          (glib:symbol-for-gtype "GtkOverlay")))
  ;; Check type initializer
  (is (eq (g:gtype "GtkOverlay")
          (g:gtype (cffi:foreign-funcall "gtk_overlay_get_type" :size))))
  ;; Check parent
  (is (eq (g:gtype "GtkWidget")
          (g:type-parent "GtkOverlay")))
  ;; Check children
  (is (equal '()
             (glib-test:list-children "GtkOverlay")))
  ;; Check interfaces
  (is (equal '("GtkAccessible" "GtkBuildable" "GtkConstraintTarget")
             (glib-test:list-interfaces "GtkOverlay")))
  ;; Check properties
  (is (equal '("child")
             (glib-test:list-properties "GtkOverlay")))
  ;; Check signals
  (is (equal '("get-child-position")
             (glib-test:list-signals "GtkOverlay")))
  ;; Check CSS name
  (is (string= "overlay"
               (gtk:widget-class-css-name "GtkOverlay")))
  ;; Check accessible role
  (is (eq :WIDGET (gtk:widget-class-accessible-role "GtkOverlay")))
  ;; Check class definition
  (is (equal '(GOBJECT:DEFINE-GOBJECT "GtkOverlay" GTK:OVERLAY
                      (:SUPERCLASS GTK:WIDGET
                       :EXPORT T
                       :INTERFACES
                       ("GtkAccessible" "GtkBuildable" "GtkConstraintTarget")
                       :TYPE-INITIALIZER "gtk_overlay_get_type")
                      ((CHILD OVERLAY-CHILD "child" "GtkWidget" T T)))
             (gobject:get-gtype-definition "GtkOverlay"))))

;;; --- Signals ----------------------------------------------------------------

(test gtk-overlay-get-child-position-signal
  (let* ((name "get-child-position")
         (gtype (g:gtype "GtkOverlay"))
         (query (g:signal-query (g:signal-lookup name gtype))))
    ;; Retrieve name and gtype
    (is (string= name (g:signal-query-signal-name query)))
    (is (eq gtype (g:signal-query-owner-type query)))
    ;; Check flags
    (is (equal '(:RUN-LAST)
               (sort (g:signal-query-signal-flags query) #'string<)))
    ;; Check return type
    (is (eq (g:gtype "gboolean") (g:signal-query-return-type query)))
    ;; Check parameter types
    (is (equal '("GtkWidget" "GdkRectangle")
               (mapcar #'g:type-name (g:signal-query-param-types query))))))

;; FIXME: The rectangle is not filled with values in the signal handler
#+nil
(test gtk-overlay-get-child-position-signal.1
  (glib-test:with-check-memory (overlay child)
    (let ((rect (gdk:rectangle-new :width 200 :height 100)))

      (setf overlay (make-instance 'gtk:overlay
                                   :child (make-instance 'gtk:button)))
      (setf child (gtk:overlay-child overlay))

      (g:signal-connect overlay "get-child-position"
              (lambda (overlay widget allocation)
                (format t "in GET-CHILD-POSITION~%")
                (format t "      overlay : ~a~%" overlay)
                (format t "       widget : ~a~%" widget)
                (format t "   allocation : ~a~%" allocation)

                (setf (gdk:rectangle-x allocation) 20)
                (setf (gdk:rectangle-y allocation) 10)

                (is-false allocation)

                gdk:+event-stop+))

      (g:signal-emit overlay "get-child-position" child rect)

      (is-false rect)

      (is-false (setf (gtk:overlay-child overlay) nil))

)))

;;; --- Properties -------------------------------------------------------------

(test gtk-overlay-child.1
  (glib-test:with-check-memory (overlay child)
    (is (typep (setf overlay
                     (make-instance 'gtk:overlay
                                    :child (make-instance 'gtk:box)))
               'gtk:overlay))
    (is (typep (setf child
                     (gtk:overlay-child overlay)) 'gtk:box))
    ;; Remove references
    (is-false (setf (gtk:overlay-child overlay) nil))))

(test gtk-overlay-child.2
  (glib-test:with-check-memory (overlay child)
    (is (typep (setf child (make-instance 'gtk:paned)) 'gtk:paned))
    (is (typep (setf overlay
                     (make-instance 'gtk:overlay :child child)) 'gtk:overlay))
    ;; Remove references
    (is-false (setf (gtk:overlay-child overlay) nil))))

;;; --- Functions --------------------------------------------------------------

;;;     gtk_overlay_new

(test gtk-overlay-new
  (glib-test:with-check-memory (overlay)
    ;; Create with constructor function
    (is (typep (setf overlay (gtk:overlay-new)) 'gtk:overlay))
    (is-false (gtk:overlay-child overlay))
    ;; Create with make-instance
    (is (typep (setf overlay (make-instance 'gtk:overlay)) 'gtk:overlay))
    (is-false (gtk:overlay-child overlay))
    ;; Create with g:object-new
    (is (typep (setf overlay (g:object-new "GtkOverlay")) 'gtk:overlay))
    (is-false (gtk:overlay-child overlay))))

;;;     gtk_overlay_add_overlay
;;;     gtk_overlay_remove_overlay

(test gtk-overlay-add/remove-overlay
  (glib-test:with-check-memory (overlay button label)
    (is (typep (setf overlay
                     (make-instance 'gtk:overlay
                                    :child (make-instance 'gtk:box)))
              'gtk:overlay))
    (is (typep (setf button (make-instance 'gtk:button)) 'gtk:button))
    (is (typep (setf label (make-instance 'gtk:label)) 'gtk:label))
    ;; Check ref count for the overlay widgets
    (is (= 1 (g:object-ref-count button)))
    (is (= 1 (g:object-ref-count label)))
    ;; Add overlay widgets
    (is-false (gtk:overlay-add-overlay overlay button))
    (is-false (gtk:overlay-add-overlay overlay label))
    ;; Ref count now 2
    (is (= 2 (g:object-ref-count button)))
    (is (= 2 (g:object-ref-count label)))
    ;; Remove overlay widgets
    (is-false (gtk:overlay-remove-overlay overlay button))
    (is-false (gtk:overlay-remove-overlay overlay label))
    ;; Ref count now 1 again
    (is (= 1 (g:object-ref-count button)))
    (is (= 1 (g:object-ref-count label)))
    ;; Remove references
    (is-false (setf (gtk:overlay-child overlay) nil))))

;;;     gtk_overlay_get_measure_overlay
;;;     gtk_overlay_set_measure_overlay

(test gtk-overlay-measure-overlay
  (glib-test:with-check-memory (overlay button label)
    (is (typep (setf overlay
                     (make-instance 'gtk:overlay
                                    :child (make-instance 'gtk:box)))
               'gtk:overlay))
    (is (typep (setf button (make-instance 'gtk:button)) 'gtk:button))
    (is (typep (setf label (make-instance 'gtk:label)) 'gtk:label))
    (is-false (gtk:overlay-add-overlay overlay button))
    (is-false (gtk:overlay-add-overlay overlay label))
    (is-false (gtk:overlay-measure-overlay overlay button))
    (is-false (gtk:overlay-measure-overlay overlay label))
    (is-true (setf (gtk:overlay-measure-overlay overlay button) t))
    (is-true (gtk:overlay-measure-overlay overlay button))
    (is-true (setf (gtk:overlay-measure-overlay overlay label) t))
    (is-true (gtk:overlay-measure-overlay overlay label))
    ;; Remove references
    (is-false (gtk:overlay-remove-overlay overlay button))
    (is-false (gtk:overlay-remove-overlay overlay label))
    (is-false (setf (gtk:overlay-child overlay) nil))))

;;;     gtk_overlay_get_clip_overlay
;;;     gtk_overlay_set_clip_overlay

(test gtk-overlay-clip-overlay
  (glib-test:with-check-memory (overlay button label)
    (is (typep (setf overlay
                     (make-instance 'gtk:overlay
                                    :child (make-instance 'gtk:box)))
               'gtk:overlay))
    (is (typep (setf button (make-instance 'gtk:button)) 'gtk:button))
    (is (typep (setf label (make-instance 'gtk:label)) 'gtk:label))
    (is-false (gtk:overlay-add-overlay overlay button))
    (is-false (gtk:overlay-add-overlay overlay label))
    (is-false (gtk:overlay-clip-overlay overlay button))
    (is-false (gtk:overlay-clip-overlay overlay label))
    (is-true (setf (gtk:overlay-clip-overlay overlay button) t))
    (is-true (gtk:overlay-clip-overlay overlay button))
    (is-true (setf (gtk:overlay-clip-overlay overlay label) t))
    (is-true (gtk:overlay-clip-overlay overlay label))
    ;; Remove references
    (is-false (gtk:overlay-remove-overlay overlay button))
    (is-false (gtk:overlay-remove-overlay overlay label))
    (is-false (setf (gtk:overlay-child overlay) nil))))

;;; 2026-10-17
