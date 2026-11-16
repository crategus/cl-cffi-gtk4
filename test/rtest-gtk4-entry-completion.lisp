(in-package :gtk-test)

(def-suite gtk-entry-completion :in gtk-deprecated)
(in-suite gtk-entry-completion)

;;; --- Types and Values -------------------------------------------------------

;;;     GtkEntryCompletion

(test gtk-entry-completion-class
  ;; Check type
  (is (g:type-is-object "GtkEntryCompletion"))
  ;; Check registered name
  (is (eq 'gtk:entry-completion
          (glib:symbol-for-gtype "GtkEntryCompletion")))
  ;; Check type initializer
  (is (eq (g:gtype "GtkEntryCompletion")
          (g:gtype (cffi:foreign-funcall "gtk_entry_completion_get_type" :size))))
  ;; Check parent
  (is (eq (g:gtype "GObject")
          (g:type-parent "GtkEntryCompletion")))
  ;; Check children
  (is (equal '()
             (glib-test:list-children "GtkEntryCompletion")))
  ;; Check interfaces
  (is (equal '("GtkCellLayout" "GtkBuildable")
             (glib-test:list-interfaces "GtkEntryCompletion")))
  ;; Check properties
  (is (equal '("cell-area" "inline-completion" "inline-selection"
               "minimum-key-length" "model" "popup-completion" "popup-set-width"
               "popup-single-match" "text-column")
             (glib-test:list-properties "GtkEntryCompletion")))
  ;; Check signals
  (is (equal '("cursor-on-match" "insert-prefix" "match-selected" "no-matches")
             (glib-test:list-signals "GtkEntryCompletion")))
  ;; Check class definition
  (is (equal '(GOBJECT:DEFINE-GOBJECT "GtkEntryCompletion" GTK:ENTRY-COMPLETION
                      (:SUPERCLASS G:OBJECT
                       :EXPORT T
                       :INTERFACES ("GtkBuildable" "GtkCellLayout")
                       :TYPE-INITIALIZER "gtk_entry_completion_get_type")
                      ((CELL-AREA ENTRY-COMPLETION-CELL-AREA
                        "cell-area" "GtkCellArea" T NIL)
                       (INLINE-COMPLETION ENTRY-COMPLETION-INLINE-COMPLETION
                        "inline-completion" "gboolean" T T)
                       (INLINE-SELECTION ENTRY-COMPLETION-INLINE-SELECTION
                        "inline-selection" "gboolean" T T)
                       (MINIMUM-KEY-LENGTH ENTRY-COMPLETION-MINIMUM-KEY-LENGTH
                        "minimum-key-length" "gint" T T)
                       (MODEL ENTRY-COMPLETION-MODEL
                        "model" "GtkTreeModel" T T)
                       (POPUP-COMPLETION ENTRY-COMPLETION-POPUP-COMPLETION
                        "popup-completion" "gboolean" T T)
                       (POPUP-SET-WIDTH ENTRY-COMPLETION-POPUP-SET-WIDTH
                        "popup-set-width" "gboolean" T T)
                       (POPUP-SINGLE-MATCH ENTRY-COMPLETION-POPUP-SINGLE-MATCH
                        "popup-single-match" "gboolean" T T)
                       (TEXT-COLUMN ENTRY-COMPLETION-TEXT-COLUMN
                        "text-column" "gint" T T)))
             (gobject:get-gtype-definition "GtkEntryCompletion"))))

;;; --- Signals ----------------------------------------------------------------

;;;     cursor-on-match

(test gtk-entry-completion-cursor-on-match-signal
  (let* ((name "cursor-on-match")
         (gtype (g:gtype "GtkEntryCompletion"))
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
    (is (equal '("GtkTreeModel" "GtkTreeIter")
               (mapcar #'g:type-name (g:signal-query-param-types query))))))

;;;     insert-prefix

(test gtk-entry-completion-insert-prefix-signal
  (let* ((name "insert-prefix")
         (gtype (g:gtype "GtkEntryCompletion"))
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
    (is (equal '("gchararray")
               (mapcar #'g:type-name (g:signal-query-param-types query))))))

;;;     match-selected

(test gtk-entry-completion-macht-selected-signal
  (let* ((name "match-selected")
         (gtype (g:gtype "GtkEntryCompletion"))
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
    (is (equal '("GtkTreeModel" "GtkTreeIter")
               (mapcar #'g:type-name (g:signal-query-param-types query))))))

;;;     no-matches

(test gtk-entry-completion-no-matches-signal
  (let* ((name "no-matches")
         (gtype (g:gtype "GtkEntryCompletion"))
         (query (g:signal-query (g:signal-lookup name gtype))))
    ;; Retrieve name and gtype
    (is (string= name (g:signal-query-signal-name query)))
    (is (eq gtype (g:signal-query-owner-type query)))
    ;; Check flags
    (is (equal '(:RUN-LAST)
               (sort (g:signal-query-signal-flags query) #'string<)))
    ;; Check return type
    (is (eq (g:gtype "void") (g:signal-query-return-type query)))
    ;; Check parameter types
    (is (equal '()
               (mapcar #'g:type-name (g:signal-query-param-types query))))))

;;; --- Properties -------------------------------------------------------------

(test gtk-entry-completion-properties
  (let ((glib-sys:*warn-deprecated* nil))
    (when *first-run-testsuite*
      (glib-test:with-check-memory (completion :strong 1)
        (is (typep (setf completion
                         (make-instance 'gtk:entry-completion)) 'gtk:entry-completion))
        (is (typep (gtk:entry-completion-cell-area completion) 'gtk:cell-area-box))
        (is-false (gtk:entry-completion-inline-completion completion))
        (is-false (gtk:entry-completion-inline-selection completion))
        (is (= 1 (gtk:entry-completion-minimum-key-length completion)))
        (is-false (gtk:entry-completion-model completion))
        (is-true (gtk:entry-completion-popup-completion completion))
        (is-true (gtk:entry-completion-popup-set-width completion))
        (is-true (gtk:entry-completion-popup-single-match completion))
        (is (= -1 (gtk:entry-completion-text-column completion)))))))

;;; --- Functions --------------------------------------------------------------

;;;     GtkEntryCompletionMatchFunc

;;;     gtk_entry_completion_new

(test gtk-entry-completion-new
  (let ((glib-sys:*warn-deprecated* nil))
    (when *first-run-testsuite*
      (glib-test:with-check-memory (completion :strong 1)
        (is (typep (setf completion
                         (gtk:entry-completion-new)) 'gtk:entry-completion))))))

;;;     gtk_entry_completion_new_with_area

(test gtk-entry-completion-new-with-area
  (let ((glib-sys:*warn-deprecated* nil))
    (when *first-run-testsuite*
      (glib-test:with-check-memory ((area :ref 4) completion :strong 1)
        (is (typep (setf area (gtk:cell-area-box-new)) 'gtk:cell-area-box))
        (is (typep (setf completion
                         (gtk:entry-completion-new-with-area area))
                   'gtk:entry-completion))
      (is (eq area
              (gtk:entry-completion-cell-area completion)))))))

;;;     gtk_entry_completion_get_entry

(test gtk-entry-completion-entry-entry
  (let ((glib-sys:*warn-deprecated* nil))
    (when *first-run-testsuite*
      (glib-test:with-check-memory (entry completion :strong 1)
        (is (typep (setf completion
                         (gtk:entry-completion-new)) 'gtk:entry-completion))
        (is-false (gtk:entry-completion-entry completion))
        ;; Set completion on an entry widget
        (is (typep (setf entry (gtk:entry-new)) 'gtk:entry))
        (is (eq completion (setf (gtk:entry-completion entry) completion)))
        (is (eq entry (gtk:entry-completion-entry completion)))
        ;; Remove references
        (is-false (setf (gtk:entry-completion entry) nil))))))

;;;     gtk_entry_completion_set_match_func
;;;     gtk_entry_completion_compute_prefix
;;;     gtk_entry_completion_complete
;;;     gtk_entry_completion_get_completion_prefix
;;;     gtk_entry_completion_insert_prefix

;;; 2026-10-02
