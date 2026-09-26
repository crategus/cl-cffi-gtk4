;;; ----------------------------------------------------------------------------
;;; gtk4.builder-scope.lisp
;;;
;;; The documentation in this file is taken from the GTK 4 Reference Manual
;;; version 4.22 and modified to document the Lisp binding to the GTK library,
;;; see <http://www.gtk.org>. The API documentation for the Lisp binding is
;;; available at <http://www.crategus.com/books/cl-cffi-gtk4/>.
;;;
;;; Copyright (C) 2011 - 2026 Dieter Kaiser
;;;
;;; Permission is hereby granted, free of charge, to any person obtaining a
;;; copy of this software and associated documentation files (the "Software"),
;;; to deal in the Software without restriction, including without limitation
;;; the rights to use, copy, modify, merge, publish, distribute, sublicense,
;;; and/or sell copies of the Software, and to permit persons to whom the
;;; Software is furnished to do so, subject to the following conditions:
;;;
;;; The above copyright notice and this permission notice shall be included in
;;; all copies or substantial portions of the Software.
;;;
;;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
;;; IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
;;; FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL
;;; THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
;;; LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
;;; FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
;;; DEALINGS IN THE SOFTWARE.
;;; ----------------------------------------------------------------------------
;;;
;;; GtkBuilderScope
;;;
;;;     Provides language binding support to GtkBuilder
;;;
;;; Types and Values
;;;
;;;     GtkBuilderClosureFlags                              not exported
;;;
;;;     GtkBuilderScope
;;;     GtkBuilderClScope
;;;
;;; Virtual functions for GtkBuilderScope
;;;
;;;     gtk_builder_scope_create_closure
;;;     gtk_builder_scope_get_type_from_function
;;;     gtk_builder_scope_get_type_from_name
;;; ----------------------------------------------------------------------------

(in-package :gtk)

;;; ----------------------------------------------------------------------------
;;; GtkBuilderClosureFlags                                  not exported
;;; ----------------------------------------------------------------------------

;; This is internally needed for the implementation of the
;; builder-scope-create-closure-impl method.

(gobject:define-gflags "GtkBuilderClosureFlags" builder-closure-flags
  (:export nil
   :type-initializer "gtk_builder_closure_flags_get_type")
  (:swapped #.(ash 1 0)))

#+liber-documentation
(setf (liber:alias-for-symbol 'builder-closure-flags)
      "GFlags"
      (liber:symbol-documentation 'builder-closure-flags)
 "@version{2025-07-12}
  @begin{declaration}
(gobject:define-gflags \"GtkBuilderClosureFlags\" builder-closure-flags
  (:export t
   :type-initializer \"gtk_builder_closure_flags_get_type\")
  (:swapped #.(ash 1 0)))
  @end{declaration}
  @begin{values}
    @begin[code]{simple-table}
      @entry[:swapped]{The closure should be created swapped.}
    @end{simple-table}
  @end{values}
  @begin{short}
    The list of flags that can be passed to the @fun{gtk:builder-create-closure}
    function.
  @end{short}
  New values may be added in the future for new features, so external
  implementations of the @class{gtk:builder-scope} interface should test the
  flags for unknown values and raise an error when they encounter one.
  @see-class{gtk:builder}
  @see-function{gtk:builder-create-closure}")

;;; ----------------------------------------------------------------------------
;;; GtkBuilderScope
;;; ----------------------------------------------------------------------------

(gobject:define-ginterface "GtkBuilderScope" builder-scope
  (:export t
   :type-initializer "gtk_builder_scope_get_type")
  nil)

#+liber-documentation
(setf (liber:alias-for-class 'builder-scope)
      "Interface"
      (documentation 'builder-scope 'type)
 "@version{2024-10-06}
  @begin{short}
    The @class{gtk:builder-scope} interface is an interface to provide language
    binding support to the @class{gtk:builder} object.
  @end{short}
  The goal of the @class{gtk:builder-scope} interface is to look up programming
  language specific values for strings that are given in a @class{gtk:builder}
  UI definition file. The primary intended audience is bindings that want to
  provide deeper integration of the @class{gtk:builder} object into the
  language.

  The @class{gtk:builder-scope} instance may be used with multiple
  @class{gtk:builder} objects, even at once. By default, GTK will use its own
  implementation of the @class{gtk:builder-scope} instance for the C language.

  If you implement the @class{gtk:builder-scope} instance for a language
  binding, you may want to (partially) derive from or fall back to the
  @code{GtkBuilderCScope} class, as that class implements support for automatic
  lookups from C symbols.
  @begin[Notes]{dictionary}
    The Lisp binding implements the @class{gtk:builder-cl-scope} subclass. For
    the Lisp binding, this subclass is the default builder scope for the
    @class{gtk:builder} object.
  @end{dictionary}
  @see-class{gtk:builder}
  @see-class{gtk:builder-cl-scope}")

;;; ----------------------------------------------------------------------------
;;; GtkBuilderScope Inferface vtable
;;; ----------------------------------------------------------------------------

(gobject:define-vtable ("GtkBuilderScope" builder-scope)
  (:skip parent-instance (:struct g:type-interface))
  ;; Methods of the GtkBuilderScope interface
  (:skip get-type-from-name :pointer)
  (:skip get-type-from-function :pointer)
  (create-closure (:pointer    ;   for (:struct g:closure))
                   (scope (g:object builder-scope))
                   (builder (g:object builder))
                   (funcname :string)
                   (flags builder-closure-flags)
                   (object :pointer)
                   (err :pointer))))

;;; ----------------------------------------------------------------------------
;;; GtkBuilderClScope
;;; ----------------------------------------------------------------------------

(gobject:define-gobject-subclass "GtkBuilderClScope" builder-cl-scope
  (:superclass g:object
   :export t
   :interfaces ("GtkBuilderScope"))
  nil)

#+liber-documentation
(setf (liber:alias-for-class 'builder-cl-scope)
      "Class"
      (documentation 'builder-cl-scope 'type)
 "@version{2024-11-03}
  @begin{short}
    The @class{gtk:builder-cl-scope} class is the implementation of the
    @class{gtk:builder-scope} interface for the Lisp binding.
  @end{short}
  This class implements the @code{GtkBuilderScope::create_closure()} virtual
  function, which creates Lisp closures for binding signal handlers to objects
  in the UI definition. An instance of the @class{gtk:builder-cl-scope} object
  is the default builder scope for the @class{gtk:builder} object.
  @see-class{gtk:builder-scope}
  @see-class{gtk:builder}")

;;; --- gtk:builder-scope-create-closure-impl ----------------------------------

;; TODO: We need the OBJECT we are creating the closure for. For this
;; implementation the OBJECT is set with the 'object' attribute in the
;; UI definition. Can we improve the implementation to allow the
;; mechanism of swapping objects?

(defmethod builder-scope-create-closure-impl
           ((scope builder-cl-scope) builder name flags object err)
  (declare (ignorable builder flags))
  (glib:with-ignore-error (err)
    (let* ((name (string-upcase name))
           (pos (position #\: name))
           (func (if pos
                     (find-symbol (string-trim ":" (subseq name (1+ pos)))
                                  (find-package (subseq name 0 pos)))
                     (find-symbol name))))
      (if func
          (if object
              (gobject:create-closure-for-instance object func)
              (progn
                (warn "BUILDER-SCOPE-CREATE-CLOSURE: No object given")
                (cffi:null-pointer)))
          (progn
            (warn "BUILDER-SCOPE-CREATE-CLOSURE: Unknown function ~a" name)
            (cffi:null-pointer))))))

;;; --- End of file gtk4.builder-scope.lisp ------------------------------------
