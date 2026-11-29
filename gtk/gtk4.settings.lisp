;;; ----------------------------------------------------------------------------
;;; gtk4.settings.lisp
;;;
;;; The documentation in this file is taken from the GTK 4 Reference Manual
;;; version 4.24 and modified to document the Lisp binding to the GTK library,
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
;;; Settings
;;;
;;;     Sharing settings between applications
;;;
;;; Types and Values
;;;
;;;     GtkSystemSetting                                    not exported
;;;     GtkFontRendering                                    Since 4.16
;;;
;;;     GtkSettings
;;;     GtkSettingsValue                                    not implemented
;;;
;;; Functions
;;;
;;;     gtk_settings_get_default
;;;     gtk_settings_get_for_display
;;;     gtk_settings_reset_property
;;;
;;; Properties
;;;
;;;     gtk-accent-color                                    Since 4.24
;;;     gtk-alternative-button-order
;;;     gtk-alternative-sort-arrows
;;;     gtk-application-prefer-dark-theme                   Deprecated 4.20
;;;     gtk-cursor-aspect-ratio
;;;     gtk-cursor-blink
;;;     gtk-cursor-blink-time
;;;     gtk-cursor-blink-timeout
;;;     gtk-cursor-theme-name
;;;     gtk-cursor-theme-size
;;;     gtk-decoration-layout
;;;     gtk-dialogs-use-header
;;;     gtk-dnd-drag-threshold
;;;     gtk-double-click-distance
;;;     gtk-double-click-time
;;;     gtk-enable-accels
;;;     gtk-enable-animations
;;;     gtk-enable-event-sounds
;;;     gtk-enable-input-feedback-sounds
;;;     gtk-enable-primary-paste
;;;     gtk-entry-password-hint-timeout
;;;     gtk-entry-select-on-focus
;;;     gtk-error-bell
;;;     gtk-font-name
;;;     gtk-font-rendering                                  Since 4.16
;;;     gtk-fontconfig-timestamp
;;;     gtk-hint-font-metrics                               Since 4.6
;;;     gtk-icon-theme-name
;;;     gtk-im-module
;;;     gtk-interface-color-scheme                          Since 4.20
;;;     gtk-interface-contrast                              Since 4.20
;;;     gtk-interface-reduced-motion                        Since 4.22
;;;     gtk-keynav-use-caret
;;;     gtk-label-select-on-focus
;;;     gtk-long-press-time
;;;     gtk-overlay-scrolling
;;;     gtk-primary-button-warps-slider
;;;     gtk-print-backends
;;;     gtk-print-preview-command
;;;     gtk-recent-files-enabled
;;;     gtk-recent-files-max-age
;;;     gtk-shell-shows-app-menu                            Deprecated 4.20
;;;     gtk-shell-shows-desktop                             Deprecated 4.20
;;;     gtk-shell-shows-menubar                             Deprecated 4.20
;;;     gtk-show-status-shapes                              Since 4.14
;;;     gtk-sound-theme-name
;;;     gtk-split-cursor
;;;     gtk-theme-name
;;;     gtk-titlebar-double-click
;;;     gtk-titlebar-middle-click
;;;     gtk-titlebar-right-click
;;;     gtk-xft-antialias
;;;     gtk-xft-dpi
;;;     gtk-xft-hinting
;;;     gtk-xft-hintstyle
;;;     gtk-xft-rgba
;;;
;;; Hierarchy
;;;
;;;     GObject
;;;     ╰── GtkSettings
;;;
;;; Implemented Interfaces
;;;
;;;     GtkStyleProvider
;;; ----------------------------------------------------------------------------

(in-package :gtk)

;;; ----------------------------------------------------------------------------
;;; GtkSystemSetting                                        not exported
;;; ----------------------------------------------------------------------------

;; TODO: Consider to remove the implementation.

(gobject:define-genum "GtkSystemSetting" system-setting
  (:export nil
   :type-initializer "gtk_system_setting_get_type")
  :dpi
  :font-name
  :font-config
  :display
  :icon-theme)

#+nil
(setf (liber:alias-for-symbol 'system-setting)
      "GEnum"
      (liber:symbol-documentation 'system-setting)
 "@version{2025-07-23}
  @begin{declaration}
(gobject:define-genum \"GtkSystemSetting\" system-setting
  (:export t
   :type-initializer \"gtk_system_setting_get_type\")
  :dpi
  :font-name
  :font-config
  :display
  :icon-theme)
  @end{declaration}
  @begin{values}
    @begin[code]{simple-table}
      @entry[:dpi]{The @slot[gtk:settings]{gtk-xft-dpi} setting has changed.}
      @entry[:font-name]{The @slot[gtk:settings]{gtk-font-name} setting has
        changed.}
      @entry[:font-config]{The font configuration has changed in a way that
        requires text to be redrawn. This can be any of the
        @slot[gtk:settings]{gtk-xft-antialias},
        @slot[gtk:settings]{gtk-xft-hinting},
        @slot[gtk:settings]{gtk-xft-hintstyle}
        @slot[gtk:settings]{gtk-xft-rgba} or
        @slot[gtk:settings]{gtk-fontconfig-timestamp} settings.}
      @entry[:display]{The display has changed.}
      @entry[:icon-theme]{The icon theme has changed in a way that requires
        icons to be looked up again.}
    @end{simple-table}
  @end{values}
  @begin{short}
    Values that can be passed to the @code{GtkWidget::system_setting_changed}
    virtual function.
  @end{short}
  The values indicate which system setting has changed. Widgets may need to drop
  caches, or react otherwise. Most of the values correspond to
  @class{gtk:settings} properties.
  @see-class{gtk:settings}
  @see-function{gtk:settings-gtk-xft-dpi}
  @see-function{gtk:settings-gtk-font-name}
  @see-function{gtk:settings-gtk-xft-antialias}
  @see-function{gtk:settings-gtk-xft-hinting}
  @see-function{gtk:settings-gtk-xft-hintstyle}
  @see-function{gtk:settings-gtk-xft-rgba}
  @see-function{gtk:settings-gtk-fontconfig-timestamp}")

;;; ----------------------------------------------------------------------------
;;; GtkFontRendering
;;; ----------------------------------------------------------------------------

#+gtk-4-16
(gobject:define-genum "GtkFontRendering" font-rendering
  (:export t
   :type-initializer "gtk_font_rendering_get_type")
  (:automatic 0)
  (:manual 1))

#+(and gtk-4-16 liber-documentation)
(setf (liber:alias-for-symbol 'font-rendering)
      "GEnum"
      (liber:symbol-documentation 'font-rendering)
 "@version{2025-07-23}
  @begin{declaration}
(gobject:define-genum \"GtkFontRendering\" font-rendering
  (:export t
   :type-initializer \"gtk_font_rendering_get_type\")
  (:automatic 0)
  (:manual 1))
  @end{declaration}
  @begin{values}
    @begin[code]{simple-table}
      @entry[:automatic]{Set up font rendering automatically, taking factors
        like screen resolution and scale into account.}
      @entry[:manual]{Follow low-level font-related settings when configuring
        font rendering.}
    @end{simple-table}
  @end{values}
  @begin{short}
    Values for the @slot[gtk:settings]{gtk-font-rendering} setting that
    influence how GTK renders fonts.
  @end{short}

  Since 4.16
  @see-class{gtk:settings}
  @see-function{gtk:settings-gtk-font-rendering}")

;;; ----------------------------------------------------------------------------
;;; GtkSettings
;;; ----------------------------------------------------------------------------

(gobject:define-gobject "GtkSettings" settings
  (:superclass g:object
   :export t
   :interfaces ("GtkStyleProvider")
   :type-initializer "gtk_settings_get_type")
  (#+gtk-4-24
   (gtk-accent-color
    settings-gtk-accent-color
    "gtk-accent-color" "GdkRGBA" t t)
   (gtk-alternative-button-order
    settings-gtk-alternative-button-order
    "gtk-alternative-button-order" "gboolean" t t)
   (gtk-alternative-sort-arrows
    settings-gtk-alternative-sort-arrows
    "gtk-alternative-sort-arrows" "gboolean" t t)
   (gtk-application-prefer-dark-theme
    settings-gtk-application-prefer-dark-theme
    "gtk-application-prefer-dark-theme" "gboolean" t t)
   (gtk-cursor-aspect-ratio
    settings-gtk-cursor-aspect-ratio
    "gtk-cursor-aspect-ratio" "gfloat" t t)
   (gtk-cursor-blink
    settings-gtk-cursor-blink
    "gtk-cursor-blink" "gboolean" t t)
   (gtk-cursor-blink-time
    settings-gtk-cursor-blink-time
    "gtk-cursor-blink-time" "gint" t t)
   (gtk-cursor-blink-timeout
    settings-gtk-cursor-blink-timeout
    "gtk-cursor-blink-timeout" "gint" t t)
   (gtk-cursor-theme-name
    settings-gtk-cursor-theme-name
    "gtk-cursor-theme-name" "gchararray" t t)
   (gtk-cursor-theme-size
    settings-gtk-cursor-theme-size
    "gtk-cursor-theme-size" "gint" t t)
   (gtk-decoration-layout
    settings-gtk-decoration-layout
    "gtk-decoration-layout" "gchararray" t t)
   (gtk-dialogs-use-header
    settings-gtk-dialogs-use-header
    "gtk-dialogs-use-header" "gboolean" t t)
   (gtk-dnd-drag-threshold
    settings-gtk-dnd-drag-threshold
    "gtk-dnd-drag-threshold" "gint" t t)
   (gtk-double-click-distance
    settings-gtk-double-click-distance
    "gtk-double-click-distance" "gint" t t)
   (gtk-double-click-time
    settings-gtk-double-click-time
    "gtk-double-click-time" "gint" t t)
   (gtk-enable-accels
    settings-gtk-enable-accels
    "gtk-enable-accels" "gboolean" t t)
   (gtk-enable-animations
    settings-gtk-enable-animations
    "gtk-enable-animations" "gboolean" t t)
   (gtk-enable-event-sounds
    settings-gtk-enable-event-sounds
    "gtk-enable-event-sounds" "gboolean" t t)
   (gtk-enable-input-feedback-sounds
    settings-gtk-enable-input-feedback-sounds
    "gtk-enable-input-feedback-sounds" "gboolean" t t)
   (gtk-enable-primary-paste
    settings-gtk-enable-primary-paste
    "gtk-enable-primary-paste" "gboolean" t t)
   (gtk-entry-password-hint-timeout
    settings-gtk-entry-password-hint-timeout
    "gtk-entry-password-hint-timeout" "guint" t t)
   (gtk-entry-select-on-focus
    settings-gtk-entry-select-on-focus
    "gtk-entry-select-on-focus" "gboolean" t t)
   (gtk-error-bell
    settings-gtk-error-bell
    "gtk-error-bell" "gboolean" t t)
   (gtk-font-name
    settings-gtk-font-name
    "gtk-font-name" "gchararray" t t)
   #+gtk-4-16
   (gtk-font-rendering
    settings-gtk-font-rendering
    "gtk-font-rendering" "GtkFontRendering" t t)
   (gtk-fontconfig-timestamp
    settings-gtk-fontconfig-timestamp
    "gtk-fontconfig-timestamp" "guint" t t)
   #+gtk-4-6
   (gtk-hint-font-metrics
    settings-gtk-hint-font-metrics
    "gtk-hint-font-metrics" "gboolean" t t)
   (gtk-icon-theme-name
    settings-gtk-icon-theme-name
    "gtk-icon-theme-name" "gchararray" t t)
   (gtk-im-module
    settings-gtk-im-module "gtk-im-module"
    "gchararray" t t)
   #+gtk-4-20
   (gtk-interface-color-scheme
    settings-gtk-interface-color-scheme
    "gtk-interface-color-scheme" "GtkInterfaceColorScheme" t t)
   #+gtk-4-20
   (gtk-interface-contrast
    settings-gtk-interface-contrast
    "gtk-interface-contrast" "GtkInterfaceContrast" t t)
   #+gtk-4-22
   (gtk-interface-reduced-motion
    settings-gtk-interface-reduced-motion
    "gtk-interface-reduced-motion" "GtkReducedMotion" t t)
   #+gtk-4-24
   (gtk-keyboard-focus-visible-timeout
    settings-gtk-keyboard-focus-visible-timeout
    "gtk-keyboard-focus-visible-timeout" "gint" t t)
   (gtk-keynav-use-caret
    settings-gtk-keynav-use-caret
    "gtk-keynav-use-caret" "gboolean" t t)
   (gtk-label-select-on-focus
    settings-gtk-label-select-on-focus
    "gtk-label-select-on-focus" "gboolean" t t)
   (gtk-long-press-time
    settings-gtk-long-press-time
    "gtk-long-press-time" "guint" t t)
   (gtk-overlay-scrolling
    settings-gtk-overlay-scrolling
    "gtk-overlay-scrolling" "gboolean" t t)
   (gtk-primary-button-warps-slider
    settings-gtk-primary-button-warps-slider
    "gtk-primary-button-warps-slider" "gboolean" t t)
   (gtk-print-backends
    settings-gtk-print-backends
    "gtk-print-backends" "gchararray" t t)
   (gtk-print-preview-command
    settings-gtk-print-preview-command
    "gtk-print-preview-command" "gchararray" t t)
   (gtk-recent-files-enabled
    settings-gtk-recent-files-enabled
    "gtk-recent-files-enabled" "gboolean" t t)
   (gtk-recent-files-max-age
    settings-gtk-recent-files-max-age
    "gtk-recent-files-max-age" "gint" t t)
   (gtk-shell-shows-app-menu
    settings-gtk-shell-shows-app-menu
    "gtk-shell-shows-app-menu" "gboolean" t t)
   (gtk-shell-shows-desktop
    settings-gtk-shell-shows-desktop
    "gtk-shell-shows-desktop" "gboolean" t t)
   (gtk-shell-shows-menubar
    settings-gtk-shell-shows-menubar
    "gtk-shell-shows-menubar" "gboolean" t t)
   #+gtk-4-14
   (gtk-show-status-shapes
    settings-gtk-show-status-shapes
    "gtk-show-status-shapes" "gboolean" t t)
   (gtk-sound-theme-name
    settings-gtk-sound-theme-name
    "gtk-sound-theme-name" "gchararray" t t)
   (gtk-split-cursor
    settings-gtk-split-cursor
    "gtk-split-cursor" "gboolean" t t)
   (gtk-theme-name
    settings-gtk-theme-name
    "gtk-theme-name" "gchararray" t t)
   (gtk-titlebar-double-click
    settings-gtk-titlebar-double-click
    "gtk-titlebar-double-click" "gchararray" t t)
   (gtk-titlebar-middle-click
    settings-gtk-titlebar-middle-click
    "gtk-titlebar-middle-click" "gchararray" t t)
   (gtk-titlebar-right-click
    settings-gtk-titlebar-right-click
    "gtk-titlebar-right-click" "gchararray" t t)
   (gtk-xft-antialias
    settings-gtk-xft-antialias
    "gtk-xft-antialias" "gint" t t)
   (gtk-xft-dpi
    settings-gtk-xft-dpi
    "gtk-xft-dpi" "gint" t t)
   (gtk-xft-hinting
    settings-gtk-xft-hinting
    "gtk-xft-hinting" "gint" t t)
   (gtk-xft-hintstyle
    settings-gtk-xft-hintstyle
    "gtk-xft-hintstyle" "gchararray" t t)
   (gtk-xft-rgba
    settings-gtk-xft-rgba
    "gtk-xft-rgba" "gchararray" t t)))

#+liber-documentation
(setf (documentation 'settings 'type)
 "@version{2026-10-25}
  @begin{short}
    The @class{gtk:settings} object provides a mechanism to share global
    settings between applications.
  @end{short}
  GTK relies on the platform-specific API to obtain desktop-wide settings. On
  Wayland, these settings are obtained via a settings portal that is part of the
  Linux desktop API for applications. On the X window system, this sharing is
  realised by an @code{XSettings} manager. On macOS, the settings are obtained
  from @code{NSUserDefaults}.

  In the absence of these sharing mechanisms, GTK reads default values for
  settings from @file{settings.ini} files in @file{/etc/gtk-4.0},
  @code{$XDG_CONFIG_DIRS/gtk-4.0} and @file{$XDG_CONFIG_HOME/gtk-4.0}. These
  files must be valid key files, see the @type{g:key-file} API, and have a
  section called \"Settings\". Themes can also provide default values for
  settings by installing a @file{settings.ini} file next to their @file{gtk.css}
  file.

  Applications can override system-wide settings with the accessor functions
  of the slots. This should be restricted to special cases though. The
  @class{gtk:settings} settings are not meant as an application configuration
  facility.

  There is one @class{gtk:settings} instance per display. It can be obtained
  with the @fun{gtk:settings-for-display} function, but in many cases, it is
  more convenient to use the @fun{gtk:widget-settings} function.
  @see-slot{gtk:settings-gtk-accent-color}
  @see-slot{gtk:settings-gtk-alternative-button-order}
  @see-slot{gtk:settings-gtk-alternative-sort-arrows}
  @see-slot{gtk:settings-gtk-application-prefer-dark-theme}
  @see-slot{gtk:settings-gtk-cursor-aspect-ratio}
  @see-slot{gtk:settings-gtk-cursor-blink}
  @see-slot{gtk:settings-gtk-cursor-blink-time}
  @see-slot{gtk:settings-gtk-cursor-blink-timeout}
  @see-slot{gtk:settings-gtk-cursor-theme-name}
  @see-slot{gtk:settings-gtk-cursor-theme-size}
  @see-slot{gtk:settings-gtk-decoration-layout}
  @see-slot{gtk:settings-gtk-dialogs-use-header}
  @see-slot{gtk:settings-gtk-dnd-drag-threshold}
  @see-slot{gtk:settings-gtk-double-click-distance}
  @see-slot{gtk:settings-gtk-double-click-time}
  @see-slot{gtk:settings-gtk-enable-accels}
  @see-slot{gtk:settings-gtk-enable-animations}
  @see-slot{gtk:settings-gtk-enable-event-sounds}
  @see-slot{gtk:settings-gtk-enable-input-feedback-sounds}
  @see-slot{gtk:settings-gtk-enable-primary-paste}
  @see-slot{gtk:settings-gtk-entry-password-hint-timeout}
  @see-slot{gtk:settings-gtk-entry-select-on-focus}
  @see-slot{gtk:settings-gtk-error-bell}
  @see-slot{gtk:settings-gtk-font-name}
  @see-slot{gtk:settings-gtk-font-rendering}
  @see-slot{gtk:settings-gtk-fontconfig-timestamp}
  @see-slot{gtk:settings-gtk-icon-theme-name}
  @see-slot{gtk:settings-gtk-im-module}
  @see-slot{gtk:settings-gtk-interface-color-scheme}
  @see-slot{gtk:settings-gtk-interface-contrast}
  @see-slot{gtk:settings-gtk-interface-reduced-motion}
  @see-slot{gtk:settings-gtk-keyboard-focus-visible-timeout}
  @see-slot{gtk:settings-gtk-keynav-use-caret}
  @see-slot{gtk:settings-gtk-label-select-on-focus}
  @see-slot{gtk:settings-gtk-long-press-time}
  @see-slot{gtk:settings-gtk-overlay-scrolling}
  @see-slot{gtk:settings-gtk-primary-button-warps-slider}
  @see-slot{gtk:settings-gtk-print-backends}
  @see-slot{gtk:settings-gtk-print-preview-command}
  @see-slot{gtk:settings-gtk-recent-files-enabled}
  @see-slot{gtk:settings-gtk-recent-files-max-age}
  @see-slot{gtk:settings-gtk-shell-shows-app-menu}
  @see-slot{gtk:settings-gtk-shell-shows-desktop}
  @see-slot{gtk:settings-gtk-shell-shows-menubar}
  @see-slot{gtk:settings-gtk-show-status-shapes}
  @see-slot{gtk:settings-gtk-sound-theme-name}
  @see-slot{gtk:settings-gtk-split-cursor}
  @see-slot{gtk:settings-gtk-theme-name}
  @see-slot{gtk:settings-gtk-titlebar-double-click}
  @see-slot{gtk:settings-gtk-titlebar-middle-click}
  @see-slot{gtk:settings-gtk-titlebar-right-click}
  @see-slot{gtk:settings-gtk-xft-antialias}
  @see-slot{gtk:settings-gtk-xft-dpi}
  @see-slot{gtk:settings-gtk-xft-hinting}
  @see-slot{gtk:settings-gtk-xft-hintstyle}
  @see-slot{gtk:settings-gtk-xft-rgba}
  @see-class{g:key-file}")

;;; ----------------------------------------------------------------------------
;;; Property and Accessor Details
;;; ----------------------------------------------------------------------------

;;; --- gtk:settings-gtk-accent-color ------------------------------------------

#+(and gtk-4-24 liber-documentation)
(setf (documentation (liber:slot-documentation "gtk-accent-color" 'settings) t)
 "The @code{gtk-accent-color} property of type @class{gdk:rgba} (Read / Write)
  @br{}
  The desktop accent color (if available). GTK provides this value to the CSS
  stylesheet as a named color under the name @code{\"accent_color\"}.
  Since 4.24")

#+(and gtk-4-24 liber-documentation)
(setf (liber:alias-for-function 'settings-gtk-accent-color)
      "Accessor"
      (documentation 'settings-gtk-accent-color 'function)
 "@version{2026-10-25}
  @syntax{(gtk:settings-gtk-accent-color object) => color}
  @syntax{(setf (gtk:settings-gtk-accent-color object) color)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[color]{a @class{gdk:rgba} instance for the accent color}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-accent-color} slot gets or
    sets the desktop accent color.
  @end{short}
  GTK provides this value to the CSS stylesheet as a named color under the name
  @code{\"accent_color\"}.

  Since 4.24
  @see-class{gtk:settings}
  @see-class{gdk:rgba}")

;;; --- gtk:settings-gtk-alternative-button-order ------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-alternative-button-order"
                                               'settings) t)
 "The @code{gtk-alternative-button-order} property of type @code{:boolean}
  (Read / Write) @br{}
  Whether buttons in dialogs should use the alternative button order. @br{}
  Default value: @em{false}")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-alternative-button-order)
      "Accessor"
      (documentation 'settings-gtk-alternative-button-order 'function)
 "@version{2026-10-25}
  @syntax{(gtk:settings-gtk-alternative-button-order object) => setting}
  @syntax{(setf (gtk:settings-gtk-alternative-button-order object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a boolean whether buttons in dialogs should use the
   alternative button order}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-alternative-button-order} slot
    gets or sets whether buttons in dialogs should use the alternative button
    order.
  @end{short}
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-alternative-sort-arrows -------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-alternative-sort-arrows"
                                               'settings) t)
 "The @code{gtk-alternative-sort-arrows} property of type @code{:boolean}
  (Read / Write) @br{}
  Controls the direction of the sort indicators in sorted list and tree views.
  By default an arrow pointing down means the column is sorted in ascending
  order. When set to @em{true}, this order will be inverted. @br{}
  Default value: @em{false}")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-alternative-sort-arrows)
      "Accessor"
      (documentation 'settings-gtk-alternative-sort-arrows 'function)
 "@version{2026-09-03}
  @syntax{(gtk:settings-gtk-alternative-sort-arrows object) => setting}
  @syntax{(setf (gtk:settings-gtk-alternative-sort-arrows object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a boolean which controls the direction of sort indicators}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-alternative-sort-arrows} slot
    gets or sets the direction of the sort indicators in sorted list and
    tree views.
  @end{short}
  By default an arrow pointing down means the column is sorted in ascending
  order. When set to @em{true}, this order will be inverted.
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-application-prefer-dark-theme -------------------------

#+liber-documentation
(setf (documentation
        (liber:slot-documentation "gtk-application-prefer-dark-theme"
                                  'settings) t)
 "The @code{gtk-application-prefer-dark-theme} property of type @code{:boolean}
  (Read / Write) @br{}
  Whether the application prefers to use a dark theme. If a GTK theme includes
  a dark variant, it will be used instead of the configured theme.
  Deprecated 4.20 @br{}
  Default value: @em{false}")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-application-prefer-dark-theme)
      "Accessor"
      (documentation 'settings-gtk-application-prefer-dark-theme 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-application-prefer-dark-theme object) => setting}
  @syntax{(setf (gtk:settings-gtk-application-prefer-dark-theme object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a boolean whether the application prefers to use a dark
    theme}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-application-prefer-dark-theme}
    slot gets or sets whether the application prefers to use a dark theme.
  @end{short}
  If a GTK theme includes a dark variant, it will be used instead of the
  configured theme.
  @begin[Warning]{dictionary}
    This property is deprecated since 4.20. Use @class{gtk:css-provider}
    properties instead.
  @end{dictionary}
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-cursor-aspect-ratio -----------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-cursor-aspect-ratio"
                                               'settings) t)
 "The @code{gtk-cursor-aspect-ratio} property of type @code{:float}
  (Read / Write) @br{}
  The aspect ratio of the text caret. @br{}
  Allowed values: [0.0, 1.0] @br{}
  Default value: 0.04")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-cursor-aspect-ratio)
      "Accessor"
      (documentation 'settings-gtk-cursor-aspect-ratio 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-cursor-aspect-ratio object) => setting}
  @syntax{(setf (gtk:settings-gtk-cursor-aspect-ratio object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a single float for the aspect ratio of the text caret}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-cursor-aspect-ratio} slot
    gets or sets the aspect ratio of the text caret.
  @end{short}
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-cursor-blink ------------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-cursor-blink" 'settings) t)
 "The @code{gtk-cursor-blink} property of type @code{:boolean} (Read / Write)
  @br{}
  Whether the cursor should blink. Also see the
  @slot[gtk:settings]{gtk-cursor-blink-timeout} setting, which allows more
  flexible control over cursor blinking. @br{}
  Default value: @em{true}")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-cursor-blink)
      "Accessor"
      (documentation 'settings-gtk-cursor-blink 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-cursor-blink object) => setting}
  @syntax{(setf (gtk:settings-gtk-cursor-blink object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a boolean whether the cursor should blink}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-cursor-blink} slot gets or
    sets whether the cursor should blink. Also see the
    @slot[gtk:settings]{gtk-cursor-blink-timeout} setting, which allows more
    flexible control over cursor blinking.
  @end{short}
  @see-class{gtk:settings}
  @see-function{gtk:settings-gtk-cursor-blink-timeout}")

;;; --- gtk:settings-gtk-cursor-blink-time -------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-cursor-blink-time"
                                               'settings) t)
 "The @code{gtk-cursor-blink-time} property of type @code{:int} (Read / Write)
  @br{}
  The length of the cursor blink cycle, in milliseconds. @br{}
  Allowed values: >= 100 @br{}
  Default value: 1200")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-cursor-blink-time)
      "Accessor"
      (documentation 'settings-gtk-cursor-blink-time 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-cursor-blink-time object) => setting}
  @syntax{(setf (gtk:settings-gtk-cursor-blink-time object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{an integer for the length of the cursor blink cycle,
    in milliseconds}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-cursor-blink-time} slot gets
    or sets the length of the cursor blink cycle, in milliseconds.
  @end{short}
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-cursor-blink-timeout ----------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-cursor-blink-timeout"
                                               'settings) t)
 "The @code{gtk-cursor-blink-timeout} property of type @code{:int}
  (Read / Write) @br{}
  The time after which the cursor stops blinking, in seconds. The timer is reset
  after each user interaction. Setting this to zero has the same effect as
  setting the @code{gtk-cursor-blink} property to @em{false}. @br{}
  Allowed values: >= 1 @br{}
  Default value: 10")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-cursor-blink-timeout)
      "Accessor"
      (documentation 'settings-gtk-cursor-blink-timeout 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-cursor-blink-timeout object) => setting}
  @syntax{(setf (gtk:settings-gtk-cursor-blink-timeout object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{an integer for the time after which the cursor stops
    blinking, in seconds}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-cursor-blink-timeout} slot
    gets or sets the time after which the cursor stops blinking, in seconds.
  @end{short}
  The timer is reset after each user interaction. Setting this to zero has the
  same effect as setting the @slot[gtk:settings]{gtk-cursor-blink} property to
  @em{false}.
  @see-class{gtk:settings}
  @see-function{gtk:settings-gtk-cursor-blink}")

;;; --- gtk:settings-gtk-cursor-theme-name -------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-cursor-theme-name"
                                               'settings) t)
 "The @code{gtk-cursor-theme-name} property of type @code{:string}
  (Read / Write) @br{}
  The name of the cursor theme to use, or @code{nil} to use the default theme.")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-cursor-theme-name)
      "Accessor"
      (documentation 'settings-gtk-cursor-theme-name 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-cursor-theme-name object) => setting}
  @syntax{(setf (gtk:settings-gtk-cursor-theme-name object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a string for the cursor theme name}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-cursor-theme-name} slot gets
    or sets the name of the cursor theme to use, or @code{nil} to use the
    default theme.
  @end{short}
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-cursor-theme-size -------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-cursor-theme-size"
                                               'settings) t)
 "The @code{gtk-cursor-theme-size} property of type @code{:int} (Read / Write)
  @br{}
  The size to use for cursors, or 0 to use the default size. @br{}
  Allowed values: [0,128] @br{}
  Default value: 0")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-cursor-theme-size)
      "Accessor"
      (documentation 'settings-gtk-cursor-theme-size 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-cursor-theme-size object) => setting}
  @syntax{(setf (gtk:settings-gtk-cursor-theme-size object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{an integer for the size to use for cursors}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-cursor-theme-size} slot gets
    or sets the size to use for cursors, or 0 to use the default size.
  @end{short}
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-decoration-layout -------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-decoration-layout"
                                               'settings) t)
 "The @code{gtk-decoration-layout} property of type @code{:string}
  (Read / Write) @br{}
  This setting determines which buttons should be put in the titlebar of
  client-side decorated windows, and whether they should be placed at the left
  or right. The format of the string is button names, separated by commas. A
  colon separates the buttons that should appear on the left from those on the
  right. Recognized button names are minimize, maximize, close, icon (the
  window icon) and menu (a menu button for the fallback app menu). For example,
  @code{\"menu:minimize,maximize,close\"} specifies a menu on the left, and
  Minimize, Maximize and Close buttons on the right. Note that buttons will only
  be shown when they are meaningful. For example, a menu button only appears
  when the desktop shell does not show the application menu, and a Close button
  only appears on a window that can be closed. Also note that the setting can be
  overridden with the @slot[gtk:header-bar]{decoration-layout} property of the
  header bar. @br{}
  Default value: @code{\"menu:minimize,maximize,close\"}")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-decoration-layout)
      "Accessor"
      (documentation 'settings-gtk-decoration-layout 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-decoration-layout object) => setting}
  @syntax{(setf (gtk:settings-gtk-decoration-layout object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a string for the settings for buttons}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-decoration-layout} slot gets
    or sets which buttons should be put in the titlebar of client-side decorated
    windows, and whether they should be placed at the left of right.
  @end{short}

  The format of the string is button names, separated by commas. A colon
  separates the buttons that should appear on the left from those on the right.
  Recognized button names are @code{\"minimize\"}, @code{\"maximize\"},
  @code{\"close\"}, @code{\"icon\"} (the window icon) and @code{\"menu\"} (a
  menu button for the fallback app menu).

  For example, @code{\"menu:minimize,maximize,close\"} specifies a menu on the
  left, and Minimize, Maximize and Close buttons on the right.

  Note that buttons will only be shown when they are meaningful. For example, a
  menu button only appears when the desktop shell does not show the app menu,
  and a Close button only appears on a window that can be closed.

  Also note that the setting can be overridden with the
  @slot[gtk:header-bar]{decoration-layout} property of the header bar.
  @see-class{gtk:settings}
  @see-class{gtk:header-bar}
  @see-function{gtk:header-bar-decoration-layout}")

;;; --- gtk:settings-gtk-dialogs-use-header ------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-dialogs-use-header"
                                               'settings) t)
 "The @code{gtk-dialogs-use-header} property of type @code{:boolean}
  (Read / Write) @br{}
  Whether built-in GTK dialogs such as the file chooser, the color chooser or
  the font chooser will use a header bar at the top to show action widgets, or
  an action area at the bottom. This setting does not affect custom dialogs
  using the @class{gtk:dialog} widget directly, or message dialogs. @br{}
  Default value: @em{false}")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-dialogs-use-header)
      "Accessor"
      (documentation 'settings-gtk-dialogs-use-header 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-dialogs-use-header object) => setting}
  @syntax{(setf (gtk:settings-gtk-dialogs-use-header object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a boolean whether dialogs use a header bar}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-dialogs-use-header} slot gets
    or sets whether built-in GTK dialogs such as the file chooser, the color
    chooser or the font chooser will use a header bar at the top to show action
    widgets, or an action area at the bottom.
  @end{short}
  This setting does not affect custom dialogs using the @class{gtk:dialog}
  widget directly, or message dialogs.
  @see-class{gtk:settings}
  @see-class{gtk:dialog}")

;;; --- gtk:settings-gtk-dnd-drag-threshold ------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-dnd-drag-threshold"
                                               'settings) t)
 "The @code{gtk-dnd-drag-threshold} property of type @code{:int} (Read / Write)
  @br{}
  The number of pixels the cursor can move before dragging. @br{}
  Allowed values: >= 1 @br{}
  Default value: 8")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-dnd-drag-threshold)
      "Accessor"
      (documentation 'settings-gtk-dnd-drag-threshold 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-dnd-drag-threshold object) => setting}
  @syntax{(setf (gtk:settings-gtk-dnd-drag-threshold object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{an integer for the number of pixels the cursor can move}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-dnd-drag-threshold} slot gets
    or sets the number of pixels the cursor can move before dragging.
  @end{short}
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-double-click-distance ---------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-double-click-distance"
                                               'settings) t)
 "The @code{gtk-double-click-distance} property of type @code{:int}
  (Read / Write) @br{}
  The maximum distance in pixels allowed between two clicks for them to be
  considered a double click. @br{}
  Allowed values: >= 0 @br{}
  Default value: 5")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-double-click-distance)
      "Accessor"
      (documentation 'settings-gtk-double-click-distance 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-double-click-distance object) => setting}
  @syntax{(setf (gtk:settings-gtk-double-click-distance object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{an integer for the maximum distance in pixels}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-double-click-distance} slot
    gets or sets the maximum distance in pixels allowed between two clicks for
    them to be considered a double click.
  @end{short}
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-double-click-time -------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-double-click-time"
                                               'settings) t)
 "The @code{gtk-double-click-time} property of type @code{:int} (Read / Write)
  @br{}
  The maximum time allowed between two clicks for them to be considered a double
  click, in milliseconds. @br{}
  Allowed values: >= 0 @br{}
  Default value: 250")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-double-click-time)
      "Accessor"
      (documentation 'settings-gtk-double-click-time 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-double-click-time object) => setting}
  @syntax{(setf (gtk:settings-gtk-double-click-time object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{an integer for the maximum time allowed between two
    clicks}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-double-click-time} slot gets
    or sets the maximum time allowed between two clicks for them to be
    considered a double click, in milliseconds.
  @end{short}
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-enable-accels -----------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-enable-accels"
                                               'settings) t)
 "The @code{gtk-enable-accels} property of type @code{:boolean} (Read / Write)
  @br{}
  Whether menu items should have visible accelerators which can be
  activated. @br{}
  Default value: @em{true}")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-enable-accels)
      "Accessor"
      (documentation 'settings-gtk-enable-accels 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-enable-accels object) => setting}
  @syntax{(setf (gtk:settings-gtk-enable-accels object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a boolean whether menu items should have visible
    accelerators}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-enable-accels} slot gets or
    sets whether menu items should have visible accelerators which can be
    activated.
  @end{short}
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-enable-animations -------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-enable-animations"
                                               'settings) t)
 "The @code{gtk-enable-animations} property of type @code{:boolean}
  (Read / Write) @br{}
  Whether to enable toolkit-wide animations. @br{}
  Default value: @em{true}")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-enable-animations)
      "Accessor"
      (documentation 'settings-gtk-enable-animations 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-enable-animations object) => setting}
  @syntax{(setf (gtk:settings-gtk-enable-animations object) setting)}
  @argument[object]{the @class{gtk:settings} object}
  @argument[setting]{a boolean whether to enable animations}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-enable-animations} slot gets
    or sets whether to enable toolkit-wide animations.
  @end{short}
  The default value is @em{true}.
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-enable-event-sounds -----------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-enable-event-sounds"
                                               'settings) t)
 "The @code{gtk-enable-event-sounds} property of type @code{:boolean}
  (Read / Write) @br{}
  Whether to play any event sounds at all. See the Sound Theme specification
  for more information on event sounds and sound themes. GTK itself does not
  support event sounds, you have to use a loadable module like the one that
  comes with the @code{libcanberra} library. @br{}
  Default value: @em{true}")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-enable-event-sounds)
      "Accessor"
      (documentation 'settings-gtk-enable-event-sounds 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-enable-event-sounds object) => setting}
  @syntax{(setf (gtk:settings-gtk-enable-event-sounds object) setting)}
  @argument[object]{the @class{gtk:settings} object}
  @argument[setting]{a boolean whether to play any event sounds at all}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-enable-event-sounds} slot gets
    or sets whether to play any event sounds at all.
  @end{short}
  See the Sound Theme specification for more information on event sounds and
  sound themes. GTK itself does not support event sounds, you have to use a
  loadable module like the one that comes with the @code{libcanberra} library.
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-enable-input-feedback-sounds --------------------------

#+liber-documentation
(setf (documentation
        (liber:slot-documentation "gtk-enable-input-feedback-sounds"
                                  'settings) t)
 "The @code{gtk-enable-input-feedback-sounds} property of type @code{:boolean}
  (Read / Write) @br{}
  Whether to play event sounds as feedback to user input. See the Sound Theme
  specification for more information on event sounds and sound themes. GTK
  itself does not support event sounds, you have to use a loadable module like
  the one that comes with the @code{libcanberra} library. @br{}
  Default value: @em{true}")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-enable-input-feedback-sounds)
      "Accessor"
      (documentation 'settings-gtk-enable-input-feedback-sounds 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-enable-input-feedback-sounds object) => setting}
  @syntax{(setf (gtk:settings-gtk-enable-input-feedback-sounds object) setting)}
  @argument[object]{the @class{gtk:settings} object}
  @argument[setting]{a boolean whether to play any event sounds at all}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-enable-input-feedback-sounds}
    slot gets or sets whether to play event sounds as feedback to user input.
  @end{short}
  See the Sound Theme specification for more information on event sounds and
  sound themes. GTK itself does not support event sounds, you have to use a
  loadable module like the one that comes with the @code{libcanberra} library.
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-enable-primary-paste ----------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-enable-primary-paste"
                                               'settings) t)
 "The @code{gtk-enable-primary-paste} property of type @code{:boolean}
  (Read / Write) @br{}
  Whether a middle click on a mouse should paste the \"PRIMARY\" clipboard
  content at the cursor location. @br{}
  Default value: @em{true}")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-enable-primary-paste)
      "Accessor"
      (documentation 'settings-gtk-enable-primary-paste 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-enable-primary-paste object) => setting}
  @syntax{(setf (gtk:settings-gtk-enable-primary-paste object) setting)}
  @argument[object]{the @class{gtk:settings} object}
  @argument[setting]{a boolean whether a middle click should paste the
    \"PRIMARY\" clipboard}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-enable-primary-paste} slot
    gets or sets whether a middle click on a mouse should paste the \"PRIMARY\"
    clipboard content at the cursor location.
  @end{short}
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-entry-password-hint-timeout ---------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-entry-password-hint-timeout"
                                               'settings) t)
 "The @code{gtk-entry-password-hint-timeout} property of type @code{:uint}
  (Read / Write) @br{}
  How long to show the last input character in hidden entries. This value is
  in milliseconds. The value 0 disables showing the last char. The value 600 is
  a good value for enabling it. @br{}
  Default value: 0")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-entry-password-hint-timeout)
      "Accessor"
      (documentation 'settings-gtk-entry-password-hint-timeout 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-entry-password-hint-timeout object) => setting}
  @syntax{(setf (gtk:settings-gtk-entry-password-hint-timeout object) setting)}
  @argument[object]{the @class{gtk:settings} object}
  @argument[setting]{an unsigned integer for how long to show the last input}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-entry-password-hint-timeout}
    slot gets or sets how long to show the last input character in hidden
    entries.
  @end{short}
  This value is in milliseconds. The value 0 disables showing the last char.
  The value 600 is a good value for enabling it.
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-entry-select-on-focus ---------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-entry-select-on-focus"
                                               'settings) t)
 "The @code{gtk-entry-select-on-focus} property of type @code{:boolean}
  (Read / Write) @br{}
  Whether to select the contents of an entry when it is focused. @br{}
  Default value: @em{true}")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-entry-select-on-focus)
      "Accessor"
      (documentation 'settings-gtk-entry-select-on-focus 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-entry-select-on-focus object) => setting}
  @syntax{(setf (gtk:settings-gtk-entry-select-on-focus object) setting)}
  @argument[object]{the @class{gtk:settings} object}
  @argument[setting]{a boolean whether to select the contents of an entry}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-entry-select-on-focus} slot
    gets or sets whether to select the contents of an entry when it is focused.
  @end{short}
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-error-bell --------------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-error-bell" 'settings) t)
 "The @code{gtk-error-bell} property of type @code{:boolean} (Read / Write)
  @br{}
  When @em{true}, keyboard navigation and other input-related errors will cause
  a beep. Since the error bell is implemented using the @fun{gdk:surface-beep}
  function, the windowing system may offer ways to configure the error bell in
  many ways, such as flashing the window or similar visual effects. @br{}
  Default value: @em{true}")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-error-bell)
      "Accessor"
      (documentation 'settings-gtk-error-bell 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-error-bell object) => setting}
  @syntax{(setf (gtk:settings-gtk-error-bell object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a boolean whether errors well cause a beep}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-error-bell} slot gets or sets
    whether keyboard navigation and other input-related errors will cause a
    beep.
  @end{short}
  Since the error bell is implemented using the @fun{gdk:surface-beep} function,
  the windowing system may offer ways to configure the error bell in many ways,
  such as flashing the window or similar visual effects.
  @see-class{gtk:settings}
  @see-function{gdk:surface-beep}")

;;; --- gtk:settings-gtk-font-name ---------------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-font-name" 'settings) t)
 "The @code{gtk-font-name} property of type @code{:string} (Read / Write) @br{}
  The name of default font to use.")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-font-name)
      "Accessor"
      (documentation 'settings-gtk-font-name 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-font-name object) => setting}
  @syntax{(setf (gtk:settings-gtk-font-name object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a string for the name of the default font to use}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-font-name} slot gets or sets
    the name of the default font to use.
  @end{short}
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-font-rendering ----------------------------------------

#+(and gtk-4-16 liber-documentation)
(setf (documentation (liber:slot-documentation "gtk-font-rendering" 'settings) t)
 "The @code{gtk-font-rendering} property of type @sym{gtk:font-rendering}
  (Read / Write) @br{}
  How GTK font rendering is set up. When set to
  @val[gtk:font-rendering]{:manual}, GTK respects the low-level font-related
  settings which are @slot[gtk:settings]{gtk-hint-font-metrics},
  @slot[gtk:settings]{gtk-xft-antialias}, @slot[gtk:settings]{gtk-xft-hinting},
  @slot[gtk:settings]{gtk-xft-hintstyle} and @slot[gtk:settings]{gtk-xft-rgba},
  as much as practical. When set to @val[gtk:font-rendering]{:automatic}, GTK
  will consider factors such as screen resolution and scale in deciding how to
  render fonts. Since 4.16 @br{}
  Default value: @val[gtk:font-rendering]{:automatic}")

#+(and gtk-4-16 liber-documentation)
(setf (liber:alias-for-function 'settings-gtk-font-rendering)
      "Accessor"
      (documentation 'settings-gtk-font-rendering 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-font-rendering object) => setting}
  @syntax{(setf (gtk:settings-gtk-font-rendering object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a @sym{gtk:font-rendering} value}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-font-rendering} slot gets or
    sets how GTK font rendering is set up.
  @end{short}

  When set to @code{:manual}, GTK respects the low-level font-related settings
  (@slot[gtk:settings]{gtk-hint-font-metrics},
  @slot[gtk:settings]{gtk-xft-antialias}, @slot[gtk:settings]{gtk-xft-hinting},
  @slot[gtk:settings]{gtk-xft-hintstyle} and @slot[gtk:settings]{gtk-xft-rgba})
  as much as practical.

  When set to @code{:automatic}, GTK will consider factors such as screen
  resolution and scale in deciding how to render fonts.

  Since 4.16
  @see-class{gtk:settings}
  @see-symbol{gtk:font-rendering}")

;;; --- gtk:settings-gtk-fontconfig-timestamp ----------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-fontconfig-timestamp"
                                               'settings) t)
 "The @code{gtk-fontconfig-timestamp} property of type @code{:uint}
  (Read / Write) @br{}
  The timestamp of the current fontconfig configuration. @br{}
  Default value: 0")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-fontconfig-timestamp)
      "Accessor"
      (documentation 'settings-gtk-fontconfig-timestamp 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-fontconfig-timestamp object) => setting}
  @syntax{(setf (gtk:settings-gtk-fontconfig-timestamp object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{an unsigned integer for the timestamp}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-fontconfig-timestamp} slot
    gets or sets the timestamp of the current fontconfig configuration.
  @end{short}
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-hint-font-metrics -------------------------------------

#+(and gtk-4-6 liber-documentation)
(setf (documentation (liber:slot-documentation "gtk-hint-font-metrics"
                                               'settings) t)
 "The @code{gtk-hint-font-metrics} property of type @code{:boolean}
  (Read / Write) @br{}
  Whether hinting should be applied to font metrics. Note that this also turns
  off subpixel positioning of glyphs, since it conflicts with metrics hinting.
  Since 4.6")

#+(and gtk-4-6 liber-documentation)
(setf (liber:alias-for-function 'settings-gtk-hint-font-metrics)
      "Accessor"
      (documentation 'settings-gtk-hint-font-metrics 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-hint-font-metrics object) => setting}
  @syntax{(setf (gtk:settings-gtk-hint-font-metrics object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a boolean whether hinting should be applied to font
    metrics}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-hint-font-metrics} slot gets
    or sets whether hinting should be applied to font metrics.
  @end{short}
  Note that this also turns off subpixel positioning of glyphs, since it
  conflicts with metrics hinting.

  Since 4.6
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-icon-theme-name ---------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-icon-theme-name"
                                               'settings) t)
 "The @code{gtk-icon-theme-name} property of type @code{:string} (Read / Write)
  @br{}
  The name of the icon theme to use.")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-icon-theme-name)
      "Accessor"
      (documentation 'settings-gtk-icon-theme-name 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-icon-theme-name object) => setting}
  @syntax{(setf (gtk:settings-gtk-icon-theme-name object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a string for the icon theme name}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-icon-theme-name} slot gets or
    sets the name of the icon theme to use.
  @end{short}
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-im-module ---------------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-im-module" 'settings) t)
 "The @code{gtk-im-module} property of type @code{:string} (Read / Write) @br{}
  Which IM (input method) module should be used by default. This is the input
  method that will be used if the user has not explicitly chosen another input
  method from the IM context menu. This also can be a colon-separated list of
  input methods, which GTK will try in turn until it finds one available on
  the system. See the @class{gtk:im-context} class and the
  @code{gtk-show-input-method-menu} setting. @br{}
  Default value: @code{nil}")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-im-module)
      "Accessor"
      (documentation 'settings-gtk-im-module 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-im-module object) => setting}
  @syntax{(setf (gtk:settings-gtk-im-module object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a string for the IM module}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-im-module} slot gets or sets
    which IM (input method) module should be used by default.
  @end{short}
  This is the input method that will be used if the user has not explicitly
  chosen another input method from the IM context menu. This also can be a
  colon-separated list of input methods, which GTK will try in turn until it
  finds one available on the system. See the @class{gtk:im-context} class and
  the @slot[gtk:settings]{gtk-show-input-method-menu} setting.
  @see-class{gtk:settings}
  @see-class{gtk:im-context}
  @see-function{gtk:settings-gtk-show-input-method-menu}")

;;; --- gtk:settings-gtk-interface-color-scheme --------------------------------

#+(and gtk-4-20 liber-documentation)
(setf (documentation (liber:slot-documentation "gtk-interface-color-scheme"
                                               'settings) t)
 "The @code{gtk-interface-color-scheme} property of type
  @sym{gtk:interface-color-scheme} (Read / Write) @br{}
  The color scheme used for rendering the user interface. @br{}
  Default value: @val[gtk:interface-color-scheme]{:unsupported}")

#+(and gtk-4-20 liber-documentation)
(setf (liber:alias-for-function 'settings-gtk-interface-color-scheme)
      "Accessor"
      (documentation 'settings-gtk-interface-color-scheme 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-interface-color-scheme object) => mode}
  @syntax{(setf (gtk:settings-gtk-interface-color-scheme object) mode)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[mode]{a @sym{gtk:interface-color-scheme} value}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-interface-color-scheme} slot
    gets or sets the color scheme used for rendering the user interface.
  @end{short}
  This setting communicates the system-wide preference. The color scheme that is
  actually used when applying CSS styles can be set with the
  @slot[gtk:css-provider]{prefers-color-scheme} property.

  Since 4.20
  @see-class{gtk:settings}
  @see-function{gtk:css-provider-prefers-color-scheme}")

;;; --- gtk:settings-gtk-interface-contrast ------------------------------------

#+(and gtk-4-20 liber-documentation)
(setf (documentation (liber:slot-documentation "gtk-interface-contrast"
                                               'settings) t)
 "The @code{gtk-interface-contrast} property of type
  @sym{gtk:interface-contrast} (Read / Write) @br{}
  The level of contrast to use for the user interface. @br{}
  Default value: @val[gtk:interface-contrast]{:unsupported}")

#+(and gtk-4-20 liber-documentation)
(setf (liber:alias-for-function 'settings-gtk-interface-contrast)
      "Accessor"
      (documentation 'settings-gtk-interface-contrast 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-interface-contrast object) => mode}
  @syntax{(setf (gtk:settings-gtk-interface-contrast object) mode)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[mode]{a @sym{gtk:interface-contrast} value}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-interface-contrast} slot gets
    or sets the level of contrast to use for the user interface.
  @end{short}
  This setting communicates the system-wide preference. The contrast level that
  is actually used when applying CSS styles can be set with the
  @slot[gtk:css-provider]{prefers-contrast} property.

  Since 4.20
  @see-class{gtk:settings}
  @see-function{gtk:css-provider-prefers-contrast}")

;;; --- gtk:settings-gtk-interface-reduced-motion ------------------------------

#+(and gtk-4-22 liber-documentation)
(setf (documentation (liber:slot-documentation "gtk-interface-reduced-motion"
                                               'settings) t)
 "The @code{gtk-interface-reduced-motion} property of type
  @sym{gtk:interface-reduced-motion} (Read / Write) @br{}
  Whether animations should be reduced to essential motions. This setting
  communicates the system-wide preference. The motion level that is actually
  used when applying CSS styles can be set with the
  @slot[gtk:css-provider]{prefers-reduced-motion} property. Since 4.22 @br{}
  Default value: @val[gtk:interface-reduced-motion]{:no-preference}")

#+(and gtk-4-22 liber-documentation)
(setf (liber:alias-for-function 'settings-gtk-interface-reduced-motion)
      "Accessor"
      (documentation 'settings-gtk-interface-reduced-motion 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-interface-reduced-motion object) => setting}
  @syntax{(setf (gtk:settings-gtk-interface-reduced-motion object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a @sym{gtk:interface-reduced-motion} value}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-interface-reduced-motion} slot
    gets or sets whether animations should be reduced to essential motions.
  @end{short}
  This setting communicates the system-wide preference. The motion level that
  is actually used when applying CSS styles can be set with the
  @slot[gtk:css-provider]{prefers-reduced-motion} property.

  Since 4.22
  @see-class{gtk:settings}
  @see-symbol{gtk:interface-reduced-motion}
  @see-function{gtk:css-provider-prefers-reduced-motion}")

;;; --- gtk:settings-gtk-keyboard-focus-visible-timeout ------------------------

#+(and gtk-4-24 liber-documentation)
(setf (documentation (liber:slot-documentation
                         "gtk-keyboard-focus-visible-timeout" 'settings) t)
 "The @code{gtk-keyboard-focus-visible-timeout} property of type @code{:int}
  (Read / Write) @br{}
  The time in seconds that the focus is visible when using keyboard navigation.
  A zero value means \"forever\", and a negative value means \"toolkit default
  timeout\". Since 4.24")

#+(and gtk-4-24 liber-documentation)
(setf (liber:alias-for-function 'settings-gtk-keyboard-focus-visible-timeout)
      "Accessor"
      (documentation 'settings-gtk-keyboard-focus-visible-timeout 'function)
 "@version{2026-10-25}
  @syntax{(gtk:settings-gtk-keyboard-focus-visible-timeout object) => timeout}
  @syntax{(setf (gtk:settings-gtk-keyboard-focus-visible-timeout object) timeout)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[timeout]{an integer for the time in seconds}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-keyboard-focus-visible-timeout}
    slot gets or sets the time in seconds that the focus is visible when using
    keyboard navigation.
  @end{short}
  A zero value means \"forever\", and a negative value means \"toolkit default
  timeout\".

  Since 4.24
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-keynav-use-caret --------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-keynav-use-caret"
                                               'settings) t)
 "The @code{gtk-keynav-use-caret} property of type @code{:boolean}
  (Read / Write) @br{}
  Whether GTK should make sure that text can be navigated with a caret, even
  if it is not editable. This is useful when using a screen reader. @br{}
  Default value: @em{false}")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-keynav-use-caret)
      "Accessor"
      (documentation 'settings-gtk-keynav-use-caret 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-keynav-use-caret object) => setting}
  @syntax{(setf (gtk:settings-gtk-keynav-use-caret object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a boolean whether GTK should make sure that text can be
    navigated with a caret}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-keynav-use-caret} slot gets
    or sets whether GTK should make sure that text can be navigated with a
    caret, even if it is not editable.
  @end{short}
  This is useful when using a screen reader.
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-label-select-on-focus ---------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-label-select-on-focus"
                                               'settings) t)
 "The @code{gtk-label-select-on-focus} property of type @code{:boolean}
  (Read / Write) @br{}
  Whether to select the contents of a selectable label when it is focused. @br{}
  Default value: @em{true}")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-label-select-on-focus)
      "Accessor"
      (documentation 'settings-gtk-label-select-on-focus 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-label-select-on-focus object) => setting}
  @syntax{(setf (gtk:settings-gtk-label-select-on-focus object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a boolean whether to select the contents of a selectable
    label}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-label-select-on-focus} slot
    gets or sets whether to select the contents of a selectable label when it
    is focused.
  @end{short}
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-long-press-time ---------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-long-press-time"
                                               'settings) t)
 "The @code{gtk-long-press-time} property of type @code{:uint} (Read / Write)
  @br{}
  The time for a button or touch press to be considered a \"long press\". @br{}
  Allowed values: <= @code{G_MAXINT} @br{}
  Default value: 50")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-long-press-time)
      "Accessor"
      (documentation 'settings-gtk-long-press-time 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-long-press-time object) => setting}
  @syntax{(setf (gtk:settings-gtk-long-press-time object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{an unsigned integer for the time for a button or touch
    press to be considered a \"long press\"}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-long-press-time} slot gets or
    sets the time for a button or touch press to be considered a \"long press\".
  @end{short}
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-overlay-scrolling -------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-overlay-scrolling"
                                               'settings) t)
 "The @code{gtk-overlay-scrolling} property of type @code{:boolean}
  (Read / Write) @br{}
  Whether scrolled windows may use overlayed scrolling indicators. If this is
  set to @em{false}, scrolled windows will have permanent scrollbars. @br{}
  Default value: @em{true}")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-overlay-scrolling)
      "Accessor"
      (documentation 'settings-gtk-overlay-scrolling 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-overlay-scrolling object) => setting}
  @syntax{(setf (gtk:settings-gtk-overlay-scrolling object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a boolean whether scrolled windows may use overlayed
    scrolled indicators}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-overlay-scrolling} slot gets
    or sets whether scrolled windows may use overlayed scrolling indicators.
  @end{short}
  If this is set to @em{false}, scrolled windows will have permanent scrollbars.
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-primary-button-warps-slider ---------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-primary-button-warps-slider"
                                               'settings) t)
 "The @code{gtk-primary-button-warps-slider} property of type @code{:boolean}
  (Read / Write) @br{}
  Whether a click in a @class{gtk:range} widget trough should scroll to the
  click position or scroll by a single page in the respective direction. @br{}
  Default value: @em{true}")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-primary-button-warps-slider)
      "Accessor"
      (documentation 'settings-gtk-primary-button-warps-slider 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-primary-button-warps-slider object) => setting}
  @syntax{(setf (gtk:settings-gtk-primary-button-warps-slider object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a boolean whether a click should scroll to the click
    position}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-primary-buton-warps-slider}
    slot gets or sets whether a click in a @class{gtk:range} widget trough
    should scroll to the click position or scroll by a single page in the
    respective direction.
  @end{short}
  @see-class{gtk:settings}
  @see-class{gtk:range}")

;;; --- gtk:settings-gtk-print-backends ----------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-print-backends"
                                               'settings) t)
 "The @code{gtk-print-backends} property of type @code{:string} (Read / Write)
  @br{}
  A comma-separated list of print backends to use in the print dialog.
  Available print backends depend on the GTK installation, and may include
  @code{\"file\"}, @code{\"cups\"}, @code{\"lpr\"} or @code{\"papi\"}. @br{}
  Default value: @code{\"file,cups\"}")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-print-backends)
      "Accessor"
      (documentation 'settings-gtk-print-backends 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-print-backends object) => setting}
  @syntax{(setf (gtk:settings-gtk-print-backends object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a string for a list of print backends}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-print-backends} slot gets or
    sets a comma-separated list of print backends to use in the print dialog.
  @end{short}
  Available print backends depend on the GTK installation, and may include
  @code{\"file\"}, @code{\"cups\"}, @code{\"lpr\"} or @code{\"papi\"}.
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-print-preview-command ---------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-print-preview-command"
                                               'settings) t)
 "The @code{gtk-print-preview-command} property of type @code{:string}
  (Read / Write) @br{}
  A command to run for displaying the print preview. The command should
  contain a @code{f} placeholder, which will get replaced by the path to the
  PDF file. The command may also contain a @code{s} placeholder, which will get
  replaced by the path to a file containing the print settings in the format
  produced by the @fun{gtk:print-settings-to-file} function. The preview
  application is responsible for removing the PDF file and the print settings
  file when it is done. @br{}
  Default value:
  @code{\"evince --unlink-tempfile --preview --print-settings %s %f\"}")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-print-preview-command)
      "Accessor"
      (documentation 'settings-gtk-print-preview-command 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-print-preview-command object) => setting}
  @syntax{(setf (gtk:settings-gtk-print-preview-command object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a string for a command to run for displaying the print
    preview}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-print-preview-command} slot
    gets or sets a command to run for displaying the print preview.
  @end{short}
  The command should contain a @code{f} placeholder, which will get replaced by
  the path to the PDF file. The command may also contain a @code{s} placeholder,
  which will get replaced by the path to a file containing the print settings in
  the format produced by the @fun{gtk:print-settings-to-file} function. The
  preview application is responsible for removing the PDF file and the print
  settings file when it is done.
  @see-class{gtk:settings}
  @see-function{gtk:print-settings-to-file}")

;;; --- gtk:settings-gtk-recent-files-enabled ----------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-recent-files-enabled"
                                               'settings) t)
 "The @code{gtk-recent-files-enabled} property of type @code{:boolean}
  (Read / Write) @br{}
  Whether GTK should keep track of items inside the recently used resources
  list. If set to @em{false}, the list will always be empty. @br{}
  Default value: @em{true}")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-recent-files-enabled)
      "Accessor"
      (documentation 'settings-gtk-recent-files-enabled 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-recent-files-enabled object) => setting}
  @syntax{(setf (gtk:settings-gtk-recent-files-enabled object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a boolean whether GTK should keep track of items inside
    the recently used resources list}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-recent-files-enabled} slot
    gets or sets whether GTK should keep track of items inside the recently
    used resources list.
  @end{short}
  If set to @em{false}, the list will always be empty.
  @see-class{gtk:settings}
  @see-class{gtk:recent-manager}")

;;; --- gtk:settings-gtk-recent-files-max-age ----------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-recent-files-max-age"
                                               'settings) t)
 "The @code{gtk-recent-files-max-age} property of type @code{:int}
  (Read / Write) @br{}
  The maximum age, in days, of the items inside the recently used resources
  list. Items older than this setting will be excised from the list. If set to
  0, the list will always be empty, if set to -1, no item will be removed. @br{}
  Default value: -1")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-recent-files-max-age)
      "Accessor"
      (documentation 'settings-gtk-recent-files-max-age 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-recent-files-max-age object) => setting}
  @syntax{(setf (gtk:settings-gtk-recent-files-max-age object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{an integer for the maximum age, in days}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-recent-files-max-age} slot
    gets or sets the maximum age, in days, of the items inside the recently
    used resources list.
  @end{short}
  Items older than this setting will be excised from the list. If set to 0, the
  list will always be empty, if set to -1, no item will be removed.
  @see-class{gtk:settings}
  @see-class{gtk:recent-manager}")

;;; --- gtk:settings-gtk-shell-shows-app-menu ----------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-shell-shows-app-menu"
                                               'settings) t)
 "The @code{shell-shows-app-menu} property of type @code{:boolean}
  (Read / Write) @br{}
  Set to @em{true} if the desktop environment is displaying the application
  menu, @em{false} if the application should display it itself. @br{}
  Default value: @em{false}")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-shell-shows-app-menu)
      "Accessor"
      (documentation 'settings-gtk-shell-shows-app-menu 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-shell-shows-app-menu object) => setting}
  @syntax{(setf (gtk:settings-gtk-shell-shows-app-menu object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a boolean whether the environment is displaying the
    application menu}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-shell-shows-app-menu} slot
    gets or sets whether the desktop environment is displaying the application
    menu.
  @end{short}
  Set to @em{true} if the desktop environment is displaying the application
  menu, @em{false} if the application should display it itself.
  @begin[Warning]{dictionary}
    This property is deprecated since 4.20. This setting is not relevant
    anymore.
  @end{dictionary}
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-shell-shows-desktop -----------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-shell-shows-desktop"
                                               'settings) t)
 "The @code{gtk-shell-shows-desktop} property of type @code{:boolean}
  (Read / Write) @br{}
  Set to @em{true} if the desktop environment is displaying the desktop folder,
  @em{false} if not. @br{}
  Default value: @em{true}")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-shell-shows-desktop)
      "Accessor"
      (documentation 'settings-gtk-shell-shows-desktop 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-shell-shows-desktop object) => setting}
  @syntax{(setf (gtk:settings-gtk-shell-shows-desktop object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a boolean whether the environment is displaying the
    desktop folder}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-shell-shows-desktop} slot gets
    or sets whether the desktop environment is displaying the desktop folder.
  @end{short}
  Set to @em{true} if the desktop environment is displaying the desktop folder,
  @em{false} if not.
  @begin[Warning]{dictionary}
    This property is deprecated since 4.20. This setting is not relevant
    anymore.
  @end{dictionary}
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-shell-shows-menubar -----------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-shell-shows-menubar"
                                               'settings) t)
 "The @code{gtk-shell-shows-menubar} property of type @code{:boolean}
  (Read / Write) @br{}
  Set to @em{true} if the desktop environment is displaying the menubar,
  @em{false} if the application should display it itself. @br{}
  Default value: @em{false}")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-shell-shows-menubar)
      "Accessor"
      (documentation 'settings-gtk-shell-shows-menubar 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-shell-shows-menubar object) => setting}
  @syntax{(setf (gtk:settings-gtk-shell-shows-menubar object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a boolean whether the environment is displaying the
    menubar}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-shell-shows-menubar} slot gets
    or sets whether the desktop environment is displaying the menubar.
  @end{short}
  Set to @em{true} if the desktop environment is displaying the menubar,
  @em{false} if the application should display it itself.
  @begin[Warning]{dictionary}
    This property is deprecated since 4.20. This setting is not relevant
    anymore.
  @end{dictionary}
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-show-status-shapes ------------------------------------

#+(and gtk-4-14 liber-documentation)
(setf (documentation (liber:slot-documentation "gtk-show-status-shapes"
                                               'settings) t)
 "The @code{gtk-show-status-shapes} property of type @code{:boolean}
  (Read / Write) @br{}
  If @em{true}, widgets like switches include shapes to indicate their on/off
  state. Since 4.14 @br{}
  Default value: @em{false}")

#+(and gtk-4-14 liber-documentation)
(setf (liber:alias-for-function 'settings-gtk-show-status-shapes)
      "Accessor"
      (documentation 'settings-gtk-show-status-shapes 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-shell-shows-menubar object) => setting}
  @syntax{(setf (gtk:settings-gtk-shell-shows-menubar object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a boolean whether widgets include shapes to indicate their
    on/off state}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-shell-shows-menubar} slot gets
    or sets whether widgets like switches include shapes to indicate their
    on/off state.
  @end{short}

  Since 4.14
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-sound-theme-name --------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-sound-theme-name"
                                               'settings) t)
 "The @code{gtk-sound-theme-name} property of type @code{:string} (Read / Write)
  @br{}
  The XDG sound theme to use for event sounds. See the Sound Theme specification
  for more information on event sounds and sound themes. GTK itself does not
  support event sounds, you have to use a loadable module like the one that
  comes with the @code{libcanberra} library.")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-sound-theme-name)
      "Accessor"
      (documentation 'settings-gtk-sound-theme-name 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-sound-theme-name object) => setting}
  @syntax{(setf (gtk:settings-gtk-sound-theme-name object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a string for the sound theme name}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-sound-theme-name} slot gets or
    sets the XDG sound theme to use for event sounds.
  @end{short}
  See the Sound Theme specification for more information on event sounds and
  sound themes. GTK itself does not support event sounds, you have to use a
  loadable module like the one that comes with the @code{libcanberra} library.
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-split-cursor ------------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-split-cursor" 'settings) t)
 "The @code{gtk-split-cursor} property of type @code{:boolean} (Read / Write)
  @br{}
  Whether two cursors should be displayed for mixed left-to-right and
  right-to-left text. @br{}
  Default value: @em{true}")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-split-cursor)
      "Accessor"
      (documentation 'settings-gtk-split-cursor 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-split-cursor object) => setting}
  @syntax{(setf (gtk:settings-gtk-split-cursor object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a boolean whether two cursors should be displayed for
    mixed left-to-right and right-to-left text}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-split-cursor} slot gets or
    sets whether two cursors should be displayed for mixed left-to-right and
    right-to-left text.
  @end{short}
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-theme-name --------------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-theme-name" 'settings) t)
 "The @code{gtk-theme-name} property of type @code{:string} (Read / Write) @br{}
  The name of the theme to load.")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-theme-name)
      "Accessor"
      (documentation 'settings-gtk-theme-name 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-theme-name object) => setting}
  @syntax{(setf (gtk:settings-gtk-theme-name object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a string for the theme name}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-theme-name} slot gets or sets
    the name of the theme to load.
  @end{short}
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-titlebar-double-click ---------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-titlebar-double-click"
                                               'settings) t)
 "The @code{gtk-titlebar-double-click} property of type @code{:string}
  (Read / Write) @br{}
  This setting determines the action to take when a double click occures on the
  titlebar of client-side decorated windows. Recognized actions are
  @code{\"minimize\"}, @code{\"toggle-maximize\"}, @code{\"menu\"},
  @code{\"lower\"} or @code{\"none\"}. @br{}
  Default value: @code{\"toggle-maximize\"}")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-titlebar-double-click)
      "Accessor"
      (documentation 'settings-gtk-titlebar-double-click 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-titlebar-double-click object) => setting}
  @syntax{(setf (gtk:settings-gtk-titlebar-double-click object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a string for an action}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-titlebar-double-click} slot
    gets or sets the action to take when a double click occures on the titlebar
    of client-side decorated windows.
  @end{short}
  Recognized actions are @code{\"minimize\"}, @code{\"toggle-maximize\"},
  @code{\"menu\"}, @code{\"lower\"} or @code{\"none\"}.
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-titlebar-middle-click ---------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-titlebar-middle-click"
                                               'settings) t)
 "The @code{gtk-titlebar-middle-click} property of type @code{:string}
  (Read / Write) @br{}
  This setting determines the action to take when a middle-click occurs on the
  titlebar of client-side decorated windows. Recognized actions are
  @code{\"minimize\"}, @code{\"toggle-maximize\"}, @code{\"menu\"},
  @code{\"lower\"} or @code{\"none\"}. @br{}
  Default value: @code{\"none\"}")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-titlebar-middle-click)
      "Accessor"
      (documentation 'settings-gtk-titlebar-middle-click 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-titlebar-middle-click object) => setting}
  @syntax{(setf (gtk:settings-gtk-titlebar-middle-click object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a string for an action}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-titlebar-middle-click} slot
    gets or sets the action to take when a middle-click occurs on the titlebar
     of client-side decorated windows.
  @end{short}
  Recognized actions are @code{\"minimize\"}, @code{\"toggle-maximize\"},
  @code{\"menu\"}, @code{\"lower\"} or @code{\"none\"}.
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-titlebar-right-click ----------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-titlebar-right-click"
                                               'settings) t)
 "The @code{gtk-titlebar-right-click} property of type @code{:string}
  (Read / Write) @br{}
  This setting determines the action to take when a right-click occurs on the
  titlebar of client-side decorated windows. Recognized actions are
  @code{\"minimize\"}, @code{\"toggle-maximize\"}, @code{\"menu\"},
  @code{\"lower\"} or @code{\"none\"}. @br{}
  Default value: @code{\"menu\"}")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-titlebar-right-click)
      "Accessor"
      (documentation 'settings-gtk-titlebar-right-click 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-titlebar-right-click object) => setting}
  @syntax{(setf (gtk:settings-gtk-titlebar-right-click object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a string for an action}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-titlebar-right-click} slot
    gets or sets the action to take when a right-click occurs on the titlebar
    of client-side decorated windows.
  @end{short}
  Recognized actions are @code{\"minimize\"}, @code{\"toggle-maximize\"},
  @code{\"menu\"}, @code{\"lower\"} or @code{\"none\"}.
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-xft-antialias -----------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-xft-antialias"
                                               'settings) t)
 "The @code{gtk-xft-antialias} property of type @code{:int} (Read / Write) @br{}
  Whether to antialias Xft fonts: 0 = no, 1 = yes, -1 = default. @br{}
  Allowed values: [-1,1] @br{}
  Default value: -1")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-xft-antialias)
      "Accessor"
      (documentation 'settings-gtk-xft-antialias 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-xft-antialias object) => setting}
  @syntax{(setf (gtk:settings-gtk-xft-antialias object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a boolean whether to antialias Xft fonts}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-xft-antialias} slot gets or
    sets whether to antialias Xft fonts: 0 = no, 1 = yes, -1 = default.
  @end{short}
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-xft-dpi -----------------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-xft-dpi" 'settings) t)
 "The @code{gtk-xft-dpi} property of type @code{:int} (Read / Write) @br{}
  The resolution for Xft, in 1024 * dots/inch. -1 to use default value. @br{}
  Allowed values: [-1,1048576] @br{}
  Default value: -1")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-xft-dpi)
      "Accessor"
      (documentation 'settings-gtk-xft-dpi 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-xft-dpi object) => setting}
  @syntax{(setf (gtk:settings-gtk-xft-dpi object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{an integer for the resolution for Xft}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-xft-dpi} slot gets or sets
    the resolution for Xft, in 1024 * dots/inch. -1 to use default value.
  @end{short}
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-xft-hinting -------------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-xft-hinting"
                                               'settings) t)
 "The @code{gtk-xft-hinting} property of type @code{:int} (Read / Write) @br{}
  Whether to hint Xft fonts: 0 = no, 1 = yes, -1 = default. @br{}
  Allowed values: [-1,1] @br{}
  Default value: -1")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-xft-hinting)
      "Accessor"
      (documentation 'settings-gtk-xft-hinting 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-xft-hinting object) => setting}
  @syntax{(setf (gtk:settings-gtk-xft-hinting object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{an integer whether to hint Xft fonts}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-xft-hinting} slot gets or
    sets whether to hint Xft fonts: 0 = no, 1 = yes, -1 = default.
  @end{short}
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-xft-hintstyle -----------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-xft-hintstyle"
                                               'settings) t)
 "The @code{gtk-xft-hintstyle} property of type @code{:string} (Read / Write)
  @br{}
  What degree of hinting to use: @code{hintnone}, @code{hintslight},
  @code{hintmedium}, or @code{hintfull}. @br{}
  Default value: @code{nil}")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-xft-hintstyle)
      "Accessor"
      (documentation 'settings-gtk-xft-hintstyle 'function)
 "@version{2026-08-30}
  @syntax{(gtk:settings-gtk-xft-hintstyle object) => setting}
  @syntax{(setf (gtk:settings-gtk-xft-hintstyle object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a string for the deegree of hinting}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-xft-hintstyle} slot gets or
    sets the degree of hinting to use: @code{hintnone}, @code{hintslight},
    @code{hintmedium}, or @code{hintfull}.
  @end{short}
  @see-class{gtk:settings}")

;;; --- gtk:settings-gtk-xft-rgba ----------------------------------------------

#+liber-documentation
(setf (documentation (liber:slot-documentation "gtk-xft-rgba" 'settings) t)
 "The @code{gtk-xft-rgba} property of type @code{:string} (Read / Write) @br{}
  The type of subpixel antialiasing:
  @code{none}, @code{rgb}, @code{bgr}, @code{vrgb}, @code{vbgr}. @br{}
  Default value: @code{nil}")

#+liber-documentation
(setf (liber:alias-for-function 'settings-gtk-xft-rgba)
      "Accessor"
      (documentation 'settings-gtk-xft-rgba 'function)
 "@version{2025-09-23}
  @syntax{(gtk:settings-gtk-xft-rgba object) => setting}
  @syntax{(setf (gtk:settings-gtk-xft-rgba object) setting)}
  @argument[object]{a @class{gtk:settings} object}
  @argument[setting]{a string for the type of subpixel antialiasing}
  @begin{short}
    The accessor for the @slot[gtk:settings]{gtk-xft-rgba} slot gets or sets
    the type of subpixel antialiasing: @code{none}, @code{rgb}, @code{bgr},
    @code{vrgb}, @code{vbgr}.
  @end{short}
  @see-class{gtk:settings}")

;;; ----------------------------------------------------------------------------
;;; gtk_settings_get_default
;;; ----------------------------------------------------------------------------

;; The default GtkSettings object for the default display is a global skeleton
;; object.

(cffi:defcfun ("gtk_settings_get_default" %settings-default) (g:object settings))

(let (settings)
  (defun settings-default  ()
   #+liber-documentation
   "@version{2026-01-17}
    @begin{return}
      The @class{gtk:settings} object, if there is no default display, then
      returns @code{nil}.
    @end{return}
    @begin{short}
      Gets the @class{gtk:settings} object for the default GDK display, creating
      it if necessary.
    @end{short}
    See the @fun{gtk:settings-for-display} function.
    @see-class{gtk:settings}
    @see-function{gtk:settings-for-display}"
    (or settings
        (setf settings (%settings-default)))))

(export 'settings-default)

;;; ----------------------------------------------------------------------------
;;; gtk_settings_get_for_display
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gtk_settings_get_for_display" settings-for-display)
    (g:object settings)
#+liber-documentation
 "@version{2026-03-26}
  @argument[display]{a @class{gdk:display} object}
  @return{The @class{gtk:settings} object.}
  @begin{short}
    Gets the @class{gtk:settings} object for @arg{display}, creating it if
    necessary.
  @end{short}
  @see-class{gtk:settings}
  @see-class{gdk:display}"
  (display (g:object gdk:display)))

(export 'settings-for-display)

;;; ----------------------------------------------------------------------------
;;; gtk_settings_reset_property
;;; ----------------------------------------------------------------------------

(cffi:defcfun ("gtk_settings_reset_property" settings-reset-property) :void
 #+liber-documentation
 "@version{2025-07-27}
  @argument[settings]{a @class{gtk:settings} object}
  @argument[name]{a string for the name of the setting to reset}
  @begin{short}
    Undoes the effect of calling the @fun{g:object-property} function to install
    an application-specific value for a setting.
  @end{short}
  After this call, the setting will again follow the session-wide value for
  this setting.
  @see-class{gtk:settings}
  @see-function{g:object-property}"
  (settings (g:object settings))
  (name :string))

(export 'settings-reset-property)

;;; --- End of file gtk4.settings.lisp -----------------------------------------
