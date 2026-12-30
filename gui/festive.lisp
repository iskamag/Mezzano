;;;; Festive holiday theme
;;;;
;;;; A cohesive, low-contrast winter palette (deep blue-grey background, warm
;;;; cream text, pine-green title bars) plus a couple of desktop icons for the
;;;; snowfall screensaver and a holiday greeting. Call INSTALL once after the
;;;; desktop and theme have been loaded; everything is additive so other
;;;; desktop customisations can append their own icons safely.

(defpackage :mezzano.gui.festive
  (:use :cl)
  (:local-nicknames (:gui :mezzano.gui)
                    (:theme :mezzano.gui.theme)
                    (:mat :mezzano.gui.material)
                    (:comp :mezzano.gui.compositor))
  (:export #:install
           #:install-theme
           #:install-icons
           #:install-wallpaper
           #:enable-screensaver
           #:*festive-wallpaper*
           #:*holiday-icons*))

(in-package :mezzano.gui.festive)

(defparameter *festive-wallpaper* "LOCAL:>Icons>mauve-snow.png")

(defparameter *holiday-icons*
  '(("LOCAL:>Icons>snowfall.png" "Snowfall" "(mezzano.gui.snowfall:spawn)")
    ("LOCAL:>Icons>festive-greeting.png" "Happy Holidays" "(ed \"LOCAL:>HOLIDAYS.md\")")))

(defun install-theme ()
  "Install the neoclassical evergreen/brass/cream palette."
  (mat:install-theme)
  (setf theme:*desktop-text* (gui:make-colour-from-octets #xFB #xF4 #xE2))
  (values))

(defun install-icons ()
  "Append the festive desktop icons if they are not already present."
  (dolist (icon *holiday-icons*)
    (unless (member icon mezzano.gui.desktop::*icons* :test #'equal)
      (setf mezzano.gui.desktop::*icons*
            (append mezzano.gui.desktop::*icons* (list icon)))))
  (values))

(defun install-wallpaper (&optional (path *festive-wallpaper*))
  "Set the desktop wallpaper if PATH exists and the desktop is running."
  (when (and path
             (boundp 'mezzano.internals::*desktop*)
             mezzano.internals::*desktop*
             (ignore-errors (probe-file path)))
    (mezzano.supervisor:fifo-push
     (make-instance 'mezzano.gui.desktop::set-background-image
                    :image-pathname (pathname path))
     mezzano.internals::*desktop*))
  (values))

(defun enable-screensaver (&optional (seconds (* 15 60)))
  "Use the snowfall screensaver after SECONDS of idleness."
  (setf comp:*screensaver-spawn-function* 'mezzano.gui.snowfall:spawn
        comp:*screensaver-time* seconds)
  (values))

(defun install (&key (palette t) (icons t) (wallpaper t) (screensaver t))
  "Install the festive palette, desktop icons, wallpaper and screensaver."
  (when palette (install-theme))
  (when icons (install-icons))
  (when wallpaper (install-wallpaper))
  (when screensaver (enable-screensaver))
  (values))
