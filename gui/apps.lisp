;;;; Shared application registry.
;;;;
;;;; Maps the desktop icon entries to launch metadata (notably the window
;;;; KIND used to detect and raise running applications).

(defpackage :mezzano.gui.apps
  (:use :cl)
  (:export #:app
           #:make-app
           #:app-name
           #:app-icon
           #:app-spawn
           #:app-kind
           #:apps
           #:default-icons
           #:find-app-for-icon
           #:register-app
           #:spawn-form
           #:spawn-icon))

(in-package :mezzano.gui.apps)

(defstruct app
  icon name spawn kind)

(defparameter *apps*
  (list
   (make-app :icon "LOCAL:>Icons>Terminal.png" :name "Lisp REPL"
             :spawn "(mezzano.gui.fancy-repl:spawn)" :kind :lisp-repl)
   (make-app :icon "LOCAL:>Icons>Chat.png" :name "IRC"
             :spawn "(mezzano.irc-client:spawn)" :kind :irc)
   (make-app :icon "LOCAL:>Icons>Editor.png" :name "Editor"
             :spawn "(med:spawn)" :kind :editor)
   (make-app :icon "LOCAL:>Icons>Mandelbrot.png" :name "Mandelbrot"
             :spawn "(mezzano.mandelbrot:spawn)" :kind :mandelbrot)
   (make-app :icon "LOCAL:>Icons>Peek.png" :name "Keymap"
             :spawn "(mezzano.gui.settings:spawn)" :kind :settings)
   (make-app :icon "LOCAL:>Icons>Peek.png" :name "Peek"
             :spawn "(mezzano.gui.peek:spawn)" :kind :peek)
   (make-app :icon "LOCAL:>Icons>Peek.png" :name "Spy"
             :spawn "(mezzano.gui.spy:spawn)" :kind :spy)
   (make-app :icon "LOCAL:>Icons>Peek.png" :name "Memory Monitor"
             :spawn "(mezzano.gui.memory-monitor:spawn)" :kind :memory-monitor)
   (make-app :icon "LOCAL:>Icons>cpu-monitor.png" :name "CPU Monitor"
             :spawn "(mezzano.gui.cpu-monitor:spawn)" :kind :cpu-monitor)
   (make-app :icon "LOCAL:>Icons>neko-icon.png" :name "Neko"
             :spawn "(mezzano.gui.neko:toggle)")
   (make-app :icon "LOCAL:>Icons>Filer.png" :name "Filer"
             :spawn "(mezzano.gui.filer:spawn)" :kind :filer)
   (make-app :icon "LOCAL:>Icons>Telnet.png" :name "Telnet"
             :spawn "(mezzano.telnet:spawn)" :kind :telnet))
  "Default applications, in desktop icon order.")

(defun apps ()
  *apps*)

(defun default-icons ()
  "Return the legacy desktop icon specs for the default applications."
  (mapcar (lambda (app) (list (app-icon app) (app-name app) (app-spawn app)))
          *apps*))

(defun find-app-for-icon (icon-spec)
  "Find the application metadata matching an icon spec (ICON NAME SPAWN)."
  (when (consp icon-spec)
    (or (find (third icon-spec) *apps* :key #'app-spawn :test #'equal)
        (find (second icon-spec) *apps* :key #'app-name :test #'equal))))

(defun register-app (name icon spawn &key kind)
  "Register an application for the desktop and dock.
Also appends the icon to the desktop's icon list when the desktop is loaded."
  (let ((app (find name *apps* :key #'app-name :test #'equal)))
    (if app
        (setf (app-icon app) icon
              (app-spawn app) spawn
              (app-kind app) kind)
        (setf *apps* (append *apps* (list (make-app :icon icon :name name :spawn spawn :kind kind)))))
    (let ((pkg (find-package :mezzano.gui.desktop)))
      (when pkg
        (let ((sym (find-symbol "*ICONS*" pkg)))
          (when (and sym (boundp sym))
            (unless (find name (symbol-value sym)
                          :key (lambda (item) (and (consp item) (second item)))
                          :test #'equal)
              (setf (symbol-value sym)
                    (append (symbol-value sym) (list (list icon name spawn)))))))))
    app))

(defun spawn-form (form)
  "Evaluate a launch form string in the CL-USER package."
  (let ((*package* (find-package :cl-user)))
    (eval (read-from-string form))))

(defun spawn-icon (icon-spec)
  "Launch the application described by an icon spec."
  (spawn-form (third icon-spec)))
