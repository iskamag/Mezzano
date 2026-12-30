;;; ps2-keyboard.lisp --- driver for PS/2 keyboard

;;; Commentary:

;; Definitions:
;;
;; PS/2: Personal System/2 standard for keyboard and mouse ports.

;;; Code:

(in-package :mezzano.supervisor.ps/2-keyboard)

;; PS/2 keyboard commands.
(defconstant +command-set-scan-code-set+ #xf0
  "Set PS/2 keyboard scan code set.")
(defconstant +command-enable-scanning+ #xf4
  "Enable PS/2 keyboard scanning.")
(defconstant +command-disable-scanning+ #xf5
  "Disable PS/2 keyboard scanning.")

(defun initialize (&optional (scan-code-set 2))
  "Initialize a PS/2 keyboard on the PS/2 controller keyboard port."
  (when (not (i8042:device-write-keyboard +command-disable-scanning+))
    (sup:debug-print-line "ps/2 keyboard disable scanning failed."))
  (i8042:data-buffer-flush)
  (sup:debug-print-line "ps/2 keyboard set scan code set " scan-code-set ".")
  (when (not (and (i8042:device-write-keyboard +command-set-scan-code-set+)
                  (i8042:device-write-keyboard scan-code-set)))
    (sup:debug-print-line "ps/2 keyboard set scan code set " scan-code-set " failed."))
  (when (not (i8042:device-write-keyboard +command-enable-scanning+))
    (sup:debug-print-line "ps/2 keyboard enable scanning failed."))
  nil)

;;; ps2-keyboard.lisp ends here
