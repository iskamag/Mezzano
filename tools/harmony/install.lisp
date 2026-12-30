;;;; Load this file from the staged tree via REMOTE: in a running Mezzano.
(in-package #:cl-user)

(let ((base (merge-pathnames "deps/" (uiop:pathname-directory-pathname *load-truename*)))
      (dest #p"LOCAL:>Source>harmony>"))
  (dolist (pattern '("**/*.lisp" "**/*.asd" "text-draw-20260101-git/styles.txt"))
    (mezzano.internals::copy-many (merge-pathnames pattern base) base dest :verbose nil))
  (mezzano.internals::copy-file (merge-pathnames "mezzano-music/Music.png" base)
                                #p"LOCAL:>Icons>Music.png" '(unsigned-byte 8))
  (load (merge-pathnames "setup.lisp" dest)))
