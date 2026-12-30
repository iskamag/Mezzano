(in-package #:cl-user)

;; The release image already contains these systems. Their build host may
;; be inaccessible, so don't ask ASDF to check timestamps on REMOTE:.
(dolist (sys '(:wasm2cl :alexandria :babel :bordeaux-threads :closer-mop :trivial-features :trivial-gray-streams))
  (asdf:register-immutable-system sys))

(let ((base (uiop:pathname-directory-pathname *load-truename*)))
  (dolist (dir '("trivial-indent-20260101-git" "documentation-utils-20260101-git"
                 "atomics-20260101-git" "stealth-mixin-20211020-git"
                 "text-draw-20260101-git" "harmony-20260101-git"
                 "cl-mixed-20260101-git" "cl-mixed-20260101-git/extensions"
                 "cffi-20260101-git" "yason-20250622-git"
                 "mezzano-audio-wasm" "mezzano-music"))
    (pushnew (merge-pathnames (make-pathname :directory (cons :relative (uiop:split-string dir :separator "/"))
                                             :defaults base)
                              base)
             asdf:*central-registry* :test #'equal)))
(let ((mezzano.internals::*compile-parallel* t) (*compile-print* nil)
      (mezzano.internals::*compile-file-worker-stack-size* (* 16 1024 1024)))
  (let ((mezzano.compiler::*optimize-policy* '(safety 0 debug 0 speed 3 compilation-speed 0))
        (mezzano.compiler.frontend::*optimization-passes* '(mezzano.compiler.frontend::apply-transforms))
        (mezzano.compiler.frontend::*max-optimizer-iterations* 5))
    (asdf:load-system :mezzano-audio-wasm))
  (asdf:load-system :harmony)
  (asdf:load-system :mezzano-music))
