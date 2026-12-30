(in-package :mezzano.internals)

(defun relativize-dir (path base)
  (let* ((p (rest (pathname-directory path)))
         (b (rest (pathname-directory base)))
         (common (loop for x in p
                       for y in b
                       while (string-equal x y)
                       count t)))
    ;; Directory listings may resolve symlinks in the prefix. If a suffix of
    ;; BASE appears later in PATH, strip through it; otherwise strip the common
    ;; prefix (e.g. a symlink target outside BASE).
    (loop for count from (min (length p) (length b)) downto 1 do
      (loop for start from (- (length p) count) downto common do
        (when (loop for i below count
                    always (string-equal (nth i (last b count))
                                         (nth (+ start i) p)))
          (return-from relativize-dir
            (list* :relative (nthcdr (+ start count) p))))))
    (list* :relative (nthcdr common p))))

(defun guess-element-type-from-extension (type-name)
  (if (member type-name '("jpeg" "jpg" "png" "gif" "bmp" "ico" "icns" "pdf"
                          "ttf" "ttc" "otf" "gz" "zip" "xz" "bz2" "7z" "rar"
                          "avi" "wav" "ogg" "mp3" "flac" "mus" "mod" "xm" "s3m" "it" "tga" "xpm"
                          "dat" "pat" "lmp" "wad" "pak" "milk"
                          "pxa" "pxe" "pxm" "pbm" "tsc" "tbl" "db"
                          "dll" "exe" "lib" "bin" "so" "o" "a"
                          "wasm" "class" "jar" "woff" "woff2")
              :test #'string-equal)
      '(unsigned-byte 8)
      'character))

(defun copy-many (files base-path dest-path &key filter (verbose t) type-resolver)
  (dolist (f (directory files))
    (when (and (pathname-name f)
               (or (not filter)
                   (funcall filter f)))
      (let* ((dir (relativize-dir f base-path))
             (real-path (merge-pathnames
                         (make-pathname :directory dir
                                        :name (pathname-name f)
                                        :type (pathname-type f)
                                        :defaults dest-path)
                         dest-path)))
        (ensure-directories-exist real-path)
        (when verbose
          (format t "Copy ~S -> ~S~%" f real-path))
        (with-simple-restart (skip "Skip copying file ~S" f)
          (copy-file f real-path (if type-resolver
                                     (funcall type-resolver f)
                                     (guess-element-type-from-extension (pathname-type f)))))))))

(defun load-mcclim-systems (&optional (home (user-homedir-pathname)))
  ;; ASDF's default HOME tree also covers the pinned mcclim-deps projects.
  ;; Keep numeric component names and temporary files on the source host.
  (let ((*default-pathname-defaults* home))
    (dolist (system '(:mcclim :clim-examples :cl-ppcre :clim-listener :clouseau))
      (asdf:load-system system))
    (assert (equal "1.0.0" (asdf:component-version (asdf:find-system :mcclim))))
    (let ((port (uiop:symbol-call :clim :find-port)))
      (assert (typep port (find-symbol "MEZZANO-PORT" :clim-mezzano)))
      ;; Load font bytes while REMOTE is available, before the release snapshot.
      (assert (uiop:symbol-call :clime :port-all-font-families port
                                :preload t :invalidate-cache t)))
    (setf *inspect-hook* (find-symbol "INSPECT" :clouseau))))

(defun mcclim-setup ()
  ;; Preserve uppercase directories when using a logical SYS:HOME registry.
  (dolist (pair '(("HOME;|mcclim|;|Backends|;PDF;**;*.*.*" "mcclim/Backends/PDF/**/")
                  ("HOME;|mcclim|;|Libraries|;ESA;**;*.*.*" "mcclim/Libraries/ESA/**/")
                  ("HOME;|mcclim|;|Toolkits|;CLIM;**;*.*.*" "mcclim/Toolkits/CLIM/**/")))
    (push (list (first pair) (merge-pathnames (second pair) (user-homedir-pathname)))
          (logical-pathname-translations "SYS")))
  (asdf:clear-configuration)
  (load-mcclim-systems)
  (let ((icon-path (translate-logical-pathname
                    (symbol-value
                     (read-from-string "clim-listener::*icon-path*")))))
    (copy-many (make-pathname :defaults icon-path
                              :name :wild
                              :type "xpm")
               icon-path
               #p"LOCAL:>Icons>"))
  (setf (symbol-value (read-from-string "clim-listener::*icon-path*")) #p"LOCAL:>Icons>")
  (clrhash (symbol-value (read-from-string "clim-listener::*icon-cache*")))
  ;;(setf (symbol-value (read-from-string "beirc::*beirc-user-init-file*"))
  ;;      #p"LOCAL:>beirc.lisp")
  (mezzano.gui.apps:register-app "McCLIM Listener" "LOCAL:>Icons>Terminal.png"
                                 "(clim-listener:run-listener :new-process t)"
                                 :kind :mcclim-listener)
  (setf mezzano.gui.desktop::*icons*
        (append mezzano.gui.desktop::*icons*
                '(;;("LOCAL:>Icons>Chat.png" "beirc" "(beirc:beirc :new-process t)")
                  ("LOCAL:>Icons>Editor.png" "McCLIM Demos" "(mezzano.supervisor:make-thread (lambda ()
                                                                                               (let ((*terminal-io* (make-instance 'mezzano.gui.popup-io-stream:popup-io-stream
                                                                                                                                   :title \"McCLIM Demos console\"))
                                                                                                     (*standard-input* (make-synonym-stream '*terminal-io*))
                                                                                                     (*standard-output* (make-synonym-stream '*terminal-io*))
                                                                                                     (*error-output* (make-synonym-stream '*terminal-io*))
                                                                                                     (*trace-output* (make-synonym-stream '*terminal-io*))
                                                                                                     (*debug-io* (make-synonym-stream '*terminal-io*))
                                                                                                     (*query-io* (make-synonym-stream '*terminal-io*)))
                                                                                                 (clim-demo:demodemo)))
                                                              :name \"McCLIM Demos\")")))))

(defun editor-backup-path-p (path)
  (let ((name (or (pathname-name path) "")))
    (and (>= (length name) 2)
         (string= name ".#" :end1 2 :end2 2))))

(defun file-filter (path)
  (not (or (member ".git" (pathname-directory path) :test #'string-equal)
           (search '("pr-review" "state") (pathname-directory path) :test #'string-equal)
           (member "notes" (pathname-directory path) :test #'string-equal)
           (member "prof" (pathname-directory path) :test #'string-equal)
           (member "iso-stage" (pathname-directory path) :test #'string-equal)
           (member "build-arm64" (pathname-directory path) :test #'string-equal)
           (member "build-x86-64" (pathname-directory path) :test #'string-equal)
           (member "target" (pathname-directory path) :test #'string-equal)
           (eql (pathname-version path) :previous)
           (editor-backup-path-p path)
           (string-equal (pathname-name path) "atom-rombios")
           (string-equal (pathname-name path) "atom-rombios2M")
           (string-equal (pathname-name path) "cbmemc-1")
           (string-equal (pathname-name path) ".git")
           (string-equal (pathname-name path) "build-x86-64")
           (string-equal (pathname-name path) "build-arm64")
           (string-equal (pathname-type path) "log")
           (string-equal (pathname-type path) "llf")
           (string-equal (pathname-type path) "fasl")
           (string-equal (pathname-type path) "image")
           (string-equal (pathname-type path) "vmdk")
           (string-equal (pathname-type path) "map")
           (string-equal (pathname-type path) "iso")
           (string-equal (pathname-type path) "img")
           (string-equal (pathname-type path) "pcap")
           (string-equal (pathname-type path) "raw")
           (string-equal (pathname-name path) "vboxserio"))))

(defun load-quicklisp ()
  (copy-many (merge-pathnames "quicklisp-client/**/*.*" (user-homedir-pathname))
             (merge-pathnames "quicklisp-client/" (user-homedir-pathname))
             #p"local:>Quicklisp>"
             :filter 'file-filter)
  (load "LOCAL:>Quicklisp>setup.lisp"))

(defun copy-sources ()
  ;; Copy Mezz source.
  (copy-many (merge-pathnames "**/*.*" *default-pathname-defaults*)
             *default-pathname-defaults*
             #p"LOCAL:>Mezzano>"
             :filter 'file-filter)
  ;; And everything else.
  (copy-many (merge-pathnames "*/**/*.*" (user-homedir-pathname))
             (user-homedir-pathname)
             #p"LOCAL:>Source>"
             :filter (lambda (path)
                       (not (or (member ".git" (pathname-directory path) :test #'string-equal)
                                (member ".cache" (pathname-directory path) :test #'string-equal)
                                (member ".slime" (pathname-directory path) :test #'string-equal)
                                ;; Huge generated wasm2cl checkout; loaded from the
                                ;; build home during release builds instead.
                                (member "wasm2cl" (pathname-directory path) :test #'string-equal)
                                (member "test-music" (pathname-directory path) :test #'string-equal)
                                (member "cerberus-bench" (pathname-directory path) :test #'string-equal)
                                (member "wasi-gl-probe-sys" (pathname-directory path) :test #'string-equal)
                                (member "target" (pathname-directory path) :test #'string-equal)
                                (member "Fonts" (pathname-directory path) :test #'string-equal)
                                (member "Iota" (pathname-directory path) :test #'string-equal)
                                (eql (pathname-version path) :previous)
                                (editor-backup-path-p path)
                                (string-equal (pathname-name path) ".git")
                                (string-equal (pathname-type path) "llf")
                                (string-equal (pathname-type path) "fasl")
                                (string-equal (pathname-type path) "avi")))))

  (copy-many (merge-pathnames "*.avi" (user-homedir-pathname))
             (user-homedir-pathname)
             #p"LOCAL:>Videos>"))

(defun warm-up-class-constructors ()
  "Populate make-instance constructors for every class in the system."
  (loop
     for class across (get-all-objects (lambda (object) (typep object 'standard-class)))
     do (ignore-errors
          (format t "~S~%" class)
          (mezzano.clos::safe-class-constructor class))))

(defpackage :prboom
  (:use :cl)
  (:export #:spawn))

(defpackage :sdlquake
  (:use :cl)
  (:export #:spawn))

(defun spawn-wasm2cl-game (system thread-name quit-message directory console-title
                           &key (kind :game) (window-name console-title))
  (mezzano.supervisor:make-thread
   (lambda ()
     (with-simple-restart (quit quit-message)
       (funcall (symbol-function (find-symbol "CALL-WITH-GRAPHICS-SUPPORT" "IOTA-SDL"))
                (lambda ()
                  (let ((*default-pathname-defaults* directory))
                    (funcall (symbol-function (find-symbol "RUN" "WASM2CL-WASIP1"))
                             system)))
                :kind kind :name window-name)))
   :name thread-name
   :initial-bindings
   `((*terminal-io* ,(make-broadcast-stream))
     (*standard-input* ,(make-synonym-stream '*terminal-io*))
     (*standard-output* ,(make-synonym-stream '*terminal-io*))
     (*error-output* ,(make-synonym-stream '*terminal-io*))
     (*trace-output* ,(make-synonym-stream '*terminal-io*))
     (*debug-io* ,(make-instance 'mezzano.gui.popup-io-stream:popup-io-stream
                                 :title console-title))
     (*query-io* ,(make-synonym-stream '*terminal-io*)))))

(defun prboom:spawn ()
  (spawn-wasm2cl-game :prboom-sys "prboom" "Quit Doom"
                      #p"LOCAL:>Games>Doom>" "prboom console"
                      :kind :doom :window-name "Doom"))

(defun sdlquake:spawn ()
  (spawn-wasm2cl-game :sdlquake-sys "sdlquake" "Quit Quake"
                      #p"LOCAL:>Games>Quake>" "sdlquake console"
                      :kind :quake :window-name "Quake"))

(defun load-release-system (name)
  ;; Register only systems actually loaded into the image. CLEAR-SYSTEM
  ;; then replaces ASDF's disk build record with the preloaded one, so
  ;; future-dated dependency outputs don't force every consumer to rebuild.
  (asdf:load-system name)
  (asdf:register-immutable-system name)
  (asdf:clear-system name))

(defun load-wasm2cl-games ()
  ;; Doom & Quake, translated by wasm2cl.
  ;; It's assumed that wasm2cl is present (or linked) in the home directory
  ;; with prboom-sys and sdlquake-sys generated and their data populated.
  (let ((*default-pathname-defaults* (merge-pathnames "wasm2cl/" (user-homedir-pathname)))
        (mezzano.compiler.frontend::*max-optimizer-iterations* 200)
        (mezzano.internals::*compile-parallel* t))
    ;; Use make clean after changing the runtime's macros or inline functions.
    (dolist (name '(:nibbles :babel))
      (load-release-system name))
    ;; Compile :wasm2cl without inline-functions so binary arithmetic ops stay
    ;; visible to ub64 transforms without globally mutating *symbol-function-info*.
    (let ((mezzano.compiler.frontend::*optimization-passes*
            (remove 'mezzano.compiler.frontend::inline-functions
                    mezzano.compiler.frontend::*optimization-passes*)))
      (load-release-system :wasm2cl))
    ;; Load CIRCE whole-module pure-CL compiler so all wasm2cl games (Doom,
    ;; Quake, projectM, Cave Story) compile via CIRCE's Tarjan-SCC Liquid backend.
    (let ((circe-dir (merge-pathnames "circe/" (user-homedir-pathname))))
      (when (probe-file (merge-pathnames "circe.asd" circe-dir))
        (pushnew circe-dir asdf:*central-registry* :test #'equal)
        (format t "~&Loading :CIRCE whole-module compiler from ~A...~%" circe-dir)
        (load-release-system :circe)))
    ;; projectM's generated imports resolve the MEZZANO-VIRGL package, so
    ;; load the WASI bridge before compiling/loading :projectm-sys.
    (asdf:load-system :mezzano-virgl-wasm)
    ;; Compile Doom and Quake with full non-inlining optimization passes
    ;; (constprop, simplify, kill-temporaries, value-aware-lowering, CFG, transforms)
    ;; so software rasterizers run at full speed while keeping ub64 transforms intact.
    (let ((*compile-parallel* t)
          (*compile-verbose* nil)
          (*compile-print* nil)
          (sys.int::*compile-file-worker-stack-size* (* 16 1024 1024))
          (mezzano.compiler::*optimize-policy*
            '(safety 0 debug 0 speed 3 compilation-speed 0))
          (mezzano.compiler.frontend::*optimization-passes*
            (remove 'mezzano.compiler.frontend::inline-functions
                    mezzano.compiler.frontend::*optimization-passes*))
          (mezzano.compiler.frontend::*max-optimizer-iterations* 20))
      (asdf:load-system :prboom-sys)
      (asdf:load-system :sdlquake-sys))
    ;; Huge generated C++ library (projectM): transform-only keeps build time & function area bounded.
    (let ((*compile-parallel* t)
          (*compile-verbose* nil)
          (*compile-print* nil)
          (sys.int::*compile-file-worker-stack-size* (* 16 1024 1024))
          (mezzano.compiler::*optimize-policy*
            '(safety 0 debug 0 speed 3 compilation-speed 0))
          (mezzano.compiler.frontend::*optimization-passes*
            '(mezzano.compiler.frontend::apply-transforms))
          (mezzano.compiler.frontend::*max-optimizer-iterations* 5))
      ;; libprojectM built for WASI and linked against Mesa's virgl driver.
      (asdf:load-system :projectm-sys))
    ;; Doom
    (ensure-directories-exist "LOCAL:>Games>Doom>")
    (copy-many (merge-pathnames "prboom-sys/data/**/*.*" *default-pathname-defaults*)
               (merge-pathnames "prboom-sys/data/" *default-pathname-defaults*)
               #p"LOCAL:>Games>Doom>"
               :type-resolver (lambda (path)
                                (declare (ignore path))
                                '(unsigned-byte 8))
               :filter (lambda (path)
                         (not (and (string-equal (pathname-name path) "Makefile")
                                   (member (pathname-type path) '("am" "in") :test #'string-equal)))))
    (ensure-directories-exist "LOCAL:>Icons>")
    (copy-file "prboom-sys/caco.png" "LOCAL:>Icons>caco.png" '(unsigned-byte 8))
    (mezzano.gui.apps:register-app "Doom" "LOCAL:>Icons>caco.png"
                                   "(prboom:spawn)" :kind :doom)
    ;; Quake
    (ensure-directories-exist "LOCAL:>Games>Quake>id1>")
    (copy-many (merge-pathnames "sdlquake-sys/id1/**/*.*" *default-pathname-defaults*)
               (merge-pathnames "sdlquake-sys/id1/" *default-pathname-defaults*)
               #p"LOCAL:>Games>Quake>id1>"
               :type-resolver (lambda (path)
                                (declare (ignore path))
                                '(unsigned-byte 8))
               :filter (lambda (path)
                         (string-equal (pathname-type path) "pak")))
    (copy-file "sdlquake-sys/quake.png" "LOCAL:>Icons>quake.png" '(unsigned-byte 8))
    (mezzano.gui.apps:register-app "Quake" "LOCAL:>Icons>quake.png"
                                   "(sdlquake:spawn)" :kind :quake)))

;;; Harmony music player + projectM visualizer.
;;;
;;; Deps are staged in Mezzano/build-harmony/deps by tools/harmony/prepare.py.

(defun load-harmony ()
  ;; Harmony's installer treats these as built into the image. On a
  ;; fresh release they haven't been pulled in by McCLIM yet.
  (dolist (name '(:alexandria :trivial-features :trivial-gray-streams :bordeaux-threads :closer-mop))
    (load-release-system name))
  (let* ((base #p"LOCAL:>Mezzano>build-harmony>deps>")
         (app-source #p"LOCAL:>Mezzano>applications>music>")
         (dest #p"LOCAL:>Source>harmony>")
         (app-dest #p"LOCAL:>Source>harmony>mezzano-music>")
         (preset-source #p"LOCAL:>Mezzano>tools>harmony>projectm-presets>")
         (preset-dest #p"LOCAL:>Games>Music>presets>")
         (music-dest #p"LOCAL:>Games>Music>")
         (music-png (make-pathname :name "Music" :type "png"
                                   :defaults app-source)))
    (ensure-directories-exist dest)
    ;; LOCAL pathnames use '>' separators; '/' in a namestring becomes part
    ;; of the file name, so build the directory components explicitly.
    (dolist (pattern
             (list (make-pathname :directory '(:relative :wild-inferiors)
                                  :name :wild :type "lisp" :defaults base)
                   (make-pathname :directory '(:relative :wild-inferiors)
                                  :name :wild :type "asd" :defaults base)
                   (make-pathname :directory '(:relative "text-draw-20260101-git")
                                  :name "styles" :type "txt" :defaults base)))
      (copy-many (merge-pathnames pattern base) base dest
                 :verbose nil
                 :filter (lambda (path)
                           (and (not (string-equal (pathname-type path) "llf"))
                                (not (member "mezzano-music" (pathname-directory path)
                                             :test #'string-equal))))))
    ;; Always copy mezzano-music from applications/music so it never lags build-harmony/deps.
    (ensure-directories-exist app-dest)
    (let* ((app-wild (make-pathname :directory (append (pathname-directory app-source)
                                                       '(:wild-inferiors))
                                    :name :wild :type :wild :defaults app-source))
           (app-files (directory app-wild)))
      (format t "Copying ~D mezzano-music files from ~S -> ~S~%"
              (length app-files) app-source app-dest)
      (copy-many app-wild app-source app-dest
                 :verbose nil
                 :filter (lambda (path)
                           (not (string-equal (pathname-type path) "llf")))))
    (ensure-directories-exist #p"LOCAL:>Icons>")
    (copy-file music-png
               #p"LOCAL:>Icons>Music.png" '(unsigned-byte 8))
    (ensure-directories-exist preset-dest)
    (copy-many (merge-pathnames "*.milk" preset-source) preset-source preset-dest
               :verbose nil
               :type-resolver (lambda (path)
                                (declare (ignore path))
                                '(unsigned-byte 8)))
    ;; Copy any small bundled music tracks into LOCAL:>Games>Music> (keep LOCAL:> lean;
    ;; large user libraries live on external ext2/FAT32 drives added via the Folders UI).
    (let* ((src #p"LOCAL:>Mezzano>tools>harmony>bundled-music>")
           (wild (make-pathname :directory (append (pathname-directory src)
                                                   '(:wild-inferiors))
                                :name :wild :type :wild :defaults src))
           (files (ignore-errors (directory wild))))
      (when files
        (format t "Copying ~D music files from ~S -> ~S~%" (length files) src music-dest)
        (ensure-directories-exist music-dest)
        (copy-many wild src music-dest :verbose nil)))
    (load (merge-pathnames "setup.lisp" dest))))

;;; Cave Story (doukutsu-rs via wasm2cl).
;;;
;;; Self-contained: call after copy-sources so the wasm2cl checkout is present
;;; under LOCAL:>Source>; falls back to the build home if called earlier.

(defun cave-story-subpath (root &rest components)
  (make-pathname :directory (append (pathname-directory root) components)
                 :defaults root))

(defun cave-story-wasm2cl-root ()
  (dolist (root (list #p"LOCAL:>Source>wasm2cl>"
                      (cave-story-subpath (user-homedir-pathname) "wasm2cl")))
    (when (probe-file
           (make-pathname :name "doukutsu-rs-host" :type "asd"
                          :defaults (cave-story-subpath root "ports" "doukutsu-rs")))
      (return root))))

(defun load-cave-story (&key (install-data nil))
  (let ((root (cave-story-wasm2cl-root)))
    (unless root
      (error "Cave Story: wasm2cl checkout not found."))
    (let ((port-root (cave-story-subpath root "ports" "doukutsu-rs"))
          (sys-root (cave-story-subpath root "doukutsu-rs-sys"))
          (runtime-root (cave-story-subpath root "runtime"))
          (games-root #p"LOCAL:>Games>Cave Story>"))
      (dolist (dir (list runtime-root sys-root port-root))
        (pushnew dir asdf:*central-registry* :test #'equal))
      ;; Prefer these local directories over the ASDF source-registry tree
      ;; (which may still point at the remote home during a release build).
      (let ((search-fn (lambda (name)
                         (dolist (dir (list port-root sys-root runtime-root))
                           (let ((asd (make-pathname
                                       :name (string-downcase (string name))
                                       :type "asd" :defaults dir)))
                             (when (probe-file asd)
                               (return asd)))))))
        (push search-fn asdf:*system-definition-search-functions*)
        (unwind-protect
             (progn
               ;; Sources are read from the fast LOCAL copy; ASDF's output
               ;; translations put the compiled llf files in the fast file
               ;; server cache rather than writing them byte-by-byte to LOCAL.
               (let ((*compile-verbose* nil)
                     (*compile-print* nil))
                 (asdf:load-system :wasm2cl))
               ;; The generated engine is thousands of small functions. Skip the
               ;; expensive optimizer passes (compilation-speed 3) and compile in
               ;; parallel; keep the host itself at the normal policy.
               (let ((*compile-parallel* t)
                     (*compile-verbose* nil)
                     (*compile-print* nil)
                     ;; Deeply nested generated functions recurse hard in the
                     ;; backend; the default 1 MB worker stack overflows.
                     (sys.int::*compile-file-worker-stack-size* (* 16 1024 1024))
                     (mezzano.compiler::*optimize-policy*
                       '(safety 0 debug 0 speed 3 compilation-speed 0))
                     (mezzano.compiler.frontend::*optimization-passes*
                       '(mezzano.compiler.frontend::apply-transforms))
                     (mezzano.compiler.frontend::*max-optimizer-iterations* 5))
                 (asdf:load-system :doukutsu-rs-sys))
               (let ((*compile-parallel* t)
                     (*compile-verbose* nil)
                     (*compile-print* nil)
                     (sys.int::*compile-file-worker-stack-size* (* 16 1024 1024)))
                 (asdf:load-system :doukutsu-rs-mezzano)))
          (setf asdf:*system-definition-search-functions*
                (remove search-fn asdf:*system-definition-search-functions*))))
      ;; Always prepare the writable save directory. Original freeware game
      ;; data is intentionally omitted by default and downloaded on demand on
      ;; first launch (pass :INSTALL-DATA T to pre-populate from a local copy).
      (let ((game-data (cave-story-subpath games-root "data")))
        (ensure-directories-exist games-root)
        (ensure-directories-exist (cave-story-subpath games-root "save"))
        (when install-data
          (let ((data-source (cave-story-subpath port-root "data" "data"))
                (data-wild (make-pathname
                            :directory (append (pathname-directory port-root)
                                               '("data" "data" :wild-inferiors))
                            :name :wild :type :wild
                            :defaults port-root))
                (exe-source (make-pathname
                             :directory (append (pathname-directory port-root)
                                                '("data"))
                             :name "Doukutsu" :type "exe"
                             :defaults port-root))
                (exe-target (make-pathname
                             :directory (pathname-directory games-root)
                             :name "Doukutsu" :type "exe"
                             :defaults games-root)))
            (ensure-directories-exist game-data)
            (copy-many data-wild data-source game-data
                       :verbose nil
                       :type-resolver (lambda (path)
                                        (declare (ignore path))
                                        '(unsigned-byte 8)))
            (copy-file exe-source exe-target '(unsigned-byte 8)))))
      ;; Desktop icon and dock entry.
      (ensure-directories-exist #p"LOCAL:>Icons>")
      (copy-file "SYS:SOURCE;GUI;CAVE-STORY.PNG"
                 #p"LOCAL:>Icons>cave-story.png"
                 '(unsigned-byte 8))
      (let ((pkg (find-package :mezzano.gui.apps)))
        (if pkg
            (funcall (find-symbol "REGISTER-APP" pkg)
                     "Cave Story" "LOCAL:>Icons>cave-story.png"
                     "(doukutsu-rs-host:spawn)" :kind :cave-story)
            (setf mezzano.gui.desktop::*icons*
                  (append mezzano.gui.desktop::*icons*
                          (list '("LOCAL:>Icons>cave-story.png" "Cave Story"
                                  "(doukutsu-rs-host:spawn)")))))))))

;; Cutting a release:
;; Start from a clean checkout of mbuild
;; Ensure that wasm2cl is present (or linked) in the home directory with prboom-sys and sdlquake-sys generated and their data populated (see wasm2cl README)
;; Set *lisp-implementation-version* appropriately (system/environment.lisp)
;; Optional: Point ASDF source registry at (pathname "SYS:HOME;") (ipl.lisp, HOME-SOURCE-REGISTRY) instead of (user-homedir-pathname). This gets the source paths right for ED.
;; Build as normal
;; In the initial repl:
;; (load "tools/load-sources.lisp")
;; (prepare-release)
;; Position windows/readme/whatever. Prod desktop to make any missing icons appear
;; Snapshot after this completes, closing the repl & saving the image.
;; Use image-manip to cut the compressed image size down:
;; (flatten-image "input.image" "release.image" :header-path "tools/disk-header.bin" :output-size (* 4 1024 1024 1024))
;; ^ produces the final VM image
;; Run tools/kboot/build-native-image to produce the usb/cd hybrid image for real hw.
;;
;; Smoke tests:
;; make sure all apps open
;; connect to nao with telnet
;; connect with irc & beirc (check network disconnects ok on quit in peek)
;; quicklisp: (ql:quickload :anaphora)
;; connect to with slime
;; source locations: (ed '+) (ed 'ql:setup) (ed 'asdf:load-system)
(defun prepare-release ()
  (load-wasm2cl-games)
  (finish-release))

;; Also usable from a snapshot taken just after LOAD-WASM2CL-GAMES.
(defun finish-release ()
  (copy-sources)
  (load-harmony)
  (load-cave-story)
  (mcclim-setup)
  (load-quicklisp)
  (finalize-release)
  (when (y-or-n-p "Snapshot?")
    (sys.int::snapshot-and-exit)))

(defun finalize-release ()
  (cal "SYS:SOURCE;GUI;COLOUR-MATRIX-DEMO.LISP")
  (setf mezzano.gui.desktop::*icons*
        (append mezzano.gui.desktop::*icons*
                '(("LOCAL:>Icons>Mandelbrot.png" "Postprocessing Demo" "(mezzano.gui.fancy-repl:spawn :initial-function 'colour-matrix-demo:demo :title \"Display Postprocessing Demo\" :width 450 :height 90)"))))
  (asdf:load-system :mezzano-virgl)
  (asdf:load-system :mezzano-virgl-wasm)
  (setf mezzano.gui.desktop::*icons*
        (append mezzano.gui.desktop::*icons*
                '(("LOCAL:>Icons>Mandelbrot.png" "Virgl 3D Demos" "(mezzano.gui.virgl.demo-menu:spawn)")
                  ("LOCAL:>Icons>Mandelbrot.png" "Shader Demo" "(mezzano.gui.virgl.demo-menu:spawn-shadertoy)"))))
  ;; Convince ASDF that ASDF and UIOP really are loaded & up to date.
  ;; This is just a hack for the demo & shouldn't be done in general.
  (asdf:register-immutable-system :uiop)
  (asdf:register-immutable-system :asdf)
  (asdf:disable-output-translations)
  (warm-up-class-constructors)
  (setf (symbol-value (read-from-string "bordeaux-threads:*default-special-bindings*"))
        '((*terminal-io* . (make-instance 'mezzano.gui.popup-io-stream:lazy-popup-io-stream))))
  ;; MED still uses this function...
  (setf (fdefinition 'mezzano.gui.compositor::fifo) #'mezzano.gui.compositor::mailbox)
  (setf (sys.int::symbol-global-value '*package*) (find-package :cl-user))
  (setf *default-pathname-defaults* (pathname "LOCAL:>")
        mezzano.file-system::*home-directory* *default-pathname-defaults*)
  (setf (mezzano.file-system:find-host :remote) nil)
  ;; Release preparation itself may take longer than the idle timeout.
  (mezzano.gui.compositor::reset-idle-time)
  (setf mezzano.gui.compositor:*screensaver-spawn-function* 'mezzano.gui.snowfall:spawn
        mezzano.gui.compositor:*screensaver-time* (* 15 60))
  (setf (logical-pathname-translations "SYS")
        '(("HOME;**;*.*.*" #P"LOCAL:>Source>**>")
          ("SOURCE;**;*.*.*" #P"LOCAL:>Mezzano>**>")))
  ;; Leave an editable startup file without shipping the build user's init.
  (with-open-file (stream "SYS:HOME;INIT.LISP" :direction :output :if-exists nil)
    (when stream (write-line ";;; This file is loaded every time Mezzano is booted." stream)))
  ;; Keep all the launchers on the default 1024x768 screen.
  (setf mezzano.gui.desktop::*icon-vertical-space* 12
        mezzano.gui.desktop::*icons*
        (append mezzano.gui.desktop::*icons*
                '(("LOCAL:>Icons>Editor.png" "Supporters!" "(ed \"LOCAL:>Mezzano>SUPPORTERS.md\")")
                  ("LOCAL:>Icons>Editor.png" "Readme" "(ed \"LOCAL:>Mezzano>README.md\")")
                  ("LOCAL:>Icons>Editor.png" "Quickstart Guide" "(ed \"LOCAL:>Mezzano>doc>quickstart.md\")"))))
  ;; Install Anton Mauve snowy winter wallpaper onto LOCAL:>Icons>.
  (ensure-directories-exist #p"LOCAL:>Icons>")
  (when (probe-file "SYS:SOURCE;GUI;MAUVE-SNOW.PNG")
    (copy-file "SYS:SOURCE;GUI;MAUVE-SNOW.PNG"
               #p"LOCAL:>Icons>mauve-snow.png"
               '(unsigned-byte 8))
    (mezzano.gui.festive:install-wallpaper #p"LOCAL:>Icons>mauve-snow.png"))
  ;; Dismiss any screensaver (e.g. Snowfall) spawned during the long build,
  ;; and reset idle time so fresh boots open directly to the desktop.
  (dolist (w (copy-list mezzano.gui.compositor::*window-list*))
    (when (eql (mezzano.gui.compositor::kind w) :screensaver)
      (ignore-errors (mezzano.gui.compositor:close-window w))))
  (mezzano.gui.compositor::reset-idle-time)
  ;; Prod the desktop to redraw the newly registered icons and wallpaper.
  (mezzano.supervisor:fifo-push
   (make-instance 'mezzano.gui.desktop::set-text-colour
                  :colour mezzano.gui.theme:*desktop-text*)
   sys.int::*desktop*)
  (sleep 0.5))
