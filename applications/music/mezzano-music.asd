(asdf:defsystem #:mezzano-music
  :description "Harmony output for Mezzano, tracker modules and the Music player"
  :depends-on (#:harmony #:cl-mixed-wav #:wasm2cl #:yason)
  :serial t
  :components ((:file "audio")
               (:file "flac")
               (:file "radio")
               (:file "visualizer")
               (:file "playlist")
               (:file "spectrum")
               (:file "artwork")
               (:file "player")
               (:file "ui")
               (:file "window")
               (:file "astrolabe")))
