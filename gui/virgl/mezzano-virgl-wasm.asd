(defsystem "mezzano-virgl-wasm"
  :depends-on ("mezzano-virgl" "wasm2cl")
  :serial t
  :components ((:file "wasm-bridge")))
