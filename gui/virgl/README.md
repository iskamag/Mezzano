# Virgl demos and external shaders

Load `mezzano-virgl` on Mezzano with a virgl-capable virtio GPU. The existing
windowed demos remain available. Fullscreen demos take exclusive compositor
ownership, receive keyboard and mouse events, and restore the desktop when
exiting normally or unwinding. Press Q or Escape to exit.

```lisp
(mezzano.gui.virgl.test:test-clear-exclusive)
(mezzano.gui.virgl.test:demo-exclusive)
(mezzano.gui.virgl.test:demo-shader #p"shader.tgsi")
(mezzano.gui.virgl.test:demo-shadertoy)
(mezzano.gui.virgl.test:demo-cdak #p"pass1.tgsi" #p"pass2.tgsi")
```

`demo-shadertoy` loads the bundled `shaders/starfield.tgsi` by default; pass a
`.tgsi` path to run another shader. Compile Shadertoy GLSL (`mainImage`) to the
TGSI/`.tok` pair with `tools/shadertoy-to-tgsi`, which wraps the source in the
`iShaderInput`/`iMouse` uniform prelude expected by the demo:

```sh
tools/shadertoy-to-tgsi gui/virgl/shaders/starfield.glsl \
  -o gui/virgl/shaders/starfield.tgsi
```

The demo menu (`(mezzano.gui.virgl.demo-menu:spawn)`), and the release desktop
icon registered by `tools/load-sources.lisp`, expose `demo-shadertoy` and
`demo-menu:spawn-shadertoy` as launch entry points.

External shaders must be TGSI text, not GLSL. Supply a sibling `.tok` file
containing the decimal **binary TGSI token count** produced by the translator.
Counting text lines does not give this count. Use `:token-count-path` with
`demo-shader`, or `:pass1-token-count-path` and `:pass2-token-count-path` with
`demo-cdak`, to specify other count files. Shader assets are caller supplied.

`make-shader-from-tgsi-text` takes a required `:token-count` keyword;
`make-shader-from-tgsi-file` reads the corresponding `.tok` file. Both support
vertex and fragment shaders. Long shaders are submitted in continuation packets.

The shader demos provide fragment constant register 0 as
`(width height 0 elapsed-seconds)`. In the two-pass demo, pass 1 samples its
previous frame from sampler 0 and pass 2 samples the current pass-1 output from
sampler 0. The vertex shader outputs clip-space position only; fragment shaders
must derive other coordinates themselves.

## Validation

For GPU-independent checks, load `encoding-tests.lisp` after `mezzano-virgl`:

```lisp
(mezzano.gui.virgl::test-shader-encoding)
(mezzano.gui.virgl::test-exclusive-mode-unwind)
```

On a virgl-capable VM, run `(mezzano.gui.virgl.test:test-texture-transfer)`
after a fresh boot to exercise context creation. It returns `T` if all 4096
pixels survive upload, clearing the guest buffer, and readback.

Before submitting fullscreen support upstream, run these checks on Mezzano:

- Run the windowed triangle and cube demos before and after fullscreen use.
- Run the clear and textured cube fullscreen demos, exit, and repeat.
- Run a shader longer than one packet and the two-pass demo using known assets.
- Try a second fullscreen application while one owns the display; acquisition
  should fail without releasing the first application's ownership.
- Trigger an error inside `with-exclusive-scanout`; check desktop redraw and
  keyboard/mouse input afterward.

Display resize and snapshot/resume while fullscreen rendering are not covered
by these checks. The existing virgl scanout wrapper does not track size changes.
