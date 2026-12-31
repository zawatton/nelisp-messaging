# A GPU back end for nl-webgl (design note, nothing built)

## Boundary

One draw call, after validation and before any vertex is processed. Clear, and the moments at which the Lisp
side reads or replaces pixels, go with it. Everything above stays as it is: object model, argument checks,
errors, `getParameter`, the JavaScript binding. Everything below (vertex cache, clipping, rasterizer, span
loops, per-fragment tests, blending) is replaced. Per-triangle or per-span boundaries are useless: the cost
is exactly there, and a round trip each would be worse.

As in nl-canvas, a slot of the context holds nil or a struct of functions. A function returns non-nil when
it has done the work; otherwise the caller brings the Lisp buffers up to date and does it on the CPU.

```elisp
(cl-defstruct (nl-webgl--backend (:constructor nl-webgl--backend-make) (:copier nil))
  draw      ; (gl call): one draw call
  clear     ; (gl target mask color depth stencil)
  sync      ; (gl object write): make the Lisp vector of OBJECT current
  discard   ; (gl object): the Lisp side changed it, upload again
  release   ; (gl object): deleted
  finish    ; (gl)
  data)
```

`draw` is called in `nl-webgl--run`, after `nl-webgl--target` and `nl-webgl--fetch-plan` have succeeded, so
an invalid call signals the same error with and without a GPU. `object` is the drawing buffer, a texture
level, a renderbuffer or a buffer object.

## What a draw call carries

All resolved: no names, no bindings, no context state to look up.

- **Vertices:** mode, first, count, instance count, index vector or nil, highest index.
- **Attributes,** per location the program reads: either a constant vec4, or buffer object, byte offset,
  stride, component type, size, normalized, divisor.
- **Program:** the two `nl-glsl-shader` forms of the linked `nl-glsl-program`, with its attribute, uniform and
  varying tables (names, types, offsets into the float vectors).
- **Uniforms:** the float vector in that layout, as `prepare` fills it (int, bool and sampler as floats).
- **Textures,** per sampler unit used: target, levels (size, format, type, texels), min and mag filter, both
  wraps; or "incomplete", which samples (0 0 0 1).
- **State:** viewport, scissor, depth test, function, write mask and range; stencil front and back; blend
  equations, factors and colour; colour mask; culling and front face; polygon offset; line width; sample
  coverage.
- **Target:** size, colour format (RGBA8, RGB8, 565, 4444, 5551 or float), alpha present, depth bits, stencil,
  4 samples or 1.

## Programs

The input is the typed form of `nl-glsl-ir.el`, not GLSL text and not the generated Lisp. Names are
resolved, types known and constants folded there, so a SPIR-V or WGSL writer is one recursive walk over the
operators listed in that file's commentary. It needs:

- loops with the same bound (`:loop-limit`), as a counter in the shader, since a GPU must not hang;
- `dFdx`, `dFdy`, `fwidth` and level of detail from the hardware, which needs a graphics pipeline or explicit
  2x2 quads in compute;
- precision: compute in 32-bit float.

Two changes are needed in nl-webgl first:

1. `nl-webgl--program` keeps the linked `nl-glsl-program` (a slot `ir`); today `nl-webgl--glsl-link` drops it.
2. Programs made with `nl-webgl-program` from Lisp functions have no `ir`: `draw` returns nil for them.

## Pixels and ownership

The Lisp vectors (packed `#xRRGGBBAA` fixnums, depth integers, float texel vectors) stay the CPU's form. The
back end holds its own copy of each object and one bit saying which side is current. `sync` is called by
`readPixels`, `copyTexImage2D`, `copyTexSubImage2D`, `generateMipmap`, a CPU draw and `nl-webgl-pixels`;
`discard` by `bufferData`, `bufferSubData`, `texImage2D` and `texSubImage2D`. These call sites are the whole
change to existing code besides `run` and `clear`. Rows are stored as they are now: the drawing buffer top
row first, framebuffer images bottom row first.

A read back into a Lisp vector costs a loop over all pixels (see nl-canvas-gpu). Presenting a canvas should
therefore take the bytes from the server directly, and a resolve of the 4 samples should happen on the GPU.

## Where to build it

A package `nl-webgl-gpu` beside `nl-canvas-gpu`, using the same nelisp-gpu server (Vulkan), on a machine with
a GPU. A graphics pipeline in the server gives rasterization, depth, stencil, blending, MSAA and derivatives
as WebGL specifies them; with compute only, all of these have to be written again. Extending the server with
a render pass is therefore the first task.

## Accuracy and tests

A GPU will not give the software rasterizer's pixels. The reference is unchanged: `tools/webgl-compare.sh`
against Chromium, with a tolerance stated per program. Build in this order, each step passing before the
next: clear and read back; one triangle with a constant colour; attributes and uniforms; depth and blending;
textures; framebuffers; the rest.
