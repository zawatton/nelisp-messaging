# A GPU back end for nl-webgl (design note)

## The interface as built

Set with `(nl-webgl-set-backend gl backend)`; the struct is `nl-webgl--backend` (nl-webgl-core.el), made with
`nl-webgl--backend-make` `:draw :clear :sync :discard :release :finish :data`. A slot left nil is not called.

| slot    | arguments                               | returns                                   |
|---------|-----------------------------------------|-------------------------------------------|
| draw    | gl call                                 | non-nil when drawn, nil for the CPU       |
| clear   | gl target mask color depth stencil      | non-nil when cleared, nil for the CPU     |
| sync    | gl object write                         | ignored; write the Lisp vectors in place  |
| discard | gl object                               | ignored                                   |
| release | gl object                               | ignored                                   |
| finish  | gl                                      | ignored (`flush` calls it too)            |

`object` is the symbol `drawing-buffer` (colour, depth, stencil and samples of the canvas), or a texture, a
renderbuffer or a buffer object (the whole object, not one level). `sync` with `write` non-nil means the Lisp
side is about to change the object, so a GPU copy is stale afterwards; texture uploads do this, as other
levels must stay. `discard` means the object was replaced and nothing needs reading back (`bufferData`,
`bufferSubData`, `renderbufferStorage`).

`call` is a `nl-webgl--call` (nl-webgl-backend.el): mode, first, count, instances, instanced, indices,
max-index, program, ir (the linked `nl-glsl-program`, nil for a program of Lisp functions), attributes (list of
`[LOCATION BUFFER OFFSET STRIDE TYPE SIZE NORMALIZED DIVISOR CONSTANT]`), uniforms (float vector at the IR's
offsets), textures (vector by sampler index of `[UNIT TEXTURE CUBE]`, TEXTURE nil when there is none or it is
incomplete), state (a plist, see `nl-webgl--state`) and target (a plist: `:objects :width :height :format
:depth-bits :stencil-bits :samples`). An instanced draw arrives once, with its instance count.

`target` of `clear` is the same plist plus `:bounds` (X0 Y0 X1 Y1, GL coordinates), `:color-mask` and
`:stencil-mask`; `mask` keeps only the buffers that exist and may be written.

## SPIR-V modules

`(nl-glsl-spirv (nl-webgl--call-ir call) &rest options)` (nl-glsl 0.2, option `:loop-limit`) returns

```
(:vertex UNIBYTE :fragment UNIBYTE
 :attributes ((NAME TYPE LOCATION COLUMNS)...)
 :uniform-block-size BYTES
 :uniforms ((:name N :type T :count C :offset BYTE :array-stride S :matrix-stride M :float-offset F)...)
 :samplers ((NAME TYPE BINDING)...)
 :push-constant-size 0-or-16)
```

Entry points are `main`, set 0 throughout. Attributes are vec4 inputs at LOCATION ... LOCATION+COLUMNS-1. The
uniform block (binding 0) is filled from the call's float vector: element E of a member starts at `:offset` +
E * `:array-stride`, column C at + 16 C, and its floats at `:float-offset` + E * size + C * rows; `int` and
`bool` members are written as 32 bit integers. Bindings 1 ... 16 are the samplers in the order of the call's
`textures` vector. A sampler array indexed by anything but a constant is refused (`nl-glsl-error`).

Depth is corrected in the module (z = (z + w) / 2); y is not. The fragment push constant at offset 0 is
`[height, y, -, -]`:

| target | y | viewport | front face |
| --- | --- | --- | --- |
| drawing buffer (top row first) | 0 | flipped | as the state says |
| framebuffer (bottom row first) | 1 | not flipped | exchanged |

With these, `gl_FragCoord`, `gl_PointCoord`, `gl_FrontFacing` and `dFdy` mean what they mean in WebGL.

Checked: every module of the test shaders passes `spirv-val --target-env vulkan1.0`. On lavapipe (Mesa,
LLVM 20) 1015 draws with a small C host, not kept here, agreed with the CPU values or the definitions, both
rows of the table included; `asin` and `acos` there are good to about 2e-4 only. Not run on a hardware GPU.

## Boundary

One draw call, after validation and before any vertex is processed. Clear, and the moments at which the Lisp
side reads or replaces pixels, go with it. Everything above stays as it is: object model, argument checks,
errors, `getParameter`, the JavaScript binding. Everything below (vertex cache, clipping, rasterizer, span
loops, per-fragment tests, blending) is replaced. Per-triangle or per-span boundaries are useless: the cost
is exactly there, and a round trip each would be worse.

As in nl-canvas, a slot of the context holds nil or a struct of functions (table above). A function returns non-nil when
it has done the work; otherwise the caller brings the Lisp buffers up to date and does it on the CPU.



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

Programs made with `nl-webgl-program` from Lisp functions have no `ir`: `draw` returns nil for them.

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

## The back end as built: nl-webgl-gpu

Two points differ from the note above.  All images, the drawing buffer too,
hold the bottom row first and are drawn with a viewport that is not flipped, so
that ties on pixel centres fall as in a browser; rows of the drawing buffer are
reversed on the way to and from Lisp for colour, while the Lisp depth and
stencil vectors are bottom row first already.  A 4-sample image cannot be copied
out of Vulkan, so the server moves samples with shaders (opcode 30): a compute
shader writes colour, depth and stencil of every sample to a buffer, and a
full-screen draw per sample, depth and stencil bit puts them back.  The float
conversion of 24-bit depth does not round trip on all hardware, so only depths
the CPU changed are written.

A WebGL 2 context is offered to the same back end (see the package README for what it takes).  Its CPU paths
write textures and renderbuffers in ways that are not all reported, so there a write to Lisp pixels, a fallback,
or a read of another framebuffer than the one drawn into reads every GPU image back.
