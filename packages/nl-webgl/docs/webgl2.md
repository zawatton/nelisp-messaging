# WebGL 2 on the CPU rasterizer: plan

## What the libraries use

Read from the npm packages three 0.188.0, pixi.js 8.24.0 and phaser 4.3.0 (names of GL calls and GLSL words
in their builds; a name found is not proof that a given page calls it).

| library | context | needs |
| --- | --- | --- |
| three.js `WebGLRenderer` | `webgl2` only | GLSL ES 3.00 (`textureLod`, `texelFetch`, `textureSize`, `switch`, `flat`, `uint`, `gl_VertexID`, `gl_InstanceID`, `gl_FragDepth`, `transpose`, `round`); `sampler2DArray`, `sampler3D`, shadow and unsigned samplers; VAOs; instancing; sized formats with `texStorage2D/3D`; `texImage3D`; `blitFramebuffer`, multisampled renderbuffers; `drawBuffers`, `readBuffer`, `clearBuffer*`; depth textures with compare mode; uniform buffers (only for its `UniformsGroup`); sync and queries (optional paths) |
| PixiJS 8 | `webgl2`, else `webgl` | GLSL ES 3.00 or 1.00; VAOs; instancing; uniform blocks; `vertexAttribIPointer`, `uniform*ui`; sampler objects; `texImage3D`; blit, multisample; transform feedback only for its particle and compute paths |
| Phaser 4 | `webgl` only | nothing of WebGL 2: VAO and instancing extensions of WebGL 1, which exist |

So three.js decides the order, PixiJS adds uniform blocks and integer attributes, Phaser is unaffected (it
stays in the WebGL 1 comparisons as a check).

## Order

1. GLSL ES 3.00 in nl-glsl (item 2): arrays as values, `switch`, non-square matrices, the missing built-ins,
   several outputs, uniform blocks with the std140 layout, the new sampler types.
2. The context (item 3), only behind `nl-webgl-enable-webgl2` until three.js runs: constants and
   `getParameter`; VAOs, instancing and `vertexAttribIPointer` as core; buffer targets and uniform buffers;
   sized formats and `texStorage*`; integer and float textures; sampler objects; 3D and array textures;
   multisampled renderbuffers, `blitFramebuffer`, `drawBuffers`, `clearBuffer*`; depth textures with compare;
   `drawRangeElements`; then transform feedback, queries and sync objects.
3. SPIR-V for the new shader parts (item 4).
4. Comparison with Chrome (item 5), then three.js (item 6).

WebGL 1 contexts keep their code paths: what WebGL 2 adds is chosen when the context is made or the program
is linked, never by a test per vertex or per pixel.

## Left out

- Compressed texture formats (`compressedTexImage*`): three.js uses them only for compressed assets.
- `RGB9_E5`, `R11F_G11F_B10F`, `SRGB8_ALPHA8` and the integer formats as render targets (the framebuffer
  is reported incomplete).
- `gl_FragDepth`: the rasterizer tests depth before it shades, so a program that writes it does not link.
- A layer of an array or 3D texture as a depth or stencil attachment.
- `R` and `RG` render targets keep all the colour channels a shader writes.
- `textureOffset` and the other offset functions of GLSL ES 3.00, `pack*`, `unpack*`, `modf`.
- Uploads from a `PIXEL_UNPACK_BUFFER`, and a part of a picture (a `texImage2D` of another size).
- `texElementSubImage2D` and other calls of no published WebGL 2 specification.
- WebXR (`makeXRCompatible` answers a resolved promise at most).
- More than 4 colour attachments, more than 4 samples.
- Anything the comparison of item 5 does not cover is not claimed as supported; the list of what is covered is
  kept at the end of this file.
