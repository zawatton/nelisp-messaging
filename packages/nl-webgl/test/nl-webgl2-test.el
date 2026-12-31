;;; nl-webgl2-test.el --- WebGL 2 on the CPU rasterizer -*- lexical-binding: t; -*-

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'nl-webgl)
(require 'nl-webgl2)

(defvar nl-webgl-enable-webgl2)

(defvar nw2-gl nil "The context of the running test.")

(defun nw2-shader (type src)
  (let ((s (nl-webgl-create-shader nw2-gl type)))
    (nl-webgl-shader-source nw2-gl s src) (nl-webgl-compile-shader nw2-gl s)
    (unless (nl-webgl-get-shader-parameter nw2-gl s nl-webgl-COMPILE_STATUS)
      (princ (nl-webgl-get-shader-info-log nw2-gl s)))
    s))
(defun nw2-program (vs fs &optional feedback)
  (let ((p (nl-webgl-create-program nw2-gl)))
    (nl-webgl-attach-shader nw2-gl p (nw2-shader nl-webgl-VERTEX_SHADER (concat "#version 300 es\n" vs)))
    (nl-webgl-attach-shader nw2-gl p (nw2-shader nl-webgl-FRAGMENT_SHADER (concat "#version 300 es\nprecision highp float;precision highp int;precision highp sampler3D;precision highp sampler2DArray;precision highp usampler2D;precision highp sampler2DShadow;\n" fs)))
    (when feedback (nl-webgl2-transform-feedback-varyings nw2-gl p feedback nl-webgl-INTERLEAVED_ATTRIBS))
    (nl-webgl-link-program nw2-gl p)
    (unless (nl-webgl-get-program-parameter nw2-gl p nl-webgl-LINK_STATUS)
      (princ (nl-webgl-get-program-info-log nw2-gl p)))
    p))
(defun nw2-pixel (x y)
  (let ((a (nl-webgl-uint8-array 4)))
    (nl-webgl-read-pixels nw2-gl x y 1 1 nl-webgl-RGBA nl-webgl-UNSIGNED_BYTE a)
    (append (nl-webgl-array-data a) nil)))
(defun nw2-is (name want got)
  "Fail, saying NAME, unless GOT equals WANT."
  (should (equal (list name got) (list name want))))
(defun nw2-ok (name) (nw2-is (concat name " error") 0 (nl-webgl-get-error nw2-gl)))
(defconst nw2-triangle "void main(){ vec2 p=vec2(gl_VertexID==1?3.0:-1.0, gl_VertexID==2?3.0:-1.0); gl_Position=vec4(p,0,1); }")

(ert-deftest nl-webgl2-uniform-blocks ()
  "gl_VertexID, a uniform block and an unsigned uniform."
  (let ((nw2-gl (nl-webgl2-create-context 8 8)))
    (let* ((p (nw2-program nw2-triangle "layout(std140) uniform B{vec4 c; float k;}; uniform uint u; out vec4 o; void main(){o=vec4(c.rgb*k, float(u)/255.0);}"))
           (b (nl-webgl-create-buffer nw2-gl)))
      (nl-webgl-use-program nw2-gl p)
      (nl-webgl-bind-buffer nw2-gl nl-webgl-UNIFORM_BUFFER b)
      (nl-webgl-buffer-data nw2-gl nl-webgl-UNIFORM_BUFFER (nl-webgl-float32-array [1.0 0.5 0.0 1.0 1.0 0 0 0]) nl-webgl-DYNAMIC_DRAW)
      (nl-webgl2-bind-buffer-base nw2-gl nl-webgl-UNIFORM_BUFFER 3 b)
      (nl-webgl2-uniform-block-binding nw2-gl p (nl-webgl2-get-uniform-block-index nw2-gl p "B") 3)
      (nl-webgl2-uniform1ui nw2-gl (nl-webgl-get-uniform-location nw2-gl p "u") 51)
      (nl-webgl-draw-arrays nw2-gl nl-webgl-TRIANGLES 0 3)
      (nw2-ok "ubo")
      (nw2-is "ubo" '(255 128 0 51) (nw2-pixel 3 3))
      (nw2-is "block size" 32 (nl-webgl2-get-active-uniform-block-parameter nw2-gl p 0 nl-webgl-UNIFORM_BLOCK_DATA_SIZE)))))

(ert-deftest nl-webgl2-instancing ()
  "Vertex arrays, instances, integer attributes and flat varyings."
  (let ((nw2-gl (nl-webgl2-create-context 8 8)))
    (let ((p (nw2-program "layout(location=0) in vec2 a; layout(location=1) in ivec2 i; flat out int v; void main(){ v=i.x; gl_PointSize=1.0; gl_Position=vec4(a.x+float(gl_InstanceID)*0.25, a.y,0,1);}"
                   "flat in int v; out vec4 o; void main(){o=vec4(float(v)/255.0,0,0,1);}"))
          (vao (nl-webgl-create-vertex-array nw2-gl))
          (b (nl-webgl-create-buffer nw2-gl)) (c (nl-webgl-create-buffer nw2-gl)))
      (nl-webgl-use-program nw2-gl p)
      (nl-webgl-bind-vertex-array nw2-gl vao)
      (nl-webgl-bind-buffer nw2-gl nl-webgl-ARRAY_BUFFER b)
      (nl-webgl-buffer-data nw2-gl nl-webgl-ARRAY_BUFFER (nl-webgl-float32-array [-0.875 -0.875]) nl-webgl-STATIC_DRAW)
      (nl-webgl-enable-vertex-attrib-array nw2-gl 0)
      (nl-webgl-vertex-attrib-pointer nw2-gl 0 2 nl-webgl-FLOAT nil 0 0)
      (nl-webgl-bind-buffer nw2-gl nl-webgl-ARRAY_BUFFER c)
      (nl-webgl-buffer-data nw2-gl nl-webgl-ARRAY_BUFFER (nl-webgl-int32-array [7 0 200 0]) nl-webgl-STATIC_DRAW)
      (nl-webgl-enable-vertex-attrib-array nw2-gl 1)
      (nl-webgl2-vertex-attrib-i-pointer nw2-gl 1 2 nl-webgl-INT 0 0)
      (nl-webgl-vertex-attrib-divisor nw2-gl 1 1)
      (nl-webgl-clear-color nw2-gl 0 0 0 0) (nl-webgl-clear nw2-gl nl-webgl-COLOR_BUFFER_BIT)
      (nl-webgl-draw-arrays-instanced nw2-gl nl-webgl-POINTS 0 1 2)
      (nw2-ok "inst")
      (nw2-is "inst0" '(7 0 0 255) (nw2-pixel 0 0))
      (nw2-is "inst1" '(200 0 0 255) (nw2-pixel 1 0))
      (nl-webgl-bind-vertex-array nw2-gl nil))))

(ert-deftest nl-webgl2-textures ()
  "Array, 3D, integer, depth and sRGB textures and a sampler object."
  (let ((nw2-gl (nl-webgl2-create-context 8 8)))
    (let* ((p (nw2-program nw2-triangle "uniform sampler2DArray a; uniform sampler3D d; uniform usampler2D u; uniform sampler2DShadow s; uniform sampler2D f; out vec4 o; void main(){ o=vec4(texture(a,vec3(0.5,0.5,1.0)).r, texture(d,vec3(0.5,0.5,0.75)).g, float(texelFetch(u,ivec2(1,0),0).r)/255.0 + 0.0*float(textureSize(a,0).z), texture(s,vec3(0.5,0.5,0.4))*0.5 + 0.5*texture(f,vec2(0.25,0.25)).r);}"))
           (ta (nl-webgl-create-texture nw2-gl)) (td (nl-webgl-create-texture nw2-gl)) (tu (nl-webgl-create-texture nw2-gl))
           (ts (nl-webgl-create-texture nw2-gl)) (tf (nl-webgl-create-texture nw2-gl)) (sm (nl-webgl2-create-sampler nw2-gl)))
      (nl-webgl-use-program nw2-gl p)
      (nl-webgl-bind-texture nw2-gl nl-webgl-TEXTURE_2D_ARRAY ta)
      (nl-webgl2-tex-storage-3d nw2-gl nl-webgl-TEXTURE_2D_ARRAY 1 nl-webgl-RGBA8 1 1 2)
      (nl-webgl2-tex-sub-image-3d nw2-gl nl-webgl-TEXTURE_2D_ARRAY 0 0 0 0 1 1 2 nl-webgl-RGBA nl-webgl-UNSIGNED_BYTE (nl-webgl-uint8-array [10 0 0 255 20 0 0 255]))
      (nl-webgl-tex-parameteri nw2-gl nl-webgl-TEXTURE_2D_ARRAY nl-webgl-TEXTURE_MIN_FILTER nl-webgl-NEAREST)
      (nl-webgl-active-texture nw2-gl (+ nl-webgl-TEXTURE0 1))
      (nl-webgl-bind-texture nw2-gl nl-webgl-TEXTURE_3D td)
      (nl-webgl2-tex-image-3d nw2-gl nl-webgl-TEXTURE_3D 0 nl-webgl-RGBA8 1 1 2 0 nl-webgl-RGBA nl-webgl-UNSIGNED_BYTE (nl-webgl-uint8-array [0 30 0 255 0 40 0 255]))
      (nl-webgl-tex-parameteri nw2-gl nl-webgl-TEXTURE_3D nl-webgl-TEXTURE_MIN_FILTER nl-webgl-NEAREST)
      (nl-webgl-tex-parameteri nw2-gl nl-webgl-TEXTURE_3D nl-webgl-TEXTURE_MAG_FILTER nl-webgl-NEAREST)
      (nl-webgl-active-texture nw2-gl (+ nl-webgl-TEXTURE0 2))
      (nl-webgl-bind-texture nw2-gl nl-webgl-TEXTURE_2D tu)
      (nl-webgl-tex-image-2d nw2-gl nl-webgl-TEXTURE_2D 0 nl-webgl-R8UI 2 1 0 nl-webgl-RED_INTEGER nl-webgl-UNSIGNED_BYTE (nl-webgl-uint8-array [5 99 0 0]))
      (nl-webgl-tex-parameteri nw2-gl nl-webgl-TEXTURE_2D nl-webgl-TEXTURE_MIN_FILTER nl-webgl-NEAREST)
      (nl-webgl-active-texture nw2-gl (+ nl-webgl-TEXTURE0 3))
      (nl-webgl-bind-texture nw2-gl nl-webgl-TEXTURE_2D ts)
      (nl-webgl2-tex-storage-2d nw2-gl nl-webgl-TEXTURE_2D 1 nl-webgl-DEPTH_COMPONENT24 1 1)
      (nl-webgl-tex-parameteri nw2-gl nl-webgl-TEXTURE_2D nl-webgl-TEXTURE_MIN_FILTER nl-webgl-NEAREST)
      (nl-webgl-tex-parameteri nw2-gl nl-webgl-TEXTURE_2D nl-webgl-TEXTURE_COMPARE_MODE nl-webgl-COMPARE_REF_TO_TEXTURE)
      (nl-webgl-active-texture nw2-gl (+ nl-webgl-TEXTURE0 4))
      (nl-webgl-bind-texture nw2-gl nl-webgl-TEXTURE_2D tf)
      (nl-webgl-tex-image-2d nw2-gl nl-webgl-TEXTURE_2D 0 nl-webgl-SRGB8_ALPHA8 1 1 0 nl-webgl-RGBA nl-webgl-UNSIGNED_BYTE (nl-webgl-uint8-array [188 0 0 255]))
      (nl-webgl2-bind-sampler nw2-gl 4 sm)
      (nl-webgl2-sampler-parameteri nw2-gl sm nl-webgl-TEXTURE_MIN_FILTER nl-webgl-NEAREST)
      (cl-loop for n in '("a" "d" "u" "s" "f") for i from 0
               do (nl-webgl-uniform1i nw2-gl (nl-webgl-get-uniform-location nw2-gl p n) i))
      (nl-webgl-draw-arrays nw2-gl nl-webgl-TRIANGLES 0 3)
      (nw2-ok "tex")
      (nw2-is "tex" '(20 40 99 64) (nw2-pixel 3 3)))))

(ert-deftest nl-webgl2-framebuffers ()
  "Two outputs, clear-buffer, and a multisampled renderbuffer blitted."
  (let ((nw2-gl (nl-webgl2-create-context 8 8)))
    (let* ((p (nw2-program nw2-triangle "layout(location=0) out vec4 a; layout(location=1) out vec4 b; void main(){a=vec4(1,0,0,1); b=vec4(0,1,0,1);}"))
           (fb (nl-webgl-create-framebuffer nw2-gl)) (ms (nl-webgl-create-framebuffer nw2-gl))
           (t0 (nl-webgl-create-texture nw2-gl)) (t1 (nl-webgl-create-texture nw2-gl))
           (rb (nl-webgl-create-renderbuffer nw2-gl)) (rd (nl-webgl-create-renderbuffer nw2-gl)))
      (nl-webgl-use-program nw2-gl p)
      (nl-webgl-active-texture nw2-gl nl-webgl-TEXTURE0)
      (nl-webgl-bind-framebuffer nw2-gl nl-webgl-FRAMEBUFFER fb)
      (cl-loop for tx in (list t0 t1) for i from 0 do
               (nl-webgl-bind-texture nw2-gl nl-webgl-TEXTURE_2D tx)
               (nl-webgl2-tex-storage-2d nw2-gl nl-webgl-TEXTURE_2D 1 nl-webgl-RGBA8 4 4)
               (nl-webgl-framebuffer-texture-2d nw2-gl nl-webgl-FRAMEBUFFER (+ nl-webgl-COLOR_ATTACHMENT0 i) nl-webgl-TEXTURE_2D tx 0))
      (nl-webgl2-draw-buffers nw2-gl (list nl-webgl-COLOR_ATTACHMENT0 nl-webgl-COLOR_ATTACHMENT1))
      (nw2-is "mrt status" nl-webgl-FRAMEBUFFER_COMPLETE (nl-webgl-check-framebuffer-status nw2-gl nl-webgl-FRAMEBUFFER))
      (nl-webgl-viewport nw2-gl 0 0 4 4)
      (nl-webgl-draw-arrays nw2-gl nl-webgl-TRIANGLES 0 3)
      (nw2-is "mrt0" '(255 0 0 255) (nw2-pixel 1 1))
      (nl-webgl2-read-buffer nw2-gl nl-webgl-COLOR_ATTACHMENT1)
      (nw2-is "mrt1" '(0 255 0 255) (nw2-pixel 1 1))
      (nl-webgl2-clear-bufferfv nw2-gl nl-webgl-COLOR 1 (nl-webgl-float32-array [0 0 1 1]))
      (nw2-is "clearbuf" '(0 0 255 255) (nw2-pixel 1 1))
      (nw2-ok "mrt")
      ;; multisampled: a triangle edge gives partial coverage after the resolve
      (nl-webgl-bind-framebuffer nw2-gl nl-webgl-FRAMEBUFFER ms)
      (nl-webgl-bind-renderbuffer nw2-gl nl-webgl-RENDERBUFFER rb)
      (nl-webgl2-renderbuffer-storage-multisample nw2-gl nl-webgl-RENDERBUFFER 4 nl-webgl-RGBA8 4 4)
      (nl-webgl-framebuffer-renderbuffer nw2-gl nl-webgl-FRAMEBUFFER nl-webgl-COLOR_ATTACHMENT0 nl-webgl-RENDERBUFFER rb)
      (nl-webgl-bind-renderbuffer nw2-gl nl-webgl-RENDERBUFFER rd)
      (nl-webgl2-renderbuffer-storage-multisample nw2-gl nl-webgl-RENDERBUFFER 4 nl-webgl-DEPTH_COMPONENT24 4 4)
      (nl-webgl-framebuffer-renderbuffer nw2-gl nl-webgl-FRAMEBUFFER nl-webgl-DEPTH_ATTACHMENT nl-webgl-RENDERBUFFER rd)
      (nw2-is "ms status" nl-webgl-FRAMEBUFFER_COMPLETE (nl-webgl-check-framebuffer-status nw2-gl nl-webgl-FRAMEBUFFER))
      (let ((q (nw2-program "void main(){ vec2 p=vec2(gl_VertexID==1?1.0:-1.0, gl_VertexID==2?1.0:-1.0); gl_Position=vec4(p,0,1); }" "out vec4 o; void main(){o=vec4(1);}")))
        (nl-webgl-use-program nw2-gl q)
        (nl-webgl-enable nw2-gl nl-webgl-DEPTH_TEST)
        (nl-webgl-clear-color nw2-gl 0 0 0 1)
        (nl-webgl-clear nw2-gl (logior nl-webgl-COLOR_BUFFER_BIT nl-webgl-DEPTH_BUFFER_BIT))
        (nl-webgl-draw-arrays nw2-gl nl-webgl-TRIANGLES 0 3)
        (nl-webgl-disable nw2-gl nl-webgl-DEPTH_TEST))
      (nl-webgl-bind-framebuffer nw2-gl nl-webgl-READ_FRAMEBUFFER ms)
      (nl-webgl-bind-framebuffer nw2-gl nl-webgl-DRAW_FRAMEBUFFER nil)
      (nl-webgl2-blit-framebuffer nw2-gl 0 0 4 4 0 0 4 4 nl-webgl-COLOR_BUFFER_BIT nl-webgl-NEAREST)
      (nl-webgl-bind-framebuffer nw2-gl nl-webgl-FRAMEBUFFER nil)
      (nl-webgl-viewport nw2-gl 0 0 8 8)
      (nw2-ok "ms")
      (nw2-is "ms inside" '(255 255 255 255) (nw2-pixel 0 0))
      (nw2-is "ms outside" '(0 0 0 255) (nw2-pixel 3 3))
      (let ((e (car (nw2-pixel 2 1)))) (nw2-is "ms edge" t (and (> e 0) (< e 255)))))))

(ert-deftest nl-webgl2-feedback ()
  "Transform feedback and queries."
  (let ((nw2-gl (nl-webgl2-create-context 8 8)))
    (let* ((p (nw2-program "out float v; void main(){ v=float(gl_VertexID)*2.0; gl_Position=vec4(0,0,0,1); gl_PointSize=1.0;}" "out vec4 o; void main(){o=vec4(1);}" '("v")))
           (b (nl-webgl-create-buffer nw2-gl)) (q (nl-webgl2-create-query nw2-gl)) (oq (nl-webgl2-create-query nw2-gl))
           (out (nl-webgl-float32-array 4)))
      (nl-webgl-use-program nw2-gl p)
      (nl-webgl-bind-buffer nw2-gl nl-webgl-TRANSFORM_FEEDBACK_BUFFER b)
      (nl-webgl-buffer-data nw2-gl nl-webgl-TRANSFORM_FEEDBACK_BUFFER 16 nl-webgl-STATIC_READ)
      (nl-webgl2-bind-buffer-base nw2-gl nl-webgl-TRANSFORM_FEEDBACK_BUFFER 0 b)
      (nl-webgl2-begin-query nw2-gl nl-webgl-TRANSFORM_FEEDBACK_PRIMITIVES_WRITTEN q)
      (nl-webgl2-begin-query nw2-gl nl-webgl-ANY_SAMPLES_PASSED oq)
      (nl-webgl2-begin-transform-feedback nw2-gl nl-webgl-POINTS)
      (nl-webgl-draw-arrays nw2-gl nl-webgl-POINTS 0 3)
      (nl-webgl2-end-transform-feedback nw2-gl)
      (nl-webgl2-end-query nw2-gl nl-webgl-TRANSFORM_FEEDBACK_PRIMITIVES_WRITTEN)
      (nl-webgl2-end-query nw2-gl nl-webgl-ANY_SAMPLES_PASSED)
      (nl-webgl2-get-buffer-sub-data nw2-gl nl-webgl-TRANSFORM_FEEDBACK_BUFFER 0 out)
      (nw2-ok "tf")
      (nw2-is "tf" '(0.0 2.0 4.0 0.0) (append (nl-webgl-array-data out) nil))
      (nw2-is "written" 3 (nl-webgl2-get-query-parameter nw2-gl q nl-webgl-QUERY_RESULT))
      (nw2-is "occlusion" 1 (nl-webgl2-get-query-parameter nw2-gl oq nl-webgl-QUERY_RESULT)))))

(ert-deftest nl-webgl2-restart ()
  "Primitive restart, non-square matrices and parameters."
  (let ((nw2-gl (nl-webgl2-create-context 8 8)))
    (let* ((p (nw2-program "in vec2 a; uniform mat2x3 m; void main(){gl_Position=vec4(a,0,1); gl_PointSize=1.0; }" "uniform mat3x2 n; out vec4 o; void main(){o=vec4(n[2][1],n[0][0],0,1);}"))
           (b (nl-webgl-create-buffer nw2-gl)) (e (nl-webgl-create-buffer nw2-gl)))
      (nl-webgl-use-program nw2-gl p)
      (nl-webgl2-uniform-matrix3x2fv nw2-gl (nl-webgl-get-uniform-location nw2-gl p "n") t (nl-webgl-float32-array [0.2 0 0 0 0 1]))
      (nl-webgl-bind-buffer nw2-gl nl-webgl-ARRAY_BUFFER b)
      (nl-webgl-buffer-data nw2-gl nl-webgl-ARRAY_BUFFER (nl-webgl-float32-array [-1 -1 1 -1 -1 1 1 1]) nl-webgl-STATIC_DRAW)
      (nl-webgl-enable-vertex-attrib-array nw2-gl 0)
      (nl-webgl-vertex-attrib-pointer nw2-gl 0 2 nl-webgl-FLOAT nil 0 0)
      (nl-webgl-bind-buffer nw2-gl nl-webgl-ELEMENT_ARRAY_BUFFER e)
      (nl-webgl-buffer-data nw2-gl nl-webgl-ELEMENT_ARRAY_BUFFER (nl-webgl-uint16-array [0 1 2 65535 1 3 2]) nl-webgl-STATIC_DRAW)
      (nl-webgl-draw-elements nw2-gl nl-webgl-TRIANGLE_STRIP 7 nl-webgl-UNSIGNED_SHORT 0)
      (nw2-ok "restart")
      (nw2-is "restart" '(255 51 0 255) (nw2-pixel 6 6))
      (nw2-is "version" "WebGL 2.0 (nl-webgl)" (nl-webgl-get-parameter nw2-gl nl-webgl-VERSION))
      (nw2-is "max draw buffers" 4 (nl-webgl-get-parameter nw2-gl nl-webgl-MAX_DRAW_BUFFERS)))))

(ert-deftest nl-webgl2-webgl1-unchanged ()
  "A WebGL 1 context refuses GLSL ES 3.00 and the targets of WebGL 2."
  (let ((nw2-gl (nl-webgl-create-context 2 2)))
    (let ((s (nl-webgl-create-shader nw2-gl nl-webgl-VERTEX_SHADER)))
      (nl-webgl-shader-source nw2-gl s "#version 300 es\nvoid main(){}")
      (nl-webgl-compile-shader nw2-gl s)
      (should-not (nl-webgl-get-shader-parameter nw2-gl s nl-webgl-COMPILE_STATUS)))
    (nl-webgl-bind-buffer nw2-gl nl-webgl-UNIFORM_BUFFER (nl-webgl-create-buffer nw2-gl))
    (should (= (nl-webgl-get-error nw2-gl) nl-webgl-INVALID_ENUM))
    (should (equal (nl-webgl-get-parameter nw2-gl nl-webgl-VERSION) "WebGL 1.0 (nl-webgl)"))))

(defconst nw2-script "var gl = canvas.getContext('webgl2', {antialias: false});
function sh(t, s) { var x = gl.createShader(t); gl.shaderSource(x, s); gl.compileShader(x);
  if (!gl.getShaderParameter(x, gl.COMPILE_STATUS)) throw new Error(gl.getShaderInfoLog(x)); return x; }
var p = gl.createProgram();
gl.attachShader(p, sh(gl.VERTEX_SHADER, `#version 300 es
in vec2 a; uniform mat4 m; void main(){ gl_Position = m * vec4(a, 0., 1.); }`));
gl.attachShader(p, sh(gl.FRAGMENT_SHADER, `#version 300 es
precision highp float; layout(std140) uniform B { vec4 tint; }; uniform vec4 c; uniform uint u;
out vec4 o; void main(){ o = vec4(tint.r, c.g, float(u) / 255., 1.); }`));
gl.linkProgram(p); gl.useProgram(p);
var vao = gl.createVertexArray(); gl.bindVertexArray(vao);
var b = gl.createBuffer(); gl.bindBuffer(gl.ARRAY_BUFFER, b);
gl.bufferData(gl.ARRAY_BUFFER, new Float32Array([9, 9, -1, -1, 3, -1, -1, 3]), gl.STATIC_DRAW, 2);
gl.enableVertexAttribArray(0); gl.vertexAttribPointer(0, 2, gl.FLOAT, false, 0, 0);
var ub = gl.createBuffer(); gl.bindBuffer(gl.UNIFORM_BUFFER, ub);
gl.bufferData(gl.UNIFORM_BUFFER, new Float32Array([1, 0, 0, 0]), gl.DYNAMIC_DRAW);
gl.bindBufferBase(gl.UNIFORM_BUFFER, 1, ub);
gl.uniformBlockBinding(p, gl.getUniformBlockIndex(p, 'B'), 1);
gl.uniformMatrix4fv(gl.getUniformLocation(p, 'm'), false, [1,0,0,0, 0,1,0,0, 0,0,1,0, 0,0,0,1]);
gl.uniform4fv(gl.getUniformLocation(p, 'c'), new Float32Array([7, 7, 0, .2, 0, 0]), 2, 4);
gl.uniform1ui(gl.getUniformLocation(p, 'u'), 102);
var s = gl.fenceSync(gl.SYNC_GPU_COMMANDS_COMPLETE, 0);
gl.drawArrays(gl.TRIANGLES, 0, 3);
var px = new Uint8Array(4); gl.readPixels(4, 4, 1, 1, gl.RGBA, gl.UNSIGNED_BYTE, px);
var back = new Float32Array(2); gl.bindBuffer(gl.ARRAY_BUFFER, b); gl.getBufferSubData(gl.ARRAY_BUFFER, 8, back);
var out = [Array.from(px), Array.from(back), gl instanceof WebGL2RenderingContext,
  gl.clientWaitSync(s, 0, 0) === gl.ALREADY_SIGNALED, Object.prototype.toString.call(vao),
  gl.getParameter(gl.VERSION), gl.getSupportedExtensions().indexOf('EXT_color_buffer_float') >= 0,
  canvas.getContext('webgl2') === gl, canvas.getContext('webgl'), gl.getError()].join(' ');")

(ert-deftest nl-webgl2-javascript ()
  "getContext of webgl2 works only when the option is on."
  (require 'nl-webgl-js)
  (let ((run (lambda (source)
               (let* ((realm (nl-js-make-realm))
                      (canvas (nl-webgl-js-canvas realm "canvas" 8 8)))
                 (ignore canvas)
                 (nl-js-run realm source)
                 (nl-js-from-utf16 (nl-js-get realm "out"))))))
    (should (equal (funcall run "var out = [canvas.getContext('webgl2'),
  typeof WebGL2RenderingContext, typeof WebGLSampler].join();")
                   ",undefined,undefined"))
    (let ((nl-webgl-enable-webgl2 t))
      (should (equal (funcall run nw2-script)
                     (concat "255,51,102,255 3,-1 true true [object WebGLVertexArrayObject] "
                             "WebGL 2.0 (nl-webgl) true true  0"))))))

(provide 'nl-webgl2-test)
;;; nl-webgl2-test.el ends here
