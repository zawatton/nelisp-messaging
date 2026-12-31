;;; nl-webgl-js-test.el --- the JavaScript binding -*- lexical-binding: t; -*-

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Code:

(require 'ert)
(require 'nl-webgl-js)

(defconst nwj-source
  "var gl = document.getElementById('c').getContext('webgl', {antialias:false});
function sh(t, s) { var x = gl.createShader(t); gl.shaderSource(x, s); gl.compileShader(x);
  if (!gl.getShaderParameter(x, gl.COMPILE_STATUS)) throw new Error(gl.getShaderInfoLog(x)); return x; }
var p = gl.createProgram();
gl.attachShader(p, sh(gl.VERTEX_SHADER, 'attribute vec2 a; void main(){ gl_Position = vec4(a,0.,1.); }'));
gl.attachShader(p, sh(gl.FRAGMENT_SHADER, 'precision mediump float; uniform vec4 c; void main(){ gl_FragColor = c; }'));
gl.linkProgram(p); if (!gl.getProgramParameter(p, gl.LINK_STATUS)) throw new Error(gl.getProgramInfoLog(p));
gl.useProgram(p);
var b = gl.createBuffer(); gl.bindBuffer(gl.ARRAY_BUFFER, b);
gl.bufferData(gl.ARRAY_BUFFER, new Float32Array([-1,-1, 3,-1, -1,3]), gl.STATIC_DRAW);
var a = gl.getAttribLocation(p, 'a'); gl.enableVertexAttribArray(a); gl.vertexAttribPointer(a, 2, gl.FLOAT, false, 0, 0);
gl.uniform4f(gl.getUniformLocation(p, 'c'), 1, 0.5, 0.25, 1);
gl.drawArrays(gl.TRIANGLES, 0, 3);
var px = new Uint8Array(4); gl.readPixels(1, 1, 1, 1, gl.RGBA, gl.UNSIGNED_BYTE, px);
var info = gl.getActiveUniform(p, 0);
var out = [px[0], px[1], px[2], px[3], gl.getError(), info.name, info.type === gl.FLOAT_VEC4, gl.getParameter(gl.VIEWPORT)[2], gl.getParameter(gl.ARRAY_BUFFER_BINDING) === b,
  b instanceof WebGLBuffer, gl.getUniformLocation(p, 'zz'), gl.getExtension('OES_element_index_uint') !== null, gl.isBuffer(b), gl.getParameter(gl.DEPTH_TEST), gl.getAttachedShaders(p).length].join(' ');
")

(defun nwj-run (source name)
  "Run SOURCE with a canvas and return the global NAME as a string."
  (let* ((realm (nl-js-make-realm))
         (canvas (nl-webgl-js-canvas realm "canvas" 8 8)))
    (nl-webgl-js-document canvas)
    (nl-js-run realm source)
    (nl-js-from-utf16 (nl-js-get realm name))))

(ert-deftest nl-webgl-js-test-program ()
  (should (equal (nwj-run nwj-source "out")
                 "255 128 64 255 0 c true 8 true true  true true false 2")))

;; No try/catch here: nl-js's does not work on a NeLisp without a byte compiler.
(ert-deftest nl-webgl-js-test-errors ()
  (should-error (nwj-run "var gl = canvas.getContext('webgl');
gl.bindBuffer(gl.ARRAY_BUFFER, gl.createTexture()); var out = '';" "out")
                :type 'nl-js-uncaught)
  (should (equal (nwj-run "var gl = canvas.getContext('webgl');
var out = '' + gl.getExtension('OES_texture_float') + ' ' + canvas.getContext('2d');
gl.enable(12345); out += ' ' + (gl.getError() === gl.INVALID_ENUM);" "out")
                 "null null true")))

(provide 'nl-webgl-js-test)
;;; nl-webgl-js-test.el ends here
