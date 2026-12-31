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

(ert-deftest nl-webgl-js-test-errors ()
  (should-error (nwj-run "var gl = canvas.getContext('webgl');
gl.bindBuffer(gl.ARRAY_BUFFER, gl.createTexture()); var out = '';" "out")
                :type 'nl-js-uncaught)
  (should (equal (nwj-run "var gl = canvas.getContext('webgl');
var out = '' + gl.getExtension('OES_texture_float') + ' ' + canvas.getContext('2d');
gl.enable(12345); out += ' ' + (gl.getError() === gl.INVALID_ENUM);" "out")
                 "null null true")))

(ert-deftest nl-webgl-js-test-catch ()
  ;; A script can catch what the context throws and go on.
  (should (equal (nwj-run "var gl = canvas.getContext('webgl'), out = '';
try { gl.bindBuffer(gl.ARRAY_BUFFER, gl.createTexture()); } catch (e) { out = e.name; }
try { gl.clearColor(); } catch (e) { out += ' ' + e.name; }
out += ' ' + gl.getError();" "out")
                 "TypeError TypeError 0")))

(ert-deftest nl-webgl-js-test-antialias ()
  ;; As in a browser, antialiasing is on unless refused: a pixel half covered
  ;; by a white triangle comes out grey.
  (should (equal (nwj-run "
var c = document.getElementById('c'), gl = c.getContext('webgl');
var p = gl.createProgram();
[[gl.VERTEX_SHADER, 'attribute vec2 a; void main(){ gl_Position = vec4(a, 0.0, 1.0); }'],
 [gl.FRAGMENT_SHADER, 'void main(){ gl_FragColor = vec4(1.0); }']].forEach(function (s) {
  var h = gl.createShader(s[0]); gl.shaderSource(h, s[1]); gl.compileShader(h); gl.attachShader(p, h); });
gl.linkProgram(p); gl.useProgram(p);
gl.bindBuffer(gl.ARRAY_BUFFER, gl.createBuffer());
gl.bufferData(gl.ARRAY_BUFFER, new Float32Array([-1, -1, 0.125, -1, 0.125, 1, -1, 1]), gl.STATIC_DRAW);
gl.enableVertexAttribArray(0);
gl.vertexAttribPointer(0, 2, gl.FLOAT, false, 0, 0);
gl.clearColor(0, 0, 0, 1);
gl.clear(gl.COLOR_BUFFER_BIT);
gl.drawArrays(gl.TRIANGLE_FAN, 0, 4);
var px = new Uint8Array(8 * 8 * 4);
gl.readPixels(0, 0, 8, 8, gl.RGBA, gl.UNSIGNED_BYTE, px);
var row = [];
for (var i = 3; i < 6; i++) row.push(px[4 * i]);
var result = [gl.getParameter(gl.SAMPLES), gl.getContextAttributes().antialias].join(' ') + ' ' + row.join(' ');
var out = result;" "out")
                 "4 true 255 128 0")))

(provide 'nl-webgl-js-test)
;;; nl-webgl-js-test.el ends here
