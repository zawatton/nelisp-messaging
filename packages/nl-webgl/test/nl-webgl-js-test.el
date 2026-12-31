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
var out = '' + gl.getExtension('OES_texture_half_float') + ' ' + canvas.getContext('2d');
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

(defun nwj-page (source)
  "Run SOURCE in a page, then its timers, and return the global `out'."
  (let ((realm (nl-webgl-js-install (nl-js-make-realm))))
    (nl-js-run realm source)
    (nl-js-run-timers realm 1000)
    (nl-js-from-utf16 (nl-js-get realm "out"))))

(defconst nwj-png
  "data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAICAYAAADED76LAAAAfUlEQVR42hXNMRVEMQgF0UiJlEih+CJSIgUpSMHJ7k0xZ6bgPNZa99vr/g5CJxdaD6+172/j7PsFJ0o3z34Hx8G53+FA6uLG6LXCi7CA0MmF1hNvIS3gpBecKN08+Q7KQXnBgdTFjan3or1oCwidXGg9/RbGAs54wYnSzYM/VkSJCiHdKHQAAAAASUVORK5CYII=")

(ert-deftest nl-webgl-js-test-image-sources ()
  ;; An Image, a 2D canvas and ImageData as textures, read back from a
  ;; framebuffer.  Texel (0 0) of the picture is (0 0 120 100).
  (should
   (equal
    (nwj-page (concat "
var gl = document.createElement('canvas').getContext('webgl'), out = '';
var t = gl.createTexture(), fb = gl.createFramebuffer();
gl.bindTexture(gl.TEXTURE_2D, t);
gl.bindFramebuffer(gl.FRAMEBUFFER, fb);
gl.framebufferTexture2D(gl.FRAMEBUFFER, gl.COLOR_ATTACHMENT0, gl.TEXTURE_2D, t, 0);
function texel(source, x, y) {
  gl.texImage2D(gl.TEXTURE_2D, 0, gl.RGBA, gl.RGBA, gl.UNSIGNED_BYTE, source);
  var px = new Uint8Array(4);
  gl.readPixels(x, y, 1, 1, gl.RGBA, gl.UNSIGNED_BYTE, px);
  return px.join(',');
}
var image = new Image();
texel(image, 0, 0);
out = gl.getError() + ' ';
image.onload = function () {
  out += image.width + ' ' + texel(image, 0, 0);
  gl.pixelStorei(gl.UNPACK_FLIP_Y_WEBGL, true);
  out += ' ' + texel(image, 0, 7);
  gl.pixelStorei(gl.UNPACK_FLIP_Y_WEBGL, false);
  gl.pixelStorei(gl.UNPACK_PREMULTIPLY_ALPHA_WEBGL, true);
  out += ' ' + texel(image, 0, 0);
  var c = document.createElement('canvas');
  c.width = c.height = 4;
  var two = c.getContext('2d');
  two.fillStyle = '#ff8000';
  two.fillRect(0, 0, 4, 4);
  out += ' ' + texel(c, 1, 1) + ' ' + texel(two.getImageData(0, 0, 2, 2), 0, 0) + ' ' + c.getContext('webgl');
};
image.src = '" nwj-png "';"))
    "1281 8 0,0,120,100 0,0,120,100 0,0,47,100 255,128,0,255 255,128,0,255 null")))

(ert-deftest nl-webgl-js-test-bad-images ()
  ;; What cannot be decoded is an error event, not a signal.
  (should (equal (nwj-page "var out = '', image = new Image();
image.onerror = function () { out = 'error ' + image.naturalWidth; };
image.src = 'data:image/png;base64,iVBORw0KGgoAAAA=';")
                 "error 0")))

(ert-deftest nl-webgl-js-test-extensions ()
  ;; What getSupportedExtensions names can be had, and nothing else; the
  ;; features are off until asked for.
  (should (equal (nwj-run "var gl = canvas.getContext('webgl'), out = '';
var names = gl.getSupportedExtensions();
out = names.length + ' ' + names.every(function (n) { return gl.getExtension(n) === gl.getExtension(n); });
var ext = gl.getExtension('OES_vertex_array_object');
var a = ext.createVertexArrayOES();
out += ' ' + ext.isVertexArrayOES(a);
ext.bindVertexArrayOES(a);
gl.enableVertexAttribArray(1);
out += ' ' + (gl.getParameter(ext.VERTEX_ARRAY_BINDING_OES) === a) + ' ' + ext.isVertexArrayOES(a);
ext.bindVertexArrayOES(null);
out += ' ' + gl.getVertexAttrib(1, gl.VERTEX_ATTRIB_ARRAY_ENABLED);
ext.deleteVertexArrayOES(a);
ext.bindVertexArrayOES(a);
out += ' ' + gl.getError();" "out")
                 "7 true false true true false 1282")))

(ert-deftest nl-webgl-js-test-extensions-off ()
  (should (equal (nwj-run "var gl = canvas.getContext('webgl'), out = '';
var t = gl.createTexture();
gl.bindTexture(gl.TEXTURE_2D, t);
gl.texImage2D(gl.TEXTURE_2D, 0, gl.RGBA, 1, 1, 0, gl.RGBA, gl.FLOAT, new Float32Array(4));
out += gl.getError();
gl.texImage2D(gl.TEXTURE_2D, 0, gl.DEPTH_COMPONENT, 1, 1, 0, gl.DEPTH_COMPONENT, gl.UNSIGNED_SHORT, null);
out += ' ' + gl.getError();" "out")
                 "1280 1281")))

(ert-deftest nl-webgl-js-test-classes ()
  ;; As libraries tell WebGL objects apart.
  (should (equal (nwj-run "var gl = canvas.getContext('webgl');
var t = gl.createTexture();
var out = [Object.prototype.toString.call(t), t instanceof WebGLTexture,
  Object.prototype.toString.call(gl), gl instanceof WebGLRenderingContext,
  WebGLRenderingContext.TRIANGLES].join(' ');" "out")
                 "[object WebGLTexture] true [object WebGLRenderingContext] true 4")))

(ert-deftest nl-webgl-js-test-float-target ()
  ;; A float texture as colour buffer: nothing is clamped, and it is read back
  ;; as floats only.
  (should (equal (nwj-run "var gl = canvas.getContext('webgl');
gl.getExtension('OES_texture_float');
var t = gl.createTexture(), f = gl.createFramebuffer();
gl.bindTexture(gl.TEXTURE_2D, t);
gl.texImage2D(gl.TEXTURE_2D, 0, gl.RGBA, 2, 2, 0, gl.RGBA, gl.FLOAT, null);
gl.bindFramebuffer(gl.FRAMEBUFFER, f);
gl.framebufferTexture2D(gl.FRAMEBUFFER, gl.COLOR_ATTACHMENT0, gl.TEXTURE_2D, t, 0);
var status = gl.checkFramebufferStatus(gl.FRAMEBUFFER) === gl.FRAMEBUFFER_COMPLETE;
gl.clearColor(2, -1, 0.5, 8);
gl.clear(gl.COLOR_BUFFER_BIT);
var seen = new Float32Array(4);
gl.readPixels(1, 1, 1, 1, gl.RGBA, gl.FLOAT, seen);
var ok = gl.getError();
gl.readPixels(1, 1, 1, 1, gl.RGBA, gl.UNSIGNED_BYTE, new Uint8Array(4));
var out = [status, seen.join(' '), ok, gl.getError()].join(' ');" "out")
                 "true 2 -1 0.5 8 0 1282")))

(provide 'nl-webgl-js-test)
;;; nl-webgl-js-test.el ends here
