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

;; WebIDL turns a boolean argument of a number into 1 or 0.
(ert-deftest nl-webgl-js-test-booleans-as-numbers ()
  (should (equal (nwj-run "var gl = canvas.getContext('webgl');
var p = gl.createProgram();
function sh(t, s) { var x = gl.createShader(t); gl.shaderSource(x, s); gl.compileShader(x); gl.attachShader(p, x); }
sh(gl.VERTEX_SHADER, 'void main(){ gl_Position = vec4(0.); }');
sh(gl.FRAGMENT_SHADER, 'precision mediump float; uniform bool a, b; uniform float f; void main(){ gl_FragColor = vec4(a, b, f, 1.); }');
gl.linkProgram(p); gl.useProgram(p);
var at = n => gl.getUniformLocation(p, n);
gl.uniform1i(at('a'), true); gl.uniform1i(at('b'), false); gl.uniform1f(at('f'), true);
var out = [gl.getUniform(p, at('a')), gl.getUniform(p, at('b')) === true, gl.getUniform(p, at('f')), gl.getError()].join(' ');" "out")
                 "true false 1 0")))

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

;;;; Back ends.

(defun nwj-recorder (log &optional clears)
  "Return a back end that writes its calls to the car of LOG.
It draws nothing; with CLEARS it takes every clear, and does nothing for it."
  (let ((record (lambda (&rest entry) (push entry (car log)) nil)))
    (nl-webgl--backend-make
     :draw (lambda (_gl call) (funcall record 'draw call))
     :clear (lambda (_gl target mask color depth stencil)
              (funcall record 'clear target mask color depth stencil)
              clears)
     :sync (lambda (_gl object write) (funcall record 'sync object write))
     :discard (lambda (_gl object) (funcall record 'discard object))
     :release (lambda (_gl object) (funcall record 'release object))
     :finish (lambda (_gl) (funcall record 'finish)))))

(defun nwj-named (log name)
  "Return the entries of LOG called NAME, oldest first."
  (let (out)
    (dolist (e (car log))
      (when (eq (car e) name) (push e out)))
    out))

(defun nwj-record (clears)
  "Draw with a recording back end; return (LOG . PIXEL-OF-THE-CENTRE)."
  (let* ((log (list nil))
         (gl (nl-webgl-create-context 4 4))
         (p (nl-webgl-create-program gl))
         (vs (nl-webgl-create-shader gl nl-webgl-VERTEX_SHADER))
         (fs (nl-webgl-create-shader gl nl-webgl-FRAGMENT_SHADER))
         (buffer (nl-webgl-create-buffer gl)))
    (nl-webgl-set-backend gl (nwj-recorder log clears))
    (nl-webgl-shader-source gl vs "attribute vec2 a; void main(){ gl_Position = vec4(a, 0., 1.); }")
    (nl-webgl-shader-source gl fs "precision mediump float; uniform vec4 c; void main(){ gl_FragColor = c; }")
    (dolist (s (list vs fs))
      (nl-webgl-compile-shader gl s)
      (nl-webgl-attach-shader gl p s))
    (nl-webgl-link-program gl p)
    (nl-webgl-use-program gl p)
    (nl-webgl-uniform4f gl (nl-webgl-get-uniform-location gl p "c") 0 1 0 1)
    (nl-webgl-bind-buffer gl nl-webgl-ARRAY_BUFFER buffer)
    (nl-webgl-buffer-data gl nl-webgl-ARRAY_BUFFER
                          (nl-webgl-float32-array '(-1 -1 3 -1 -1 3)) nl-webgl-STATIC_DRAW)
    (nl-webgl-enable-vertex-attrib-array gl 0)
    (nl-webgl-vertex-attrib-pointer gl 0 2 nl-webgl-FLOAT nil 0 0)
    (nl-webgl-clear-color gl 1 0 0 1)
    (nl-webgl-clear gl nl-webgl-COLOR_BUFFER_BIT)
    (nl-webgl-draw-arrays-instanced gl nl-webgl-TRIANGLES 0 3 2)
    (nl-webgl-finish gl)
    (let ((out (nl-webgl-uint8-array 4)))
      (nl-webgl-read-pixels gl 1 1 1 1 nl-webgl-RGBA nl-webgl-UNSIGNED_BYTE out)
      (nl-webgl-delete-buffer gl buffer)
      (cons log (append (nl-webgl--array-data out) nil)))))

(ert-deftest nl-webgl-js-test-backend-declines ()
  ;; A back end that does nothing: the CPU draws, after asking for its vectors.
  (let* ((result (nwj-record nil))
         (log (car result))
         (draws (nwj-named log 'draw))
         (call (nth 1 (car draws))))
    (should (equal (cdr result) '(0 255 0 255)))
    ;; An instanced call reaches the back end once.
    (should (= (length draws) 1))
    (should (= (nl-webgl--call-instances call) 2))
    (should (nl-glsl-program-p (nl-webgl--call-ir call)))
    (should (equal (append (nl-webgl--call-uniforms call) nil) '(0.0 1.0 0.0 1.0)))
    (should (equal (mapcar (lambda (a) (list (aref a 0) (aref a 3) (aref a 5)))
                           (nl-webgl--call-attributes call))
                   '((0 8 2))))
    (should (eq (plist-get (nl-webgl--call-target call) :format) 'rgba8))
    (should (= (nth 2 (car (nwj-named log 'clear))) nl-webgl-COLOR_BUFFER_BIT))
    ;; Written by the clear and the draw, then read.
    (should (equal (mapcar #'caddr (nwj-named log 'sync)) '(t t nil)))
    (should (= (length (nwj-named log 'finish)) 1))
    (should (= (length (nwj-named log 'discard)) 1))
    (should (= (length (nwj-named log 'release)) 1))))

(ert-deftest nl-webgl-js-test-backend-clears ()
  ;; A clear the back end takes leaves the Lisp pixels alone.
  (let* ((result (nwj-record t))
         (syncs (nwj-named (car result) 'sync)))
    (should (= (length (nwj-named (car result) 'clear)) 1))
    (should (equal (mapcar #'caddr syncs) '(t nil)))
    ;; The draw, declined, still ran on the CPU.
    (should (equal (cdr result) '(0 255 0 255)))))

(provide 'nl-webgl-js-test)
;;; nl-webgl-js-test.el ends here
