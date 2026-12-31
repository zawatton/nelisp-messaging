;;; nl-webgl-glsl-test.el --- WebGL programs from GLSL source -*- lexical-binding: t; -*-

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'nl-webgl)

(defconst nwg-vs "attribute vec2 p; varying vec2 v;
void main(){ v = p * 0.5 + 0.5; gl_Position = vec4(p, 0.0, 1.0); }")

(defun nwg-shader (gl type source)
  "Compile SOURCE as a shader of TYPE in GL."
  (let ((s (nl-webgl-create-shader gl type)))
    (nl-webgl-shader-source gl s source)
    (nl-webgl-compile-shader gl s)
    s))

(defun nwg-program (gl vs fs &optional bindings)
  "Link VS and FS in GL with BINDINGS, use the program, set a full triangle."
  (let ((p (nl-webgl-create-program gl)))
    (nl-webgl-attach-shader gl p (nwg-shader gl nl-webgl-VERTEX_SHADER vs))
    (nl-webgl-attach-shader gl p (nwg-shader gl nl-webgl-FRAGMENT_SHADER fs))
    (dolist (b bindings) (nl-webgl-bind-attrib-location gl p (cdr b) (car b)))
    (nl-webgl-link-program gl p)
    (should (equal (nl-webgl-get-program-info-log gl p) ""))
    (should (nl-webgl-get-program-parameter gl p nl-webgl-LINK_STATUS))
    (nl-webgl-use-program gl p)
    (let ((at (nl-webgl-get-attrib-location gl p "p")))
      (nl-webgl-bind-buffer gl nl-webgl-ARRAY_BUFFER (nl-webgl-create-buffer gl))
      (nl-webgl-buffer-data gl nl-webgl-ARRAY_BUFFER
                            (nl-webgl-float32-array '(-1 -1 3 -1 -1 3)) nl-webgl-STATIC_DRAW)
      (nl-webgl-enable-vertex-attrib-array gl at)
      (nl-webgl-vertex-attrib-pointer gl at 2 nl-webgl-FLOAT nil 0 0))
    p))

(defun nwg-draw (gl)
  "Draw the triangle in GL and return the pixel in the middle."
  (nl-webgl-draw-arrays gl nl-webgl-TRIANGLES 0 3)
  (should (= (nl-webgl-get-error gl) 0))
  (format "%08x" (aref (nl-webgl-pixels gl) (+ 4 (* 8 4)))))

(ert-deftest nl-webgl-glsl-test-compile-log ()
  (let* ((gl (nl-webgl-create-context 8 8))
         (s (nwg-shader gl nl-webgl-FRAGMENT_SHADER "void main(){ gl_FragColor = vec4(x); }")))
    (should-not (nl-webgl-get-shader-parameter gl s nl-webgl-COMPILE_STATUS))
    (should (string-prefix-p "ERROR: 0:1:" (nl-webgl-get-shader-info-log gl s)))
    (let ((p (nl-webgl-create-program gl)))
      (nl-webgl-attach-shader gl p s)
      (nl-webgl-link-program gl p)
      (should-not (nl-webgl-get-program-parameter gl p nl-webgl-LINK_STATUS))
      (should (string-match-p "link" (nl-webgl-get-program-info-log gl p)))
      (nl-webgl-use-program gl p)
      (should (= (nl-webgl-get-error gl) nl-webgl-INVALID_OPERATION)))
    (should-not (nl-webgl-get-shader-parameter
                 gl (nwg-shader gl nl-webgl-VERTEX_SHADER
                                "#version 300 es\nvoid main(){}")
                 nl-webgl-COMPILE_STATUS))))

(ert-deftest nl-webgl-glsl-test-uniforms ()
  (let* ((gl (nl-webgl-create-context 8 8))
         (p (nwg-program gl nwg-vs "precision mediump float;
struct S { vec3 c[2]; float k; };
uniform S s[2]; uniform int i; uniform bool b; uniform mat2 m; uniform vec2 a[3];
void main(){
  vec2 r = m * a[2];
  gl_FragColor = vec4(r.x, b ? s[1].c[1].y : 0.0, float(i) * s[0].k, 1.0);
}"))
         (loc (lambda (n) (nl-webgl-get-uniform-location gl p n))))
    (nl-webgl-uniform3fv gl (funcall loc "s[1].c[0]") '(0 0 0 0 0.6 0))
    (nl-webgl-uniform1f gl (funcall loc "s[0].k") 0.2)
    (nl-webgl-uniform1i gl (funcall loc "i") 2)
    (nl-webgl-uniform1i gl (funcall loc "b") 1)
    (nl-webgl-uniform-matrix2fv gl (funcall loc "m") nil '(1 0 0 1))
    (nl-webgl-uniform2fv gl (funcall loc "a") '(0 0 0 0 0.2 0))
    (should (equal (nwg-draw gl) "339966ff"))
    (should (= (nl-webgl-get-uniform gl p (funcall loc "i")) 2))
    (should (nl-webgl-get-program-parameter gl p nl-webgl-ACTIVE_UNIFORMS))
    (should (cl-some (lambda (k)
                       (equal (plist-get (nl-webgl-get-active-uniform gl p k) :name) "a[0]"))
                     (number-sequence 0 (1- (nl-webgl-get-program-parameter
                                             gl p nl-webgl-ACTIVE_UNIFORMS)))))))

(ert-deftest nl-webgl-glsl-test-attribute-binding ()
  (let* ((gl (nl-webgl-create-context 8 8))
         (p (nwg-program gl nwg-vs "precision mediump float; void main(){ gl_FragColor = vec4(1.0); }"
                         '(("p" . 5)))))
    (should (= (nl-webgl-get-attrib-location gl p "p") 5))
    (should (= (nl-webgl-get-attrib-location gl p "q") -1))
    (should (equal (plist-get (nl-webgl-get-active-attrib gl p 0) :type) nl-webgl-FLOAT_VEC2))
    (should (equal (nwg-draw gl) "ffffffff"))))

(ert-deftest nl-webgl-glsl-test-derivatives ()
  (let ((gl (nl-webgl-create-context 8 8)))
    (nwg-program gl nwg-vs "#extension GL_OES_standard_derivatives : enable
precision mediump float; varying vec2 v;
void main(){ gl_FragColor = vec4(dFdx(v.x) * 4.0, dFdy(v.y) * 2.0, fwidth(v.x + v.y), 1.0); }")
    (should (equal (nwg-draw gl) "804040ff"))))

(ert-deftest nl-webgl-glsl-test-shapes-draw-the-same ()
  (dolist (fs '("uniform vec4 c; void main(){ gl_FragColor = c; }"
                "varying vec2 v; uniform sampler2D s; void main(){ gl_FragColor = texture2D(s, v); }"))
    (let ((images
           (mapcar
            (lambda (specialize)
              (let* ((nl-webgl-specialize specialize)
                     (gl (nl-webgl-create-context 16 16))
                     (p (nwg-program gl nwg-vs (concat "precision mediump float; " fs)))
                     (c (nl-webgl-get-uniform-location gl p "c"))
                     (texels (nl-webgl-uint8-array 64)))
                (should (nl-webgl--program-shape p))
                (dotimes (i 64) (aset (nl-webgl-array-data texels) i (% (* i 29) 256)))
                (nl-webgl-bind-texture gl nl-webgl-TEXTURE_2D (nl-webgl-create-texture gl))
                (nl-webgl-tex-image-2d gl nl-webgl-TEXTURE_2D 0 nl-webgl-RGBA 4 4 0
                                       nl-webgl-RGBA nl-webgl-UNSIGNED_BYTE texels)
                (nl-webgl-tex-parameteri gl nl-webgl-TEXTURE_2D nl-webgl-TEXTURE_MIN_FILTER
                                         nl-webgl-LINEAR)
                (when c (nl-webgl-uniform4f gl c 0.3 2 -1 0.5))
                (nl-webgl-draw-arrays gl nl-webgl-TRIANGLES 0 3)
                (append (nl-webgl-pixels gl) nil)))
            '(t nil))))
      (should (equal (car images) (cadr images))))))

(ert-deftest nl-webgl-glsl-test-runaway-shader ()
  (let ((gl (nl-webgl-create-context 4 4)))
    (nwg-program gl nwg-vs "precision mediump float;
void main(){ float x = 0.0; for (int i = 0; i < 100000; i++) x += 1.0; gl_FragColor = vec4(x); }")
    (should-error (nl-webgl-draw-arrays gl nl-webgl-TRIANGLES 0 3) :type 'nl-webgl-error)))

(provide 'nl-webgl-glsl-test)
;;; nl-webgl-glsl-test.el ends here
