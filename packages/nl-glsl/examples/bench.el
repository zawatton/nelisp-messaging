;;; bench.el --- time a textured and lit fragment shader -*- lexical-binding: t; -*-

;; This file is part of nl-glsl.

;; nl-glsl is free software: you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by the
;; Free Software Foundation, either version 3 of the License, or (at your
;; option) any later version.
;;
;; nl-glsl is distributed in the hope that it will be useful, but WITHOUT
;; ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
;; FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License
;; for more details.
;;
;; You should have received a copy of the GNU General Public License along
;; with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; nelisp or emacs -Q --batch -L src -l examples/bench.el [RUNS]

;;; Code:

(require 'nl-glsl)

(defconst nl-glsl-bench--vertex
  "attribute vec3 position; attribute vec3 normal; attribute vec2 uv;
uniform mat4 mvp; uniform mat3 nm;
varying vec3 v_normal; varying vec2 v_uv;
void main() {
  v_normal = nm * normal; v_uv = uv;
  gl_Position = mvp * vec4(position, 1.0);
}")

(defconst nl-glsl-bench--fragment
  "precision mediump float;
uniform sampler2D tex; uniform vec3 light; uniform vec3 ambient;
varying vec3 v_normal; varying vec2 v_uv;
void main() {
  vec3 n = normalize(v_normal);
  float diffuse = max(dot(n, light), 0.0);
  vec4 base = texture2D(tex, v_uv);
  gl_FragColor = vec4(base.rgb * (ambient + vec3(diffuse)), base.a);
}")

(defun nl-glsl-bench--compile (form)
  "Byte-compile FORM, or evaluate it where no byte compiler loads."
  (let ((lexical-binding t))
    (condition-case nil (byte-compile form) (error (eval form t)))))

(defun nl-glsl-bench--run (runs)
  "Time RUNS invocations of the fragment shader."
  (let* ((program (nl-glsl-link (nl-glsl-compile nl-glsl-bench--vertex 'vertex)
                                (nl-glsl-compile nl-glsl-bench--fragment 'fragment)))
         (texels (make-string (* 64 64 4) 0))
         ;; Nearest sampling of a 64x64 RGBA texture that repeats.
         (sampler (funcall
                     (nl-glsl-bench--compile
                      '(lambda (texels)
                         (lambda (_unit s tt _lod out)
                           (let ((i (* 4 (+ (logand (truncate (* s 64.0)) 63)
                                            (* 64 (logand (truncate (* tt 64.0)) 63))))))
                             (aset out 0 (/ (aref texels i) 255.0))
                             (aset out 1 (/ (aref texels (+ i 1)) 255.0))
                             (aset out 2 (/ (aref texels (+ i 2)) 255.0))
                             (aset out 3 (/ (aref texels (+ i 3)) 255.0))))))
                   texels))
         (fragment (nl-glsl-function program 'fragment :sampler sampler))
         (uniforms (make-vector (nl-glsl-program-uniform-size program) 0.0))
         (varyings (vector 0.3 0.4 0.8 0.25 0.75))
         (in (make-vector 7 0.5))
         (out (make-vector 4 0.0))
         (loop (nl-glsl-bench--compile
                  '(lambda (function in uniforms varyings out n)
                     (let ((i 0))
                       (while (< i n)
                         (aset varyings 3 (* (logand i 255) 0.00390625))
                         (funcall function in uniforms varyings out)
                         (setq i (1+ i))))))))
    (dotimes (i (length texels))
      (aset texels i (logand (* i 7) 127)))
    ;; Sampler unit, light, ambient.
    (let ((values [("tex" 0.0) ("light" 0.0 0.0 1.0) ("ambient" 0.1 0.1 0.1)]))
      (dotimes (k (length values))
        (let ((entry (aref values k)))
          (dolist (u (nl-glsl-program-uniforms program))
            (when (equal (aref u 0) (car entry))
              (let ((offset (aref u 3)))
                (dolist (x (cdr entry))
                  (aset uniforms offset x)
                  (setq offset (1+ offset)))))))))
    (let ((start (float-time)))
      (funcall loop fragment in uniforms varyings out runs)
      (let ((seconds (- (float-time) start)))
        (princ (format "%d runs (%s): %.2f s, %.2f us per run, last %S\n"
                       runs
                       (if (byte-code-function-p fragment) "byte-compiled" "interpreted")
                       seconds (/ (* 1e6 seconds) runs) out))))))


(let ((runs (if command-line-args-left
                (string-to-number (car command-line-args-left))
              480000)))
  (setq command-line-args-left nil)
  (nl-glsl-bench--run runs))

;;; bench.el ends here
