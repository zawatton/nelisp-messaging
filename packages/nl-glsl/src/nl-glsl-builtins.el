;;; nl-glsl-builtins.el --- signatures of the built-ins -*- lexical-binding: t; -*-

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

;; `nl-glsl--builtin-table' maps a name to a list of signatures
;; (RETURN PARAMS FLAG), where FLAG restricts them: nil, `es1', `es3',
;; `fragment', `derivative' or `vertex'.

;;; Code:

(require 'cl-lib)
(require 'nl-glsl-types)

(defun nl-glsl--signatures ()
  "Build the table of built-in signatures."
  (let ((table (make-hash-table :test 'equal)))
    (cl-flet* ((add (name ret params &optional flag)
                 (puthash name (nconc (gethash name table) (list (list ret params flag))) table))
               (each (name fn &optional flag)
                 ;; FN is called with a float vector type and its size.
                 (dotimes (i 4)
                   (let ((sig (funcall fn (nl-glsl--vector-of 'float (1+ i)) (1+ i))))
                     (add name (car sig) (cdr sig) flag)))))
      (dolist (name '("radians" "degrees" "sin" "cos" "tan" "asin" "acos" "exp"
                      "log" "exp2" "log2" "sqrt" "inversesqrt" "floor" "ceil" "fract"))
        (each name (lambda (g _) (list g g))))
      (each "atan" (lambda (g _) (list g g g)))
      (each "atan" (lambda (g _) (list g g)))
      (each "pow" (lambda (g _) (list g g g)))
      (dolist (name '("abs" "sign"))
        (each name (lambda (g _) (list g g))))
      (dolist (name '("min" "max" "mod"))
        (each name (lambda (g n) (list g g (if (= n 1) g 'float))))
        (dolist (n '(2 3 4))
          (let ((g (nl-glsl--vector-of 'float n)))
            (add name g (list g g)))))
      (each "clamp" (lambda (g _) (list g g 'float 'float)))
      (each "mix" (lambda (g _) (list g g g 'float)))
      (each "step" (lambda (g _) (list g 'float g)))
      (each "smoothstep" (lambda (g _) (list g 'float 'float g)))
      (dolist (n '(2 3 4))
        (let ((g (nl-glsl--vector-of 'float n)))
          (add "clamp" g (list g g g))
          (add "mix" g (list g g g))
          (add "step" g (list g g))
          (add "smoothstep" g (list g g g))))
      (each "length" (lambda (g _) (list 'float g)))
      (each "distance" (lambda (g _) (list 'float g g)))
      (each "dot" (lambda (g _) (list 'float g g)))
      (add "cross" 'vec3 '(vec3 vec3))
      (each "normalize" (lambda (g _) (list g g)))
      (each "faceforward" (lambda (g _) (list g g g g)))
      (each "reflect" (lambda (g _) (list g g g)))
      (each "refract" (lambda (g _) (list g g g 'float)))
      (dolist (m '(mat2 mat3 mat4))
        (add "matrixCompMult" m (list m m)))
      (dolist (name '("lessThan" "lessThanEqual" "greaterThan" "greaterThanEqual"))
        (dolist (n '(2 3 4))
          (dolist (base '(float int uint))
            (let ((v (nl-glsl--vector-of base n)))
              (add name (nl-glsl--vector-of 'bool n) (list v v) (and (eq base 'uint) 'es3))))))
      (dolist (name '("equal" "notEqual"))
        (dolist (n '(2 3 4))
          (dolist (base '(float int uint bool))
            (let ((v (nl-glsl--vector-of base n)))
              (add name (nl-glsl--vector-of 'bool n) (list v v) (and (eq base 'uint) 'es3))))))
      (dolist (n '(2 3 4))
        (let ((b (nl-glsl--vector-of 'bool n)))
          (add "any" 'bool (list b))
          (add "all" 'bool (list b))
          (add "not" b (list b))))
      ;; Integer forms of 3.00.
      (dolist (n '(1 2 3 4))
        (dolist (base '(int uint))
          (let ((g (nl-glsl--vector-of base n)))
            (add "min" g (list g g) 'es3)
            (add "max" g (list g g) 'es3)
            (add "clamp" g (list g g g) 'es3)
            (unless (= n 1)
              (add "min" g (list g base) 'es3)
              (add "max" g (list g base) 'es3)
              (add "clamp" g (list g base base) 'es3))
            (when (eq base 'int)
              (add "abs" g (list g) 'es3)
              (add "sign" g (list g) 'es3)))))
      (dolist (name '("sinh" "cosh" "tanh" "asinh" "acosh" "atanh" "trunc" "round" "roundEven"))
        (each name (lambda (g _) (list g g)) 'es3))
      (each "mix" (lambda (g n) (list g g g (nl-glsl--vector-of 'bool n))) 'es3)
      (add "transpose" 'mat2 '(mat2) 'es3)
      (add "transpose" 'mat3 '(mat3) 'es3)
      (add "transpose" 'mat4 '(mat4) 'es3)
      ;; Textures.
      (add "texture2D" 'vec4 '(sampler2D vec2) 'es1)
      (add "texture2D" 'vec4 '(sampler2D vec2 float) 'fragment-es1)
      (add "texture2DProj" 'vec4 '(sampler2D vec3) 'es1)
      (add "texture2DProj" 'vec4 '(sampler2D vec4) 'es1)
      (add "texture2DProj" 'vec4 '(sampler2D vec3 float) 'fragment-es1)
      (add "texture2DProj" 'vec4 '(sampler2D vec4 float) 'fragment-es1)
      (add "texture2DLod" 'vec4 '(sampler2D vec2 float) 'vertex-es1)
      (add "texture2DProjLod" 'vec4 '(sampler2D vec3 float) 'vertex-es1)
      (add "texture2DProjLod" 'vec4 '(sampler2D vec4 float) 'vertex-es1)
      (add "textureCube" 'vec4 '(samplerCube vec3) 'es1)
      (add "textureCube" 'vec4 '(samplerCube vec3 float) 'fragment-es1)
      (add "textureCubeLod" 'vec4 '(samplerCube vec3 float) 'vertex-es1)
      (add "texture" 'vec4 '(sampler2D vec2) 'es3)
      (add "texture" 'vec4 '(sampler2D vec2 float) 'fragment-es3)
      (add "texture" 'vec4 '(samplerCube vec3) 'es3)
      (add "texture" 'vec4 '(samplerCube vec3 float) 'fragment-es3)
      (add "textureLod" 'vec4 '(sampler2D vec2 float) 'es3)
      (add "textureLod" 'vec4 '(samplerCube vec3 float) 'es3)
      (add "textureProj" 'vec4 '(sampler2D vec3) 'es3)
      (add "textureProj" 'vec4 '(sampler2D vec4) 'es3)
      (dolist (name '("dFdx" "dFdy" "fwidth"))
        (each name (lambda (g _) (list g g)) 'derivative)))
    table))

(defconst nl-glsl--builtin-table (nl-glsl--signatures)
  "Signatures of the built-in functions.")

(defun nl-glsl--builtin-available (flag stage version extensions)
  "Non-nil if a signature marked FLAG exists in STAGE, VERSION and EXTENSIONS."
  (pcase flag
    ('nil t)
    ('es1 (= version 100))
    ('es3 (>= version 300))
    ('fragment-es1 (and (= version 100) (eq stage 'fragment)))
    ('vertex-es1 (and (= version 100) (eq stage 'vertex)))
    ('fragment-es3 (and (>= version 300) (eq stage 'fragment)))
    ('derivative (and (eq stage 'fragment)
                      (or (>= version 300)
                          (member "GL_OES_standard_derivatives" extensions))))))

(provide 'nl-glsl-builtins)
;;; nl-glsl-builtins.el ends here
