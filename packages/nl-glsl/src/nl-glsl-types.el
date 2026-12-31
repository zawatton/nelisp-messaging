;;; nl-glsl-types.el --- GLSL types, limits and errors -*- lexical-binding: t; -*-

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

;; A type is one of
;;   a symbol: void float int uint bool vec2..vec4 ivec2..ivec4
;;             uvec2..uvec4 bvec2..bvec4 mat2..mat4 sampler2D samplerCube
;;   (array ELEMENT LENGTH)
;;   (struct NAME ((FIELD . TYPE) ...) ID)
;; Every value is a flat sequence of scalars; matrices are column major.

;;; Code:

(require 'cl-lib)

(define-error 'nl-glsl-error "GLSL error")

(defconst nl-glsl--max-source (* 256 1024) "Largest accepted source, in characters.")
(defconst nl-glsl--max-tokens 100000 "Largest number of tokens after preprocessing.")
(defconst nl-glsl--max-type-size 65536 "Largest number of scalars in one type.")
(defconst nl-glsl--max-depth 400 "Deepest accepted syntax tree.")
(defconst nl-glsl--max-nesting 100 "Deepest accepted nesting while parsing.")

(defun nl-glsl--fail (line fmt &rest args)
  "Signal `nl-glsl-error' for LINE with a message made from FMT and ARGS."
  (signal 'nl-glsl-error
          (list (format "ERROR: 0:%d: %s\n" (or line 0) (apply #'format fmt args)))))

(defconst nl-glsl--basic-types
  ;; NAME BASE ROWS COLUMNS
  '((float float 1 1) (int int 1 1) (uint uint 1 1) (bool bool 1 1)
    (vec2 float 2 1) (vec3 float 3 1) (vec4 float 4 1)
    (ivec2 int 2 1) (ivec3 int 3 1) (ivec4 int 4 1)
    (uvec2 uint 2 1) (uvec3 uint 3 1) (uvec4 uint 4 1)
    (bvec2 bool 2 1) (bvec3 bool 3 1) (bvec4 bool 4 1)
    (mat2 float 2 2) (mat3 float 3 3) (mat4 float 4 4)
    (sampler2D sampler2D 1 1) (samplerCube samplerCube 1 1))
  "Shape of every basic type.")

(defun nl-glsl--base (type)
  "Return the scalar kind of the basic TYPE, or nil."
  (and (symbolp type) (nth 1 (assq type nl-glsl--basic-types))))

(defun nl-glsl--rows (type)
  "Return the number of components of a column of the basic TYPE."
  (nth 2 (assq type nl-glsl--basic-types)))

(defun nl-glsl--cols (type)
  "Return the number of columns of the basic TYPE."
  (nth 3 (assq type nl-glsl--basic-types)))

(defun nl-glsl--scalar-p (type)
  "Non-nil if TYPE is float, int, uint or bool."
  (memq type '(float int uint bool)))

(defun nl-glsl--vector-p (type)
  "Non-nil if TYPE is a vector."
  (and (nl-glsl--base type) (> (nl-glsl--rows type) 1) (= (nl-glsl--cols type) 1)))

(defun nl-glsl--matrix-p (type)
  "Non-nil if TYPE is a matrix."
  (and (nl-glsl--base type) (> (nl-glsl--cols type) 1)))

(defun nl-glsl--sampler-p (type)
  "Non-nil if TYPE is a sampler."
  (memq type '(sampler2D samplerCube)))

(defun nl-glsl--vector-of (base n)
  "Return the type with N components of scalar kind BASE."
  (if (= n 1) base
    (aref (pcase base
            ('float [vec2 vec3 vec4]) ('int [ivec2 ivec3 ivec4])
            ('uint [uvec2 uvec3 uvec4]) (_ [bvec2 bvec3 bvec4]))
          (- n 2))))

(defun nl-glsl--size (type)
  "Return the number of scalars in TYPE."
  (pcase type
    (`(array ,elt ,n) (* n (nl-glsl--size elt)))
    (`(struct ,_ ,fields ,_)
     (let ((s 0))
       (dolist (f fields s) (setq s (+ s (nl-glsl--size (cdr f)))))))
    ('void 0)
    (_ (let ((e (assq type nl-glsl--basic-types))) (* (nth 2 e) (nth 3 e))))))

(defun nl-glsl--contains (type pred)
  "Non-nil if TYPE, or a part of it, satisfies PRED."
  (or (funcall pred type)
      (pcase type
        (`(array ,elt ,_) (nl-glsl--contains elt pred))
        (`(struct ,_ ,fields ,_)
         (let ((found nil))
           (dolist (f fields found)
             (when (nl-glsl--contains (cdr f) pred) (setq found t))))))))

(defun nl-glsl--array-p (type)
  "Non-nil if TYPE is an array."
  (eq (car-safe type) 'array))

(defun nl-glsl--struct-p (type)
  "Non-nil if TYPE is a structure."
  (eq (car-safe type) 'struct))

(defun nl-glsl--leaves (type)
  "Return the scalar kind of every scalar of TYPE, in order, as a list."
  (let ((out nil))
    (cl-labels ((walk (type)
                  (pcase type
                    (`(array ,elt ,n) (dotimes (_ n) (walk elt)))
                    (`(struct ,_ ,fields ,_) (dolist (f fields) (walk (cdr f))))
                    ('void nil)
                    (_ (dotimes (_ (nl-glsl--size type))
                         (push (nl-glsl--base type) out))))))
      (walk type))
    (nreverse out)))

(defun nl-glsl--type-name (type)
  "Return the GLSL name of TYPE for messages."
  (pcase type
    (`(array ,elt ,n) (format "%s[%d]" (nl-glsl--type-name elt) n))
    (`(struct ,name ,_ ,_) (format "struct %s" (or name "")))
    (_ (symbol-name type))))

(provide 'nl-glsl-types)
;;; nl-glsl-types.el ends here
