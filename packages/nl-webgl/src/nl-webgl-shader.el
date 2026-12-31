;;; nl-webgl-shader.el --- shader objects and programs from GLSL -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; The WebGL calls that make a program from GLSL source.  Nothing here needs
;; the compiler: nl-webgl-glsl.el, which needs nl-glsl, is loaded when the
;; first shader is compiled.

;;; Code:

(require 'nl-webgl-core)
(require 'nl-webgl-program)

(declare-function nl-webgl--glsl-compile "nl-webgl-glsl" (source stage))
(declare-function nl-webgl--glsl-link "nl-webgl-glsl" (program vertex fragment))
(declare-function nl-webgl2--link "nl-webgl2" (program vertex fragment))
(defvar nl-webgl--glsl-es3)

(defconst nl-webgl--max-source (ash 1 18) "Largest shader source in characters.")

(cl-defstruct (nl-webgl--shader (:constructor nl-webgl--shader-make) (:copier nil))
  "A shader object.  OBJECT is what the compiler made, or nil."
  owner deleted type (source "") object (log ""))

(defun nl-webgl-create-shader (gl type)
  "Return a new shader of TYPE, VERTEX_SHADER or FRAGMENT_SHADER, of GL."
  (nl-webgl--check gl)
  (if (not (memql type (list nl-webgl-VERTEX_SHADER nl-webgl-FRAGMENT_SHADER)))
      (nl-webgl--error gl nl-webgl-INVALID_ENUM)
    (nl-webgl--shader-make :owner gl :type type)))

(defun nl-webgl-shader-source (gl shader source)
  "Set the GLSL SOURCE of SHADER."
  (nl-webgl--check gl)
  (when (nl-webgl--owned gl shader #'nl-webgl--shader-p)
    (unless (and (stringp source) (<= (length source) nl-webgl--max-source))
      (nl-webgl--fail "shader source must be a string of bounded length"))
    (setf (nl-webgl--shader-source shader) (copy-sequence source))
    nil))

(defun nl-webgl-compile-shader (gl shader)
  "Compile the source of SHADER."
  (nl-webgl--check gl)
  (when (nl-webgl--owned gl shader #'nl-webgl--shader-p)
    (require 'nl-webgl-glsl)
    (let ((result (let ((nl-webgl--glsl-es3 (nl-webgl--context-es3 gl)))
                    (nl-webgl--glsl-compile
                     (nl-webgl--shader-source shader)
                     (if (= (nl-webgl--shader-type shader) nl-webgl-VERTEX_SHADER)
                         'vertex 'fragment)))))
      (setf (nl-webgl--shader-object shader) (car result)
            (nl-webgl--shader-log shader) (cdr result))
      nil)))

(defun nl-webgl-get-shader-parameter (gl shader pname)
  "Return the property PNAME of SHADER."
  (nl-webgl--check gl)
  (when (nl-webgl--owned gl shader #'nl-webgl--shader-p)
    (cond ((eql pname nl-webgl-COMPILE_STATUS) (and (nl-webgl--shader-object shader) t))
          ((eql pname nl-webgl-SHADER_TYPE) (nl-webgl--shader-type shader))
          ((eql pname nl-webgl-DELETE_STATUS) (and (nl-webgl--shader-deleted shader) t))
          (t (nl-webgl--error gl nl-webgl-INVALID_ENUM)))))

(defun nl-webgl-get-shader-info-log (gl shader)
  "Return the messages of the last compilation of SHADER."
  (nl-webgl--check gl)
  (when (nl-webgl--owned gl shader #'nl-webgl--shader-p)
    (nl-webgl--shader-log shader)))

(defun nl-webgl-get-shader-source (gl shader)
  "Return the source of SHADER."
  (nl-webgl--check gl)
  (when (nl-webgl--owned gl shader #'nl-webgl--shader-p)
    (nl-webgl--shader-source shader)))

(defun nl-webgl-delete-shader (gl shader)
  "Delete SHADER.  Programs it is attached to keep it."
  (nl-webgl--check gl)
  (when (and (nl-webgl--shader-p shader) (eq (nl-webgl--shader-owner shader) gl))
    (setf (nl-webgl--shader-deleted shader) t))
  nil)

(defun nl-webgl-is-shader (gl shader)
  "Non-nil when SHADER is a shader of GL that is not deleted."
  (nl-webgl--check gl)
  (and (nl-webgl--shader-p shader) (eq (nl-webgl--shader-owner shader) gl)
       (not (nl-webgl--shader-deleted shader))))

(defun nl-webgl-get-shader-precision-format (gl shadertype precisiontype)
  "Return (:range-min N :range-max N :precision N) of PRECISIONTYPE."
  (nl-webgl--check gl)
  (cond ((not (memql shadertype (list nl-webgl-VERTEX_SHADER nl-webgl-FRAGMENT_SHADER)))
         (nl-webgl--error gl nl-webgl-INVALID_ENUM))
        ((memql precisiontype (list nl-webgl-LOW_FLOAT nl-webgl-MEDIUM_FLOAT
                                    nl-webgl-HIGH_FLOAT))
         (list :range-min 127 :range-max 127 :precision 23))
        ((memql precisiontype (list nl-webgl-LOW_INT nl-webgl-MEDIUM_INT nl-webgl-HIGH_INT))
         (list :range-min 31 :range-max 30 :precision 0))
        (t (nl-webgl--error gl nl-webgl-INVALID_ENUM))))

(defun nl-webgl-create-program (gl)
  "Return a new program of GL, to be linked from two attached shaders."
  (nl-webgl--check gl)
  (nl-webgl--program-make :owner gl :linked nil :attributes [] :uniforms []
                          :values (make-vector 0 0) :nvaryings 0 :shaders nil :log ""))

(defun nl-webgl-attach-shader (gl program shader)
  "Attach SHADER to PROGRAM."
  (nl-webgl--check gl)
  (when (and (nl-webgl--owned gl program #'nl-webgl--program-p)
             (nl-webgl--owned gl shader #'nl-webgl--shader-p))
    (let ((type (nl-webgl--shader-type shader)))
      (if (cl-some (lambda (s) (= (nl-webgl--shader-type s) type))
                   (nl-webgl--program-shaders program))
          (nl-webgl--error gl nl-webgl-INVALID_OPERATION)
        (setf (nl-webgl--program-shaders program)
              (append (nl-webgl--program-shaders program) (list shader)))
        nil))))

(defun nl-webgl-detach-shader (gl program shader)
  "Detach SHADER from PROGRAM."
  (nl-webgl--check gl)
  (when (and (nl-webgl--owned gl program #'nl-webgl--program-p)
             (nl-webgl--owned gl shader #'nl-webgl--shader-p))
    (if (not (memq shader (nl-webgl--program-shaders program)))
        (nl-webgl--error gl nl-webgl-INVALID_OPERATION)
      (setf (nl-webgl--program-shaders program)
            (delq shader (copy-sequence (nl-webgl--program-shaders program))))
      nil)))

(defun nl-webgl-get-attached-shaders (gl program)
  "Return the list of the shaders attached to PROGRAM."
  (nl-webgl--check gl)
  (when (nl-webgl--owned gl program #'nl-webgl--program-p)
    (copy-sequence (nl-webgl--program-shaders program))))

(defun nl-webgl-get-program-info-log (gl program)
  "Return the messages of the last link of PROGRAM."
  (nl-webgl--check gl)
  (when (nl-webgl--owned gl program #'nl-webgl--program-p)
    (or (nl-webgl--program-log program) "")))

(defun nl-webgl--link-shaders (program)
  "Link PROGRAM from its attached shaders."
  (let ((vertex nil) (fragment nil))
    (dolist (s (nl-webgl--program-shaders program))
      (if (= (nl-webgl--shader-type s) nl-webgl-VERTEX_SHADER)
          (setq vertex (nl-webgl--shader-object s))
        (setq fragment (nl-webgl--shader-object s))))
    (if (not (and vertex fragment))
        (progn (setf (nl-webgl--program-linked program) nil)
               (setf (nl-webgl--program-log program)
                     "ERROR: link: a compiled vertex and a compiled fragment shader are needed\n"))
      (if (nl-webgl--context-es3 (nl-webgl--program-owner program))
          (nl-webgl2--link program vertex fragment)
        (nl-webgl--glsl-link program vertex fragment)))
    (setf (nl-webgl--program-generation program)
          (1+ (nl-webgl--program-generation program)))))

(provide 'nl-webgl-shader)
;;; nl-webgl-shader.el ends here
