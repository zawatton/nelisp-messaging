;;; nl-glsl.el --- GLSL ES compiler and CPU back end -*- lexical-binding: t; -*-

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

;; Compiles the shaders of WebGL 1 programs (GLSL ES 1.00, and part of
;; 3.00) into Lisp functions.  See README.org.

;;; Code:

(require 'nl-glsl-types)
(require 'nl-glsl-pp)
(require 'nl-glsl-parse)
(require 'nl-glsl-check)
(require 'nl-glsl-lisp)
(require 'nl-glsl-link)

(defmacro nl-glsl--guarded (&rest body)
  "Run BODY, turning every error into `nl-glsl-error'."
  `(let ((max-lisp-eval-depth (max max-lisp-eval-depth 20000)))
     (condition-case err
         (progn ,@body)
       (nl-glsl-error (signal 'nl-glsl-error (cdr err)))
       (error (signal 'nl-glsl-error
                      (list (format "ERROR: 0:0: internal error: %S\n" err)))))))

(defun nl-glsl-compile (source stage)
  "Compile the GLSL ES string SOURCE for STAGE, `vertex' or `fragment'.
Return a shader object.  Signal `nl-glsl-error', whose data is a log
in the form \"ERROR: 0:LINE: ...\", if the shader is not accepted."
  (unless (memq stage '(vertex fragment))
    (nl-glsl--fail 0 "'' : unknown shader stage"))
  (nl-glsl--guarded
   (pcase-let ((`(,version ,tokens ,extensions) (nl-glsl--preprocess source stage)))
     (nl-glsl--check (nl-glsl--parse tokens (>= version 300))
                     stage version extensions))))

(defun nl-glsl-link (vertex fragment &optional bindings capture)
  "Link the shader objects VERTEX and FRAGMENT into a program.
BINDINGS is an alist of attribute name to location.  CAPTURE is a list of
names of vertex outputs to pass on even when the fragment shader does not
read them.  Signal `nl-glsl-error' if they do not link."
  (nl-glsl--guarded (nl-glsl--link vertex fragment bindings capture)))

(defun nl-glsl-function (program stage &rest options)
  "Return the Lisp function that runs STAGE of PROGRAM.

The function is called with (INPUT UNIFORMS VARYINGS OUTPUT), float
vectors laid out as README.org describes, and returns nil if the
fragment was discarded, else t.  It is not reentrant.

OPTIONS is a plist:
  :sampler FN       (FN UNIT S T LOD OUT) fills the 4-vector OUT
  :cube-sampler FN  (FN UNIT X Y Z LOD OUT) likewise for cube maps
  :derivative FN    (FN SITE AXIS VALUE) returns dFdx (AXIS 0) or dFdy (1)
  :loop-limit N     loop iterations of one invocation, default 65536
  :texture FN       (FN FUNCTION SAMPLER UNIT X Y Z W LOD OUT) for the
                    other samplers and texture functions of 3.00: FUNCTION is
                    `texture' (LOD is a bias), `lod', `fetch', `size' or `grad'
                    (the gradients are in OUT[0..2] and OUT[3..5] on entry);
                    a shadow sampler takes its reference in Z (2D) or W and
                    fills OUT[0]

The outputs of a 3.00 fragment shader go to OUTPUT at 4 times their
location; gl_FragDepth, when the shader writes it, to OUTPUT[16]."
  (nl-glsl--guarded
   (let ((shader (pcase stage
                   ('vertex (nl-glsl-program-vertex program))
                   ('fragment (nl-glsl-program-fragment program))
                   (_ (nl-glsl--fail 0 "'' : unknown shader stage"))))
         (limit (or (plist-get options :loop-limit) 65536)))
     (unless (and (integerp limit) (> limit 0))
       (nl-glsl--fail 0 "'' : bad loop limit"))
     (nl-glsl--generate
      shader (nl-glsl-program-plan program)
      (list (or (plist-get options :sampler)
                (lambda (_unit _s _t _lod out) (fillarray out 0.0) (aset out 3 1.0)))
            (or (plist-get options :cube-sampler)
                (lambda (_unit _x _y _z _lod out) (fillarray out 0.0) (aset out 3 1.0)))
            (or (plist-get options :derivative)
                (lambda (_site _axis _value) 0.0))
            (or (plist-get options :texture)
                (lambda (_function _sampler _unit _x _y _z _w _lod out)
                  (fillarray out 0))))
      limit))))

(provide 'nl-glsl)
;;; nl-glsl.el ends here
