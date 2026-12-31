;;; nl-webgl.el --- the state machine and rasterizer of WebGL 1 -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; WebGL 1 on the CPU: functions named after the methods of
;; WebGLRenderingContext, taking the context first, drawing into the pixel
;; vector of an nl-canvas style picture.  Programs are Lisp functions, see
;; nl-webgl-program.el.  Requiring this file loads the whole package;
;; `nl-webgl-compile' byte compiles the inner loops.

;;; Code:

(require 'nl-webgl-const)
(require 'nl-webgl-core)
(require 'nl-webgl-buffer)
(require 'nl-webgl-program)
(require 'nl-webgl-texture)
(require 'nl-webgl-fbo)
(require 'nl-webgl-raster)
(require 'nl-webgl-draw)
(require 'nl-webgl-shader)
(require 'nl-webgl-ext)

(declare-function nl-webgl2--parameter "nl-webgl2" (gl pname))

(defun nl-webgl--stencil-value (gl index back)
  "Return slot INDEX of the front or BACK stencil state of GL."
  (aref (if back (nl-webgl--context-stencil-back gl) (nl-webgl--context-stencil-front gl))
        index))

(defun nl-webgl--bits (gl index)
  "Return the INDEXth of R G B A DEPTH STENCIL bits of the current target of GL."
  (let ((fb (nl-webgl--context-framebuffer gl)))
    (cond
     ((not fb)
      (let ((attributes (nl-webgl--context-attributes gl)))
        (cond ((< index 3) 8)
              ((= index 3) (if (plist-get attributes :alpha) 8 0))
              ((= index 4) (if (plist-get attributes :depth) 24 0))
              (t (if (plist-get attributes :stencil) 8 0)))))
     ((/= (nl-webgl--framebuffer-status fb) nl-webgl-FRAMEBUFFER_COMPLETE) 0)
     ((< index 4)
      (let* ((a (nl-webgl--framebuffer-color fb))
             (format (and a (aref (nl-webgl--image-of a) 2)))
             (kind (if (consp format) (cdr format) format)))
        (cond ((not a) 0)
              ((or (eql kind nl-webgl-RGBA4) (eql kind nl-webgl-UNSIGNED_SHORT_4_4_4_4)) 4)
              ((or (eql kind nl-webgl-RGB565) (eql kind nl-webgl-UNSIGNED_SHORT_5_6_5))
               (aref [5 6 5 0] index))
              ((or (eql kind nl-webgl-RGB5_A1) (eql kind nl-webgl-UNSIGNED_SHORT_5_5_5_1))
               (aref [5 5 5 1] index))
              ((and (= index 3) (eql (car format) nl-webgl-RGB)) 0)
              (t 8))))
     (t (let ((target (nl-webgl--target gl)))
          (if (= index 4)
              (if (aref target 5) (aref target 6) 0)
            (if (aref target 7) 8 0)))))))

(defun nl-webgl-get-parameter (gl pname)
  "Return the value of the state PNAME of the context GL.
Vectors are fresh copies; objects are returned as they are, or nil."
  (nl-webgl--check gl)
  (let ((unit (nl-webgl--context-active-unit gl))
        (blend (nl-webgl--context-blend-state gl))
        (more (and (nl-webgl--context-es3 gl) (nl-webgl2--parameter gl pname))))
    (cond
     (more (car more))
     ((memql pname (list nl-webgl-CULL_FACE nl-webgl-BLEND nl-webgl-DEPTH_TEST
                         nl-webgl-STENCIL_TEST nl-webgl-SCISSOR_TEST nl-webgl-DITHER
                         nl-webgl-POLYGON_OFFSET_FILL nl-webgl-SAMPLE_ALPHA_TO_COVERAGE
                         nl-webgl-SAMPLE_COVERAGE))
      (nl-webgl-is-enabled gl pname))
     ((eql pname nl-webgl-VENDOR) "nl")
     ((eql pname nl-webgl-RENDERER) "nl-webgl software rasterizer")
     ((eql pname nl-webgl-VERSION) "WebGL 1.0 (nl-webgl)")
     ((eql pname nl-webgl-SHADING_LANGUAGE_VERSION) "WebGL GLSL ES 1.0 (Lisp programs)")
     ((eql pname nl-webgl-MAX_TEXTURE_SIZE) nl-webgl-max-size)
     ((eql pname nl-webgl-MAX_CUBE_MAP_TEXTURE_SIZE) nl-webgl-max-size)
     ((eql pname nl-webgl-MAX_RENDERBUFFER_SIZE) nl-webgl-max-size)
     ((eql pname nl-webgl-MAX_VIEWPORT_DIMS) (vector nl-webgl-max-size nl-webgl-max-size))
     ((eql pname nl-webgl-MAX_VERTEX_ATTRIBS) nl-webgl-max-attribs)
     ((eql pname nl-webgl-MAX_VARYING_VECTORS) (/ nl-webgl--max-varyings 4))
     ((eql pname nl-webgl-MAX_VERTEX_UNIFORM_VECTORS) 256)
     ((eql pname nl-webgl-MAX_FRAGMENT_UNIFORM_VECTORS) 256)
     ((eql pname nl-webgl-MAX_TEXTURE_IMAGE_UNITS) nl-webgl-max-units)
     ((eql pname nl-webgl-MAX_VERTEX_TEXTURE_IMAGE_UNITS) nl-webgl-max-units)
     ((eql pname nl-webgl-MAX_COMBINED_TEXTURE_IMAGE_UNITS) nl-webgl-max-units)
     ((eql pname nl-webgl-ALIASED_POINT_SIZE_RANGE) (vector 1 1024))
     ((eql pname nl-webgl-ALIASED_LINE_WIDTH_RANGE) (vector 1 1))
     ((eql pname nl-webgl-SUBPIXEL_BITS) nl-webgl-subpixel-bits)
     ((and (eql pname nl-webgl-VERTEX_ARRAY_BINDING_OES)
           (member "OES_vertex_array_object" (nl-webgl--context-extensions gl)))
      (nl-webgl--context-vertex-array gl))
     ((eql pname nl-webgl-SAMPLES) (if (nl-webgl--multisample-p gl) 4 0))
     ((eql pname nl-webgl-SAMPLE_BUFFERS) (if (nl-webgl--multisample-p gl) 1 0))
     ((eql pname nl-webgl-COMPRESSED_TEXTURE_FORMATS) (vector))
     ((eql pname nl-webgl-IMPLEMENTATION_COLOR_READ_FORMAT) nl-webgl-RGBA)
     ((eql pname nl-webgl-IMPLEMENTATION_COLOR_READ_TYPE) nl-webgl-UNSIGNED_BYTE)
     ((eql pname nl-webgl-RED_BITS) (nl-webgl--bits gl 0))
     ((eql pname nl-webgl-GREEN_BITS) (nl-webgl--bits gl 1))
     ((eql pname nl-webgl-BLUE_BITS) (nl-webgl--bits gl 2))
     ((eql pname nl-webgl-ALPHA_BITS) (nl-webgl--bits gl 3))
     ((eql pname nl-webgl-DEPTH_BITS) (nl-webgl--bits gl 4))
     ((eql pname nl-webgl-STENCIL_BITS) (nl-webgl--bits gl 5))
     ((eql pname nl-webgl-VIEWPORT) (copy-sequence (nl-webgl--context-viewport gl)))
     ((eql pname nl-webgl-SCISSOR_BOX) (copy-sequence (nl-webgl--context-scissor gl)))
     ((eql pname nl-webgl-COLOR_CLEAR_VALUE)
      (copy-sequence (nl-webgl--context-clear-color gl)))
     ((eql pname nl-webgl-COLOR_WRITEMASK) (copy-sequence (nl-webgl--context-color-mask gl)))
     ((eql pname nl-webgl-DEPTH_CLEAR_VALUE) (nl-webgl--context-clear-depth gl))
     ((eql pname nl-webgl-STENCIL_CLEAR_VALUE) (nl-webgl--context-clear-stencil gl))
     ((eql pname nl-webgl-DEPTH_WRITEMASK) (nl-webgl--context-depth-mask gl))
     ((eql pname nl-webgl-DEPTH_FUNC) (nl-webgl--context-depth-func gl))
     ((eql pname nl-webgl-DEPTH_RANGE) (copy-sequence (nl-webgl--context-depth-range gl)))
     ((eql pname nl-webgl-STENCIL_FUNC) (nl-webgl--stencil-value gl 0 nil))
     ((eql pname nl-webgl-STENCIL_REF) (nl-webgl--stencil-value gl 1 nil))
     ((eql pname nl-webgl-STENCIL_VALUE_MASK) (nl-webgl--stencil-value gl 2 nil))
     ((eql pname nl-webgl-STENCIL_WRITEMASK) (nl-webgl--stencil-value gl 3 nil))
     ((eql pname nl-webgl-STENCIL_FAIL) (nl-webgl--stencil-value gl 4 nil))
     ((eql pname nl-webgl-STENCIL_PASS_DEPTH_FAIL) (nl-webgl--stencil-value gl 5 nil))
     ((eql pname nl-webgl-STENCIL_PASS_DEPTH_PASS) (nl-webgl--stencil-value gl 6 nil))
     ((eql pname nl-webgl-STENCIL_BACK_FUNC) (nl-webgl--stencil-value gl 0 t))
     ((eql pname nl-webgl-STENCIL_BACK_REF) (nl-webgl--stencil-value gl 1 t))
     ((eql pname nl-webgl-STENCIL_BACK_VALUE_MASK) (nl-webgl--stencil-value gl 2 t))
     ((eql pname nl-webgl-STENCIL_BACK_WRITEMASK) (nl-webgl--stencil-value gl 3 t))
     ((eql pname nl-webgl-STENCIL_BACK_FAIL) (nl-webgl--stencil-value gl 4 t))
     ((eql pname nl-webgl-STENCIL_BACK_PASS_DEPTH_FAIL) (nl-webgl--stencil-value gl 5 t))
     ((eql pname nl-webgl-STENCIL_BACK_PASS_DEPTH_PASS) (nl-webgl--stencil-value gl 6 t))
     ((or (eql pname nl-webgl-BLEND_EQUATION) (eql pname nl-webgl-BLEND_EQUATION_RGB))
      (aref blend 0))
     ((eql pname nl-webgl-BLEND_EQUATION_ALPHA) (aref blend 1))
     ((eql pname nl-webgl-BLEND_SRC_RGB) (aref blend 2))
     ((eql pname nl-webgl-BLEND_DST_RGB) (aref blend 3))
     ((eql pname nl-webgl-BLEND_SRC_ALPHA) (aref blend 4))
     ((eql pname nl-webgl-BLEND_DST_ALPHA) (aref blend 5))
     ((eql pname nl-webgl-BLEND_COLOR) (copy-sequence (nl-webgl--context-blend-color gl)))
     ((eql pname nl-webgl-POLYGON_OFFSET_FACTOR) (nl-webgl--context-poly-factor gl))
     ((eql pname nl-webgl-POLYGON_OFFSET_UNITS) (nl-webgl--context-poly-units gl))
     ((eql pname nl-webgl-CULL_FACE_MODE) (nl-webgl--context-cull-mode gl))
     ((eql pname nl-webgl-FRONT_FACE) (nl-webgl--context-front-face gl))
     ((eql pname nl-webgl-LINE_WIDTH) (nl-webgl--context-line-width gl))
     ((eql pname nl-webgl-GENERATE_MIPMAP_HINT) (nl-webgl--context-mipmap-hint gl))
     ((eql pname nl-webgl-SAMPLE_COVERAGE_VALUE) (nl-webgl--context-coverage-value gl))
     ((eql pname nl-webgl-SAMPLE_COVERAGE_INVERT) (nl-webgl--context-coverage-invert gl))
     ((eql pname nl-webgl-PACK_ALIGNMENT) (nl-webgl--context-pack-alignment gl))
     ((eql pname nl-webgl-UNPACK_ALIGNMENT) (nl-webgl--context-unpack-alignment gl))
     ((eql pname nl-webgl-UNPACK_FLIP_Y_WEBGL) (nl-webgl--context-flip-y gl))
     ((eql pname nl-webgl-UNPACK_PREMULTIPLY_ALPHA_WEBGL) (nl-webgl--context-premultiply gl))
     ((eql pname nl-webgl-UNPACK_COLORSPACE_CONVERSION_WEBGL) (nl-webgl--context-colorspace gl))
     ((eql pname nl-webgl-ACTIVE_TEXTURE) (+ nl-webgl-TEXTURE0 unit))
     ((eql pname nl-webgl-TEXTURE_BINDING_2D) (aref (nl-webgl--context-units2d gl) unit))
     ((eql pname nl-webgl-TEXTURE_BINDING_CUBE_MAP)
      (aref (nl-webgl--context-unitscube gl) unit))
     ((eql pname nl-webgl-ARRAY_BUFFER_BINDING) (nl-webgl--context-array-buffer gl))
     ((eql pname nl-webgl-ELEMENT_ARRAY_BUFFER_BINDING) (nl-webgl--context-element-buffer gl))
     ((eql pname nl-webgl-FRAMEBUFFER_BINDING) (nl-webgl--context-framebuffer gl))
     ((eql pname nl-webgl-RENDERBUFFER_BINDING) (nl-webgl--context-renderbuffer gl))
     ((eql pname nl-webgl-CURRENT_PROGRAM) (nl-webgl--context-program gl))
     (t (nl-webgl--error gl nl-webgl-INVALID_ENUM)))))

(defconst nl-webgl--hot-functions
  '(nl-webgl--span nl-webgl--fill nl-webgl--triangle nl-webgl--emit nl-webgl--draw-triangle
    nl-webgl--assemble nl-webgl--vertex nl-webgl--clip-polygon nl-webgl--between
    nl-webgl--cut nl-webgl--distance nl-webgl--finite-vertex-p nl-webgl--blend
    nl-webgl--factor nl-webgl--quantized nl-webgl--stencil-apply nl-webgl--sample nl-webgl--sample-level
    nl-webgl--sampler nl-webgl--describe nl-webgl--rho-lod nl-webgl--needs-lod
    nl-webgl--derivative nl-webgl-texture2d nl-webgl-texture2d-varying nl-webgl--line
    nl-webgl--point nl-webgl--flat nl-webgl--draw-line nl-webgl--draw-point
    nl-webgl-clear nl-webgl-present nl-webgl--unpack nl-webgl--unpack-image nl-webgl--halve
    nl-webgl--premultiply nl-webgl--expand nl-webgl-read-pixels nl-webgl--fetch-plan
    nl-webgl--float-bits nl-webgl--bits-float nl-webgl--encode nl-webgl--decode)
  "The functions `nl-webgl-compile' byte compiles.")

(defun nl-webgl-compile ()
  "Byte compile the inner loops when they were loaded as source.
Worth calling in a long running process: NeLisp runs compiled code much
faster, after a few seconds spent loading its compiler.  Shader functions
given to `nl-webgl-program' are not compiled; compile them yourself."
  (when (and (fboundp 'byte-compile) (require 'bytecomp nil t))
    (setq nl-webgl--compile-spans t)
    (dolist (f nl-webgl--hot-functions)
      (unless (or (not (fboundp f)) (compiled-function-p (symbol-function f)))
        (byte-compile f)))))

(provide 'nl-webgl)
;;; nl-webgl.el ends here
