;;; nl-webgl-backend.el --- what a back end is given -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; The resolved description of a draw call, of a clear and of their target for
;; a `nl-webgl--backend' (see nl-webgl-core.el and docs/webgl-gpu.md).  Only
;; called when a context has one.

;;; Code:

(require 'cl-lib)
(require 'nl-webgl-core)
(declare-function nl-webgl2--link-floats "nl-webgl2")
(declare-function nl-webgl2--state-read-framebuffer "nl-webgl2")
(require 'nl-webgl-texture)
(require 'nl-webgl-program)

(declare-function nl-webgl--image-of "nl-webgl-fbo")
(declare-function nl-webgl--target "nl-webgl-fbo")
(declare-function nl-webgl--bounds "nl-webgl-draw")

(cl-defstruct (nl-webgl--call (:constructor nl-webgl--call-make) (:copier nil))
  "One draw call with everything resolved."
  mode first count
  instances                             ; 1 when not instanced
  instanced                             ; non-nil for the instanced functions
  indices                               ; the index vector or nil
  max-index
  program                               ; `nl-webgl--program'
  ir                                    ; its `nl-glsl-program' or nil
  ;; List of [LOCATION BUFFER OFFSET STRIDE TYPE SIZE NORMALIZED DIVISOR
  ;; CONSTANT]; BUFFER is nil for a constant attribute, whose value is
  ;; CONSTANT.  OFFSET and STRIDE are in bytes.
  attributes
  uniforms                              ; floats, at the offsets of the IR
  ;; Vector by sampler index (the order of the sampler uniforms, arrays
  ;; element by element) of [UNIT TEXTURE CUBE]; TEXTURE is nil when the
  ;; unit has none or an incomplete one, which samples (0 0 0 1).
  textures
  state                                 ; see `nl-webgl--state'
  target)                               ; see `nl-webgl--describe-target'

(defun nl-webgl--target-objects (gl)
  "Return the objects the current target of GL is made of."
  (let ((fb (nl-webgl--context-framebuffer gl)))
    (if (not fb) (list 'drawing-buffer)
      (delq nil (mapcar (lambda (a) (and a (aref a 0)))
                        (list (nl-webgl--framebuffer-color fb)
                              (nl-webgl--framebuffer-depth fb)
                              (nl-webgl--framebuffer-stencil fb)
                              (nl-webgl--framebuffer-depth-stencil fb)))))))

(defun nl-webgl--sync-target (gl write)
  "Bring the current target of GL up to date; WRITE if it will change."
  ;; WebGL 2 may read from another framebuffer than it draws into: take
  ;; everything back then.
  (when (and (not write) (nl-webgl--context-es3 gl)
             (not (eq (nl-webgl2--state-read-framebuffer (nl-webgl--context-es3 gl))
                      (nl-webgl--context-framebuffer gl))))
    (nl-webgl--sync gl 'drawing-buffer t))
  (dolist (object (nl-webgl--target-objects gl))
    (nl-webgl--sync gl object write)))

(defun nl-webgl--sampled (gl program)
  "Return the [UNIT TEXTURE CUBE] that PROGRAM samples in GL, by sampler index."
  (let ((uniforms (nl-webgl--program-uniforms program))
        (values (nl-webgl--program-values program))
        (out nil))
    (dotimes (i (length uniforms))
      (let* ((u (aref uniforms i))
             (cube (= (aref u 1) nl-webgl-SAMPLER_CUBE)))
        (when (or cube (= (aref u 1) nl-webgl-SAMPLER_2D)
                  (= (aref u 1) #x8B62))        ; sampler2DShadow
          (dotimes (k (aref u 2))
            (let* ((unit (aref values (+ (aref u 4) k)))
                   (texture (and (< -1 unit nl-webgl-max-units)
                                 (aref (if cube (nl-webgl--context-unitscube gl)
                                         (nl-webgl--context-units2d gl))
                                       unit))))
              (push (vector unit
                            (and texture (vectorp (nl-webgl--describe texture)) texture)
                            cube)
                    out))))))
    (vconcat (nreverse out))))

(defun nl-webgl--describe-target (gl target)
  "Return the plist describing TARGET, the render target vector of GL."
  (let* ((fb (nl-webgl--context-framebuffer gl))
         (color (and fb (nl-webgl--framebuffer-color fb)))
         (format (and color (aref (nl-webgl--image-of color) 2)))
         (alpha (aref target 9)))
    (list :objects (nl-webgl--target-objects gl)
          :width (aref target 3)
          :height (aref target 4)
          :format (cond ((not (aref target 0)) nil)
                        ((eq (aref target 8) 'float) 'float)
                        ((eql format nl-webgl-RGBA4) 'rgba4)
                        ((eql format nl-webgl-RGB565) 'rgb565)
                        ((eql format nl-webgl-RGB5_A1) 'rgb5-a1)
                        ((and (consp format)
                              (eql (cdr format) nl-webgl-UNSIGNED_SHORT_4_4_4_4))
                         'rgba4)
                        ((and (consp format)
                              (eql (cdr format) nl-webgl-UNSIGNED_SHORT_5_6_5))
                         'rgb565)
                        ((and (consp format)
                              (eql (cdr format) nl-webgl-UNSIGNED_SHORT_5_5_5_1))
                         'rgb5-a1)
                        (alpha 'rgba8)
                        (t 'rgb8))
          :depth-bits (and (aref target 5) (aref target 6))
          :stencil-bits (and (aref target 7) 8)
          :samples (if (nl-webgl--multisample-p gl) 4 1))))

(defun nl-webgl--state (gl)
  "Return the plist of the fixed function state of GL."
  (list
   :viewport (copy-sequence (nl-webgl--context-viewport gl))
   :scissor (and (nl-webgl--context-scissor-test gl)
                 (copy-sequence (nl-webgl--context-scissor gl)))
   :depth (and (nl-webgl--context-depth-test gl)
               (list (nl-webgl--context-depth-func gl)
                     (and (nl-webgl--context-depth-mask gl) t)
                     (copy-sequence (nl-webgl--context-depth-range gl))))
   :stencil (and (nl-webgl--context-stencil-test gl)
                 (list (copy-sequence (nl-webgl--context-stencil-front gl))
                       (copy-sequence (nl-webgl--context-stencil-back gl))))
   :blend (and (nl-webgl--context-blend gl)
               (list (copy-sequence (nl-webgl--context-blend-state gl))
                     (copy-sequence (nl-webgl--context-blend-color gl))))
   :color-mask (copy-sequence (nl-webgl--context-color-mask gl))
   :cull (and (nl-webgl--context-cull gl) (nl-webgl--context-cull-mode gl))
   :front-face (nl-webgl--context-front-face gl)
   :polygon-offset (and (nl-webgl--context-offset-fill gl)
                        (cons (nl-webgl--context-poly-factor gl)
                              (nl-webgl--context-poly-units gl)))
   :line-width (nl-webgl--context-line-width gl)
   :sample-coverage (and (nl-webgl--context-sample-cov gl)
                         (cons (nl-webgl--context-coverage-value gl)
                               (nl-webgl--context-coverage-invert gl)))
   :alpha-to-coverage (and (nl-webgl--context-a2c gl) t)
   :dither (and (nl-webgl--context-dither gl) t)))

(defun nl-webgl--attributes (gl program)
  "Return the resolved attributes that PROGRAM reads from GL."
  (let ((out nil))
    (dotimes (i (length (nl-webgl--program-attributes program)))
      (let ((decl (aref (nl-webgl--program-attributes program) i)))
        (dotimes (column (aref decl 2))
          (let* ((location (+ (aref decl 5) column))
                 (a (aref (nl-webgl--context-attribs gl) location))
                 (on (nl-webgl--attrib-enabled a))
                 (type (nl-webgl--attrib-type a))
                 (size (nl-webgl--attrib-size a))
                 (stride (nl-webgl--attrib-stride a)))
            (push (if on
                      (vector location (nl-webgl--attrib-buffer a) (nl-webgl--attrib-offset a)
                              (if (= stride 0) (* size (nl-webgl--type-size type)) stride)
                              type size (and (nl-webgl--attrib-normalized a) t)
                              (nl-webgl--attrib-divisor a) nil)
                    (vector location nil 0 0 nl-webgl-FLOAT 4 nil 0
                            (copy-sequence (nl-webgl--attrib-current a))))
                  out)))))
    (nreverse out)))

(defun nl-webgl--backend-values (program)
  "Return the uniform floats of PROGRAM in the layout of its IR."
  (let ((values (nl-webgl--program-values program))
        (data (nl-webgl--program-es3 program)))
    (if (not data) values
      ;; A 3.00 program has the uniform blocks and unsigned types in a vector
      ;; of its own, which `prepare' fills.
      (when (nl-webgl--program-prepare program)
        (funcall (nl-webgl--program-prepare program) values))
      (nl-webgl2--link-floats data))))

(defun nl-webgl--backend-draws (gl program mode indices first count max-index instances)
  "Offer the checked draw call to the back end of GL; non-nil if it drew.
When it did not, bring up to date what the CPU is about to use."
  (let ((draw (nl-webgl--backend-draw (nl-webgl--context-backend gl))))
    (or (and draw
             (funcall
              draw gl
              (nl-webgl--call-make
               :mode mode :first first :count count
               :instances (or instances 1) :instanced (and instances t)
               :indices indices :max-index max-index
               :program program :ir (nl-webgl--program-ir program)
               :attributes (nl-webgl--attributes gl program)
               :uniforms (let ((v (vconcat (nl-webgl--backend-values program))))
                           (dotimes (i (length v)) (aset v i (float (aref v i))))
                           v)
               :textures (nl-webgl--sampled gl program)
               :state (nl-webgl--state gl)
               :target (nl-webgl--describe-target
                        gl (let ((nl-webgl--sample (and (nl-webgl--multisample-p gl) 0)))
                             (nl-webgl--target gl))))))
        (progn
          (mapc (lambda (s) (when (aref s 1) (nl-webgl--sync gl (aref s 1) nil)))
                (nl-webgl--sampled gl program))
          (nl-webgl--sync-target gl t)
          nil))))

(defun nl-webgl--backend-clears (gl mask)
  "Offer a valid clear of MASK to the back end of GL; non-nil if it did it.
The target plist also holds :bounds, the (X0 Y0 X1 Y1) to clear.  MASK has
only the bits of buffers that are there and may be written."
  (let ((clear (nl-webgl--backend-clear (nl-webgl--context-backend gl)))
        (bits (nl-webgl--int mask)))
    (when (and clear (= 0 (logand bits (lognot (logior nl-webgl-COLOR_BUFFER_BIT
                                                       nl-webgl-DEPTH_BUFFER_BIT
                                                       nl-webgl-STENCIL_BUFFER_BIT)))))
      (let ((target (let ((nl-webgl--sample (and (nl-webgl--multisample-p gl) 0)))
                      (nl-webgl--target gl))))
        (when target
          (unless (aref target 0)
            (setq bits (logand bits (lognot nl-webgl-COLOR_BUFFER_BIT))))
          (unless (and (aref target 5) (nl-webgl--context-depth-mask gl))
            (setq bits (logand bits (lognot nl-webgl-DEPTH_BUFFER_BIT))))
          (unless (aref target 7)
            (setq bits (logand bits (lognot nl-webgl-STENCIL_BUFFER_BIT))))
          (funcall clear gl
                   (append (list :bounds (nl-webgl--bounds gl target)
                                 :color-mask (copy-sequence (nl-webgl--context-color-mask gl))
                                 :stencil-mask
                                 (aref (nl-webgl--context-stencil-front gl) 3))
                           (nl-webgl--describe-target gl target))
                   bits
                   (copy-sequence (nl-webgl--context-clear-color gl))
                   (nl-webgl--context-clear-depth gl)
                   (nl-webgl--context-clear-stencil gl)))))))

(provide 'nl-webgl-backend)
;;; nl-webgl-backend.el ends here
