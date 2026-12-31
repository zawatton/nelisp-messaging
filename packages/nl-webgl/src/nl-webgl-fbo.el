;;; nl-webgl-fbo.el --- framebuffers, clear and reading back -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; Renderbuffers, framebuffer objects with their completeness rules, the
;; render target of a call, `clear', `read-pixels' and the copies into
;; textures.
;;
;; A target is [COLOR C0 CSTRIDE WIDTH HEIGHT DEPTH DEPTH-BITS STENCIL QUANT
;; ALPHA].  GL row y of the colour vector starts at C0 + y * CSTRIDE; depth
;; and stencil rows start at y * WIDTH.

;;; Code:

(require 'nl-webgl-core)
(require 'nl-webgl-buffer)
(require 'nl-webgl-texture)
(require 'nl-webgl-backend)

(declare-function nl-webgl2--bind-framebuffer "nl-webgl2-fbo")
(declare-function nl-webgl2--renderbuffer-storage "nl-webgl2-fbo")
(declare-function nl-webgl2--renderbuffer-parameter "nl-webgl2-fbo")
(declare-function nl-webgl2--framebuffer-texture-2d "nl-webgl2-fbo")
(declare-function nl-webgl2--framebuffer-renderbuffer "nl-webgl2-fbo")
(declare-function nl-webgl2--detach "nl-webgl2-fbo")
(declare-function nl-webgl2-get-framebuffer-attachment-parameter "nl-webgl2-fbo")
(declare-function nl-webgl2-check-framebuffer-status "nl-webgl2-fbo")
(declare-function nl-webgl2--draw-target "nl-webgl2-fbo")
(declare-function nl-webgl2--read-target "nl-webgl2-fbo")
(declare-function nl-webgl2--clear "nl-webgl2-fbo")
(declare-function nl-webgl2--forget-framebuffer "nl-webgl2-fbo")

(defun nl-webgl--quant-table (max)
  "Return the table rounding 0..255 to multiples of 1/MAX."
  (let ((v (make-vector 256 0)))
    (dotimes (i 256)
      (aset v i (nl-webgl--quantize-channel i max)))
    v))

(defun nl-webgl--quant (format)
  "Return [R G B A RMAX GMAX BMAX AMAX] for the colour FORMAT, nil for 8 bits.
R G B A are tables rounding a byte to the precision of the channel, the MAX
the largest level of each (0 for a missing channel)."
  (let ((max (cond ((or (eql format nl-webgl-RGBA4)
                        (eql format nl-webgl-UNSIGNED_SHORT_4_4_4_4))
                    [15 15 15 15])
                   ((or (eql format nl-webgl-RGB565)
                        (eql format nl-webgl-UNSIGNED_SHORT_5_6_5))
                    [31 63 31 0])
                   ((or (eql format nl-webgl-RGB5_A1)
                        (eql format nl-webgl-UNSIGNED_SHORT_5_5_5_1))
                    [31 31 31 1]))))
    (when max
      (let ((v (make-vector 8 nil)))
        (dotimes (i 4)
          (let ((m (aref max i)))
            (aset v i (if (= m 0) (make-vector 256 255) (nl-webgl--quant-table m)))
            (aset v (+ i 4) m)))
        v))))


;;;; Objects.

(defun nl-webgl-create-renderbuffer (gl)
  "Return a new renderbuffer."
  (nl-webgl--check gl)
  (nl-webgl--renderbuffer-make :owner gl))

(defun nl-webgl-create-framebuffer (gl)
  "Return a new framebuffer."
  (nl-webgl--check gl)
  (nl-webgl--framebuffer-make :owner gl))

(defun nl-webgl-is-renderbuffer (gl renderbuffer)
  "Non-nil when RENDERBUFFER is a bound, undeleted renderbuffer of GL."
  (nl-webgl--check gl)
  (and (nl-webgl--renderbuffer-p renderbuffer)
       (eq (nl-webgl--renderbuffer-owner renderbuffer) gl)
       (not (nl-webgl--renderbuffer-deleted renderbuffer))
       (nl-webgl--renderbuffer-bound renderbuffer)))

(defun nl-webgl-is-framebuffer (gl framebuffer)
  "Non-nil when FRAMEBUFFER is a bound, undeleted framebuffer of GL."
  (nl-webgl--check gl)
  (and (nl-webgl--framebuffer-p framebuffer)
       (eq (nl-webgl--framebuffer-owner framebuffer) gl)
       (not (nl-webgl--framebuffer-deleted framebuffer))
       (nl-webgl--framebuffer-bound framebuffer)))

(defun nl-webgl-bind-renderbuffer (gl target renderbuffer)
  "Bind RENDERBUFFER, or nil, to TARGET (RENDERBUFFER)."
  (nl-webgl--check gl)
  (cond ((not (eql target nl-webgl-RENDERBUFFER)) (nl-webgl--error gl nl-webgl-INVALID_ENUM))
        ((and renderbuffer (not (nl-webgl--owned gl renderbuffer #'nl-webgl--renderbuffer-p)))
         nil)
        (t (when renderbuffer (setf (nl-webgl--renderbuffer-bound renderbuffer) t))
           (setf (nl-webgl--context-renderbuffer gl) renderbuffer)
           nil)))

(defun nl-webgl-bind-framebuffer (gl target framebuffer)
  "Draw into FRAMEBUFFER, or into the drawing buffer when nil."
  (nl-webgl--check gl)
  (if (nl-webgl--context-es3 gl)
      (nl-webgl2--bind-framebuffer gl target framebuffer)
      (cond ((not (eql target nl-webgl-FRAMEBUFFER)) (nl-webgl--error gl nl-webgl-INVALID_ENUM))
            ((and framebuffer (not (nl-webgl--owned gl framebuffer #'nl-webgl--framebuffer-p)))
             nil)
            (t (when framebuffer (setf (nl-webgl--framebuffer-bound framebuffer) t))
               (setf (nl-webgl--context-framebuffer gl) framebuffer)
               nil))))

(defun nl-webgl-renderbuffer-storage (gl target format width height)
  "Allocate WIDTH by HEIGHT of FORMAT for the bound renderbuffer."
  (nl-webgl--check gl)
  (if (nl-webgl--context-es3 gl)
      (nl-webgl2--renderbuffer-storage gl target 0 format width height)
      (setq width (nl-webgl--int width) height (nl-webgl--int height))
      (let ((rb (nl-webgl--context-renderbuffer gl)))
        (cond
         ((not (eql target nl-webgl-RENDERBUFFER)) (nl-webgl--error gl nl-webgl-INVALID_ENUM))
         ((not (memql format (list nl-webgl-RGBA4 nl-webgl-RGB565 nl-webgl-RGB5_A1
                                   nl-webgl-DEPTH_COMPONENT16 nl-webgl-STENCIL_INDEX8
                                   nl-webgl-DEPTH_STENCIL)))
          (nl-webgl--error gl nl-webgl-INVALID_ENUM))
         ((or (< width 0) (< height 0) (> width nl-webgl-max-size) (> height nl-webgl-max-size))
          (nl-webgl--error gl nl-webgl-INVALID_VALUE))
         ((not rb) (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
         (t (let ((n (* width height)))
              (setf (nl-webgl--renderbuffer-format rb) format
                    (nl-webgl--renderbuffer-width rb) width
                    (nl-webgl--renderbuffer-height rb) height
                    (nl-webgl--renderbuffer-color rb)
                    (and (memql format (list nl-webgl-RGBA4 nl-webgl-RGB565 nl-webgl-RGB5_A1))
                         (make-vector n (if (= format nl-webgl-RGB565) 255 0)))
                    (nl-webgl--renderbuffer-depth rb)
                    (and (memql format (list nl-webgl-DEPTH_COMPONENT16 nl-webgl-DEPTH_STENCIL))
                         (make-vector n (if (= format nl-webgl-DEPTH_STENCIL) #xffffff #xffff)))
                    (nl-webgl--renderbuffer-stencil rb)
                    (and (memql format (list nl-webgl-STENCIL_INDEX8 nl-webgl-DEPTH_STENCIL))
                         (make-vector n 0))))
            (nl-webgl--discard gl rb)
            nil)))))

(defun nl-webgl-get-renderbuffer-parameter (gl target pname)
  "Return the parameter PNAME of the bound renderbuffer."
  (nl-webgl--check gl)
  (let ((rb (nl-webgl--context-renderbuffer gl)))
    (cond
     ((not (eql target nl-webgl-RENDERBUFFER)) (nl-webgl--error gl nl-webgl-INVALID_ENUM))
     ((not rb) (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
     ((nl-webgl--context-es3 gl) (nl-webgl2--renderbuffer-parameter gl rb pname))
     (t (let* ((f (nl-webgl--renderbuffer-format rb))
               (bits (cond ((= f nl-webgl-RGBA4) [4 4 4 4 0 0])
                           ((= f nl-webgl-RGB565) [5 6 5 0 0 0])
                           ((= f nl-webgl-RGB5_A1) [5 5 5 1 0 0])
                           ((= f nl-webgl-DEPTH_COMPONENT16) [0 0 0 0 16 0])
                           ((= f nl-webgl-STENCIL_INDEX8) [0 0 0 0 0 8])
                           (t [0 0 0 0 24 8]))))
          (cond ((eql pname nl-webgl-RENDERBUFFER_WIDTH) (nl-webgl--renderbuffer-width rb))
                ((eql pname nl-webgl-RENDERBUFFER_HEIGHT) (nl-webgl--renderbuffer-height rb))
                ((eql pname nl-webgl-RENDERBUFFER_INTERNAL_FORMAT) f)
                ((eql pname nl-webgl-RENDERBUFFER_RED_SIZE) (aref bits 0))
                ((eql pname nl-webgl-RENDERBUFFER_GREEN_SIZE) (aref bits 1))
                ((eql pname nl-webgl-RENDERBUFFER_BLUE_SIZE) (aref bits 2))
                ((eql pname nl-webgl-RENDERBUFFER_ALPHA_SIZE) (aref bits 3))
                ((eql pname nl-webgl-RENDERBUFFER_DEPTH_SIZE) (aref bits 4))
                ((eql pname nl-webgl-RENDERBUFFER_STENCIL_SIZE) (aref bits 5))
                (t (nl-webgl--error gl nl-webgl-INVALID_ENUM))))))))

(defun nl-webgl--attach (gl fb attachment value)
  "Store VALUE as ATTACHMENT of FB, recording INVALID_ENUM in GL."
  (cond ((eql attachment nl-webgl-COLOR_ATTACHMENT0)
         (setf (nl-webgl--framebuffer-color fb) value))
        ((eql attachment nl-webgl-DEPTH_ATTACHMENT)
         (setf (nl-webgl--framebuffer-depth fb) value))
        ((eql attachment nl-webgl-STENCIL_ATTACHMENT)
         (setf (nl-webgl--framebuffer-stencil fb) value))
        ((eql attachment nl-webgl-DEPTH_STENCIL_ATTACHMENT)
         (setf (nl-webgl--framebuffer-depth-stencil fb) value))
        (t (nl-webgl--error gl nl-webgl-INVALID_ENUM)))
  nil)

(defun nl-webgl-framebuffer-texture-2d (gl target attachment textarget texture level)
  "Attach LEVEL (0) of the TEXTARGET image of TEXTURE to the bound framebuffer."
  (nl-webgl--check gl)
  (if (nl-webgl--context-es3 gl)
      (nl-webgl2--framebuffer-texture-2d gl target attachment textarget texture level)
      (let ((fb (nl-webgl--context-framebuffer gl))
            (cube (and (integerp textarget)
                       (<= nl-webgl-TEXTURE_CUBE_MAP_POSITIVE_X textarget
                           nl-webgl-TEXTURE_CUBE_MAP_NEGATIVE_Z))))
        (cond
         ((not (eql target nl-webgl-FRAMEBUFFER)) (nl-webgl--error gl nl-webgl-INVALID_ENUM))
         ((not fb) (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
         ((not texture) (nl-webgl--attach gl fb attachment nil))
         ((not (nl-webgl--owned gl texture #'nl-webgl--texture-p)) nil)
         ((not (or (eql textarget nl-webgl-TEXTURE_2D) cube))
          (nl-webgl--error gl nl-webgl-INVALID_ENUM))
         ((not (eql level 0)) (nl-webgl--error gl nl-webgl-INVALID_VALUE))
         ((not (eql (nl-webgl--texture-target texture)
                    (if cube nl-webgl-TEXTURE_CUBE_MAP nl-webgl-TEXTURE_2D)))
          (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
         (t (nl-webgl--attach gl fb attachment (vector texture textarget level)))))))

(defun nl-webgl-framebuffer-renderbuffer (gl target attachment rbtarget renderbuffer)
  "Attach RENDERBUFFER, or nothing, to the bound framebuffer."
  (nl-webgl--check gl)
  (if (nl-webgl--context-es3 gl)
      (nl-webgl2--framebuffer-renderbuffer gl target attachment rbtarget renderbuffer)
      (let ((fb (nl-webgl--context-framebuffer gl)))
        (cond
         ((not (and (eql target nl-webgl-FRAMEBUFFER) (eql rbtarget nl-webgl-RENDERBUFFER)))
          (nl-webgl--error gl nl-webgl-INVALID_ENUM))
         ((not fb) (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
         ((not renderbuffer) (nl-webgl--attach gl fb attachment nil))
         ((not (nl-webgl--owned gl renderbuffer #'nl-webgl--renderbuffer-p)) nil)
         (t (nl-webgl--attach gl fb attachment (vector renderbuffer nil 0)))))))

(defun nl-webgl--detach (gl object)
  "Remove OBJECT from the bound framebuffer of GL."
  (when (nl-webgl--context-es3 gl) (nl-webgl2--detach gl object))
  (let ((fb (and (not (nl-webgl--context-es3 gl)) (nl-webgl--context-framebuffer gl))))
    (when fb
      (dolist (attachment (list nl-webgl-COLOR_ATTACHMENT0 nl-webgl-DEPTH_ATTACHMENT
                                nl-webgl-STENCIL_ATTACHMENT nl-webgl-DEPTH_STENCIL_ATTACHMENT))
        (let ((a (nl-webgl--attachment fb attachment)))
          (when (and a (eq (aref a 0) object))
            (nl-webgl--attach gl fb attachment nil)))))))

(defun nl-webgl--attachment (fb attachment)
  "Return what is attached to ATTACHMENT of FB."
  (cond ((eql attachment nl-webgl-COLOR_ATTACHMENT0) (nl-webgl--framebuffer-color fb))
        ((eql attachment nl-webgl-DEPTH_ATTACHMENT) (nl-webgl--framebuffer-depth fb))
        ((eql attachment nl-webgl-STENCIL_ATTACHMENT) (nl-webgl--framebuffer-stencil fb))
        (t (nl-webgl--framebuffer-depth-stencil fb))))

(defun nl-webgl-delete-renderbuffer (gl renderbuffer)
  "Delete RENDERBUFFER."
  (nl-webgl--check gl)
  (when (and renderbuffer (nl-webgl--renderbuffer-p renderbuffer)
             (eq (nl-webgl--renderbuffer-owner renderbuffer) gl))
    (nl-webgl--release gl renderbuffer)
    (setf (nl-webgl--renderbuffer-deleted renderbuffer) t)
    (when (eq (nl-webgl--context-renderbuffer gl) renderbuffer)
      (setf (nl-webgl--context-renderbuffer gl) nil))
    (nl-webgl--detach gl renderbuffer)
    nil))

(defun nl-webgl-delete-framebuffer (gl framebuffer)
  "Delete FRAMEBUFFER."
  (nl-webgl--check gl)
  (when (and framebuffer (nl-webgl--framebuffer-p framebuffer)
             (eq (nl-webgl--framebuffer-owner framebuffer) gl))
    (setf (nl-webgl--framebuffer-deleted framebuffer) t)
    (when (eq (nl-webgl--context-framebuffer gl) framebuffer)
      (setf (nl-webgl--context-framebuffer gl) nil))
    (when (nl-webgl--context-es3 gl) (nl-webgl2--forget-framebuffer gl framebuffer))
    nil))

(defun nl-webgl-get-framebuffer-attachment-parameter (gl target attachment pname)
  "Return the parameter PNAME of ATTACHMENT of the bound framebuffer."
  (nl-webgl--check gl)
  (if (nl-webgl--context-es3 gl)
      (nl-webgl2-get-framebuffer-attachment-parameter gl target attachment pname)
      (let ((fb (nl-webgl--context-framebuffer gl)))
        (cond
         ((or (not (eql target nl-webgl-FRAMEBUFFER))
              (not (memql attachment (list nl-webgl-COLOR_ATTACHMENT0 nl-webgl-DEPTH_ATTACHMENT
                                           nl-webgl-STENCIL_ATTACHMENT
                                           nl-webgl-DEPTH_STENCIL_ATTACHMENT))))
          (nl-webgl--error gl nl-webgl-INVALID_ENUM))
         ((not fb) (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
         (t (let* ((a (nl-webgl--attachment fb attachment))
                   (texture (and a (nl-webgl--texture-p (aref a 0)))))
              (cond ((eql pname nl-webgl-FRAMEBUFFER_ATTACHMENT_OBJECT_TYPE)
                     (cond ((not a) nl-webgl-NONE) (texture nl-webgl-TEXTURE)
                           (t nl-webgl-RENDERBUFFER)))
                    ((not a) (nl-webgl--error gl nl-webgl-INVALID_ENUM))
                    ((eql pname nl-webgl-FRAMEBUFFER_ATTACHMENT_OBJECT_NAME) (aref a 0))
                    ((and texture (eql pname nl-webgl-FRAMEBUFFER_ATTACHMENT_TEXTURE_LEVEL))
                     (aref a 2))
                    ((and texture
                          (eql pname nl-webgl-FRAMEBUFFER_ATTACHMENT_TEXTURE_CUBE_MAP_FACE))
                     (if (eql (aref a 1) nl-webgl-TEXTURE_2D) 0 (aref a 1)))
                    (t (nl-webgl--error gl nl-webgl-INVALID_ENUM)))))))))

;;;; Completeness and the render target.

(defun nl-webgl--image-of (a)
  "Return [WIDTH HEIGHT FORMAT PIXELS] of the attachment A, or nil."
  (let ((object (aref a 0)))
    (if (nl-webgl--renderbuffer-p object)
        (and (not (nl-webgl--renderbuffer-deleted object))
             (vector (nl-webgl--renderbuffer-width object)
                     (nl-webgl--renderbuffer-height object)
                     (nl-webgl--renderbuffer-format object)
                     (nl-webgl--renderbuffer-color object)))
      (let* ((face (if (eql (aref a 1) nl-webgl-TEXTURE_2D) 0
                     (- (aref a 1) nl-webgl-TEXTURE_CUBE_MAP_POSITIVE_X)))
             (level (and (not (nl-webgl--texture-deleted object))
                         (aref (aref (nl-webgl--texture-faces object) face) (aref a 2)))))
        (and level
             (vector (aref level 0) (aref level 1)
                     (cons (aref level 2) (aref level 3)) (aref level 4)))))))

(defun nl-webgl--depth-plane (a)
  "Return the vector of depths of the attachment A."
  (if (nl-webgl--renderbuffer-p (aref a 0))
      (nl-webgl--renderbuffer-depth (aref a 0))
    (aref (nl-webgl--image-of a) 3)))

(defun nl-webgl--stencil-plane (a)
  "Return the vector of stencil values of the depth and stencil attachment A."
  (let ((object (aref a 0)))
    (if (nl-webgl--renderbuffer-p object)
        (nl-webgl--renderbuffer-stencil object)
      (aref (aref (aref (nl-webgl--texture-faces object) 0) (aref a 2)) 5))))

(defun nl-webgl--framebuffer-status (fb)
  "Return the completeness status of the framebuffer FB."
  (let ((color (nl-webgl--framebuffer-color fb))
        (depth (nl-webgl--framebuffer-depth fb))
        (stencil (nl-webgl--framebuffer-stencil fb))
        (both (nl-webgl--framebuffer-depth-stencil fb))
        (size nil)
        (status nil))
    (dolist (slot (list (cons 'color color) (cons 'depth depth) (cons 'stencil stencil)
                        (cons 'both both)))
      (let ((a (cdr slot)))
        (when (and a (not status))
          (let* ((image (nl-webgl--image-of a))
                 (format (and image (aref image 2)))
                 (fits (and image (> (aref image 0) 0) (> (aref image 1) 0)
                            (cond
                             ((eq (car slot) 'color)
                              (if (consp format)
                                  ;; Of the float textures only RGBA can be
                                  ;; drawn to.
                                  (if (eql (cdr format) nl-webgl-FLOAT)
                                      (eql (car format) nl-webgl-RGBA)
                                    (memql (car format) (list nl-webgl-RGBA nl-webgl-RGB)))
                                (memql format (list nl-webgl-RGBA4 nl-webgl-RGB565
                                                    nl-webgl-RGB5_A1))))
                             ;; Textures of WEBGL_depth_texture.
                             ((consp format)
                              (cond ((eq (car slot) 'depth)
                                     (eql (car format) nl-webgl-DEPTH_COMPONENT))
                                    ((eq (car slot) 'both)
                                     (eql (car format) nl-webgl-DEPTH_STENCIL))))
                             ((eq (car slot) 'depth) (= format nl-webgl-DEPTH_COMPONENT16))
                             ((eq (car slot) 'stencil) (= format nl-webgl-STENCIL_INDEX8))
                             (t (= format nl-webgl-DEPTH_STENCIL))))))
            (cond ((not fits) (setq status nl-webgl-FRAMEBUFFER_INCOMPLETE_ATTACHMENT))
                  ((not size) (setq size (cons (aref image 0) (aref image 1))))
                  ((not (equal size (cons (aref image 0) (aref image 1))))
                   (setq status nl-webgl-FRAMEBUFFER_INCOMPLETE_DIMENSIONS)))))))
    (cond (status status)
          ((not size) nl-webgl-FRAMEBUFFER_INCOMPLETE_MISSING_ATTACHMENT)
          ((or (and depth stencil) (and both (or depth stencil)))
           nl-webgl-FRAMEBUFFER_UNSUPPORTED)
          (t nl-webgl-FRAMEBUFFER_COMPLETE))))

(defun nl-webgl-check-framebuffer-status (gl target)
  "Return the completeness status of the framebuffer bound to TARGET."
  (nl-webgl--check gl)
  (if (nl-webgl--context-es3 gl)
      (nl-webgl2-check-framebuffer-status gl target)
      (cond ((not (eql target nl-webgl-FRAMEBUFFER))
             (nl-webgl--error gl nl-webgl-INVALID_ENUM) 0)
            ((not (nl-webgl--context-framebuffer gl)) nl-webgl-FRAMEBUFFER_COMPLETE)
            (t (nl-webgl--framebuffer-status (nl-webgl--context-framebuffer gl))))))

(defun nl-webgl--target (gl)
  "Return the render target of GL, or record the error and return nil."
  (if (nl-webgl--context-es3 gl)
      (nl-webgl2--draw-target gl)
    (nl-webgl--target-1 gl)))

(defun nl-webgl--target-1 (gl)
  "`nl-webgl--target' for a WebGL 1 context."
  (let ((fb (nl-webgl--context-framebuffer gl)))
    (if (not fb)
        ;; A multisampled buffer is drawn to one sample at a time and read
        ;; resolved.
        (let ((w (nl-webgl--context-width gl))
              (h (nl-webgl--context-height gl))
              (plane (and nl-webgl--sample
                          (aref (nl-webgl--context-samples gl) nl-webgl--sample))))
          (unless plane (nl-webgl--resolve gl))
          (vector (if plane (aref plane 0) (nl-webgl--context-color gl))
                  (* (1- h) w) (- w) w h
                  (if plane (aref plane 1) (nl-webgl--context-depth gl)) 24
                  (if plane (aref plane 2) (nl-webgl--context-stencil gl)) nil
                  (plist-get (nl-webgl--context-attributes gl) :alpha)))
      (if (/= (nl-webgl--framebuffer-status fb) nl-webgl-FRAMEBUFFER_COMPLETE)
          (nl-webgl--error gl nl-webgl-INVALID_FRAMEBUFFER_OPERATION)
        (let* ((color (nl-webgl--framebuffer-color fb))
               (depth (nl-webgl--framebuffer-depth fb))
               (stencil (nl-webgl--framebuffer-stencil fb))
               (both (nl-webgl--framebuffer-depth-stencil fb))
               (image (nl-webgl--image-of (or color depth stencil both)))
               (w (aref image 0))
               (format (and color (aref image 2)))
               (kind (if (consp format) (cdr format) format)))
          (vector (and color (aref image 3)) 0 w w (aref image 1)
                  (cond ((or depth both) (nl-webgl--depth-plane (or depth both))))
                  (cond ((and depth (not (nl-webgl--renderbuffer-p (aref depth 0))))
                         (if (eql (cdr (aref (nl-webgl--image-of depth) 2))
                                  nl-webgl-UNSIGNED_SHORT)
                             16 24))
                        (both 24)
                        (t 16))
                  (cond (stencil (nl-webgl--renderbuffer-stencil (aref stencil 0)))
                        (both (nl-webgl--stencil-plane both)))
                  (and color (if (eql kind nl-webgl-FLOAT) 'float (nl-webgl--quant kind)))
                  (cond ((consp format) (= (car format) nl-webgl-RGBA))
                        (color (not (= format nl-webgl-RGB565))))))))))

;;;; Clear.

(defun nl-webgl--channel-mask (gl alpha)
  "Return the #xRRGGBBAA bits GL may write; ALPHA says the target stores it."
  (let ((m (nl-webgl--context-color-mask gl)))
    (logior (if (aref m 0) #xff000000 0) (if (aref m 1) #xff0000 0)
            (if (aref m 2) #xff00 0) (if (and alpha (aref m 3)) #xff 0))))

(defun nl-webgl--bounds (gl target)
  "Return (X0 Y0 X1 Y1) of the pixels of TARGET that the scissor test allows."
  (let ((x0 0) (y0 0) (x1 (aref target 3)) (y1 (aref target 4)))
    (when (nl-webgl--context-scissor-test gl)
      (let ((s (nl-webgl--context-scissor gl)))
        (setq x0 (max x0 (aref s 0))
              y0 (max y0 (aref s 1))
              x1 (min x1 (+ (aref s 0) (aref s 2)))
              y1 (min y1 (+ (aref s 1) (aref s 3))))))
    (list x0 y0 (max x0 x1) (max y0 y1))))

(defun nl-webgl--byte (f)
  "Return the float F, clamped to [0,1], as a byte."
  (cond ((>= f 1.0) 255) ((> f 0.0) (round (* 255.0 f))) (t 0)))

(defun nl-webgl-clear (gl mask)
  "Clear the buffers selected by MASK (the *_BUFFER_BIT constants)."
  (nl-webgl--check gl)
  (cond
   ((and (nl-webgl--context-backend gl) (nl-webgl--backend-clears gl mask)) nil)
   (t
    (when (nl-webgl--context-backend gl) (nl-webgl--sync-target gl t))
    (if (and (not nl-webgl--sample) (nl-webgl--multisample-p gl))
        (progn
          (dotimes (k 4)
            (let ((nl-webgl--sample k)) (nl-webgl--clear gl mask)))
          (unless (nl-webgl--context-framebuffer gl)
            (setf (nl-webgl--context-unresolved gl) t))
          nil)
      (nl-webgl--clear gl mask)))))

(defun nl-webgl--clear (gl mask)
  "Clear the buffers of GL selected by MASK, for one sample."
  (if (nl-webgl--context-es3 gl)
      (nl-webgl2--clear gl mask)
    (nl-webgl--clear-target gl mask)))

(defun nl-webgl--clear-target (gl mask)
  "Clear the buffers of the current target of GL selected by MASK."
  (setq mask (nl-webgl--int mask))
  (if (/= 0 (logand mask (lognot (logior nl-webgl-COLOR_BUFFER_BIT nl-webgl-DEPTH_BUFFER_BIT
                                         nl-webgl-STENCIL_BUFFER_BIT))))
      (nl-webgl--error gl nl-webgl-INVALID_VALUE)
    (let ((target (nl-webgl--target gl)))
      (when target
        (let* ((bounds (nl-webgl--bounds gl target))
               (x0 (nth 0 bounds)) (y0 (nth 1 bounds))
               (x1 (nth 2 bounds)) (y1 (nth 3 bounds))
               (w (aref target 3))
               (color (and (/= 0 (logand mask nl-webgl-COLOR_BUFFER_BIT)) (aref target 0)))
               (depth (and (/= 0 (logand mask nl-webgl-DEPTH_BUFFER_BIT))
                           (nl-webgl--context-depth-mask gl) (aref target 5)))
               (stencil (and (/= 0 (logand mask nl-webgl-STENCIL_BUFFER_BIT)) (aref target 7))))
          (when color
            (let* ((cc (nl-webgl--context-clear-color gl))
                   (q (aref target 8))
                   (r (nl-webgl--byte (aref cc 0)))
                   (g (nl-webgl--byte (aref cc 1)))
                   (b (nl-webgl--byte (aref cc 2)))
                   (a (if (aref target 9) (nl-webgl--byte (aref cc 3)) 255))
                   (bits (nl-webgl--channel-mask gl (aref target 9)))
                   (keep (logxor bits #xffffffff))
                   (value 0)
                   (y y0))
              (when (eq q 'float)
                (setq value (vector (float (aref cc 0)) (float (aref cc 1))
                                    (float (aref cc 2)) (float (aref cc 3))))
                (while (< y y1)
                  (let ((i (+ (aref target 1) (* y (aref target 2)) x0))
                        (end (+ (aref target 1) (* y (aref target 2)) x1)))
                    (while (< i end)
                      (if (= bits #xffffffff)
                          (aset color i value)
                        (nl-webgl--store-float color i value nil bits))
                      (setq i (1+ i))))
                  (setq y (1+ y))))
              (when (and q (not (eq q 'float)))
                (setq r (aref (aref q 0) r) g (aref (aref q 1) g) b (aref (aref q 2) b)
                      a (if (aref target 9) (aref (aref q 3) a) 255)))
              (unless (eq q 'float)
                (setq value (logand (logior (ash r 24) (ash g 16) (ash b 8) a) bits)))
              (while (< y y1)
                (let ((i (+ (aref target 1) (* y (aref target 2)) x0))
                      (end (+ (aref target 1) (* y (aref target 2)) x1)))
                  (if (= bits #xffffffff)
                      (while (< i end) (aset color i value) (setq i (1+ i)))
                    (while (< i end)
                      (aset color i (logior (logand (aref color i) keep) value))
                      (setq i (1+ i)))))
                (setq y (1+ y)))))
          (when depth
            (let ((value (round (* (nl-webgl--context-clear-depth gl)
                                   (1- (ash 1 (aref target 6))))))
                  (y y0))
              (while (< y y1)
                (let ((i (+ (* y w) x0))
                      (end (+ (* y w) x1)))
                  (while (< i end) (aset depth i value) (setq i (1+ i))))
                (setq y (1+ y)))))
          (when stencil
            (let* ((write (logand (aref (nl-webgl--context-stencil-front gl) 3) 255))
                   (keep (logxor write 255))
                   (value (logand (nl-webgl--context-clear-stencil gl) write))
                   (y y0))
              (while (< y y1)
                (let ((i (+ (* y w) x0))
                      (end (+ (* y w) x1)))
                  (while (< i end)
                    (aset stencil i (logior (logand (aref stencil i) keep) value))
                    (setq i (1+ i))))
                (setq y (1+ y))))))
        nil))))

;;;; Reading back.

(defun nl-webgl-read-pixels (gl x y width height format type pixels)
  "Copy a rectangle of the current colour buffer into the Uint8Array PIXELS.
Rows run from the bottom (GL y) up.  FORMAT is RGBA; TYPE is UNSIGNED_BYTE,
or FLOAT with a Float32Array for a float colour buffer.  Pixels outside the buffer are left alone."
  (nl-webgl--check gl)
  (setq x (nl-webgl--int x) y (nl-webgl--int y)
        width (nl-webgl--int width) height (nl-webgl--int height))
  (cond
   ((not (and (eql format nl-webgl-RGBA)
              (memql type (list nl-webgl-UNSIGNED_BYTE nl-webgl-FLOAT))))
    (nl-webgl--error gl (if (and (memql format (list nl-webgl-ALPHA nl-webgl-RGB nl-webgl-RGBA))
                                 (memql type (list nl-webgl-UNSIGNED_BYTE
                                                   nl-webgl-UNSIGNED_SHORT_5_6_5
                                                   nl-webgl-UNSIGNED_SHORT_4_4_4_4
                                                   nl-webgl-UNSIGNED_SHORT_5_5_5_1)))
                            nl-webgl-INVALID_OPERATION
                          nl-webgl-INVALID_ENUM)))
   ((or (< width 0) (< height 0)) (nl-webgl--error gl nl-webgl-INVALID_VALUE))
   ((not (and (nl-webgl-array-p pixels)
              (eql (nl-webgl--array-type pixels) type)))
    (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
   (t
    (when (nl-webgl--context-backend gl) (nl-webgl--sync-target gl nil))
    (let* ((out (nl-webgl--array-data pixels))
           (align (nl-webgl--context-pack-alignment gl))
           (stride (* align (/ (+ (* 4 width) (1- align)) align)))
           (target (if (nl-webgl--context-es3 gl) (nl-webgl2--read-target gl)
                     (nl-webgl--target gl))))
      (cond
       ((not target) nil)
       ((not (aref target 0)) (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
       ;; A buffer is read in its own type.
       ((not (eq (eql type nl-webgl-FLOAT) (eq (aref target 8) 'float)))
        (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
       ((and (> width 0) (> height 0)
             (< (length out) (+ (* stride (1- height)) (* 4 width))))
        (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
       (t
        (let ((color (aref target 0))
              (yy (max 0 y))
              (ymax (min (aref target 4) (+ y height)))
              (xmax (min (aref target 3) (+ x width))))
          (while (< yy ymax)
            (let ((from (+ (aref target 1) (* yy (aref target 2))))
                  (xx (max 0 x))
                  (at (+ (* stride (- yy y)) (* 4 (- (max 0 x) x)))))
              (while (< xx xmax)
                (let ((p (aref color (+ from xx))))
                  (if (eql type nl-webgl-FLOAT)
                      (dotimes (c 4)
                        (aset out (+ at c) (aref p c)))
                    (aset out at (ash p -24))
                    (aset out (+ at 1) (logand (ash p -16) 255))
                    (aset out (+ at 2) (logand (ash p -8) 255))
                    (aset out (+ at 3) (logand p 255))))
                (setq xx (1+ xx) at (+ at 4))))
            (setq yy (1+ yy)))
          nil)))))))

;;;; Copies into textures.

(defun nl-webgl--grab (gl target x y width height format)
  "Return texels of FORMAT from the WIDTH by HEIGHT rectangle at X Y of TARGET."
  (ignore gl)
  (let ((out (make-vector (* width height) 0))
        (color (aref target 0))
        (j 0))
    (while (< j height)
      (let ((yy (+ y j))
            (i 0))
        (while (< i width)
          (let* ((xx (+ x i))
                 (p (if (and (>= xx 0) (>= yy 0) (< xx (aref target 3)) (< yy (aref target 4)))
                        (aref color (+ (aref target 1) (* yy (aref target 2)) xx))
                      0)))
            (aset out (+ (* j width) i)
                  (nl-webgl--expand format (ash p -24) (logand (ash p -16) 255)
                                    (logand (ash p -8) 255) (logand p 255))))
          (setq i (1+ i))))
      (setq j (1+ j)))
    out))

(defun nl-webgl--needs-alpha (format)
  "Non-nil when a FORMAT texture keeps an alpha channel."
  (memql format (list nl-webgl-RGBA nl-webgl-ALPHA nl-webgl-LUMINANCE_ALPHA)))

(defun nl-webgl-copy-tex-image-2d (gl target level internalformat x y width height border)
  "Define a texture image from the rectangle X Y WIDTH HEIGHT of the framebuffer."
  (nl-webgl--check gl)
  (setq level (nl-webgl--int level) x (nl-webgl--int x) y (nl-webgl--int y)
        width (nl-webgl--int width) height (nl-webgl--int height)
        border (nl-webgl--int border))
  (let ((bound (nl-webgl--bound-texture gl target)))
    (cond
     ((not bound) nil)
     ((not (nl-webgl--format-p internalformat)) (nl-webgl--error gl nl-webgl-INVALID_ENUM))
     ((not (nl-webgl--size-ok gl target level width height border)) nil)
     (t (when (nl-webgl--context-backend gl) (nl-webgl--sync-target gl nil))
        (let ((from (if (nl-webgl--context-es3 gl) (nl-webgl2--read-target gl)
                      (nl-webgl--target gl))))
          (cond ((not from) nil)
                ((or (not (aref from 0)) (eq (aref from 8) 'float)
                     (and (nl-webgl--needs-alpha internalformat) (not (aref from 9))))
                 (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
                (t (nl-webgl--store-level
                    bound level width height internalformat nl-webgl-UNSIGNED_BYTE
                    (nl-webgl--grab gl from x y width height internalformat)))))))))

(defun nl-webgl-copy-tex-sub-image-2d (gl target level xoffset yoffset x y width height)
  "Replace part of a texture image from the framebuffer."
  (nl-webgl--check gl)
  (setq level (nl-webgl--int level) xoffset (nl-webgl--int xoffset)
        yoffset (nl-webgl--int yoffset) x (nl-webgl--int x) y (nl-webgl--int y)
        width (nl-webgl--int width) height (nl-webgl--int height))
  (let* ((bound (nl-webgl--bound-texture gl target))
         (old (and bound (< -1 level nl-webgl--levels)
                   (aref (aref (nl-webgl--texture-faces (car bound)) (cdr bound)) level))))
    (cond
     ((not bound) nil)
     ((not old) (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
     ((or (< xoffset 0) (< yoffset 0) (< width 0) (< height 0)
          (> (+ xoffset width) (aref old 0)) (> (+ yoffset height) (aref old 1)))
      (nl-webgl--error gl nl-webgl-INVALID_VALUE))
     (t (when (nl-webgl--context-backend gl) (nl-webgl--sync-target gl nil))
        (let ((from (if (nl-webgl--context-es3 gl) (nl-webgl2--read-target gl)
                      (nl-webgl--target gl))))
          (cond ((not from) nil)
                ((or (not (aref from 0)) (eq (aref from 8) 'float)
                     (and (nl-webgl--needs-alpha (aref old 2)) (not (aref from 9))))
                 (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
                (t (nl-webgl--sync gl (car bound) t)
                   (nl-webgl--blit (aref old 4) (aref old 0) xoffset yoffset
                                   (nl-webgl--grab gl from x y width height (aref old 2))
                                   width height)
                   nil)))))))

(provide 'nl-webgl-fbo)
;;; nl-webgl-fbo.el ends here
