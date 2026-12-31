;;; nl-webgl2-fbo.el --- WebGL 2 framebuffers -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; Read and draw framebuffers, several colour attachments, multisampled
;; renderbuffers, `blit-framebuffer', `clear-buffer' and the attachment of
;; texture levels and layers.
;;
;; The `es3' slot of a framebuffer is [C1 C2 C3 DRAW-BUFFERS READ-BUFFER], that
;; of a renderbuffer a plist of :samples and :planes, four of
;; [COLOR DEPTH STENCIL].  An attachment is [OBJECT TEXTARGET LEVEL LAYER].
;;
;; A draw into several colour attachments runs once for each, with the depth
;; and stencil planes put back in between.

;;; Code:

(require 'cl-lib)
(require 'nl-webgl2)

(defvar nl-webgl2--pass nil "The draw buffer being drawn, or nil.")

;;;; Attachments.

(defun nl-webgl2--extra (fb)
  "Return [C1 C2 C3 DRAW-BUFFERS READ-BUFFER] of the framebuffer FB."
  (or (nl-webgl--framebuffer-es3 fb)
      (setf (nl-webgl--framebuffer-es3 fb)
            (vector nil nil nil
                    (vector nl-webgl-COLOR_ATTACHMENT0 nl-webgl-NONE nl-webgl-NONE nl-webgl-NONE)
                    nl-webgl-COLOR_ATTACHMENT0))))

(defun nl-webgl2--color (fb i)
  "Return colour attachment I of FB."
  (if (= i 0) (nl-webgl--framebuffer-color fb)
    (aref (nl-webgl2--extra fb) (1- i))))

(defun nl-webgl2--color-index (attachment)
  "Return the number of the colour attachment ATTACHMENT, or nil."
  (and (integerp attachment)
       (<= nl-webgl-COLOR_ATTACHMENT0 attachment (+ nl-webgl-COLOR_ATTACHMENT0 3))
       (- attachment nl-webgl-COLOR_ATTACHMENT0)))

(defun nl-webgl2--attachment-p (attachment)
  "Non-nil when ATTACHMENT names an attachment point."
  (or (nl-webgl2--color-index attachment)
      (memql attachment (list nl-webgl-DEPTH_ATTACHMENT nl-webgl-STENCIL_ATTACHMENT
                              nl-webgl-DEPTH_STENCIL_ATTACHMENT))))

(defun nl-webgl2--attach (gl fb attachment value)
  "Store VALUE as ATTACHMENT of FB."
  (let ((i (nl-webgl2--color-index attachment)))
    (cond ((eql i 0) (setf (nl-webgl--framebuffer-color fb) value) nil)
          (i (aset (nl-webgl2--extra fb) (1- i) value) nil)
          (t (nl-webgl--attach gl fb attachment value)))))

(defun nl-webgl2--attachment (fb attachment)
  "Return what is attached to ATTACHMENT of FB."
  (let ((i (nl-webgl2--color-index attachment)))
    (if i (nl-webgl2--color fb i) (nl-webgl--attachment fb attachment))))

(defun nl-webgl2--bound-framebuffer (gl target)
  "Return (FB) bound to TARGET of GL, FB nil for the drawing buffer, or nil."
  (cond ((or (eql target nl-webgl-FRAMEBUFFER) (eql target nl-webgl-DRAW_FRAMEBUFFER))
         (list (nl-webgl--context-framebuffer gl)))
        ((eql target nl-webgl-READ_FRAMEBUFFER)
         (list (nl-webgl2--state-read-framebuffer (nl-webgl--context-es3 gl))))
        (t (nl-webgl--error gl nl-webgl-INVALID_ENUM))))

(defun nl-webgl2--bind-framebuffer (gl target framebuffer)
  "`nl-webgl-bind-framebuffer' for a WebGL 2 context."
  (let ((state (nl-webgl--context-es3 gl)))
    (cond
     ((not (memql target (list nl-webgl-FRAMEBUFFER nl-webgl-DRAW_FRAMEBUFFER
                               nl-webgl-READ_FRAMEBUFFER)))
      (nl-webgl--error gl nl-webgl-INVALID_ENUM))
     ((and framebuffer (not (nl-webgl--owned gl framebuffer #'nl-webgl--framebuffer-p))) nil)
     (t (when framebuffer (setf (nl-webgl--framebuffer-bound framebuffer) t))
        (unless (eql target nl-webgl-READ_FRAMEBUFFER)
          (setf (nl-webgl--context-framebuffer gl) framebuffer))
        (unless (eql target nl-webgl-DRAW_FRAMEBUFFER)
          (setf (nl-webgl2--state-read-framebuffer state) framebuffer))
        nil))))

(defun nl-webgl2--forget-framebuffer (gl framebuffer)
  "Stop reading from the deleted FRAMEBUFFER of GL."
  (let ((state (nl-webgl--context-es3 gl)))
    (when (eq (nl-webgl2--state-read-framebuffer state) framebuffer)
      (setf (nl-webgl2--state-read-framebuffer state) nil))))

(defun nl-webgl2--texture-attachment (gl target attachment texture level layer textarget)
  "Attach LEVEL, and LAYER, of TEXTURE to the framebuffer at TARGET."
  (let ((bound (nl-webgl2--bound-framebuffer gl target)))
    (cond
     ((not bound) nil)
     ((not (car bound)) (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
     ((not (nl-webgl2--attachment-p attachment)) (nl-webgl--error gl nl-webgl-INVALID_ENUM))
     ((not texture) (nl-webgl2--attach gl (car bound) attachment nil))
     ((not (nl-webgl--owned gl texture #'nl-webgl--texture-p)) nil)
     ((not (and (< -1 (nl-webgl--int level) nl-webgl--levels) (>= (nl-webgl--int layer) 0)))
      (nl-webgl--error gl nl-webgl-INVALID_VALUE))
     (t (nl-webgl2--attach gl (car bound) attachment
                           (vector texture textarget (nl-webgl--int level)
                                   (nl-webgl--int layer)))))))

(defun nl-webgl2--framebuffer-texture-2d (gl target attachment textarget texture level)
  "`nl-webgl-framebuffer-texture-2d' for a WebGL 2 context."
  (let ((cube (and (integerp textarget)
                   (<= nl-webgl-TEXTURE_CUBE_MAP_POSITIVE_X textarget
                       nl-webgl-TEXTURE_CUBE_MAP_NEGATIVE_Z))))
    (cond ((and texture (not (or (eql textarget nl-webgl-TEXTURE_2D) cube)))
           (nl-webgl--error gl nl-webgl-INVALID_ENUM))
          ((and texture (nl-webgl--texture-p texture)
                (not (eql (nl-webgl--texture-target texture)
                          (if cube nl-webgl-TEXTURE_CUBE_MAP nl-webgl-TEXTURE_2D))))
           (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
          (t (nl-webgl2--texture-attachment gl target attachment texture level 0 textarget)))))

(defun nl-webgl2-framebuffer-texture-layer (gl target attachment texture level layer)
  "Attach LAYER of LEVEL of a 3D or array TEXTURE."
  (nl-webgl2--state gl)
  (if (and texture (nl-webgl--texture-p texture)
           (not (memql (nl-webgl--texture-target texture)
                       (list nl-webgl-TEXTURE_3D nl-webgl-TEXTURE_2D_ARRAY))))
      (nl-webgl--error gl nl-webgl-INVALID_OPERATION)
    (nl-webgl2--texture-attachment gl target attachment texture level layer nil)))

(defun nl-webgl2--framebuffer-renderbuffer (gl target attachment rbtarget renderbuffer)
  "`nl-webgl-framebuffer-renderbuffer' for a WebGL 2 context."
  (let ((bound (nl-webgl2--bound-framebuffer gl target)))
    (cond
     ((not bound) nil)
     ((not (and (eql rbtarget nl-webgl-RENDERBUFFER) (nl-webgl2--attachment-p attachment)))
      (nl-webgl--error gl nl-webgl-INVALID_ENUM))
     ((not (car bound)) (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
     ((not renderbuffer) (nl-webgl2--attach gl (car bound) attachment nil))
     ((not (nl-webgl--owned gl renderbuffer #'nl-webgl--renderbuffer-p)) nil)
     (t (nl-webgl2--attach gl (car bound) attachment (vector renderbuffer nil 0 0))))))

(defun nl-webgl2--detach (gl object)
  "Remove OBJECT from the bound framebuffers of GL."
  (dolist (fb (delete-dups (list (nl-webgl--context-framebuffer gl)
                                 (nl-webgl2--state-read-framebuffer
                                  (nl-webgl--context-es3 gl)))))
    (when fb
      (dolist (attachment (list nl-webgl-COLOR_ATTACHMENT0 nl-webgl-COLOR_ATTACHMENT1
                                nl-webgl-COLOR_ATTACHMENT2 nl-webgl-COLOR_ATTACHMENT3
                                nl-webgl-DEPTH_ATTACHMENT nl-webgl-STENCIL_ATTACHMENT
                                nl-webgl-DEPTH_STENCIL_ATTACHMENT))
        (let ((a (nl-webgl2--attachment fb attachment)))
          (when (and a (eq (aref a 0) object))
            (nl-webgl2--attach gl fb attachment nil)))))))

(defun nl-webgl2-get-framebuffer-attachment-parameter (gl target attachment pname)
  "Return the parameter PNAME of ATTACHMENT of the framebuffer at TARGET."
  (nl-webgl2--state gl)
  (let ((bound (nl-webgl2--bound-framebuffer gl target)))
    (cond
     ((not bound) nil)
     ((not (car bound))
      (cond ((eql pname nl-webgl-FRAMEBUFFER_ATTACHMENT_OBJECT_TYPE) nl-webgl-FRAMEBUFFER_DEFAULT)
            ((eql pname nl-webgl-FRAMEBUFFER_ATTACHMENT_COLOR_ENCODING) nl-webgl-LINEAR)
            (t (nl-webgl--error gl nl-webgl-INVALID_ENUM))))
     ((not (nl-webgl2--attachment-p attachment)) (nl-webgl--error gl nl-webgl-INVALID_ENUM))
     (t (let* ((a (nl-webgl2--attachment (car bound) attachment))
               (texture (and a (nl-webgl--texture-p (aref a 0)))))
          (cond ((eql pname nl-webgl-FRAMEBUFFER_ATTACHMENT_OBJECT_TYPE)
                 (cond ((not a) nl-webgl-NONE) (texture nl-webgl-TEXTURE)
                       (t nl-webgl-RENDERBUFFER)))
                ((not a) (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
                ((eql pname nl-webgl-FRAMEBUFFER_ATTACHMENT_OBJECT_NAME) (aref a 0))
                ((eql pname nl-webgl-FRAMEBUFFER_ATTACHMENT_COLOR_ENCODING) nl-webgl-LINEAR)
                ((and texture (eql pname nl-webgl-FRAMEBUFFER_ATTACHMENT_TEXTURE_LEVEL))
                 (aref a 2))
                ((and texture (eql pname nl-webgl-FRAMEBUFFER_ATTACHMENT_TEXTURE_LAYER))
                 (aref a 3))
                ((and texture
                      (eql pname nl-webgl-FRAMEBUFFER_ATTACHMENT_TEXTURE_CUBE_MAP_FACE))
                 (if (memql (aref a 1) (list nil nl-webgl-TEXTURE_2D)) 0 (aref a 1)))
                (t (nl-webgl--error gl nl-webgl-INVALID_ENUM))))))))

;;;; Renderbuffers.

(defconst nl-webgl2--color-renderbuffer
  (list nl-webgl-R8 nl-webgl-RG8 nl-webgl-RGB8 nl-webgl-RGBA8 nl-webgl-RGBA4 nl-webgl-RGB565
        nl-webgl-RGB5_A1 nl-webgl-R16F nl-webgl-RG16F nl-webgl-RGBA16F nl-webgl-R32F
        nl-webgl-RG32F nl-webgl-RGBA32F)
  "The colour formats a renderbuffer can have.")

(defun nl-webgl2--float-format-p (internal)
  "Non-nil when INTERNAL is a float colour format."
  (memql internal (list nl-webgl-R16F nl-webgl-RG16F nl-webgl-RGBA16F nl-webgl-R32F
                        nl-webgl-RG32F nl-webgl-RGBA32F)))

(defun nl-webgl2--opaque-format-p (internal)
  "Non-nil when the colour format INTERNAL has no alpha."
  (memql internal (list nl-webgl-R8 nl-webgl-RG8 nl-webgl-RGB8 nl-webgl-RGB565)))

(defun nl-webgl2--planes (internal n)
  "Return [COLOR DEPTH STENCIL] of N pixels for the format INTERNAL."
  (let ((color (and (memql internal nl-webgl2--color-renderbuffer) t))
        (info (nl-webgl2--format internal)))
    (vector
     (cond ((not color) nil)
           ((nl-webgl2--float-format-p internal)
            (make-vector n (vector 0.0 0.0 0.0 0.0)))
           (t (make-vector n (if (nl-webgl2--opaque-format-p internal) 255 0))))
     (cond ((= internal nl-webgl-DEPTH_COMPONENT16) (make-vector n #xffff))
           ((or (= internal nl-webgl-DEPTH_STENCIL)
                (and (eq (nth 1 info) 'depth) (not color)))
            (make-vector n #xffffff)))
     (and (memql internal (list nl-webgl-STENCIL_INDEX8 nl-webgl-DEPTH_STENCIL
                                nl-webgl-DEPTH24_STENCIL8 nl-webgl-DEPTH32F_STENCIL8))
          (make-vector n 0)))))

(defun nl-webgl2--renderbuffer-storage (gl target samples format width height)
  "Allocate WIDTH by HEIGHT of FORMAT with SAMPLES for the bound renderbuffer."
  (setq width (nl-webgl--int width) height (nl-webgl--int height)
        samples (nl-webgl--int samples))
  (let ((rb (nl-webgl--context-renderbuffer gl)))
    (cond
     ((not (eql target nl-webgl-RENDERBUFFER)) (nl-webgl--error gl nl-webgl-INVALID_ENUM))
     ((not (or (memql format nl-webgl2--color-renderbuffer)
               (memql format (list nl-webgl-DEPTH_COMPONENT16 nl-webgl-DEPTH_COMPONENT24
                                   nl-webgl-DEPTH_COMPONENT32F nl-webgl-DEPTH24_STENCIL8
                                   nl-webgl-DEPTH32F_STENCIL8 nl-webgl-STENCIL_INDEX8
                                   nl-webgl-DEPTH_STENCIL))))
      (nl-webgl--error gl nl-webgl-INVALID_ENUM))
     ((or (< width 0) (< height 0) (< samples 0)
          (> width nl-webgl-max-size) (> height nl-webgl-max-size))
      (nl-webgl--error gl nl-webgl-INVALID_VALUE))
     ((> samples 4) (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
     ((not rb) (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
     (t (let* ((n (* width height))
               (one (nl-webgl2--planes format n))
               (planes (and (> samples 0)
                            (let ((v (make-vector 4 nil)))
                              (dotimes (k 4) (aset v k (nl-webgl2--planes format n)))
                              v))))
          (setf (nl-webgl--renderbuffer-format rb) format
                (nl-webgl--renderbuffer-width rb) width
                (nl-webgl--renderbuffer-height rb) height
                (nl-webgl--renderbuffer-color rb) (aref one 0)
                (nl-webgl--renderbuffer-depth rb) (aref one 1)
                (nl-webgl--renderbuffer-stencil rb) (aref one 2)
                (nl-webgl--renderbuffer-es3 rb)
                (list :samples (if planes 4 0) :planes planes)))
        (nl-webgl--discard gl rb)
        nil))))

(defun nl-webgl2-renderbuffer-storage-multisample (gl target samples format width height)
  "`nl-webgl-renderbuffer-storage' with SAMPLES, at most 4."
  (nl-webgl2--state gl)
  (nl-webgl2--renderbuffer-storage gl target samples format width height))

(defun nl-webgl2--renderbuffer-parameter (gl rb pname)
  "Return the parameter PNAME of the renderbuffer RB."
  (let* ((f (nl-webgl--renderbuffer-format rb))
         (bits (cond ((= f nl-webgl-RGBA4) [4 4 4 4 0 0])
                     ((= f nl-webgl-RGB565) [5 6 5 0 0 0])
                     ((= f nl-webgl-RGB5_A1) [5 5 5 1 0 0])
                     ((= f nl-webgl-R8) [8 0 0 0 0 0])
                     ((= f nl-webgl-RG8) [8 8 0 0 0 0])
                     ((= f nl-webgl-RGB8) [8 8 8 0 0 0])
                     ((= f nl-webgl-RGBA8) [8 8 8 8 0 0])
                     ((= f nl-webgl-R16F) [16 0 0 0 0 0])
                     ((= f nl-webgl-RG16F) [16 16 0 0 0 0])
                     ((= f nl-webgl-RGBA16F) [16 16 16 16 0 0])
                     ((= f nl-webgl-R32F) [32 0 0 0 0 0])
                     ((= f nl-webgl-RG32F) [32 32 0 0 0 0])
                     ((= f nl-webgl-RGBA32F) [32 32 32 32 0 0])
                     ((= f nl-webgl-DEPTH_COMPONENT16) [0 0 0 0 16 0])
                     ((= f nl-webgl-DEPTH_COMPONENT24) [0 0 0 0 24 0])
                     ((= f nl-webgl-DEPTH_COMPONENT32F) [0 0 0 0 32 0])
                     ((= f nl-webgl-STENCIL_INDEX8) [0 0 0 0 0 8])
                     ((= f nl-webgl-DEPTH32F_STENCIL8) [0 0 0 0 32 8])
                     (t [0 0 0 0 24 8]))))
    (cond ((eql pname nl-webgl-RENDERBUFFER_WIDTH) (nl-webgl--renderbuffer-width rb))
          ((eql pname nl-webgl-RENDERBUFFER_HEIGHT) (nl-webgl--renderbuffer-height rb))
          ((eql pname nl-webgl-RENDERBUFFER_INTERNAL_FORMAT) f)
          ((eql pname nl-webgl-RENDERBUFFER_SAMPLES)
           (or (plist-get (nl-webgl--renderbuffer-es3 rb) :samples) 0))
          ((eql pname nl-webgl-RENDERBUFFER_RED_SIZE) (aref bits 0))
          ((eql pname nl-webgl-RENDERBUFFER_GREEN_SIZE) (aref bits 1))
          ((eql pname nl-webgl-RENDERBUFFER_BLUE_SIZE) (aref bits 2))
          ((eql pname nl-webgl-RENDERBUFFER_ALPHA_SIZE) (aref bits 3))
          ((eql pname nl-webgl-RENDERBUFFER_DEPTH_SIZE) (aref bits 4))
          ((eql pname nl-webgl-RENDERBUFFER_STENCIL_SIZE) (aref bits 5))
          (t (nl-webgl--error gl nl-webgl-INVALID_ENUM)))))

(defun nl-webgl2-get-internalformat-parameter (gl target internal pname)
  "Return the SAMPLES that renderbuffers of the format INTERNAL can have."
  (nl-webgl2--state gl)
  (cond ((not (and (eql target nl-webgl-RENDERBUFFER) (eql pname nl-webgl-SAMPLES)))
         (nl-webgl--error gl nl-webgl-INVALID_ENUM))
        (t (nl-webgl--array-make
            :type nl-webgl-INT
            :data (if (memql internal (list nl-webgl-R32F nl-webgl-RG32F nl-webgl-RGBA32F))
                      (vector)
                    (vector 4 2 1))))))

;;;; Completeness and targets.

(defun nl-webgl2--image (a)
  "Return [WIDTH HEIGHT INTERNAL COLOR DEPTH STENCIL SAMPLES LAYERED] of A, or nil."
  (let ((object (aref a 0)))
    (if (nl-webgl--renderbuffer-p object)
        (and (not (nl-webgl--renderbuffer-deleted object))
             (vector (nl-webgl--renderbuffer-width object)
                     (nl-webgl--renderbuffer-height object)
                     (nl-webgl--renderbuffer-format object)
                     (nl-webgl--renderbuffer-color object)
                     (nl-webgl--renderbuffer-depth object)
                     (nl-webgl--renderbuffer-stencil object)
                     (or (plist-get (nl-webgl--renderbuffer-es3 object) :samples) 0)
                     0))
      (let* ((face (if (memql (aref a 1) (list nil nl-webgl-TEXTURE_2D)) 0
                     (- (aref a 1) nl-webgl-TEXTURE_CUBE_MAP_POSITIVE_X)))
             (level (and (not (nl-webgl--texture-deleted object))
                         (nl-webgl2--level object face (aref a 2))))
             (layers (and level (nl-webgl2--depth-of level))))
        (and level (< (aref a 3) layers)
             (let* ((internal (if (> (length level) 7) (aref level 7)
                                (let ((f (aref level 2)) (type (aref level 3)))
                                  (cond ((eql type nl-webgl-FLOAT)
                                         (if (eql f nl-webgl-RGBA) nl-webgl-RGBA32F
                                           nl-webgl-RGB32F))
                                        ((eql type nl-webgl-UNSIGNED_SHORT_4_4_4_4)
                                         nl-webgl-RGBA4)
                                        ((eql type nl-webgl-UNSIGNED_SHORT_5_6_5)
                                         nl-webgl-RGB565)
                                        ((eql type nl-webgl-UNSIGNED_SHORT_5_5_5_1)
                                         nl-webgl-RGB5_A1)
                                        ((eql f nl-webgl-RGBA) nl-webgl-RGBA8)
                                        ((eql f nl-webgl-RGB) nl-webgl-RGB8)
                                        (t f)))))
                    (depth (nl-webgl--depth-format-p (aref level 2))))
               (vector (aref level 0) (aref level 1) internal
                       (and (not depth) (aref level 4))
                       (and depth (aref level 4))
                       (and depth (aref level 5))
                       0 (if (> layers 1) (aref a 3) 0))))))))

(defun nl-webgl2--fits (image point)
  "Non-nil when IMAGE can be attached at POINT.
POINT is `color', `depth', `stencil' or `both'."
  (let ((internal (aref image 2)))
    (and (> (aref image 0) 0) (> (aref image 1) 0)
         (pcase point
           ('color (and (memql internal nl-webgl2--color-renderbuffer) (aref image 3)))
           ('depth (and (aref image 4)
                        ;; The rasterizer does not offset depth planes.
                        (= (aref image 7) 0)))
           ('stencil (and (aref image 5) (= (aref image 7) 0)))
           (_ (and (aref image 4) (aref image 5) (= (aref image 7) 0)))))))

(defun nl-webgl2--status (fb)
  "Return the completeness status of the framebuffer FB."
  (let ((size nil) (samples nil) (status nil))
    (dolist (slot (list (cons 'color (nl-webgl2--color fb 0))
                        (cons 'color (nl-webgl2--color fb 1))
                        (cons 'color (nl-webgl2--color fb 2))
                        (cons 'color (nl-webgl2--color fb 3))
                        (cons 'depth (nl-webgl--framebuffer-depth fb))
                        (cons 'stencil (nl-webgl--framebuffer-stencil fb))
                        (cons 'both (nl-webgl--framebuffer-depth-stencil fb))))
      (let ((a (cdr slot)))
        (when (and a (not status))
          (let ((image (nl-webgl2--image a)))
            (cond ((not (and image (nl-webgl2--fits image (car slot))))
                   (setq status nl-webgl-FRAMEBUFFER_INCOMPLETE_ATTACHMENT))
                  (t (let ((s (cons (aref image 0) (aref image 1))))
                       (cond ((not size) (setq size s samples (aref image 6)))
                             ((/= samples (aref image 6))
                              (setq status nl-webgl-FRAMEBUFFER_INCOMPLETE_MULTISAMPLE))
                             ;; All attachments of one size, as WebGL 1.
                             ((not (equal size s))
                              (setq status
                                    nl-webgl-FRAMEBUFFER_INCOMPLETE_DIMENSIONS))))))))))
    (cond (status status)
          ((not size) nl-webgl-FRAMEBUFFER_INCOMPLETE_MISSING_ATTACHMENT)
          ((and (or (nl-webgl--framebuffer-depth fb) (nl-webgl--framebuffer-stencil fb))
                (or (nl-webgl--framebuffer-depth-stencil fb)
                    (and (nl-webgl--framebuffer-depth fb) (nl-webgl--framebuffer-stencil fb))))
           nl-webgl-FRAMEBUFFER_UNSUPPORTED)
          (t nl-webgl-FRAMEBUFFER_COMPLETE))))

(defun nl-webgl2-check-framebuffer-status (gl target)
  "Return the completeness status of the framebuffer at TARGET."
  (nl-webgl2--state gl)
  (let ((bound (nl-webgl2--bound-framebuffer gl target)))
    (cond ((not bound) 0)
          ((not (car bound)) nl-webgl-FRAMEBUFFER_COMPLETE)
          (t (nl-webgl2--status (car bound))))))

(defun nl-webgl2--draw-buffer (gl i)
  "Return draw buffer I of the draw framebuffer of GL."
  (let ((fb (nl-webgl--context-framebuffer gl)))
    (cond (fb (aref (aref (nl-webgl2--extra fb) 3) i))
          ((= i 0) (nl-webgl2--state-draw-buffer (nl-webgl--context-es3 gl)))
          (t nl-webgl-NONE))))

(defun nl-webgl2--read-buffer (gl)
  "Return the read buffer of the read framebuffer of GL."
  (let* ((state (nl-webgl--context-es3 gl))
         (fb (nl-webgl2--state-read-framebuffer state)))
    (if fb (aref (nl-webgl2--extra fb) 4) (nl-webgl2--state-read-buffer state))))

(defun nl-webgl2--fb-target (gl fb index)
  "Return the render target of FB with colour attachment INDEX, or INDEX nil."
  (if (/= (nl-webgl2--status fb) nl-webgl-FRAMEBUFFER_COMPLETE)
      (nl-webgl--error gl nl-webgl-INVALID_FRAMEBUFFER_OPERATION)
    (let* ((color (and index (nl-webgl2--color fb index)))
           (depth (nl-webgl--framebuffer-depth fb))
           (stencil (nl-webgl--framebuffer-stencil fb))
           (both (nl-webgl--framebuffer-depth-stencil fb))
           (any (or color depth stencil both (nl-webgl2--color fb 0)
                    (nl-webgl2--color fb 1) (nl-webgl2--color fb 2) (nl-webgl2--color fb 3)))
           (image (nl-webgl2--image any))
           (w (aref image 0))
           (ci (and color (nl-webgl2--image color)))
           (internal (and ci (aref ci 2)))
           (di (let ((a (or depth both))) (and a (nl-webgl2--image a))))
           (si (let ((a (or stencil both))) (and a (nl-webgl2--image a))))
           (planes (lambda (a)
                     (and nl-webgl--sample a (nl-webgl--renderbuffer-p (aref a 0))
                          (plist-get (nl-webgl--renderbuffer-es3 (aref a 0)) :planes)))))
      (vector
       (and color
            (let ((p (funcall planes color)))
              (if p (aref (aref p nl-webgl--sample) 0) (aref ci 3))))
       (if ci (* (aref ci 7) w (aref ci 1)) 0)
       w w (aref image 1)
       (and di (let ((p (funcall planes (or depth both))))
                 (if p (aref (aref p nl-webgl--sample) 1) (aref di 4))))
       (cond ((and di (eql (aref di 2) nl-webgl-DEPTH_COMPONENT16)) 16)
             ((and di (nl-webgl--texture-p (aref (or depth both) 0))
                   (let ((level (nl-webgl2--level (aref (or depth both) 0) 0
                                                  (aref (or depth both) 2))))
                     (and level (eql (aref level 3) nl-webgl-UNSIGNED_SHORT))))
              16)
             (t 24))
       (and si (let ((p (funcall planes (or stencil both))))
                 (if p (aref (aref p nl-webgl--sample) 2) (aref si 5))))
       (cond ((not internal) nil)
             ((nl-webgl2--float-format-p internal) 'float)
             (t (nl-webgl--quant internal)))
       (and internal (not (nl-webgl2--opaque-format-p internal)))))))

(defun nl-webgl2--default-target (gl color)
  "Return the render target of the drawing buffer of GL; without COLOR when nil."
  (let ((w (nl-webgl--context-width gl))
        (h (nl-webgl--context-height gl))
        (plane (and nl-webgl--sample (nl-webgl--context-samples gl)
                    (aref (nl-webgl--context-samples gl) nl-webgl--sample))))
    (unless plane (nl-webgl--resolve gl))
    (vector (and color (if plane (aref plane 0) (nl-webgl--context-color gl)))
            (* (1- h) w) (- w) w h
            (if plane (aref plane 1) (nl-webgl--context-depth gl)) 24
            (if plane (aref plane 2) (nl-webgl--context-stencil gl)) nil
            (plist-get (nl-webgl--context-attributes gl) :alpha))))

(defun nl-webgl2--pass-target (gl i)
  "Return the draw target of GL for draw buffer I."
  (let ((fb (nl-webgl--context-framebuffer gl))
        (on (not (eql (nl-webgl2--draw-buffer gl i) nl-webgl-NONE))))
    (if fb
        (nl-webgl2--fb-target gl fb (and on (nl-webgl2--color fb i) i))
      (nl-webgl2--default-target gl on))))

(defun nl-webgl2--draw-target (gl)
  "`nl-webgl--target' for a WebGL 2 context."
  (nl-webgl2--pass-target
   gl (or nl-webgl2--pass (car (nl-webgl2--pass-list gl)) 0)))

(defun nl-webgl2--pass-list (gl)
  "Return the draw buffers of GL that have somewhere to draw."
  (let ((fb (nl-webgl--context-framebuffer gl)))
    (cl-loop for i below (if fb nl-webgl2--max-draw-buffers 1)
             when (and (not (eql (nl-webgl2--draw-buffer gl i) nl-webgl-NONE))
                       (or (not fb) (nl-webgl2--color fb i)))
             collect i)))

(defun nl-webgl2--sample-planes (gl)
  "Return the four [COLOR DEPTH STENCIL] of a multisampled draw of GL, or nil."
  (let ((fb (nl-webgl--context-framebuffer gl)))
    (if (not fb)
        (nl-webgl--context-samples gl)
      (and (nl-webgl2--multisampled-p fb)
           (let ((v (make-vector 4 nil)))
             (dotimes (k 4)
               (let ((nl-webgl--sample k))
                 (let ((target (nl-webgl2--draw-target gl)))
                   (aset v k (vector (aref target 0) (aref target 5) (aref target 7))))))
             v)))))

(defun nl-webgl2--multisampled-p (fb)
  "Non-nil when the complete framebuffer FB is multisampled."
  (let ((a (or (nl-webgl2--color fb 0) (nl-webgl--framebuffer-depth-stencil fb)
               (nl-webgl--framebuffer-depth fb) (nl-webgl2--color fb 1)
               (nl-webgl2--color fb 2) (nl-webgl2--color fb 3)
               (nl-webgl--framebuffer-stencil fb))))
    (and a (nl-webgl--renderbuffer-p (aref a 0))
         (plist-get (nl-webgl--renderbuffer-es3 (aref a 0)) :planes)
         t)))

(defun nl-webgl2--multisample-p (gl)
  "`nl-webgl--multisample-p' for a WebGL 2 context."
  (let ((fb (nl-webgl--context-framebuffer gl)))
    (if fb (nl-webgl2--multisampled-p fb)
      (and (nl-webgl--context-samples gl) t))))

(defun nl-webgl2--depth-planes (gl)
  "Return the depth and stencil vectors a draw of GL may write."
  (let* ((n (nl-webgl2--sample-planes gl))
         (list (if n (append n nil)
                 (let ((target (nl-webgl2--draw-target gl)))
                   (list (vector nil (aref target 5) (aref target 7)))))))
    (delq nil (cl-loop for p in list append (list (aref p 1) (aref p 2))))))

(defun nl-webgl2--passes (gl program draw)
  "Call DRAW, which draws with PROGRAM, once for each draw buffer of GL."
  (let* ((data (nl-webgl--program-es3 program))
         (list (nl-webgl2--pass-list gl)))
    (if (not (cdr list))
        (let ((nl-webgl2--pass (car list)))
          (when data (setcar (nl-webgl2--link-output data) (or (car list) 0)))
          (funcall draw))
      (let* ((planes (let ((nl-webgl2--pass (car list))) (nl-webgl2--depth-planes gl)))
             (before (mapcar #'copy-sequence planes))
             (first t))
        (dolist (i list)
          (unless first
            (cl-mapc #'cl-replace planes before))
          (setq first nil)
          (let ((nl-webgl2--pass i))
            (when data (setcar (nl-webgl2--link-output data) i))
            (funcall draw)))))))

(defun nl-webgl2-draw-buffers (gl buffers)
  "Say which colour attachments the outputs 0 to 3 are written to."
  (let* ((state (nl-webgl2--state gl))
         (fb (nl-webgl--context-framebuffer gl))
         (list (append buffers nil)))
    (cond
     ((not fb)
      (if (and (= (length list) 1) (memql (car list) (list nl-webgl-BACK nl-webgl-NONE)))
          (progn (setf (nl-webgl2--state-draw-buffer state) (car list)) nil)
        (nl-webgl--error gl nl-webgl-INVALID_OPERATION)))
     ((> (length list) 4) (nl-webgl--error gl nl-webgl-INVALID_VALUE))
     ((cl-loop for b in list for i from 0
               thereis (not (or (eql b nl-webgl-NONE)
                                (eql b (+ nl-webgl-COLOR_ATTACHMENT0 i)))))
      (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
     (t (let ((v (make-vector 4 nl-webgl-NONE)))
          (cl-loop for b in list for i from 0 do (aset v i b))
          (aset (nl-webgl2--extra fb) 3 v)
          nil)))))

(defun nl-webgl2-read-buffer (gl mode)
  "Say which colour attachment `read-pixels' and the copies read."
  (let* ((state (nl-webgl2--state gl))
         (fb (nl-webgl2--state-read-framebuffer state)))
    (cond (fb (if (or (eql mode nl-webgl-NONE) (nl-webgl2--color-index mode))
                  (progn (aset (nl-webgl2--extra fb) 4 mode) nil)
                (nl-webgl--error gl nl-webgl-INVALID_OPERATION)))
          ((memql mode (list nl-webgl-BACK nl-webgl-NONE))
           (setf (nl-webgl2--state-read-buffer state) mode)
           nil)
          (t (nl-webgl--error gl nl-webgl-INVALID_OPERATION)))))

(defun nl-webgl2--read-target (gl)
  "Return the target of GL that is read from, or record the error."
  (let ((fb (nl-webgl2--state-read-framebuffer (nl-webgl--context-es3 gl)))
        (mode (nl-webgl2--read-buffer gl))
        (nl-webgl--sample nil))
    (cond ((not fb) (nl-webgl2--default-target gl (not (eql mode nl-webgl-NONE))))
          ((and (= (nl-webgl2--status fb) nl-webgl-FRAMEBUFFER_COMPLETE)
                (nl-webgl2--multisampled-p fb))
           (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
          (t (let ((i (nl-webgl2--color-index mode)))
               (nl-webgl2--fb-target gl fb (and i (nl-webgl2--color fb i) i)))))))

;;;; Clearing.

(defun nl-webgl2--clear (gl mask)
  "`nl-webgl--clear' for a WebGL 2 context: every draw buffer."
  (let ((list (nl-webgl2--pass-list gl))
        (color (logand (nl-webgl--int mask) nl-webgl-COLOR_BUFFER_BIT)))
    (if (not (cdr list))
        (let ((nl-webgl2--pass (car list)))
          (nl-webgl--clear-target gl mask))
      (let ((first t))
        (dolist (i list)
          (let ((nl-webgl2--pass i))
            (nl-webgl--clear-target gl (if first mask color)))
          (setq first nil))))))

(defun nl-webgl2--cpu-takes (gl)
  "Before the CPU reads or writes pixels of GL, take them back from a back end."
  (when (nl-webgl--context-backend gl)
    (nl-webgl--sync gl 'drawing-buffer t)))

(defun nl-webgl2--clear-buffer (gl buffer drawbuffer values kind)
  "Do `clear-buffer-*v': clear BUFFER number DRAWBUFFER to VALUES of KIND."
  (nl-webgl2--state gl)
  (nl-webgl2--cpu-takes gl)
  (setq drawbuffer (nl-webgl--int drawbuffer))
  (let ((v (and values (nl-webgl--vector values 1)))
        (saved-color (copy-sequence (nl-webgl--context-clear-color gl)))
        (saved-depth (nl-webgl--context-clear-depth gl))
        (saved-stencil (nl-webgl--context-clear-stencil gl))
        (mask nil))
    (cond
     ((and (eql buffer nl-webgl-COLOR) (< -1 drawbuffer 4))
      (let ((c (nl-webgl--context-clear-color gl)))
        (dotimes (i 4)
          (aset c i (if (< i (length v)) (float (aref v i)) 0.0))))
      (setq mask nl-webgl-COLOR_BUFFER_BIT))
     ((and (eql buffer nl-webgl-DEPTH) (= drawbuffer 0) (eq kind 'float))
      (setf (nl-webgl--context-clear-depth gl) (nl-webgl--unit (aref v 0)))
      (setq mask nl-webgl-DEPTH_BUFFER_BIT))
     ((and (eql buffer nl-webgl-STENCIL) (= drawbuffer 0) (eq kind 'int))
      (setf (nl-webgl--context-clear-stencil gl) (nl-webgl--int (aref v 0)))
      (setq mask nl-webgl-STENCIL_BUFFER_BIT)))
    (if (not mask)
        (nl-webgl--error gl nl-webgl-INVALID_ENUM)
      (unwind-protect
          (unless (and (= mask nl-webgl-COLOR_BUFFER_BIT)
                       (not (memql drawbuffer (nl-webgl2--pass-list gl))))
            (let ((draw (lambda ()
                          (let ((nl-webgl2--pass
                                 (if (= mask nl-webgl-COLOR_BUFFER_BIT) drawbuffer
                                   (car (nl-webgl2--pass-list gl)))))
                            (nl-webgl--clear-target gl mask)))))
              (if (nl-webgl2--multisample-p gl)
                  (dotimes (k 4)
                    (let ((nl-webgl--sample k)) (funcall draw)))
                (funcall draw))
              (unless (nl-webgl--context-framebuffer gl)
                (when (nl-webgl--context-samples gl)
                  (setf (nl-webgl--context-unresolved gl) t)))))
        (cl-replace (nl-webgl--context-clear-color gl) saved-color)
        (setf (nl-webgl--context-clear-depth gl) saved-depth
              (nl-webgl--context-clear-stencil gl) saved-stencil))
      nil)))

(defun nl-webgl2-clear-bufferfv (gl buffer drawbuffer values)
  "Clear a float colour buffer or the depth buffer."
  (nl-webgl2--clear-buffer gl buffer drawbuffer values 'float))
(defun nl-webgl2-clear-bufferiv (gl buffer drawbuffer values)
  "Clear the stencil buffer."
  (nl-webgl2--clear-buffer gl buffer drawbuffer values 'int))
(defun nl-webgl2-clear-bufferuiv (gl buffer drawbuffer values)
  "Clear an unsigned integer buffer, of which there are none."
  (nl-webgl2--clear-buffer gl buffer drawbuffer values 'uint))

(defun nl-webgl2-clear-bufferfi (gl buffer drawbuffer depth stencil)
  "Clear the depth and stencil buffers to DEPTH and STENCIL."
  (nl-webgl2--state gl)
  (if (not (and (eql buffer nl-webgl-DEPTH_STENCIL) (eql drawbuffer 0)))
      (nl-webgl--error gl nl-webgl-INVALID_ENUM)
    (nl-webgl2--clear-buffer gl nl-webgl-DEPTH 0 (vector depth) 'float)
    (nl-webgl2--clear-buffer gl nl-webgl-STENCIL 0 (vector stencil) 'int)))

(defun nl-webgl2-invalidate-framebuffer (gl target _attachments)
  "Accept that the contents of the framebuffer at TARGET are not needed."
  (nl-webgl2--state gl)
  (nl-webgl2--bound-framebuffer gl target)
  nil)

(defun nl-webgl2-invalidate-sub-framebuffer (gl target attachments &rest _box)
  "Like `nl-webgl2-invalidate-framebuffer'."
  (nl-webgl2-invalidate-framebuffer gl target attachments))

;;;; Blitting.

(defun nl-webgl2--resolved (planes i float)
  "Return the average at I of the colour of the four PLANES; FLOAT says their kind."
  (let ((a (aref (aref (aref planes 0) 0) i)) (b (aref (aref (aref planes 1) 0) i))
        (c (aref (aref (aref planes 2) 0) i)) (d (aref (aref (aref planes 3) 0) i)))
    (cond (float (let ((v (vector 0.0 0.0 0.0 0.0)))
                   (dotimes (k 4)
                     (aset v k (* 0.25 (+ (aref a k) (aref b k) (aref c k) (aref d k)))))
                   v))
          ((and (= a b) (= a c) (= a d)) a)
          (t (let ((value 0))
               (dolist (shift '(0 8 16 24))
                 (setq value (logior value
                                     (ash (ash (+ (logand (ash a (- shift)) 255)
                                                  (logand (ash b (- shift)) 255)
                                                  (logand (ash c (- shift)) 255)
                                                  (logand (ash d (- shift)) 255)
                                                  2)
                                               -2)
                                          shift))))
               value)))))

(defun nl-webgl2--mix (p q f)
  "Return the colour F of the way from P to Q."
  (if (vectorp p)
      (let ((v (vector 0.0 0.0 0.0 0.0)))
        (dotimes (k 4) (aset v k (+ (aref p k) (* f (- (aref q k) (aref p k))))))
        v)
    (let ((value 0))
      (dolist (shift '(0 8 16 24))
        (let ((x (logand (ash p (- shift)) 255))
              (y (logand (ash q (- shift)) 255)))
          (setq value (logior value (ash (round (+ x (* f (- y x)))) shift)))))
      value)))

(defun nl-webgl2--convert-texel (p from to)
  "Return the texel P of the quantization FROM as one of TO."
  (cond ((eq (eq from 'float) (eq to 'float)) p)
        ((eq to 'float) (vector (/ (ash p -24) 255.0) (/ (logand (ash p -16) 255) 255.0)
                                (/ (logand (ash p -8) 255) 255.0) (/ (logand p 255) 255.0)))
        (t (logior (ash (nl-webgl--byte (aref p 0)) 24) (ash (nl-webgl--byte (aref p 1)) 16)
                   (ash (nl-webgl--byte (aref p 2)) 8) (nl-webgl--byte (aref p 3))))))

(defun nl-webgl2--source-planes (gl)
  "Return (COLOR-PLANES . DEPTH-PLANES) of a multisampled read framebuffer of GL."
  (let ((fb (nl-webgl2--state-read-framebuffer (nl-webgl--context-es3 gl))))
    (if (not fb)
        (let ((s (nl-webgl--context-samples gl))) (and s (cons s s)))
      (and (= (nl-webgl2--status fb) nl-webgl-FRAMEBUFFER_COMPLETE)
           (nl-webgl2--multisampled-p fb)
           (let ((color (let ((i (nl-webgl2--color-index (nl-webgl2--read-buffer gl))))
                          (and i (nl-webgl2--color fb i))))
                 (depth (or (nl-webgl--framebuffer-depth-stencil fb)
                            (nl-webgl--framebuffer-depth fb))))
             (cons (and color (plist-get (nl-webgl--renderbuffer-es3 (aref color 0)) :planes))
                   (and depth
                        (plist-get (nl-webgl--renderbuffer-es3 (aref depth 0)) :planes))))))))

(defun nl-webgl2--backend-blits (gl mask src dst)
  "Offer a checked blit of GL to its back end; non-nil if it did it."
  (let* ((backend (nl-webgl--context-backend gl))
         (blit (and backend (nl-webgl--backend-blit backend))))
    (and blit (funcall blit gl mask src dst))))

(defun nl-webgl2-blit-framebuffer (gl sx0 sy0 sx1 sy1 dx0 dy0 dx1 dy1 mask filter)
  "Copy a rectangle of the read framebuffer into the draw framebuffer."
  (nl-webgl2--state gl)
  (setq sx0 (nl-webgl--int sx0) sy0 (nl-webgl--int sy0)
        sx1 (nl-webgl--int sx1) sy1 (nl-webgl--int sy1)
        dx0 (nl-webgl--int dx0) dy0 (nl-webgl--int dy0)
        dx1 (nl-webgl--int dx1) dy1 (nl-webgl--int dy1)
        mask (nl-webgl--int mask))
  (let* ((depth-bits (logior nl-webgl-DEPTH_BUFFER_BIT nl-webgl-STENCIL_BUFFER_BIT))
         (planes (nl-webgl2--source-planes gl))
         (nl-webgl--sample nil))
    (cond
     ((/= 0 (logand mask (lognot (logior depth-bits nl-webgl-COLOR_BUFFER_BIT))))
      (nl-webgl--error gl nl-webgl-INVALID_VALUE))
     ((not (memql filter (list nl-webgl-NEAREST nl-webgl-LINEAR)))
      (nl-webgl--error gl nl-webgl-INVALID_ENUM))
     ((and (/= 0 (logand mask depth-bits)) (not (eql filter nl-webgl-NEAREST)))
      (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
     ;; A resolve does not scale or move.
     ((and planes (not (and (= sx0 dx0) (= sy0 dy0) (= sx1 dx1) (= sy1 dy1))))
      (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
     ((let ((fb (nl-webgl--context-framebuffer gl)))
        (if fb (and (= (nl-webgl2--status fb) nl-webgl-FRAMEBUFFER_COMPLETE)
                    (nl-webgl2--multisampled-p fb))
          (nl-webgl--context-samples gl)))
      (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
     (t
      (let ((from (if (car planes)
                      ;; The attributes of the source, from its first sample.
                      (let ((nl-webgl--sample 0))
                        (if (nl-webgl2--state-read-framebuffer (nl-webgl--context-es3 gl))
                            (let* ((fb (nl-webgl2--state-read-framebuffer
                                        (nl-webgl--context-es3 gl)))
                                   (i (nl-webgl2--color-index (nl-webgl2--read-buffer gl))))
                              (nl-webgl2--fb-target gl fb i))
                          (nl-webgl2--default-target gl t)))
                    (let ((fb (nl-webgl2--state-read-framebuffer (nl-webgl--context-es3 gl))))
                      (if (not fb)
                          (nl-webgl2--default-target gl t)
                        (let ((i (nl-webgl2--color-index (nl-webgl2--read-buffer gl))))
                          (nl-webgl2--fb-target gl fb (and i (nl-webgl2--color fb i) i)))))))
            (passes (nl-webgl2--pass-list gl))
            (done-depth nil))
        (when (and from
                   (not (nl-webgl2--backend-blits
                         gl mask (list sx0 sy0 sx1 sy1) (list dx0 dy0 dx1 dy1))))
          (nl-webgl2--cpu-takes gl)
          (dolist (pass (or passes (list 0)))
            (let ((to (nl-webgl2--pass-target gl pass)))
              (when to
                (nl-webgl2--blit gl from to planes
                                 (vector sx0 sy0 sx1 sy1) (vector dx0 dy0 dx1 dy1)
                                 (logand mask (if done-depth nl-webgl-COLOR_BUFFER_BIT -1))
                                 (eql filter nl-webgl-LINEAR))
                (setq done-depth t))))
          (unless (nl-webgl--context-framebuffer gl)
            (nl-webgl--discard gl 'drawing-buffer)))
        nil)))))

(defun nl-webgl2--blit (gl from to planes src dst mask linear)
  "Copy the pixels MASK names from the target FROM to the target TO of GL."
  (let* ((w (- (aref dst 2) (aref dst 0)))
         (h (- (aref dst 3) (aref dst 1)))
         (scale-x (if (= w 0) 0.0 (/ (float (- (aref src 2) (aref src 0))) w)))
         (scale-y (if (= h 0) 0.0 (/ (float (- (aref src 3) (aref src 1))) h)))
         (bounds (nl-webgl--bounds gl to))
         (sw (aref from 3))
         (sh (aref from 4))
         (color (and (/= 0 (logand mask nl-webgl-COLOR_BUFFER_BIT)) (aref from 0) (aref to 0)))
         (depth (and (/= 0 (logand mask nl-webgl-DEPTH_BUFFER_BIT)) (aref from 5) (aref to 5)))
         (stencil (and (/= 0 (logand mask nl-webgl-STENCIL_BUFFER_BIT))
                       (aref from 7) (aref to 7)))
         (resolve (car planes))
         ;; The source may be the destination.
         (cs (and color (not resolve) (copy-sequence (aref from 0))))
         (ds (and depth (copy-sequence (aref from 5))))
         (ss (and stencil (copy-sequence (aref from 7))))
         (x0 (max (min (aref dst 0) (aref dst 2)) (nth 0 bounds)))
         (x1 (min (max (aref dst 0) (aref dst 2)) (nth 2 bounds)))
         (y0 (max (min (aref dst 1) (aref dst 3)) (nth 1 bounds)))
         (y1 (min (max (aref dst 1) (aref dst 3)) (nth 3 bounds))))
    (cl-loop
     for y from y0 below y1 do
     (cl-loop
      for x from x0 below x1 do
      (let* ((u (+ (aref src 0) (* (- (+ x 0.5) (aref dst 0)) scale-x)))
             (v (+ (aref src 1) (* (- (+ y 0.5) (aref dst 1)) scale-y)))
             (sx (floor u))
             (sy (floor v)))
        (when (and (< -1 sx sw) (< -1 sy sh))
          (let ((at (+ sx (* sy sw)))
                (cat (+ (aref from 1) (* sy (aref from 2)) sx))
                (to-at (+ x (* y (aref to 3)))))
            (when color
              (let ((p (cond
                        (resolve
                         ;; The planes of the drawing buffer have its row order.
                         (nl-webgl2--resolved resolve cat (eq (aref from 8) 'float)))
                        (linear
                         (let* ((fu (- u 0.5)) (fv (- v 0.5))
                                (i (floor fu)) (j (floor fv))
                                (a (- fu i)) (b (- fv j))
                                (i0 (max 0 (min (1- sw) i))) (i1 (max 0 (min (1- sw) (1+ i))))
                                (j0 (max 0 (min (1- sh) j))) (j1 (max 0 (min (1- sh) (1+ j))))
                                (get (lambda (i j)
                                       (aref cs (+ (aref from 1) (* j (aref from 2)) i)))))
                           (nl-webgl2--mix
                            (nl-webgl2--mix (funcall get i0 j0) (funcall get i1 j0) a)
                            (nl-webgl2--mix (funcall get i0 j1) (funcall get i1 j1) a)
                            b)))
                        (t (aref cs cat)))))
                (setq p (nl-webgl2--convert-texel p (aref from 8) (aref to 8)))
                (unless (or (aref to 9) (vectorp p))
                  (setq p (logior p 255)))
                (aset (aref to 0) (+ (aref to 1) (* y (aref to 2)) x) p)))
            (when depth
              (let ((z (if (cdr planes) (aref (aref (aref (cdr planes) 0) 1) at) (aref ds at))))
                (aset (aref to 5) to-at
                      (cond ((= (aref from 6) (aref to 6)) z)
                            ((> (aref to 6) (aref from 6)) (ash z 8))
                            (t (ash z -8))))))
            (when stencil
              (aset (aref to 7) to-at
                    (if (cdr planes) (aref (aref (aref (cdr planes) 0) 2) at)
                      (aref ss at)))))))))))

(provide 'nl-webgl2-fbo)
;;; nl-webgl2-fbo.el ends here
