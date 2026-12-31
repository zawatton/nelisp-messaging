;;; nl-webgl-texture.el --- textures and sampling -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; Every texel is stored as one #xRRGGBBAA fixnum, rows from t = 0.  A level is
;; [WIDTH HEIGHT FORMAT TYPE TEXELS].  Filtering is in integers with 8 bit
;; weights, so sampling allocates nothing but the coordinate floats.

;;; Code:

(require 'nl-webgl-core)
(require 'nl-webgl-buffer)

(defconst nl-webgl--levels 13 "Number of mipmap levels of a 4096 texture.")

(defconst nl-webgl--unit-table
  (let ((v (make-vector 256 0.0)) (i 0))
    (while (< i 256)
      (aset v i (/ i 255.0))
      (setq i (1+ i)))
    v)
  "The floats 0/255 to 255/255.")

;;;; Images.

(cl-defstruct (nl-webgl--image (:constructor nl-webgl--image-make) (:copier nil))
  "A picture to upload: straight alpha, row 0 at the top."
  width height pixels)

(defun nl-webgl-image (width height pixels)
  "Return an image source of WIDTH by HEIGHT from a vector PIXELS.
PIXELS holds #xRRGGBBAA values with straight alpha, row 0 at the top, as the
pixel vector of an nl-canvas picture."
  (unless (and (integerp width) (integerp height)
               (<= 0 width nl-webgl-max-size) (<= 0 height nl-webgl-max-size)
               (vectorp pixels) (= (length pixels) (* width height)))
    (nl-webgl--fail "bad image source"))
  (nl-webgl--image-make :width width :height height :pixels pixels))

;;;; Objects and binding.

(defun nl-webgl-create-texture (gl)
  "Return a new texture object."
  (nl-webgl--check gl)
  (nl-webgl--texture-make :owner gl))

(defun nl-webgl-is-texture (gl texture)
  "Non-nil when TEXTURE is a bound, undeleted texture of GL."
  (nl-webgl--check gl)
  (and (nl-webgl--texture-p texture) (eq (nl-webgl--texture-owner texture) gl)
       (not (nl-webgl--texture-deleted texture))
       (and (nl-webgl--texture-target texture) t)))

(defun nl-webgl-active-texture (gl unit)
  "Make the texture unit UNIT (TEXTURE0 + n) active."
  (nl-webgl--check gl)
  (if (and (integerp unit)
           (< (1- nl-webgl-TEXTURE0) unit (+ nl-webgl-TEXTURE0 nl-webgl-max-units)))
      (progn (setf (nl-webgl--context-active-unit gl) (- unit nl-webgl-TEXTURE0)) nil)
    (nl-webgl--error gl nl-webgl-INVALID_ENUM)))

(declare-function nl-webgl2--tex-image-2d "nl-webgl2-texture")
(declare-function nl-webgl2--tex-sub-image-2d "nl-webgl2-texture")
(declare-function nl-webgl2--generate-mipmap "nl-webgl2-texture")
(declare-function nl-webgl2--tex-parameter "nl-webgl2-texture")
(declare-function nl-webgl2--tex-parameter-1 "nl-webgl2-texture")
(declare-function nl-webgl2--unbind-texture "nl-webgl2-texture")
(declare-function nl-webgl2--describe "nl-webgl2-texture")
(declare-function nl-webgl2--units "nl-webgl2-texture")
(declare-function nl-webgl2--get-tex-parameter "nl-webgl2-texture")
(declare-function nl-webgl--detach "nl-webgl-fbo")

(defun nl-webgl-bind-texture (gl target texture)
  "Bind TEXTURE, or nil, to TARGET of the active unit."
  (nl-webgl--check gl)
  (cond
   ((not (or (memql target (list nl-webgl-TEXTURE_2D nl-webgl-TEXTURE_CUBE_MAP))
             (and (nl-webgl--context-es3 gl)
                  (memql target (list #x806F #x8C1A))))) ; 3D, 2D_ARRAY
    (nl-webgl--error gl nl-webgl-INVALID_ENUM))
   ((and texture (not (nl-webgl--owned gl texture #'nl-webgl--texture-p))) nil)
   ((and texture (nl-webgl--texture-target texture)
         (/= (nl-webgl--texture-target texture) target))
    (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
   (t (when (and texture (not (nl-webgl--texture-target texture)))
        (let* ((cube (= target nl-webgl-TEXTURE_CUBE_MAP))
               (faces (make-vector (if cube 6 1) nil)))
          (dotimes (i (length faces))
            (aset faces i (make-vector nl-webgl--levels nil)))
          (setf (nl-webgl--texture-target texture) target
                (nl-webgl--texture-faces texture) faces)))
      (aset (cond ((= target nl-webgl-TEXTURE_2D) (nl-webgl--context-units2d gl))
                  ((= target nl-webgl-TEXTURE_CUBE_MAP) (nl-webgl--context-unitscube gl))
                  (t (nl-webgl2--units gl target)))
            (nl-webgl--context-active-unit gl) texture)
      nil)))

(defun nl-webgl-delete-texture (gl texture)
  "Delete TEXTURE, unbinding it and detaching it from the bound framebuffer."
  (nl-webgl--check gl)
  (when (and texture (nl-webgl--texture-p texture) (eq (nl-webgl--texture-owner texture) gl)
             (not (nl-webgl--texture-deleted texture)))
    (nl-webgl--release gl texture)
    (setf (nl-webgl--texture-deleted texture) t)
    (dotimes (i nl-webgl-max-units)
      (when (eq (aref (nl-webgl--context-units2d gl) i) texture)
        (aset (nl-webgl--context-units2d gl) i nil))
      (when (eq (aref (nl-webgl--context-unitscube gl) i) texture)
        (aset (nl-webgl--context-unitscube gl) i nil)))
    (if (nl-webgl--context-es3 gl)
        (progn (nl-webgl2--unbind-texture gl texture)
               (nl-webgl--detach gl texture))
      (let ((fb (nl-webgl--context-framebuffer gl)))
        (when fb
          (when (eq (aref (or (nl-webgl--framebuffer-color fb) [nil]) 0) texture)
            (setf (nl-webgl--framebuffer-color fb) nil)))))
    nil))

(defun nl-webgl--bound-texture (gl target)
  "Return (TEXTURE . FACE) for an image TARGET of GL, or record the error."
  (let ((face (cond ((eql target nl-webgl-TEXTURE_2D) 0)
                    ((and (integerp target)
                          (<= nl-webgl-TEXTURE_CUBE_MAP_POSITIVE_X target
                              nl-webgl-TEXTURE_CUBE_MAP_NEGATIVE_Z))
                     (- target nl-webgl-TEXTURE_CUBE_MAP_POSITIVE_X)))))
    (if (not face)
        (nl-webgl--error gl nl-webgl-INVALID_ENUM)
      (let ((texture (aref (if (eql target nl-webgl-TEXTURE_2D)
                               (nl-webgl--context-units2d gl)
                             (nl-webgl--context-unitscube gl))
                           (nl-webgl--context-active-unit gl))))
        (if texture (cons texture face)
          (nl-webgl--error gl nl-webgl-INVALID_OPERATION))))))

;;;; Pixel store.

(defun nl-webgl-pixel-storei (gl pname value)
  "Set the pixel storage parameter PNAME to VALUE."
  (nl-webgl--check gl)
  (cond
   ((or (eql pname nl-webgl-PACK_ALIGNMENT) (eql pname nl-webgl-UNPACK_ALIGNMENT))
    (if (not (memql value '(1 2 4 8)))
        (nl-webgl--error gl nl-webgl-INVALID_VALUE)
      (if (= pname nl-webgl-PACK_ALIGNMENT)
          (setf (nl-webgl--context-pack-alignment gl) value)
        (setf (nl-webgl--context-unpack-alignment gl) value))
      nil))
   ((eql pname nl-webgl-UNPACK_FLIP_Y_WEBGL)
    (setf (nl-webgl--context-flip-y gl) (and value (not (eql value 0)) t)) nil)
   ((eql pname nl-webgl-UNPACK_PREMULTIPLY_ALPHA_WEBGL)
    (setf (nl-webgl--context-premultiply gl) (and value (not (eql value 0)) t)) nil)
   ((eql pname nl-webgl-UNPACK_COLORSPACE_CONVERSION_WEBGL)
    (if (memql value (list nl-webgl-NONE nl-webgl-BROWSER_DEFAULT_WEBGL))
        (progn (setf (nl-webgl--context-colorspace gl) value) nil)
      (nl-webgl--error gl nl-webgl-INVALID_VALUE)))
   (t (nl-webgl--error gl nl-webgl-INVALID_ENUM))))

;;;; Uploading.

(defun nl-webgl--format-p (format)
  "Non-nil when FORMAT is a texture format of WebGL 1."
  (memql format (list nl-webgl-ALPHA nl-webgl-RGB nl-webgl-RGBA nl-webgl-LUMINANCE
                      nl-webgl-LUMINANCE_ALPHA)))

(defconst nl-webgl-UNSIGNED_INT_24_8_WEBGL #x84FA)

(defun nl-webgl--depth-format-p (format)
  "Non-nil when FORMAT is one of WEBGL_depth_texture."
  (memql format (list nl-webgl-DEPTH_COMPONENT nl-webgl-DEPTH_STENCIL)))

(defun nl-webgl--enabled-p (gl name)
  "Non-nil when the extension NAME of GL has been asked for."
  (member name (nl-webgl--context-extensions gl)))

(defun nl-webgl--combination (gl format type)
  "Non-nil when TYPE goes with FORMAT; record the GL error of GL otherwise."
  (cond ((and (nl-webgl--depth-format-p format)
              (nl-webgl--enabled-p gl "WEBGL_depth_texture"))
         (or (if (= format nl-webgl-DEPTH_STENCIL)
                 (eql type nl-webgl-UNSIGNED_INT_24_8_WEBGL)
               (memql type (list nl-webgl-UNSIGNED_SHORT nl-webgl-UNSIGNED_INT)))
             (nl-webgl--error gl nl-webgl-INVALID_OPERATION)))
        ((not (nl-webgl--format-p format)) (nl-webgl--error gl nl-webgl-INVALID_ENUM))
        ((and (eql type nl-webgl-FLOAT) (nl-webgl--enabled-p gl "OES_texture_float")) t)
        ((eql type nl-webgl-UNSIGNED_BYTE) t)
        ((eql type nl-webgl-UNSIGNED_SHORT_5_6_5)
         (or (= format nl-webgl-RGB) (nl-webgl--error gl nl-webgl-INVALID_OPERATION)))
        ((or (eql type nl-webgl-UNSIGNED_SHORT_4_4_4_4)
             (eql type nl-webgl-UNSIGNED_SHORT_5_5_5_1))
         (or (= format nl-webgl-RGBA) (nl-webgl--error gl nl-webgl-INVALID_OPERATION)))
        (t (nl-webgl--error gl nl-webgl-INVALID_ENUM))))

(defun nl-webgl--components (format)
  "Return the number of bytes per texel of FORMAT with UNSIGNED_BYTE."
  (cond ((= format nl-webgl-RGBA) 4)
        ((= format nl-webgl-RGB) 3)
        ((= format nl-webgl-LUMINANCE_ALPHA) 2)
        (t 1)))

(defun nl-webgl--expand (format r g b a)
  "Return the texel a FORMAT texture makes of the colour R G B A."
  (cond ((= format nl-webgl-RGBA) (logior (ash r 24) (ash g 16) (ash b 8) a))
        ((= format nl-webgl-RGB) (logior (ash r 24) (ash g 16) (ash b 8) 255))
        ((= format nl-webgl-ALPHA) a)
        ((= format nl-webgl-LUMINANCE) (logior (ash r 24) (ash r 16) (ash r 8) 255))
        (t (logior (ash r 24) (ash r 16) (ash r 8) a))))

(defun nl-webgl--premultiply (p)
  "Return the texel P with its colours multiplied by its alpha."
  (let ((a (logand p 255)))
    (logior (ash (/ (+ (* (ash p -24) a) 127) 255) 24)
            (ash (/ (+ (* (logand (ash p -16) 255) a) 127) 255) 16)
            (ash (/ (+ (* (logand (ash p -8) 255) a) 127) 255) 8)
            a)))

(defun nl-webgl--unpack (gl width height format type source)
  "Return the texels of a WIDTH by HEIGHT upload from SOURCE, or nil.
SOURCE is a typed array, a unibyte string, or nil for zeros.  Records the GL
error of GL when SOURCE does not fit."
  (let ((out (make-vector (* width height) 0)))
    (if (null source)
        ;; A null upload is zero filled; formats without alpha read as opaque.
        (progn (fillarray out (nl-webgl--expand format 0 0 0 0)) out)
      (let* ((bytes (eql type nl-webgl-UNSIGNED_BYTE))
             (data (cond ((and bytes (stringp source) (not (multibyte-string-p source))) source)
                         ((and (nl-webgl-array-p source)
                               (eql (nl-webgl--array-type source)
                                    (if bytes nl-webgl-UNSIGNED_BYTE nl-webgl-UNSIGNED_SHORT)))
                          (nl-webgl--array-data source))))
             (per (if bytes (nl-webgl--components format) 1))
             (unit (if bytes 1 2))
             (row (* width per unit))
             (align (nl-webgl--context-unpack-alignment gl))
             (stride (/ (* align (/ (+ row (1- align)) align)) unit)))
        (cond
         ((not data) (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
         ((and (> height 0) (< (length data) (+ (* stride (1- height)) (* width per))))
          (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
         (t
          (let ((flip (nl-webgl--context-flip-y gl))
                (pre (nl-webgl--context-premultiply gl))
                (y 0))
            (while (< y height)
              (let ((at (* stride y))
                    (to (* width (if flip (- height 1 y) y)))
                    (x 0))
                (while (< x width)
                  (let ((p (cond
                            ((not bytes)
                             (let ((v (aref data (+ at x))))
                               (cond ((eql type nl-webgl-UNSIGNED_SHORT_5_6_5)
                                      (let ((r (ash v -11)) (g (logand (ash v -5) 63))
                                            (b (logand v 31)))
                                        (logior (ash (logior (ash r 3) (ash r -2)) 24)
                                                (ash (logior (ash g 2) (ash g -4)) 16)
                                                (ash (logior (ash b 3) (ash b -2)) 8)
                                                255)))
                                     ((eql type nl-webgl-UNSIGNED_SHORT_4_4_4_4)
                                      (logior (ash (* 17 (ash v -12)) 24)
                                              (ash (* 17 (logand (ash v -8) 15)) 16)
                                              (ash (* 17 (logand (ash v -4) 15)) 8)
                                              (* 17 (logand v 15))))
                                     (t (let ((r (ash v -11)) (g (logand (ash v -6) 31))
                                              (b (logand (ash v -1) 31)))
                                          (logior (ash (logior (ash r 3) (ash r -2)) 24)
                                                  (ash (logior (ash g 3) (ash g -2)) 16)
                                                  (ash (logior (ash b 3) (ash b -2)) 8)
                                                  (* 255 (logand v 1))))))))
                            ((= per 4)
                             (let ((i (+ at (* x 4))))
                               (logior (ash (aref data i) 24) (ash (aref data (+ i 1)) 16)
                                       (ash (aref data (+ i 2)) 8) (aref data (+ i 3)))))
                            ((= per 3)
                             (let ((i (+ at (* x 3))))
                               (logior (ash (aref data i) 24) (ash (aref data (+ i 1)) 16)
                                       (ash (aref data (+ i 2)) 8) 255)))
                            ((= per 2)
                             (let ((i (+ at (* x 2))))
                               (nl-webgl--expand format (aref data i) 0 0 (aref data (+ i 1)))))
                            (t (let ((v (aref data (+ at x))))
                                 (nl-webgl--expand format v v v v))))))
                    (aset out (+ to x) (if pre (nl-webgl--premultiply p) p)))
                  (setq x (1+ x))))
              (setq y (1+ y)))
            out)))))))

(defun nl-webgl--float-texel (format r g b a)
  "Return the float texel a FORMAT texture makes of R G B A."
  (cond ((= format nl-webgl-RGBA) (vector r g b a))
        ((= format nl-webgl-RGB) (vector r g b 1.0))
        ((= format nl-webgl-ALPHA) (vector 0.0 0.0 0.0 a))
        ((= format nl-webgl-LUMINANCE) (vector r r r 1.0))
        (t (vector r r r a))))

(defun nl-webgl--unpack-float (gl width height format source)
  "Return the float texels of a WIDTH by HEIGHT upload from SOURCE, or nil."
  (let ((out (make-vector (* width height) nil))
        (per (cond ((= format nl-webgl-RGBA) 4) ((= format nl-webgl-RGB) 3)
                   ((= format nl-webgl-LUMINANCE_ALPHA) 2) (t 1))))
    (if (not source)
        (let ((zero (nl-webgl--float-texel format 0.0 0.0 0.0 0.0)))
          (fillarray out zero)
          out)
      (let* ((data (and (nl-webgl-array-p source)
                        (eql (nl-webgl--array-type source) nl-webgl-FLOAT)
                        (nl-webgl--array-data source)))
             (row (* width per 4))
             (align (nl-webgl--context-unpack-alignment gl))
             (stride (/ (* align (/ (+ row (1- align)) align)) 4))
             (flip (nl-webgl--context-flip-y gl))
             (pre (nl-webgl--context-premultiply gl)))
        (cond
         ((not data) (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
         ((and (> height 0) (< (length data) (+ (* stride (1- height)) (* width per))))
          (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
         (t
          (dotimes (y height)
            (dotimes (x width)
              (let* ((i (+ (* stride y) (* x per)))
                     (c0 (float (aref data i)))
                     (r c0) (g 0.0) (b 0.0) (a 1.0))
                (cond ((= per 4) (setq g (float (aref data (+ i 1)))
                                       b (float (aref data (+ i 2)))
                                       a (float (aref data (+ i 3)))))
                      ((= per 3) (setq g (float (aref data (+ i 1)))
                                       b (float (aref data (+ i 2)))))
                      ((= per 2) (setq a (float (aref data (+ i 1)))))
                      ((= format nl-webgl-ALPHA) (setq a c0)))
                (when pre (setq r (* r a) g (* g a) b (* b a)))
                (aset out (+ (* width (if flip (- height 1 y) y)) x)
                      (nl-webgl--float-texel format r g b a)))))
          out))))))

(defun nl-webgl--unpack-depth (gl width height type source)
  "Return (DEPTHS . STENCILS) of a WIDTH by HEIGHT upload from SOURCE, or nil."
  (let* ((n (* width height))
         (depth (make-vector n 0))
         (stencil (and (eql type nl-webgl-UNSIGNED_INT_24_8_WEBGL) (make-vector n 0)))
         (data (and source (nl-webgl-array-p source)
                    (eql (nl-webgl--array-type source)
                         (if (eql type nl-webgl-UNSIGNED_SHORT) nl-webgl-UNSIGNED_SHORT
                           nl-webgl-UNSIGNED_INT))
                    (nl-webgl--array-data source))))
    (cond
     ((not source) (cons depth stencil))
     ((or (not data) (< (length data) n)) (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
     (t (dotimes (i n)
          (let ((v (aref data i)))
            (cond (stencil (aset depth i (ash v -8)) (aset stencil i (logand v 255)))
                  ((eql type nl-webgl-UNSIGNED_INT) (aset depth i (ash v -8)))
                  (t (aset depth i v)))))
        (cons depth stencil)))))

(defun nl-webgl--unpack-image (gl image format type)
  "Return the texels of IMAGE as a FORMAT and TYPE texture of GL."
  (let* ((width (nl-webgl--image-width image))
         (height (nl-webgl--image-height image))
         (source (nl-webgl--image-pixels image))
         (flip (nl-webgl--context-flip-y gl))
         (pre (nl-webgl--context-premultiply gl))
         (out (make-vector (* width height) 0))
         (y 0))
    (while (< y height)
      (let ((from (* width y))
            (to (* width (if flip (- height 1 y) y)))
            (x 0))
        (while (< x width)
          (let ((p (aref source (+ from x))))
            (unless (integerp p) (nl-webgl--fail "image pixels must be integers"))
            (setq p (nl-webgl--expand format (logand (ash p -24) 255) (logand (ash p -16) 255)
                                      (logand (ash p -8) 255) (logand p 255)))
            (when pre (setq p (nl-webgl--premultiply p)))
            (aset out (+ to x)
                  (if (eql type nl-webgl-FLOAT)
                      (vector (/ (ash p -24) 255.0) (/ (logand (ash p -16) 255) 255.0)
                              (/ (logand (ash p -8) 255) 255.0) (/ (logand p 255) 255.0))
                    (nl-webgl--quantize-texel p type))))
          (setq x (1+ x))))
      (setq y (1+ y)))
    out))

(defun nl-webgl--quantize-channel (v max)
  "Return V (0..255) rounded to a multiple of 1/MAX, again in 0..255."
  (/ (+ (* (/ (+ (* v max) 127) 255) 255) (/ max 2)) max))

(defun nl-webgl--quantize-texel (p type)
  "Return the texel P with the precision of TYPE."
  (if (eql type nl-webgl-UNSIGNED_BYTE) p
    (let ((r (ash p -24)) (g (logand (ash p -16) 255))
          (b (logand (ash p -8) 255)) (a (logand p 255)))
      (cond ((eql type nl-webgl-UNSIGNED_SHORT_5_6_5)
             (setq r (nl-webgl--quantize-channel r 31) g (nl-webgl--quantize-channel g 63)
                   b (nl-webgl--quantize-channel b 31)))
            ((eql type nl-webgl-UNSIGNED_SHORT_4_4_4_4)
             (setq r (nl-webgl--quantize-channel r 15) g (nl-webgl--quantize-channel g 15)
                   b (nl-webgl--quantize-channel b 15) a (nl-webgl--quantize-channel a 15)))
            (t (setq r (nl-webgl--quantize-channel r 31) g (nl-webgl--quantize-channel g 31)
                     b (nl-webgl--quantize-channel b 31) a (if (< a 128) 0 255))))
      (logior (ash r 24) (ash g 16) (ash b 8) a))))

(defun nl-webgl--pot-p (n)
  "Non-nil when N is zero or a power of two."
  (= (logand n (1- n)) 0))

(defun nl-webgl--size-ok (gl target level width height border)
  "Check the LEVEL, WIDTH, HEIGHT and BORDER of an image for TARGET of GL."
  (cond ((or (< level 0) (>= level nl-webgl--levels) (< width 0) (< height 0)
             (> width (ash nl-webgl-max-size (- level)))
             (> height (ash nl-webgl-max-size (- level)))
             (/= border 0)
             (and (/= target nl-webgl-TEXTURE_2D) (/= width height))
             (and (> level 0) (not (and (nl-webgl--pot-p width) (nl-webgl--pot-p height)))))
         (nl-webgl--error gl nl-webgl-INVALID_VALUE))
        (t t)))

(defun nl-webgl--store-level (bound level width height format type texels &optional stencil)
  "Store TEXELS as LEVEL of the (TEXTURE . FACE) pair BOUND."
  (nl-webgl--sync (nl-webgl--texture-owner (car bound)) (car bound) t)
  (let ((texture (car bound)))
    (aset (aref (nl-webgl--texture-faces texture) (cdr bound)) level
          (vector width height format type texels stencil))
    (setf (nl-webgl--texture-cache texture) nil)
    nil))

(defun nl-webgl-tex-image-2d (gl target level internalformat &rest args)
  "Define a texture image.
ARGS is WIDTH HEIGHT BORDER FORMAT TYPE PIXELS, or FORMAT TYPE IMAGE with an
image made by `nl-webgl-image'.  PIXELS is a Uint8Array or unibyte string
for UNSIGNED_BYTE, a Uint16Array for the packed types, or nil."
  (nl-webgl--check gl)
  (if (nl-webgl--context-es3 gl)
      (nl-webgl2--tex-image-2d gl target level internalformat args)
      (let ((image nil) width height border format type pixels bound)
        (cond ((= (length args) 6)
               (setq width (nl-webgl--int (nth 0 args)) height (nl-webgl--int (nth 1 args))
                     border (nl-webgl--int (nth 2 args)) format (nth 3 args)
                     type (nth 4 args) pixels (nth 5 args)))
              ((and (= (length args) 3) (nl-webgl--image-p (nth 2 args)))
               (setq image (nth 2 args) format (nth 0 args) type (nth 1 args) border 0
                     width (nl-webgl--image-width image) height (nl-webgl--image-height image)))
              (t (nl-webgl--fail "bad arguments to tex-image-2d")))
        (setq level (nl-webgl--int level)
              bound (nl-webgl--bound-texture gl target))
        (cond
         ((not bound) nil)
         ((not (or (nl-webgl--format-p internalformat)
                   (and (nl-webgl--depth-format-p internalformat)
                        (nl-webgl--enabled-p gl "WEBGL_depth_texture"))))
          (nl-webgl--error gl nl-webgl-INVALID_VALUE))
         ((not (nl-webgl--combination gl format type)) nil)
         ((/= format internalformat) (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
         ((and image (not (nl-webgl--image-pixels image)))
          (nl-webgl--error gl nl-webgl-INVALID_VALUE))
         ((not (nl-webgl--size-ok gl target level width height border)) nil)
         ((nl-webgl--depth-format-p format)
          (if (or image (/= target nl-webgl-TEXTURE_2D) (/= level 0))
              (nl-webgl--error gl nl-webgl-INVALID_OPERATION)
            (let ((planes (nl-webgl--unpack-depth gl width height type pixels)))
              (when planes
                (nl-webgl--store-level bound level width height format type
                                       (car planes) (cdr planes))))))
         (t (let ((texels (cond (image (nl-webgl--unpack-image gl image format type))
                                ((eql type nl-webgl-FLOAT)
                                 (nl-webgl--unpack-float gl width height format pixels))
                                (t (nl-webgl--unpack gl width height format type pixels)))))
              (when texels
                (nl-webgl--store-level bound level width height format type texels))))))))

(defun nl-webgl--blit (texels dw x y source w h)
  "Copy the W by H SOURCE to X, Y of TEXELS, a picture DW wide."
  (dotimes (row h)
    (let ((from (* row w))
          (to (+ (* (+ y row) dw) x))
          (i 0))
      (while (< i w)
        (aset texels (+ to i) (aref source (+ from i)))
        (setq i (1+ i))))))

(defun nl-webgl-tex-sub-image-2d (gl target level xoffset yoffset &rest args)
  "Replace part of a texture image.
ARGS is WIDTH HEIGHT FORMAT TYPE PIXELS, or FORMAT TYPE IMAGE."
  (nl-webgl--check gl)
  (if (nl-webgl--context-es3 gl)
      (nl-webgl2--tex-sub-image-2d gl target level xoffset yoffset args)
      (let ((image nil) width height format type pixels bound)
        (cond ((= (length args) 5)
               (setq width (nl-webgl--int (nth 0 args)) height (nl-webgl--int (nth 1 args))
                     format (nth 2 args) type (nth 3 args) pixels (nth 4 args)))
              ((and (= (length args) 3) (nl-webgl--image-p (nth 2 args)))
               (setq image (nth 2 args) format (nth 0 args) type (nth 1 args)
                     width (nl-webgl--image-width image) height (nl-webgl--image-height image)))
              (t (nl-webgl--fail "bad arguments to tex-sub-image-2d")))
        (setq level (nl-webgl--int level) xoffset (nl-webgl--int xoffset)
              yoffset (nl-webgl--int yoffset)
              bound (nl-webgl--bound-texture gl target))
        (when (and image (not (nl-webgl--image-pixels image)))
          (nl-webgl--error gl nl-webgl-INVALID_VALUE)
          (setq bound nil))
        (when (and bound (nl-webgl--combination gl format type))
          (let ((old (and (< -1 level nl-webgl--levels)
                          (aref (aref (nl-webgl--texture-faces (car bound)) (cdr bound)) level))))
            (cond
             ((nl-webgl--depth-format-p format) (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
             ((or (< xoffset 0) (< yoffset 0) (< width 0) (< height 0) (< level 0)
                  (>= level nl-webgl--levels))
              (nl-webgl--error gl nl-webgl-INVALID_VALUE))
             ((or (not old) (/= (aref old 2) format) (/= (aref old 3) type))
              (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
             ((or (> (+ xoffset width) (aref old 0)) (> (+ yoffset height) (aref old 1)))
              (nl-webgl--error gl nl-webgl-INVALID_VALUE))
             ((and (not image) (not pixels)) (nl-webgl--error gl nl-webgl-INVALID_VALUE))
             (t (let ((texels (cond (image (nl-webgl--unpack-image gl image format type))
                                    ((eql type nl-webgl-FLOAT)
                                     (nl-webgl--unpack-float gl width height format pixels))
                                    (t (nl-webgl--unpack gl width height format type pixels)))))
                  (when texels
                    (nl-webgl--sync gl (car bound) t)
                    (nl-webgl--blit (aref old 4) (aref old 0) xoffset yoffset texels width height)
                    nil)))))))))

(defun nl-webgl-compressed-tex-image-2d (gl _target _level _internalformat &rest _args)
  "Record INVALID_ENUM: no compressed texture format is supported by GL."
  (nl-webgl--check gl)
  (nl-webgl--error gl nl-webgl-INVALID_ENUM))

(defun nl-webgl-compressed-tex-sub-image-2d (gl &rest _args)
  "Record INVALID_ENUM: no compressed texture format is supported by GL."
  (nl-webgl--check gl)
  (nl-webgl--error gl nl-webgl-INVALID_ENUM))

;;;; Parameters and mipmaps.

(defun nl-webgl-tex-parameteri (gl target pname value)
  "Set the parameter PNAME of the texture bound to TARGET."
  (nl-webgl--check gl)
  (if (nl-webgl--context-es3 gl)
      (when (eq (nl-webgl2--tex-parameter gl target pname value) 'no)
        (nl-webgl2--tex-parameter-1 gl target pname value))
      (let ((texture (cond ((eql target nl-webgl-TEXTURE_2D)
                            (aref (nl-webgl--context-units2d gl)
                                  (nl-webgl--context-active-unit gl)))
                           ((eql target nl-webgl-TEXTURE_CUBE_MAP)
                            (aref (nl-webgl--context-unitscube gl)
                                  (nl-webgl--context-active-unit gl)))
                           (t 'bad))))
        (cond
         ((eq texture 'bad) (nl-webgl--error gl nl-webgl-INVALID_ENUM))
         ((not texture) (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
         (t
          (when (floatp value) (setq value (nl-webgl--int value)))
          (let ((wrap (memql value (list nl-webgl-REPEAT nl-webgl-CLAMP_TO_EDGE
                                         nl-webgl-MIRRORED_REPEAT)))
                (mag (memql value (list nl-webgl-NEAREST nl-webgl-LINEAR)))
                (mip (memql value (list nl-webgl-NEAREST_MIPMAP_NEAREST
                                        nl-webgl-LINEAR_MIPMAP_NEAREST
                                        nl-webgl-NEAREST_MIPMAP_LINEAR
                                        nl-webgl-LINEAR_MIPMAP_LINEAR)))
                (ok t))
            (cond ((and (eql pname nl-webgl-TEXTURE_MIN_FILTER) (or mag mip))
                   (setf (nl-webgl--texture-min-filter texture) value))
                  ((and (eql pname nl-webgl-TEXTURE_MAG_FILTER) mag)
                   (setf (nl-webgl--texture-mag-filter texture) value))
                  ((and (eql pname nl-webgl-TEXTURE_WRAP_S) wrap)
                   (setf (nl-webgl--texture-wrap-s texture) value))
                  ((and (eql pname nl-webgl-TEXTURE_WRAP_T) wrap)
                   (setf (nl-webgl--texture-wrap-t texture) value))
                  (t (setq ok nil)))
            (if (not ok)
                (nl-webgl--error gl nl-webgl-INVALID_ENUM)
              (setf (nl-webgl--texture-cache texture) nil)
              nil)))))))

(defun nl-webgl-tex-parameterf (gl target pname value)
  "Like `nl-webgl-tex-parameteri' with a float VALUE."
  (nl-webgl-tex-parameteri gl target pname (nl-webgl--int value)))

(defun nl-webgl-get-tex-parameter (gl target pname)
  "Return the parameter PNAME of the texture bound to TARGET."
  (nl-webgl--check gl)
  (if (nl-webgl--context-es3 gl)
      (nl-webgl2--get-tex-parameter gl target pname)
      (let ((texture (and (memql target (list nl-webgl-TEXTURE_2D nl-webgl-TEXTURE_CUBE_MAP))
                          (aref (if (= target nl-webgl-TEXTURE_2D)
                                    (nl-webgl--context-units2d gl)
                                  (nl-webgl--context-unitscube gl))
                                (nl-webgl--context-active-unit gl)))))
        (cond ((not texture) (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
              ((eql pname nl-webgl-TEXTURE_MIN_FILTER) (nl-webgl--texture-min-filter texture))
              ((eql pname nl-webgl-TEXTURE_MAG_FILTER) (nl-webgl--texture-mag-filter texture))
              ((eql pname nl-webgl-TEXTURE_WRAP_S) (nl-webgl--texture-wrap-s texture))
              ((eql pname nl-webgl-TEXTURE_WRAP_T) (nl-webgl--texture-wrap-t texture))
              (t (nl-webgl--error gl nl-webgl-INVALID_ENUM))))))

(defun nl-webgl--halve (level format type)
  "Return the next mipmap level of LEVEL, keeping FORMAT and TYPE."
  (let* ((w (aref level 0))
         (h (aref level 1))
         (src (aref level 4))
         (nw (max 1 (ash w -1)))
         (nh (max 1 (ash h -1)))
         (dx (if (> w 1) 1 0))
         (dy (if (> h 1) w 0))
         (out (make-vector (* nw nh) 0))
         (y 0))
    (while (< y nh)
      (let ((x 0))
        (while (< x nw)
          (let* ((i (+ (* (if (> h 1) (* 2 y) 0) w) (if (> w 1) (* 2 x) 0)))
                 (p (aref src i))
                 (q (aref src (+ i dx)))
                 (r (aref src (+ i dy)))
                 (s (aref src (+ i dx dy)))
                 (result 0)
                 (shift 0))
            (while (< shift 32)
              (setq result
                    (logior result
                            (ash (ash (+ (logand (ash p (- shift)) 255)
                                         (logand (ash q (- shift)) 255)
                                         (logand (ash r (- shift)) 255)
                                         (logand (ash s (- shift)) 255)
                                         2)
                                      -2)
                                 shift))
                    shift (+ shift 8)))
            (aset out (+ (* y nw) x) (nl-webgl--quantize-texel result type)))
          (setq x (1+ x))))
      (setq y (1+ y)))
    (vector nw nh format type out)))

(defun nl-webgl--raw-base-p (bound)
  "Non-nil when the base level of BOUND holds float or depth texels."
  (let ((level (and bound (aref (aref (nl-webgl--texture-faces (car bound)) (cdr bound)) 0))))
    (and level (or (eql (aref level 3) nl-webgl-FLOAT)
                   (nl-webgl--depth-format-p (aref level 2))))))

(defun nl-webgl-generate-mipmap (gl target)
  "Build the smaller levels of the texture bound to TARGET."
  (nl-webgl--check gl)
  (if (nl-webgl--context-es3 gl)
      (nl-webgl2--generate-mipmap gl target)
      (let ((texture (cond ((eql target nl-webgl-TEXTURE_2D)
                            (aref (nl-webgl--context-units2d gl)
                                  (nl-webgl--context-active-unit gl)))
                           ((eql target nl-webgl-TEXTURE_CUBE_MAP)
                            (aref (nl-webgl--context-unitscube gl)
                                  (nl-webgl--context-active-unit gl)))
                           (t 'bad))))
        (cond
         ((eq texture 'bad) (nl-webgl--error gl nl-webgl-INVALID_ENUM))
         ((or (not texture)
              (nl-webgl--raw-base-p (cons texture 0)))
          (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
         (t
          (let* ((faces (nl-webgl--texture-faces texture))
                 (first (aref (aref faces 0) 0))
                 (ok first))
            (dotimes (f (length faces))
              (let ((base (aref (aref faces f) 0)))
                (unless (and base first
                             (= (aref base 0) (aref first 0)) (= (aref base 1) (aref first 1))
                             (= (aref base 2) (aref first 2)) (= (aref base 3) (aref first 3))
                             (> (aref base 0) 0) (> (aref base 1) 0)
                             (nl-webgl--pot-p (aref base 0)) (nl-webgl--pot-p (aref base 1)))
                  (setq ok nil))))
            (if (not ok)
                (nl-webgl--error gl nl-webgl-INVALID_OPERATION)
              (nl-webgl--sync gl texture t)
              (dotimes (f (length faces))
                (let* ((levels (aref faces f))
                       (level (aref levels 0))
                       (n 1))
                  (while (and (< n nl-webgl--levels) (> (max (aref level 0) (aref level 1)) 1))
                    (setq level (nl-webgl--halve level (aref level 2) (aref level 3)))
                    (aset levels n level)
                    (setq n (1+ n)))))
              (setf (nl-webgl--texture-cache texture) nil)
              nil)))))))

;;;; Sampling.

(defun nl-webgl--describe (texture)
  "Return the sampler description of TEXTURE, or `incomplete'.
The description is [MAG-LINEAR MIN-LINEAR MIP WRAP-S WRAP-T FACES TOP], MIP
being 0 (none), 1 (nearest level) or 2 (linear between levels)."
  (or (nl-webgl--texture-cache texture)
      (setf (nl-webgl--texture-cache texture)
            (let* ((faces (nl-webgl--texture-faces texture))
                   (min (nl-webgl--texture-min-filter texture))
                   (mip (cond ((memql min (list nl-webgl-NEAREST_MIPMAP_NEAREST
                                                nl-webgl-LINEAR_MIPMAP_NEAREST))
                               1)
                              ((memql min (list nl-webgl-NEAREST_MIPMAP_LINEAR
                                                nl-webgl-LINEAR_MIPMAP_LINEAR))
                               2)
                              (t 0)))
                   (first (and faces (aref (aref faces 0) 0)))
                   (top 0)
                   (ok (and first (> (aref first 0) 0) (> (aref first 1) 0)))
                   (kind (and ok (cond ((eql (aref first 3) nl-webgl-FLOAT) 'float)
                                       ((nl-webgl--depth-format-p (aref first 2)) 'depth)))))
              ;; Depth has no mipmaps.
              (when (and (eq kind 'depth) (or (> mip 0) (> (length faces) 1)))
                (setq ok nil))
              (when ok
                (let ((w (aref first 0))
                      (h (aref first 1)))
                  (when (and (not (and (nl-webgl--pot-p w) (nl-webgl--pot-p h)))
                             (not (nl-webgl--context-es3 (nl-webgl--texture-owner texture)))
                             (not (and (= mip 0)
                                       (= (nl-webgl--texture-wrap-s texture)
                                          nl-webgl-CLAMP_TO_EDGE)
                                       (= (nl-webgl--texture-wrap-t texture)
                                          nl-webgl-CLAMP_TO_EDGE))))
                    (setq ok nil))
                  (when (> mip 0)
                    (while (> (max (ash w (- top)) (ash h (- top))) 1)
                      (setq top (1+ top)))
                    ;; Immutable storage may stop early.
                    (let ((levels (plist-get (nl-webgl--texture-es3 texture) :levels)))
                      (when levels (setq top (min top (1- levels))))))
                  (dotimes (f (length faces))
                    (dotimes (n (1+ top))
                      (let ((level (aref (aref faces f) n)))
                        (unless (and level
                                     (= (aref level 0) (max 1 (ash w (- n))))
                                     (= (aref level 1) (max 1 (ash h (- n))))
                                     (= (aref level 2) (aref first 2))
                                     (= (aref level 3) (aref first 3)))
                          (setq ok nil)))))))
              (if (not ok) 'incomplete
                (vector (= (nl-webgl--texture-mag-filter texture) nl-webgl-LINEAR)
                        (and (memql min (list nl-webgl-LINEAR nl-webgl-LINEAR_MIPMAP_NEAREST
                                              nl-webgl-LINEAR_MIPMAP_LINEAR))
                             t)
                        mip (nl-webgl--texture-wrap-s texture)
                        (nl-webgl--texture-wrap-t texture) faces top kind))))))

(defsubst nl-webgl--wrap (i n mode)
  "Return the texel index I wrapped into 0..N-1 as MODE says."
  (cond ((and (>= i 0) (< i n)) i)
        ((= mode 10497)                        ; REPEAT
         (if (= (logand n (1- n)) 0) (logand i (1- n)) (mod i n)))
        ((= mode 33071) (if (< i 0) 0 (1- n))) ; CLAMP_TO_EDGE
        (t (let ((m (mod i (* 2 n))))          ; MIRRORED_REPEAT
             (if (< m n) m (- (1- (* 2 n)) m))))))


(defsubst nl-webgl--mix2 (p q a)
  "Mix the texels P and Q with the weight A (0..256) of Q."
  ;; Two channels at once, 16 bits apart: red and blue, green and alpha.
  (let ((b (- 256 a)))
    (logior
     (ash (logand (ash (+ (+ (* (logand (ash p -8) #xff00ff) b) (* (logand (ash q -8) #xff00ff) a))
                          #x800080)
                       -8)
                  #xff00ff)
          8)
     (logand (ash (+ (+ (* (logand p #xff00ff) b) (* (logand q #xff00ff) a)) #x800080) -8)
             #xff00ff))))


(defun nl-webgl--sample-level (level s tt linear ws wt)
  "Return the texel of LEVEL at the finite coordinates S and TT.
LINEAR selects filtering, WS and WT the wrap modes."
  (let ((w (aref level 0))
        (h (aref level 1))
        (texels (aref level 4)))
    (if (not linear)
        (aref texels (+ (* (nl-webgl--wrap (floor (* tt h)) h wt) w)
                        (nl-webgl--wrap (floor (* s w)) w ws)))
      (let* ((fu (- (floor (* s (* w 256))) 128))
             (fv (- (floor (* tt (* h 256))) 128))
             (a (logand fu 255))
             (i (ash fu -8))
             (j (ash fv -8))
             (i0 (nl-webgl--wrap i w ws))
             (i1 (nl-webgl--wrap (1+ i) w ws))
             (j0 (* w (nl-webgl--wrap j h wt)))
             (j1 (* w (nl-webgl--wrap (1+ j) h wt))))
        (nl-webgl--mix2 (nl-webgl--mix2 (aref texels (+ j0 i0)) (aref texels (+ j0 i1)) a)
                        (nl-webgl--mix2 (aref texels (+ j1 i0)) (aref texels (+ j1 i1)) a)
                        (logand fv 255))))))


(defsubst nl-webgl--finite (x)
  "Return the float X, or 0.0 when it is not a usable coordinate."
  (if (and (< x 1000000.0) (> x -1000000.0)) x 0.0))

(defun nl-webgl--sample (d face s tt lod out o)
  "Sample FACE of the description D at S, TT and level of detail LOD.
Store four floats into OUT from index O."
  (let ((levels (aref (aref d 5) face))
        (mag (aref d 0))
        (mip (aref d 2))
        (ws (aref d 3))
        (wt (aref d 4))
        p)
    (setq s (nl-webgl--finite s)
          tt (nl-webgl--finite tt))
    (when (and lod (/= lod lod)) (setq lod nil))
    (if (aref d 7)
        (nl-webgl--sample-raw d face s tt lod out o)
      (if (or (not lod)
            (<= lod (if (and mag (not (aref d 1)) (> mip 0)) 0.5 0.0)))
        (setq p (nl-webgl--sample-level (aref levels 0) s tt mag ws wt))
      (let ((top (aref d 6))
            (linear (aref d 1)))
        (cond ((= mip 0)
               (setq p (nl-webgl--sample-level (aref levels 0) s tt linear ws wt)))
              ((= mip 1)
               (setq p (nl-webgl--sample-level
                        (aref levels (min top (max 0 (1- (ceiling (+ (min lod 20.0) 0.5))))))
                        s tt linear ws wt)))
              (t (let* ((l (min (max lod 0.0) (float top)))
                        (n (floor l))
                        (f (floor (* 256.0 (- l n)))))
                   (setq p (nl-webgl--sample-level (aref levels n) s tt linear ws wt))
                   (when (and (> f 0) (< n top))
                     (setq p (nl-webgl--mix2
                              p (nl-webgl--sample-level (aref levels (1+ n)) s tt linear ws wt)
                              f))))))))
    (let ((table nl-webgl--unit-table))
      (aset out o (aref table (ash p -24)))
      (aset out (+ o 1) (aref table (logand (ash p -16) 255)))
      (aset out (+ o 2) (aref table (logand (ash p -8) 255)))
      (aset out (+ o 3) (aref table (logand p 255)))))))

(defun nl-webgl--float-fetch (level s tt linear ws wt out o f)
  "Add F times the colour of the float texture LEVEL at S TT to OUT at O."
  (let ((w (aref level 0))
        (h (aref level 1))
        (texels (aref level 4)))
    (if (not linear)
        (let ((p (aref texels (+ (* (nl-webgl--wrap (floor (* tt h)) h wt) w)
                                 (nl-webgl--wrap (floor (* s w)) w ws)))))
          (dotimes (c 4)
            (aset out (+ o c) (+ (aref out (+ o c)) (* f (aref p c))))))
      (let* ((u (- (* s w) 0.5))
             (q (- (* tt h) 0.5))
             (i (floor u))
             (j (floor q))
             (a (- u i))
             (b (- q j))
             (i0 (nl-webgl--wrap i w ws))
             (i1 (nl-webgl--wrap (1+ i) w ws))
             (j0 (* w (nl-webgl--wrap j h wt)))
             (j1 (* w (nl-webgl--wrap (1+ j) h wt)))
             (p (aref texels (+ j0 i0)))
             (p1 (aref texels (+ j0 i1)))
             (p2 (aref texels (+ j1 i0)))
             (p3 (aref texels (+ j1 i1))))
        (dotimes (c 4)
          (aset out (+ o c)
                (+ (aref out (+ o c))
                   (* f (+ (* (- 1.0 b) (+ (* (- 1.0 a) (aref p c)) (* a (aref p1 c))))
                           (* b (+ (* (- 1.0 a) (aref p2 c)) (* a (aref p3 c)))))))))))))

(defun nl-webgl--sample-float (d levels s tt lod out o)
  "Sample the float texture described by D, whose face holds LEVELS."
  (let ((mag (aref d 0)) (mip (aref d 2)) (ws (aref d 3)) (wt (aref d 4))
        (top (aref d 6)) (linear (aref d 1)))
    (dotimes (c 4) (aset out (+ o c) 0.0))
    (cond
     ((or (not lod) (<= lod (if (and mag (not linear) (> mip 0)) 0.5 0.0)))
      (nl-webgl--float-fetch (aref levels 0) s tt mag ws wt out o 1.0))
     ((= mip 0) (nl-webgl--float-fetch (aref levels 0) s tt linear ws wt out o 1.0))
     ((= mip 1)
      (nl-webgl--float-fetch
       (aref levels (min top (max 0 (1- (ceiling (+ (min lod 20.0) 0.5))))))
       s tt linear ws wt out o 1.0))
     (t (let* ((l (min (max lod 0.0) (float top)))
               (n (floor l))
               (f (if (< n top) (- l n) 0.0)))
          (nl-webgl--float-fetch (aref levels n) s tt linear ws wt out o (- 1.0 f))
          (when (> f 0.0)
            (nl-webgl--float-fetch (aref levels (1+ n)) s tt linear ws wt out o f)))))))

(defun nl-webgl--sample-raw (d face s tt lod out o)
  "Sample a float or depth texture, whose texels are not packed colours."
  (if (eq (aref d 7) 'float)
      (nl-webgl--sample-float d (aref (aref d 5) face) s tt lod out o)
    (let* ((level (aref (aref (aref d 5) face) 0))
           (w (aref level 0))
           (h (aref level 1))
           (texels (aref level 4))
           (ws (aref d 3))
           (wt (aref d 4)))
      (let* ((max (if (eql (aref level 3) nl-webgl-UNSIGNED_SHORT) 65535.0 16777215.0))
             (v (if (not (aref d 0))
                    (/ (aref texels (+ (* (nl-webgl--wrap (floor (* tt h)) h wt) w)
                                       (nl-webgl--wrap (floor (* s w)) w ws)))
                       max)
                  (let* ((u (- (* s w) 0.5))
                         (q (- (* tt h) 0.5))
                         (i (floor u))
                         (j (floor q))
                         (a (- u i))
                         (b (- q j))
                         (i0 (nl-webgl--wrap i w ws))
                         (i1 (nl-webgl--wrap (1+ i) w ws))
                         (j0 (* w (nl-webgl--wrap j h wt)))
                         (j1 (* w (nl-webgl--wrap (1+ j) h wt))))
                    (/ (+ (* (- 1.0 b) (+ (* (- 1.0 a) (aref texels (+ j0 i0)))
                                          (* a (aref texels (+ j0 i1)))))
                          (* b (+ (* (- 1.0 a) (aref texels (+ j1 i0)))
                                  (* a (aref texels (+ j1 i1))))))
                       max)))))
        (aset out o v)
        (aset out (+ o 1) v)
        (aset out (+ o 2) v)
        (aset out (+ o 3) 1.0)))))

(defun nl-webgl--sampler (gl cube unit)
  "Return the description of the complete texture of GL at UNIT, or nil."
  (let ((texture (and (integerp unit) (< -1 unit nl-webgl-max-units)
                      (aref (if cube (nl-webgl--context-unitscube gl)
                              (nl-webgl--context-units2d gl))
                            unit))))
    (when texture
      (let ((d (if (nl-webgl--context-es3 gl)
                   (nl-webgl2--describe gl unit texture)
                 (nl-webgl--describe texture))))
        (and (vectorp d) d)))))

(defun nl-webgl--sample-none (out o)
  "Store the colour of an incomplete texture, (0 0 0 1), into OUT at O."
  (aset out o 0.0)
  (aset out (+ o 1) 0.0)
  (aset out (+ o 2) 0.0)
  (aset out (+ o 3) 1.0))

(defun nl-webgl--cube-face (x y z)
  "Return the number of the cube face that the direction X Y Z points to."
  (let ((ax (abs x)) (ay (abs y)) (az (abs z)))
    (cond ((and (>= ax ay) (>= ax az)) (if (< x 0) 1 0))
          ((>= ay az) (if (< y 0) 3 2))
          (t (if (< z 0) 5 4)))))

(defun nl-webgl--cube-coords (face x y z st)
  "Store into ST the coordinates on FACE of the direction X Y Z."
  (let (sc tc ma)
    (cond ((= face 0) (setq sc (- z) tc (- y) ma x))
          ((= face 1) (setq sc z tc (- y) ma x))
          ((= face 2) (setq sc x tc z ma y))
          ((= face 3) (setq sc x tc (- z) ma y))
          ((= face 4) (setq sc x tc (- y) ma z))
          (t (setq sc (- x) tc (- y) ma z)))
    (setq ma (abs ma))
    (if (= ma 0) (progn (aset st 0 0.5) (aset st 1 0.5))
      (aset st 0 (* 0.5 (1+ (/ sc ma))))
      (aset st 1 (* 0.5 (1+ (/ tc ma)))))))

(provide 'nl-webgl-texture)
;;; nl-webgl-texture.el ends here
