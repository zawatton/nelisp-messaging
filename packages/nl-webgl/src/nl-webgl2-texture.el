;;; nl-webgl2-texture.el --- WebGL 2 textures and samplers -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; Sized internal formats, 3D and array textures, immutable storage,
;; sampler objects and the texture functions of GLSL ES 3.00 that
;; nl-webgl-texture.el does not do.
;;
;; A level is [WIDTH HEIGHT FORMAT TYPE TEXELS STENCIL DEPTH INTERNAL].  The
;; first five are those of a WebGL 1 level, so that 2D and cube textures of
;; normalized, float and depth formats are sampled by the WebGL 1 code.
;; Texels of integer formats are vectors of four integers; sRGB texels are
;; decoded to floats when they are uploaded.

;;; Code:

(require 'cl-lib)
(require 'nl-webgl2)

(defconst nl-webgl2--max-texels (* 4096 4096) "Most texels of one level.")

(defconst nl-webgl2--formats
  ;; INTERNAL KIND BASE-FORMAT STORED-TYPE
  (let ((f nil))
    (cl-flet ((add (kind base type &rest names)
                (dolist (n names) (push (list n kind base type) f))))
      (add 'unorm nl-webgl-RGB nl-webgl-UNSIGNED_BYTE
           nl-webgl-R8 nl-webgl-RG8 nl-webgl-RGB8 nl-webgl-RGB565)
      (add 'unorm nl-webgl-RGBA nl-webgl-UNSIGNED_BYTE
           nl-webgl-RGBA8 nl-webgl-RGBA4 nl-webgl-RGB5_A1)
      (add 'float nl-webgl-RGB nl-webgl-FLOAT
           nl-webgl-SRGB8 nl-webgl-RGB16F nl-webgl-RGB32F nl-webgl-R11F_G11F_B10F)
      (add 'float nl-webgl-RGBA nl-webgl-FLOAT
           nl-webgl-SRGB8_ALPHA8 nl-webgl-R16F nl-webgl-RG16F nl-webgl-RGBA16F
           nl-webgl-R32F nl-webgl-RG32F nl-webgl-RGBA32F)
      (add 'int nl-webgl-RGBA nl-webgl-INT
           nl-webgl-R8I nl-webgl-R16I nl-webgl-R32I nl-webgl-RG8I nl-webgl-RG16I
           nl-webgl-RG32I nl-webgl-RGB8I nl-webgl-RGB16I nl-webgl-RGB32I
           nl-webgl-RGBA8I nl-webgl-RGBA16I nl-webgl-RGBA32I)
      (add 'int nl-webgl-RGBA nl-webgl-UNSIGNED_INT
           nl-webgl-R8UI nl-webgl-R16UI nl-webgl-R32UI nl-webgl-RG8UI nl-webgl-RG16UI
           nl-webgl-RG32UI nl-webgl-RGB8UI nl-webgl-RGB16UI nl-webgl-RGB32UI
           nl-webgl-RGBA8UI nl-webgl-RGBA16UI nl-webgl-RGBA32UI)
      (add 'depth nl-webgl-DEPTH_COMPONENT nl-webgl-UNSIGNED_SHORT
           nl-webgl-DEPTH_COMPONENT16)
      (add 'depth nl-webgl-DEPTH_COMPONENT nl-webgl-UNSIGNED_INT
           nl-webgl-DEPTH_COMPONENT24 nl-webgl-DEPTH_COMPONENT32F)
      (add 'depth nl-webgl-DEPTH_STENCIL nl-webgl-UNSIGNED_INT_24_8
           nl-webgl-DEPTH24_STENCIL8 nl-webgl-DEPTH32F_STENCIL8))
    f)
  "The sized internal formats.")

(defun nl-webgl2--format (internal)
  "Return (INTERNAL KIND BASE TYPE) of INTERNAL, sized or not, or nil."
  (or (assq internal nl-webgl2--formats)
      (cond ((nl-webgl--format-p internal)
             (list internal 'unorm internal nl-webgl-UNSIGNED_BYTE)))))

(defun nl-webgl2--source-components (format)
  "Return the number of components of the pixel FORMAT, or nil."
  (cond ((memql format (list nl-webgl-RED nl-webgl-RED_INTEGER nl-webgl-ALPHA
                             nl-webgl-LUMINANCE nl-webgl-DEPTH_COMPONENT
                             nl-webgl-DEPTH_STENCIL))
         1)
        ((memql format (list nl-webgl-RG nl-webgl-RG_INTEGER nl-webgl-LUMINANCE_ALPHA)) 2)
        ((memql format (list nl-webgl-RGB nl-webgl-RGB_INTEGER)) 3)
        ((memql format (list nl-webgl-RGBA nl-webgl-RGBA_INTEGER)) 4)))

(defun nl-webgl2--packed-p (type)
  "Non-nil when one element of TYPE holds a whole pixel."
  (memql type (list nl-webgl-UNSIGNED_SHORT_5_6_5 nl-webgl-UNSIGNED_SHORT_4_4_4_4
                    nl-webgl-UNSIGNED_SHORT_5_5_5_1 nl-webgl-UNSIGNED_INT_24_8
                    nl-webgl-UNSIGNED_INT_2_10_10_10_REV)))

(defun nl-webgl2--array-type (type)
  "Return the element type of the typed array that holds pixels of TYPE."
  (cond ((= type nl-webgl-HALF_FLOAT) nl-webgl-UNSIGNED_SHORT)
        ((memql type (list nl-webgl-UNSIGNED_SHORT_5_6_5 nl-webgl-UNSIGNED_SHORT_4_4_4_4
                           nl-webgl-UNSIGNED_SHORT_5_5_5_1))
         nl-webgl-UNSIGNED_SHORT)
        ((memql type (list nl-webgl-UNSIGNED_INT_24_8 nl-webgl-UNSIGNED_INT_2_10_10_10_REV))
         nl-webgl-UNSIGNED_INT)
        (t type)))

(defun nl-webgl2--half (bits)
  "Return the float whose half precision bits are BITS."
  (let* ((e (logand (ash bits -10) 31))
         (m (logand bits 1023))
         (v (cond ((= e 0) (nl-webgl--scale (float m) -24))
                  ((= e 31) (if (= m 0) 1.0e+INF 0.0e+NaN))
                  (t (nl-webgl--scale (float (+ m 1024)) (- e 25))))))
    (if (= (logand bits #x8000) 0) v (- v))))

(defun nl-webgl2--unit-byte (x)
  "Return the number X of [0,1] as a byte."
  (cond ((>= x 1.0) 255) ((> x 0.0) (round (* 255.0 x))) (t 0)))

(defun nl-webgl2--linear (c)
  "Return the sRGB byte C as a linear float."
  (let ((x (/ c 255.0)))
    (if (<= x 0.04045) (/ x 12.92) (expt (/ (+ x 0.055) 1.055) 2.4))))

(defun nl-webgl2--rgba (format values unorm)
  "Return [R G B A] that the components VALUES of a pixel of FORMAT stand for.
UNORM says that the values are bytes of a normalized format."
  (let* ((one (if unorm 255 1))
         (a (car values))
         (b (nth 1 values)))
    (cond ((memql format (list nl-webgl-RGBA nl-webgl-RGBA_INTEGER))
           (vector a b (nth 2 values) (nth 3 values)))
          ((memql format (list nl-webgl-RGB nl-webgl-RGB_INTEGER))
           (vector a b (nth 2 values) one))
          ((memql format (list nl-webgl-RG nl-webgl-RG_INTEGER)) (vector a b 0 one))
          ((= format nl-webgl-ALPHA) (vector 0 0 0 a))
          ((= format nl-webgl-LUMINANCE) (vector a a a one))
          ((= format nl-webgl-LUMINANCE_ALPHA) (vector a a a b))
          (t (vector a 0 0 one)))))

(defun nl-webgl2--pixel (data at n type)
  "Return the N components of TYPE that begin at element AT of DATA."
  (cond
   ((= type nl-webgl-UNSIGNED_SHORT_5_6_5)
    (let ((v (aref data at)))
      (list (/ (ash v -11) 31.0) (/ (logand (ash v -5) 63) 63.0) (/ (logand v 31) 31.0))))
   ((= type nl-webgl-UNSIGNED_SHORT_4_4_4_4)
    (let ((v (aref data at)))
      (list (/ (ash v -12) 15.0) (/ (logand (ash v -8) 15) 15.0)
            (/ (logand (ash v -4) 15) 15.0) (/ (logand v 15) 15.0))))
   ((= type nl-webgl-UNSIGNED_SHORT_5_5_5_1)
    (let ((v (aref data at)))
      (list (/ (ash v -11) 31.0) (/ (logand (ash v -6) 31) 31.0)
            (/ (logand (ash v -1) 31) 31.0) (float (logand v 1)))))
   ((= type nl-webgl-UNSIGNED_INT_2_10_10_10_REV)
    (let ((v (aref data at)))
      (list (/ (logand v 1023) 1023.0) (/ (logand (ash v -10) 1023) 1023.0)
            (/ (logand (ash v -20) 1023) 1023.0) (/ (ash v -30) 3.0))))
   ((= type nl-webgl-HALF_FLOAT)
    (cl-loop for k below n collect (nl-webgl2--half (aref data (+ at k)))))
   (t (cl-loop for k below n collect (aref data (+ at k))))))

(defun nl-webgl2--texel (info format type values)
  "Return the stored texel of the internal format INFO for a pixel VALUES.
VALUES are the components of FORMAT and TYPE."
  (pcase-let ((`(,internal ,kind ,_ ,stored) info))
    (pcase kind
      ('unorm
       (let* ((bytes (if (= type nl-webgl-UNSIGNED_BYTE) values
                       (mapcar #'nl-webgl2--unit-byte values)))
              (c (nl-webgl2--rgba format bytes t))
              (p (logior (ash (aref c 0) 24) (ash (aref c 1) 16) (ash (aref c 2) 8)
                         (aref c 3))))
         (cond ((= internal nl-webgl-RGB565)
                (nl-webgl--quantize-texel p nl-webgl-UNSIGNED_SHORT_5_6_5))
               ((= internal nl-webgl-RGBA4)
                (nl-webgl--quantize-texel p nl-webgl-UNSIGNED_SHORT_4_4_4_4))
               ((= internal nl-webgl-RGB5_A1)
                (nl-webgl--quantize-texel p nl-webgl-UNSIGNED_SHORT_5_5_5_1))
               (t p))))
      ('float
       (if (memql internal (list nl-webgl-SRGB8 nl-webgl-SRGB8_ALPHA8))
           (let ((c (nl-webgl2--rgba format values t)))
             (vector (nl-webgl2--linear (aref c 0)) (nl-webgl2--linear (aref c 1))
                     (nl-webgl2--linear (aref c 2)) (/ (aref c 3) 255.0)))
         (let ((c (nl-webgl2--rgba
                   format
                   (if (= type nl-webgl-UNSIGNED_BYTE)
                       (mapcar (lambda (v) (/ v 255.0)) values)
                     (mapcar #'float values))
                   nil)))
           (dotimes (k 4) (aset c k (float (aref c k))))
           c)))
      ('int (nl-webgl2--rgba format values nil))
      (_ (let ((v (car values))
               (top (if (= stored nl-webgl-UNSIGNED_SHORT) 65535 16777215)))
           (cond ((= type nl-webgl-FLOAT) (round (* (max 0.0 (min 1.0 v)) top)))
                 ((= type nl-webgl-UNSIGNED_SHORT)
                  (if (= top 65535) v (/ (+ (* v top) 32767) 65535)))
                 (t (if (= top 65535) (ash v -16) (ash v -8)))))))))

(defun nl-webgl2--blank (info)
  "Return the texel of a level of INFO that was given no pixels."
  (pcase (nth 1 info)
    ('unorm (if (= (nth 2 info) nl-webgl-RGBA) 0 255))
    ('float (vector 0.0 0.0 0.0 (if (= (nth 2 info) nl-webgl-RGB) 1.0 0.0)))
    ('int (vector 0 0 0 0))
    (_ 0)))

(defun nl-webgl2--upload (gl info format type data width height depth flat)
  "Return (TEXELS . STENCILS) for WIDTH by HEIGHT by DEPTH pixels of DATA, or nil.
DATA holds FORMAT and TYPE, or is nil.  FLAT says that the pixel store flags
for two dimensional images apply.  Records the GL error when DATA does not fit."
  (let* ((n (* width height depth))
         (stencil (and (eq (nth 2 info) nl-webgl-DEPTH_STENCIL) (make-vector n 0))))
    (if (> n nl-webgl2--max-texels)
        (nl-webgl--error gl nl-webgl-OUT_OF_MEMORY)
      (let ((out (make-vector n (nl-webgl2--blank info))))
        (if (not data)
            (cons out stencil)
          (let* ((state (nl-webgl--context-es3 gl))
                 (components (nl-webgl2--source-components format))
                 (array (and components
                             (nl-webgl-array-p data)
                             (eql (nl-webgl--array-type data) (nl-webgl2--array-type type))
                             (nl-webgl--array-data data))))
            (if (not array)
                (nl-webgl--error gl nl-webgl-INVALID_OPERATION)
              (let* ((per (if (nl-webgl2--packed-p type) 1 components))
                     (unit (nl-webgl--type-size (nl-webgl2--array-type type)))
                     (row (* (if (> (nl-webgl2--state-row-length state) 0)
                                 (nl-webgl2--state-row-length state)
                               width)
                             per unit))
                     (align (nl-webgl--context-unpack-alignment gl))
                     (stride (/ (* align (/ (+ row (1- align)) align)) unit))
                     (image (* stride (if (and (> (nl-webgl2--state-image-height state) 0)
                                               (> depth 1))
                                          (nl-webgl2--state-image-height state)
                                        height)))
                     (start (+ (* (nl-webgl2--state-skip-images state) image)
                               (* (nl-webgl2--state-skip-rows state) stride)
                               (* (nl-webgl2--state-skip-pixels state) per)))
                     (flip (and flat (nl-webgl--context-flip-y gl)))
                     (pre (and flat (nl-webgl--context-premultiply gl))))
                (if (and (> n 0)
                         (< (length array)
                            (+ start (* (1- depth) image) (* (1- height) stride)
                               (* width per))))
                    (nl-webgl--error gl nl-webgl-INVALID_OPERATION)
                  (dotimes (z depth)
                    (dotimes (y height)
                      (let ((at (+ start (* z image) (* y stride)))
                            (to (+ (* z width height)
                                   (* width (if flip (- height 1 y) y)))))
                        (dotimes (x width)
                          (if stencil
                              (let ((v (aref array (+ at x))))
                                (aset out (+ to x) (ash v -8))
                                (aset stencil (+ to x) (logand v 255)))
                            (let ((texel (nl-webgl2--texel
                                          info format type
                                          (nl-webgl2--pixel array (+ at (* x per))
                                                            components type))))
                              (when pre
                                (setq texel
                                      (if (integerp texel) (nl-webgl--premultiply texel)
                                        (let ((a (aref texel 3)))
                                          (vector (* a (aref texel 0)) (* a (aref texel 1))
                                                  (* a (aref texel 2)) a)))))
                              (aset out (+ to x) texel)))))))
                  (cons out stencil))))))))))

(defun nl-webgl2--image-texels (gl info format type image)
  "Return (TEXELS) of the picture IMAGE as INFO, FORMAT and TYPE, for GL."
  (let* ((width (nl-webgl--image-width image))
         (height (nl-webgl--image-height image))
         (source (nl-webgl--image-pixels image))
         (flip (nl-webgl--context-flip-y gl))
         (pre (nl-webgl--context-premultiply gl))
         (components (nl-webgl2--source-components format))
         (out (make-vector (* width height) 0)))
    (unless components (nl-webgl--fail "bad image format"))
    (dotimes (y height)
      (dotimes (x width)
        (let* ((p (aref source (+ (* width y) x)))
               (rgba (progn
                       (unless (integerp p) (nl-webgl--fail "image pixels must be integers"))
                       (list (logand (ash p -24) 255) (logand (ash p -16) 255)
                             (logand (ash p -8) 255) (logand p 255))))
               (values (cond ((= format nl-webgl-ALPHA) (list (nth 3 rgba)))
                             ((= format nl-webgl-LUMINANCE_ALPHA)
                              (list (car rgba) (nth 3 rgba)))
                             (t (cl-subseq rgba 0 components))))
               (bytes (if (memql type (list nl-webgl-FLOAT nl-webgl-HALF_FLOAT))
                          (mapcar (lambda (v) (/ v 255.0)) values)
                        values))
               (texel (nl-webgl2--texel info format
                                        (if (= type nl-webgl-HALF_FLOAT) nl-webgl-FLOAT
                                          (if (nl-webgl2--packed-p type) nl-webgl-UNSIGNED_BYTE
                                            type))
                                        bytes)))
          (when (and pre (integerp texel)) (setq texel (nl-webgl--premultiply texel)))
          (aset out (+ (* width (if flip (- height 1 y) y)) x) texel))))
    (list out)))

;;;; Objects.

(defun nl-webgl2--units (gl target)
  "Return the texture units of GL for the binding TARGET, or nil."
  (cond ((eql target nl-webgl-TEXTURE_2D) (nl-webgl--context-units2d gl))
        ((eql target nl-webgl-TEXTURE_CUBE_MAP) (nl-webgl--context-unitscube gl))
        ((eql target nl-webgl-TEXTURE_3D)
         (nl-webgl2--state-units3d (nl-webgl--context-es3 gl)))
        ((eql target nl-webgl-TEXTURE_2D_ARRAY)
         (nl-webgl2--state-units-array (nl-webgl--context-es3 gl)))))

(defun nl-webgl2--bound (gl target)
  "Return (TEXTURE . FACE) of the image TARGET of GL, or record the error."
  (let* ((face (and (integerp target)
                    (<= nl-webgl-TEXTURE_CUBE_MAP_POSITIVE_X target
                        nl-webgl-TEXTURE_CUBE_MAP_NEGATIVE_Z)
                    (- target nl-webgl-TEXTURE_CUBE_MAP_POSITIVE_X)))
         (units (nl-webgl2--units gl (if face nl-webgl-TEXTURE_CUBE_MAP target))))
    (cond ((or (not units) (eql target nl-webgl-TEXTURE_CUBE_MAP))
           (nl-webgl--error gl nl-webgl-INVALID_ENUM))
          ((aref units (nl-webgl--context-active-unit gl))
           (cons (aref units (nl-webgl--context-active-unit gl)) (or face 0)))
          (t (nl-webgl--error gl nl-webgl-INVALID_OPERATION)))))

(defun nl-webgl2--unbind-texture (gl texture)
  "Unbind the deleted TEXTURE from the units WebGL 2 adds."
  (dolist (units (list (nl-webgl2--state-units3d (nl-webgl--context-es3 gl))
                       (nl-webgl2--state-units-array (nl-webgl--context-es3 gl))))
    (dotimes (i (length units))
      (when (eq (aref units i) texture) (aset units i nil)))))

(defun nl-webgl2--level (texture face level)
  "Return the level vector LEVEL of FACE of TEXTURE, or nil."
  (and (< -1 level nl-webgl--levels)
       (aref (aref (nl-webgl--texture-faces texture) face) level)))

(defun nl-webgl2--set-level (gl bound level vector)
  "Store VECTOR as LEVEL of the (TEXTURE . FACE) pair BOUND of GL."
  (nl-webgl--sync gl (car bound) t)
  (aset (aref (nl-webgl--texture-faces (car bound)) (cdr bound)) level vector)
  (setf (nl-webgl--texture-cache (car bound)) nil)
  nil)

(defun nl-webgl2--size-ok (gl level width height depth)
  "Check the size of a level of a texture of GL."
  (or (and (< -1 level nl-webgl--levels)
           (<= 0 width (ash nl-webgl-max-size (- level)))
           (<= 0 height (ash nl-webgl-max-size (- level)))
           (<= 0 depth 2048)
           (<= (* width height depth) nl-webgl2--max-texels))
      (nl-webgl--error gl nl-webgl-INVALID_VALUE)))

(defun nl-webgl2--mutable-p (gl texture)
  "Non-nil unless TEXTURE of GL has immutable storage."
  (or (not (plist-get (nl-webgl--texture-es3 texture) :immutable))
      (nl-webgl--error gl nl-webgl-INVALID_OPERATION)))

(defun nl-webgl2--define (gl bound level internal width height depth format type source flat)
  "Define a level of BOUND from SOURCE: a typed array, an image or nil."
  (let ((info (nl-webgl2--format internal)))
    (cond
     ((not info) (nl-webgl--error gl nl-webgl-INVALID_VALUE))
     ((not (nl-webgl2--size-ok gl level width height depth)) nil)
     ((and (nl-webgl--image-p source)    ; no sub-rectangle of a picture
           (not (and (= width (nl-webgl--image-width source))
                     (= height (nl-webgl--image-height source)))))
      (nl-webgl--error gl nl-webgl-INVALID_VALUE))
     ((not (nl-webgl2--mutable-p gl (car bound))) nil)
     (t (let ((made (if (nl-webgl--image-p source)
                        (nl-webgl2--image-texels gl info format type source)
                      (nl-webgl2--upload gl info format type source width height depth flat))))
          (when made
            (nl-webgl2--set-level
             gl bound level
             (vector width height (nth 2 info)
                     (if (assq internal nl-webgl2--formats) (nth 3 info) type)
                     (car made) (cdr made) depth internal))))))))

(defun nl-webgl2--tex-image-2d (gl target level internal args)
  "`nl-webgl-tex-image-2d' for a WebGL 2 context."
  (let ((bound (nl-webgl2--bound gl target)))
    (when bound
      (setq level (nl-webgl--int level))
      (cond
       ((and (= (length args) 3) (nl-webgl--image-p (nth 2 args)))
        (let ((image (nth 2 args)))
          (if (not (nl-webgl--image-pixels image))
              (nl-webgl--error gl nl-webgl-INVALID_VALUE)
            (nl-webgl2--define gl bound level internal (nl-webgl--image-width image)
                               (nl-webgl--image-height image) 1
                               (nth 0 args) (nth 1 args) image t))))
       ((memq (length args) '(6 7))
        (let ((width (nl-webgl--int (nth 0 args)))
              (height (nl-webgl--int (nth 1 args)))
              (data (nth 5 args)))
          (when (and data (nth 6 args))
            (setq data (nl-webgl2--slice data (nth 6 args) nil)))
          (when (and data (stringp data))
            (setq data (nl-webgl-uint8-array (vconcat data))))
          (if (/= (nl-webgl--int (nth 2 args)) 0)
              (nl-webgl--error gl nl-webgl-INVALID_VALUE)
            (nl-webgl2--define gl bound level internal width height 1
                               (nth 3 args) (nth 4 args) data t))))
       (t (nl-webgl--fail "bad arguments to tex-image-2d"))))))

(defun nl-webgl2-tex-image-3d (gl target level internal width height depth border
                                  format type data &optional offset)
  "Define a level of a 3D or array texture."
  (nl-webgl2--state gl)
  (let ((bound (and (memql target (list nl-webgl-TEXTURE_3D nl-webgl-TEXTURE_2D_ARRAY))
                    (nl-webgl2--bound gl target))))
    (cond
     ((not (memql target (list nl-webgl-TEXTURE_3D nl-webgl-TEXTURE_2D_ARRAY)))
      (nl-webgl--error gl nl-webgl-INVALID_ENUM))
     ((not bound) nil)
     ((/= (nl-webgl--int border) 0) (nl-webgl--error gl nl-webgl-INVALID_VALUE))
     (t (nl-webgl2--define gl bound (nl-webgl--int level) internal
                           (nl-webgl--int width) (nl-webgl--int height) (nl-webgl--int depth)
                           format type
                           (if (and data offset) (nl-webgl2--slice data offset nil) data)
                           nil)))))

(defun nl-webgl2--replace (gl bound level x y z width height depth format type source flat)
  "Replace the box at X Y Z of LEVEL of BOUND with SOURCE."
  (let ((old (nl-webgl2--level (car bound) (cdr bound) level)))
    (cond
     ((not old) (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
     ((or (< x 0) (< y 0) (< z 0) (< width 0) (< height 0) (< depth 0)
          (> (+ x width) (aref old 0)) (> (+ y height) (aref old 1))
          (> (+ z depth) (if (> (length old) 6) (aref old 6) 1)))
      (nl-webgl--error gl nl-webgl-INVALID_VALUE))
     (t (let* ((internal (if (> (length old) 7) (aref old 7) (aref old 2)))
               (info (nl-webgl2--format internal))
               (made (and source
                          (if (nl-webgl--image-p source)
                              (nl-webgl2--image-texels gl info format type source)
                            (nl-webgl2--upload gl info format type source
                                               width height depth flat)))))
          (when made
            (nl-webgl--sync gl (car bound) t)
            (dotimes (k depth)
              (dotimes (j height)
                (cl-replace (aref old 4) (car made)
                            :start1 (+ (* (+ z k) (aref old 0) (aref old 1))
                                       (* (+ y j) (aref old 0)) x)
                            :start2 (+ (* k width height) (* j width))
                            :end2 (+ (* k width height) (* j width) width))))
            (setf (nl-webgl--texture-cache (car bound)) nil)
            nil))))))

(defun nl-webgl2--tex-sub-image-2d (gl target level xoffset yoffset args)
  "`nl-webgl-tex-sub-image-2d' for a WebGL 2 context."
  (let ((bound (nl-webgl2--bound gl target)))
    (when bound
      (setq level (nl-webgl--int level) xoffset (nl-webgl--int xoffset)
            yoffset (nl-webgl--int yoffset))
      (cond
       ((and (= (length args) 3) (nl-webgl--image-p (nth 2 args)))
        (let ((image (nth 2 args)))
          (if (not (nl-webgl--image-pixels image))
              (nl-webgl--error gl nl-webgl-INVALID_VALUE)
            (nl-webgl2--replace gl bound level xoffset yoffset 0 (nl-webgl--image-width image)
                                (nl-webgl--image-height image) 1
                                (nth 0 args) (nth 1 args) image t))))
       ((memq (length args) '(5 6))
        (let ((data (nth 4 args)))
          (when (and data (nth 5 args))
            (setq data (nl-webgl2--slice data (nth 5 args) nil)))
          (when (stringp data) (setq data (nl-webgl-uint8-array (vconcat data))))
          (if (not data)
              (nl-webgl--error gl nl-webgl-INVALID_VALUE)
            (nl-webgl2--replace gl bound level xoffset yoffset 0
                                (nl-webgl--int (nth 0 args)) (nl-webgl--int (nth 1 args)) 1
                                (nth 2 args) (nth 3 args) data t))))
       (t (nl-webgl--fail "bad arguments to tex-sub-image-2d"))))))

(defun nl-webgl2-tex-sub-image-3d (gl target level x y z width height depth
                                      format type data &optional offset)
  "Replace part of a level of a 3D or array texture."
  (nl-webgl2--state gl)
  (let ((bound (and (memql target (list nl-webgl-TEXTURE_3D nl-webgl-TEXTURE_2D_ARRAY))
                    (nl-webgl2--bound gl target))))
    (cond ((not bound) nil)
          ((not data) (nl-webgl--error gl nl-webgl-INVALID_VALUE))
          (t (nl-webgl2--replace
              gl bound (nl-webgl--int level) (nl-webgl--int x) (nl-webgl--int y)
              (nl-webgl--int z) (nl-webgl--int width) (nl-webgl--int height)
              (nl-webgl--int depth) format type
              (if offset (nl-webgl2--slice data offset nil) data) nil)))))

(defun nl-webgl2--storage (gl target levels internal width height depth)
  "Give the texture at TARGET of GL immutable storage."
  (let* ((cube (eql target nl-webgl-TEXTURE_CUBE_MAP))
         (units (nl-webgl2--units gl target))
         (texture (and units (aref units (nl-webgl--context-active-unit gl))))
         (info (assq internal nl-webgl2--formats)))
    (setq levels (nl-webgl--int levels) width (nl-webgl--int width)
          height (nl-webgl--int height) depth (nl-webgl--int depth))
    (cond
     ((not units) (nl-webgl--error gl nl-webgl-INVALID_ENUM))
     ((not info) (nl-webgl--error gl nl-webgl-INVALID_ENUM))
     ((not texture) (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
     ((or (< levels 1) (< width 1) (< height 1) (< depth 1) (and cube (/= width height)))
      (nl-webgl--error gl nl-webgl-INVALID_VALUE))
     ((> levels (1+ (floor (log (max width height
                                     (if (eql target nl-webgl-TEXTURE_3D) depth 1))
                                2))))
      (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
     ((not (nl-webgl2--size-ok gl 0 width height depth)) nil)
     ((not (nl-webgl2--mutable-p gl texture)) nil)
     (t (dotimes (face (if cube 6 1))
          (dotimes (n levels)
            (let* ((w (max 1 (ash width (- n))))
                   (h (max 1 (ash height (- n))))
                   (d (if (eql target nl-webgl-TEXTURE_3D) (max 1 (ash depth (- n))) depth))
                   (stencil (and (eq (nth 2 info) nl-webgl-DEPTH_STENCIL)
                                 (make-vector (* w h d) 0))))
              (nl-webgl2--set-level
               gl (cons texture face) n
               (vector w h (nth 2 info) (nth 3 info)
                       (make-vector (* w h d) (nl-webgl2--blank info)) stencil d internal)))))
        (setf (nl-webgl--texture-es3 texture)
              (plist-put (plist-put (nl-webgl--texture-es3 texture) :immutable t)
                         :levels levels))
        nil))))

(defun nl-webgl2-tex-storage-2d (gl target levels internal width height)
  "Allocate LEVELS of a 2D or cube texture."
  (nl-webgl2--state gl)
  (if (memql target (list nl-webgl-TEXTURE_2D nl-webgl-TEXTURE_CUBE_MAP))
      (nl-webgl2--storage gl target levels internal width height 1)
    (nl-webgl--error gl nl-webgl-INVALID_ENUM)))

(defun nl-webgl2-tex-storage-3d (gl target levels internal width height depth)
  "Allocate LEVELS of a 3D or array texture."
  (nl-webgl2--state gl)
  (if (memql target (list nl-webgl-TEXTURE_3D nl-webgl-TEXTURE_2D_ARRAY))
      (nl-webgl2--storage gl target levels internal width height depth)
    (nl-webgl--error gl nl-webgl-INVALID_ENUM)))

(defun nl-webgl2-copy-tex-sub-image-3d (gl target level x y z from-x from-y width height)
  "Copy a rectangle of the read framebuffer into a slice of a 3D texture."
  (nl-webgl2--state gl)
  (setq width (nl-webgl--int width) height (nl-webgl--int height))
  (let ((bound (and (memql target (list nl-webgl-TEXTURE_3D nl-webgl-TEXTURE_2D_ARRAY))
                    (nl-webgl2--bound gl target))))
    (when (and bound (nl-webgl2--size-ok gl 0 width height 1))
      (let ((bytes (make-vector (* 4 width height) 0)))
        (nl-webgl-read-pixels gl from-x from-y width height nl-webgl-RGBA
                              nl-webgl-UNSIGNED_BYTE
                              (nl-webgl--array-make :type nl-webgl-UNSIGNED_BYTE :data bytes))
        (nl-webgl2--replace gl bound (nl-webgl--int level) (nl-webgl--int x)
                            (nl-webgl--int y) (nl-webgl--int z) width height 1
                            nl-webgl-RGBA nl-webgl-UNSIGNED_BYTE
                            (nl-webgl--array-make :type nl-webgl-UNSIGNED_BYTE :data bytes)
                            nil)))))

;;;; Mipmaps.

(defun nl-webgl2--reduce (level volume)
  "Return the level after LEVEL; VOLUME non-nil halves the depth too."
  (pcase-let* ((`[,w ,h ,format ,type ,texels ,_ ,depth ,internal] level)
               (nw (max 1 (ash w -1)))
               (nh (max 1 (ash h -1)))
               (nd (if volume (max 1 (ash depth -1)) depth))
               (out (make-vector (* nw nh nd) 0))
               (zs (if (and volume (> depth 1)) 2 1)))
    (dotimes (z nd)
      (dotimes (y nh)
        (dotimes (x nw)
          (let ((samples nil))
            (dotimes (k zs)
              (dolist (j (if (> h 1) '(0 1) '(0)))
                (dolist (i (if (> w 1) '(0 1) '(0)))
                  (push (aref texels (+ (* (if volume (+ (* zs z) k) z) w h)
                                        (* (+ (if (> h 1) (* 2 y) 0) j) w)
                                        (if (> w 1) (* 2 x) 0) i))
                        samples))))
            (let ((n (length samples)))
              (aset out (+ (* z nw nh) (* y nw) x)
                    (if (integerp (car samples))
                        (let ((p 0))
                          (dolist (shift '(0 8 16 24))
                            (let ((sum (/ n 2)))
                              (dolist (s samples)
                                (setq sum (+ sum (logand (ash s (- shift)) 255))))
                              (setq p (logior p (ash (/ sum n) shift)))))
                          p)
                      (let ((v (vector 0.0 0.0 0.0 0.0)))
                        (dolist (s samples)
                          (dotimes (c 4) (aset v c (+ (aref v c) (/ (aref s c) (float n))))))
                        v))))))))
    (vector nw nh format type out nil nd internal)))

(defun nl-webgl2--generate-mipmap (gl target)
  "`nl-webgl-generate-mipmap' for a WebGL 2 context."
  (let* ((units (nl-webgl2--units gl target))
         (texture (and units (aref units (nl-webgl--context-active-unit gl)))))
    (cond
     ((not units) (nl-webgl--error gl nl-webgl-INVALID_ENUM))
     ((not texture) (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
     (t (let ((faces (nl-webgl--texture-faces texture))
              (levels (plist-get (nl-webgl--texture-es3 texture) :levels)))
          (nl-webgl--sync gl texture t)
          (dotimes (f (length faces))
            (let ((level (aref (aref faces f) 0))
                  (n 1))
              (if (or (not level) (nl-webgl--depth-format-p (aref level 2))
                      (and (vectorp (aref (aref level 4) 0))
                           (integerp (aref (aref (aref level 4) 0) 0))))
                  (nl-webgl--error gl nl-webgl-INVALID_OPERATION)
                (while (and (< n (or levels nl-webgl--levels))
                            (> (max (aref level 0) (aref level 1)
                                    (if (eql target nl-webgl-TEXTURE_3D) (aref level 6) 1))
                               1))
                  (setq level (nl-webgl2--reduce level (eql target nl-webgl-TEXTURE_3D)))
                  (aset (aref faces f) n level)
                  (setq n (1+ n))))))
          (setf (nl-webgl--texture-cache texture) nil)
          nil)))))

;;;; Parameters.

(defconst nl-webgl2--texture-parameters
  (list (cons nl-webgl-TEXTURE_WRAP_R :wrap-r)
        (cons nl-webgl-TEXTURE_COMPARE_MODE :compare-mode)
        (cons nl-webgl-TEXTURE_COMPARE_FUNC :compare-func)
        (cons nl-webgl-TEXTURE_MIN_LOD :min-lod)
        (cons nl-webgl-TEXTURE_MAX_LOD :max-lod)
        (cons nl-webgl-TEXTURE_BASE_LEVEL :base-level)
        (cons nl-webgl-TEXTURE_MAX_LEVEL :max-level))
  "The texture parameters WebGL 2 adds, and their keys.")

(defun nl-webgl2--parameter-ok (key value)
  "Non-nil when VALUE fits the parameter KEY."
  (pcase key
    (:wrap-r (memql value (list nl-webgl-REPEAT nl-webgl-CLAMP_TO_EDGE
                                nl-webgl-MIRRORED_REPEAT)))
    (:compare-mode (memql value (list nl-webgl-NONE nl-webgl-COMPARE_REF_TO_TEXTURE)))
    (:compare-func (nl-webgl--comparison-p value))
    (_ (numberp value))))

(defun nl-webgl2--tex-parameter (gl target pname value)
  "Set a parameter that WebGL 2 adds; return `no' for the others."
  (let ((key (cdr (assq pname nl-webgl2--texture-parameters))))
    (if (not key) 'no
      (let* ((units (nl-webgl2--units gl target))
             (texture (and units (aref units (nl-webgl--context-active-unit gl)))))
        (cond ((not units) (nl-webgl--error gl nl-webgl-INVALID_ENUM))
              ((not texture) (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
              ((not (nl-webgl2--parameter-ok key value))
               (nl-webgl--error gl nl-webgl-INVALID_ENUM))
              (t (setf (nl-webgl--texture-es3 texture)
                       (plist-put (nl-webgl--texture-es3 texture) key value))
                 (setf (nl-webgl--texture-cache texture) nil)
                 nil))))))

;; The four parameters of WebGL 1, for every target.
(defun nl-webgl2--tex-parameter-1 (gl target pname value)
  "Set the filter or wrap parameter PNAME of the texture at TARGET to VALUE."
  (let* ((units (nl-webgl2--units gl target))
         (texture (and units (aref units (nl-webgl--context-active-unit gl)))))
    (cond
     ((not units) (nl-webgl--error gl nl-webgl-INVALID_ENUM))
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
          nil))))))

(defun nl-webgl2--get-tex-parameter (gl target pname)
  "Return the parameter PNAME of the texture bound to TARGET."
  (let* ((units (nl-webgl2--units gl target))
         (texture (and units (aref units (nl-webgl--context-active-unit gl))))
         (key (cdr (assq pname nl-webgl2--texture-parameters))))
    (cond ((not units) (nl-webgl--error gl nl-webgl-INVALID_ENUM))
          ((not texture) (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
          ((eql pname nl-webgl-TEXTURE_MIN_FILTER) (nl-webgl--texture-min-filter texture))
          ((eql pname nl-webgl-TEXTURE_MAG_FILTER) (nl-webgl--texture-mag-filter texture))
          ((eql pname nl-webgl-TEXTURE_WRAP_S) (nl-webgl--texture-wrap-s texture))
          ((eql pname nl-webgl-TEXTURE_WRAP_T) (nl-webgl--texture-wrap-t texture))
          ((eql pname nl-webgl-TEXTURE_IMMUTABLE_FORMAT)
           (and (plist-get (nl-webgl--texture-es3 texture) :immutable) t))
          ((eql pname nl-webgl-TEXTURE_IMMUTABLE_LEVELS)
           (or (plist-get (nl-webgl--texture-es3 texture) :levels) 0))
          (key (or (plist-get (nl-webgl--texture-es3 texture) key)
                   (pcase key
                     (:wrap-r nl-webgl-REPEAT)
                     (:compare-mode nl-webgl-NONE)
                     (:compare-func nl-webgl-LEQUAL)
                     (:min-lod -1000.0)
                     (:max-lod 1000.0)
                     (:base-level 0)
                     (_ 1000))))
          (t (nl-webgl--error gl nl-webgl-INVALID_ENUM)))))

;;;; Sampler objects.

(cl-defstruct (nl-webgl2--sampler (:constructor nl-webgl2--sampler-make) (:copier nil))
  owner deleted
  (min-filter nl-webgl-NEAREST_MIPMAP_LINEAR) (mag-filter nl-webgl-LINEAR)
  (wrap-s nl-webgl-REPEAT) (wrap-t nl-webgl-REPEAT)
  (more nil)                            ; plist of the other parameters
  cache)                                ; (BASE . DESCRIPTION)

(defun nl-webgl2-create-sampler (gl)
  "Return a new sampler object."
  (nl-webgl2--state gl)
  (nl-webgl2--sampler-make :owner gl))

(defun nl-webgl2-delete-sampler (gl sampler)
  "Delete SAMPLER."
  (let ((units (nl-webgl2--state-samplers (nl-webgl2--state gl))))
    (when (and (nl-webgl2--sampler-p sampler) (eq (nl-webgl2--sampler-owner sampler) gl))
      (setf (nl-webgl2--sampler-deleted sampler) t)
      (dotimes (i (length units))
        (when (eq (aref units i) sampler) (aset units i nil)))
      nil)))

(defun nl-webgl2-is-sampler (gl sampler)
  "Non-nil when SAMPLER is a sampler of GL."
  (nl-webgl2--state gl)
  (and (nl-webgl2--sampler-p sampler) (eq (nl-webgl2--sampler-owner sampler) gl)
       (not (nl-webgl2--sampler-deleted sampler))))

(defun nl-webgl2-bind-sampler (gl unit sampler)
  "Sample through SAMPLER, or nil, at the texture UNIT (a number from 0)."
  (let ((state (nl-webgl2--state gl)))
    (setq unit (nl-webgl--int unit))
    (cond ((not (< -1 unit nl-webgl-max-units)) (nl-webgl--error gl nl-webgl-INVALID_VALUE))
          ((and sampler (not (nl-webgl--owned gl sampler #'nl-webgl2--sampler-p))) nil)
          (t (aset (nl-webgl2--state-samplers state) unit sampler)
             nil))))

(defun nl-webgl2-sampler-parameteri (gl sampler pname value)
  "Set the parameter PNAME of SAMPLER."
  (nl-webgl2--state gl)
  (when (nl-webgl--owned gl sampler #'nl-webgl2--sampler-p)
    (when (floatp value) (setq value (nl-webgl--int value)))
    (let ((wrap (memql value (list nl-webgl-REPEAT nl-webgl-CLAMP_TO_EDGE
                                   nl-webgl-MIRRORED_REPEAT)))
          (mag (memql value (list nl-webgl-NEAREST nl-webgl-LINEAR)))
          (mip (memql value (list nl-webgl-NEAREST_MIPMAP_NEAREST
                                  nl-webgl-LINEAR_MIPMAP_NEAREST
                                  nl-webgl-NEAREST_MIPMAP_LINEAR
                                  nl-webgl-LINEAR_MIPMAP_LINEAR)))
          (key (cdr (assq pname nl-webgl2--texture-parameters))))
      (setf (nl-webgl2--sampler-cache sampler) nil)
      (cond ((and (eql pname nl-webgl-TEXTURE_MIN_FILTER) (or mag mip))
             (setf (nl-webgl2--sampler-min-filter sampler) value) nil)
            ((and (eql pname nl-webgl-TEXTURE_MAG_FILTER) mag)
             (setf (nl-webgl2--sampler-mag-filter sampler) value) nil)
            ((and (eql pname nl-webgl-TEXTURE_WRAP_S) wrap)
             (setf (nl-webgl2--sampler-wrap-s sampler) value) nil)
            ((and (eql pname nl-webgl-TEXTURE_WRAP_T) wrap)
             (setf (nl-webgl2--sampler-wrap-t sampler) value) nil)
            ((and key (not (memq key '(:base-level :max-level)))
                  (nl-webgl2--parameter-ok key value))
             (setf (nl-webgl2--sampler-more sampler)
                   (plist-put (nl-webgl2--sampler-more sampler) key value))
             nil)
            (t (nl-webgl--error gl nl-webgl-INVALID_ENUM))))))
(defalias 'nl-webgl2-sampler-parameterf #'nl-webgl2-sampler-parameteri)

(defun nl-webgl2-get-sampler-parameter (gl sampler pname)
  "Return the parameter PNAME of SAMPLER."
  (nl-webgl2--state gl)
  (when (nl-webgl--owned gl sampler #'nl-webgl2--sampler-p)
    (let ((key (cdr (assq pname nl-webgl2--texture-parameters))))
      (cond ((eql pname nl-webgl-TEXTURE_MIN_FILTER) (nl-webgl2--sampler-min-filter sampler))
            ((eql pname nl-webgl-TEXTURE_MAG_FILTER) (nl-webgl2--sampler-mag-filter sampler))
            ((eql pname nl-webgl-TEXTURE_WRAP_S) (nl-webgl2--sampler-wrap-s sampler))
            ((eql pname nl-webgl-TEXTURE_WRAP_T) (nl-webgl2--sampler-wrap-t sampler))
            (key (plist-get (nl-webgl2--sampler-more sampler) key))
            (t (nl-webgl--error gl nl-webgl-INVALID_ENUM))))))

(defun nl-webgl2--describe (gl unit texture)
  "Return what `nl-webgl--describe' gives for TEXTURE sampled at UNIT of GL."
  (let ((sampler (aref (nl-webgl2--state-samplers (nl-webgl--context-es3 gl)) unit)))
    (if (not sampler)
        (nl-webgl--describe texture)
      (let ((base (nl-webgl--describe texture))
            (cache (nl-webgl2--sampler-cache sampler)))
        (if (and cache (vectorp base) (eq (car cache) base))
            (cdr cache)
          (let ((old (list (nl-webgl--texture-min-filter texture)
                           (nl-webgl--texture-mag-filter texture)
                           (nl-webgl--texture-wrap-s texture)
                           (nl-webgl--texture-wrap-t texture)))
                (made nil))
            (setf (nl-webgl--texture-min-filter texture) (nl-webgl2--sampler-min-filter sampler)
                  (nl-webgl--texture-mag-filter texture) (nl-webgl2--sampler-mag-filter sampler)
                  (nl-webgl--texture-wrap-s texture) (nl-webgl2--sampler-wrap-s sampler)
                  (nl-webgl--texture-wrap-t texture) (nl-webgl2--sampler-wrap-t sampler)
                  (nl-webgl--texture-cache texture) nil)
            (setq made (nl-webgl--describe texture))
            (setf (nl-webgl--texture-min-filter texture) (nth 0 old)
                  (nl-webgl--texture-mag-filter texture) (nth 1 old)
                  (nl-webgl--texture-wrap-s texture) (nth 2 old)
                  (nl-webgl--texture-wrap-t texture) (nth 3 old)
                  (nl-webgl--texture-cache texture) (and (vectorp base) base))
            (setf (nl-webgl2--sampler-cache sampler) (cons base made))
            made))))))

;;;; The texture functions of 3.00.

(defun nl-webgl2--sampler-target (sampler)
  "Return the binding target of the GLSL SAMPLER type."
  (cond ((memq sampler '(sampler3D isampler3D usampler3D)) nl-webgl-TEXTURE_3D)
        ((memq sampler '(sampler2DArray isampler2DArray usampler2DArray sampler2DArrayShadow))
         nl-webgl-TEXTURE_2D_ARRAY)
        ((memq sampler '(samplerCube isamplerCube usamplerCube samplerCubeShadow))
         nl-webgl-TEXTURE_CUBE_MAP)
        (t nl-webgl-TEXTURE_2D)))

(defun nl-webgl2--read (level i)
  "Return the four components of texel I of LEVEL."
  (let ((p (aref (aref level 4) i)))
    (cond ((vectorp p) p)
          ((nl-webgl--depth-format-p (aref level 2))
           (vector (/ p (if (eql (aref level 3) nl-webgl-UNSIGNED_SHORT) 65535.0 16777215.0))
                   0.0 0.0 1.0))
          (t (vector (/ (ash p -24) 255.0) (/ (logand (ash p -16) 255) 255.0)
                     (/ (logand (ash p -8) 255) 255.0) (/ (logand p 255) 255.0))))))

(defun nl-webgl2--depth-of (level)
  "Return the number of slices of LEVEL."
  (if (> (length level) 6) (aref level 6) 1))

(defun nl-webgl2--filter (level coords wraps linear reference func out)
  "Add to OUT the sample of LEVEL at COORDS.
COORDS are (S T) and possibly R, or the layer as an integer; WRAPS the wrap
modes; with REFERENCE each texel is first compared with it by FUNC."
  (let* ((w (aref level 0))
         (h (aref level 1))
         (d (nl-webgl2--depth-of level))
         (s (nth 0 coords))
         (tt (nth 1 coords))
         (r (nth 2 coords))
         (volume (floatp r))
         (axes (list (cons (* s w) w) (cons (* tt h) h)))
         (taps nil))
    (when volume (setq axes (append axes (list (cons (* r d) d)))))
    ;; Each tap is (WEIGHT INDEX...) built one axis at a time.
    (setq taps (list (list 1.0)))
    (let ((k 0))
      (dolist (axis axes)
        (let* ((n (cdr axis))
               (wrap (nth k wraps))
               (next nil))
          (dolist (tap taps)
            (if (not linear)
                (push (append tap (list (nl-webgl--wrap (floor (car axis)) n wrap))) next)
              (let* ((u (- (car axis) 0.5))
                     (i (floor u))
                     (a (- u i)))
                (push (cons (* (car tap) (- 1.0 a))
                            (append (cdr tap) (list (nl-webgl--wrap i n wrap))))
                      next)
                (push (cons (* (car tap) a)
                            (append (cdr tap) (list (nl-webgl--wrap (1+ i) n wrap))))
                      next))))
          (setq taps next k (1+ k)))))
    (dolist (tap taps)
      (let* ((i (nth 1 tap))
             (j (nth 2 tap))
             (z (cond (volume (nth 3 tap)) (r r) (t 0)))
             (texel (nl-webgl2--read level (+ (* z w h) (* j w) i)))
             (weight (car tap)))
        (if reference
            (let* ((v (aref texel 0))
                   (ref (max 0.0 (min 1.0 reference)))
                   (pass (pcase (logand func 7)
                           (0 nil) (1 (< ref v)) (2 (= ref v)) (3 (<= ref v))
                           (4 (> ref v)) (5 (/= ref v)) (6 (>= ref v)) (_ t))))
              (aset out 0 (+ (aref out 0) (if pass weight 0.0))))
          (if (integerp (aref texel 0))
              (dotimes (c 4) (aset out c (aref texel c)))
            (dotimes (c 4)
              (aset out c (+ (aref out c) (* weight (aref texel c)))))))))))

(defun nl-webgl2--texture (gl function sampler unit x y z w lod out)
  "Do the texture function FUNCTION of the GLSL SAMPLER type for GL.
UNIT, the coordinates X Y Z W, LOD and OUT are as `nl-glsl-function' says."
  (let* ((target (nl-webgl2--sampler-target sampler))
         (units (nl-webgl2--units gl target))
         (texture (and (< -1 unit (length units)) (aref units unit)))
         (object (and texture (aref (nl-webgl2--state-samplers (nl-webgl--context-es3 gl)) unit)))
         (more (and texture (if object (nl-webgl2--sampler-more object)
                              (nl-webgl--texture-es3 texture))))
         (shadow (memq sampler '(sampler2DShadow samplerCubeShadow sampler2DArrayShadow)))
         (cube (eql target nl-webgl-TEXTURE_CUBE_MAP))
         (face 0)
         (s x) (tt y)
         (base (and texture (plist-get (nl-webgl--texture-es3 texture) :base-level)))
         (first nil)
         (gradient (and (eq function 'grad)
                        (vector (aref out 0) (aref out 1) (aref out 2)
                                (aref out 3) (aref out 4) (aref out 5)))))
    (fillarray out 0.0)
    (setq base (if base (min base (1- nl-webgl--levels)) 0))
    (when (and cube texture (not (memq function '(size fetch))))
      (let ((st (vector 0.0 0.0)))
        (setq face (nl-webgl--cube-face x y z))
        (nl-webgl--cube-coords face x y z st)
        (setq s (aref st 0) tt (aref st 1))))
    (setq first (and texture (nl-webgl--texture-faces texture)
                     (aref (aref (nl-webgl--texture-faces texture) face) base)))
    (cond
     ((not first) (unless (eq function 'size) (aset out 3 1.0)))
     ((eq function 'size)
      (let ((level (or (nl-webgl2--level texture 0 (+ base (truncate lod))) first)))
        (aset out 0 (aref level 0))
        (aset out 1 (aref level 1))
        (aset out 2 (nl-webgl2--depth-of level))))
     ((eq function 'fetch)
      (let ((level (nl-webgl2--level texture 0 (+ base (truncate lod))))
            (i (truncate x)) (j (truncate y))
            (k (if (memql target (list nl-webgl-TEXTURE_3D nl-webgl-TEXTURE_2D_ARRAY))
                   (truncate z) 0)))
        (if (and level (< -1 i (aref level 0)) (< -1 j (aref level 1))
                 (< -1 k (nl-webgl2--depth-of level)))
            (let ((texel (nl-webgl2--read level (+ (* k (aref level 0) (aref level 1))
                                                   (* j (aref level 0)) i))))
              (dotimes (c 4) (aset out c (aref texel c))))
          (aset out 3 1.0))))
     (t
      (let* ((min (if object (nl-webgl2--sampler-min-filter object)
                    (nl-webgl--texture-min-filter texture)))
             (mag (if object (nl-webgl2--sampler-mag-filter object)
                    (nl-webgl--texture-mag-filter texture)))
             (ws (if object (nl-webgl2--sampler-wrap-s object)
                   (nl-webgl--texture-wrap-s texture)))
             (wt (if object (nl-webgl2--sampler-wrap-t object)
                   (nl-webgl--texture-wrap-t texture)))
             (wraps (if cube (list nl-webgl-CLAMP_TO_EDGE nl-webgl-CLAMP_TO_EDGE)
                      (list ws wt (or (plist-get more :wrap-r) nl-webgl-REPEAT))))
             (compare (and shadow
                           (eql (plist-get more :compare-mode)
                                nl-webgl-COMPARE_REF_TO_TEXTURE)
                           (or (plist-get more :compare-func) nl-webgl-LEQUAL)))
             (reference (and compare (if (eq sampler 'sampler2DShadow) z w)))
             (lambda_
              (if gradient
                  (let* ((sizes (list (aref first 0) (aref first 1)
                                      (nl-webgl2--depth-of first)))
                         (rho (max (sqrt (cl-loop for k below 3 for n in sizes
                                                  sum (expt (* n (aref gradient k)) 2)))
                                   (sqrt (cl-loop for k below 3 for n in sizes
                                                  sum (expt (* n (aref gradient (+ k 3))) 2))))))
                    (if (> rho 0) (/ (log rho) (log 2)) -1.0))
                (if (= lod lod) lod 0.0)))
             (minify (> lambda_ (if (and (eql mag nl-webgl-LINEAR)
                                         (memql min (list nl-webgl-NEAREST_MIPMAP_NEAREST
                                                          nl-webgl-NEAREST_MIPMAP_LINEAR)))
                                    0.5 0.0)))
             (linear (if minify
                         (memql min (list nl-webgl-LINEAR nl-webgl-LINEAR_MIPMAP_NEAREST
                                          nl-webgl-LINEAR_MIPMAP_LINEAR))
                       (eql mag nl-webgl-LINEAR)))
             (coords
              (list (nl-webgl--finite s) (nl-webgl--finite tt)))
             (at (lambda (level)
                   (cond ((eql target nl-webgl-TEXTURE_3D)
                          (append coords (list (float (nl-webgl--finite z)))))
                         ((eql target nl-webgl-TEXTURE_2D_ARRAY)
                          (append coords
                                  (list (max 0 (min (1- (nl-webgl2--depth-of level))
                                                    (round (nl-webgl--finite z)))))))
                         (t coords))))
             (faces (aref (nl-webgl--texture-faces texture) face))
             (top (let ((n base))
                    (while (and (< (1+ n) nl-webgl--levels) (aref faces (1+ n))
                                (< n (or (plist-get more :max-level) nl-webgl--levels)))
                      (setq n (1+ n)))
                    n))
             (nearest (memql min (list nl-webgl-NEAREST_MIPMAP_NEAREST
                                       nl-webgl-LINEAR_MIPMAP_NEAREST)))
             (mip (and minify (not (memql min (list nl-webgl-NEAREST nl-webgl-LINEAR))))))
        (cond
         ((not mip)
          (nl-webgl2--filter first (funcall at first) wraps linear reference compare out))
         (nearest
          (let ((level (aref faces (min top (+ base (max 0 (1- (ceiling (+ (min lambda_ 20.0)
                                                                           0.5)))))))))
            (nl-webgl2--filter level (funcall at level) wraps linear reference compare out)))
         (t (let* ((l (min (max lambda_ 0.0) (float (- top base))))
                   (n (floor l))
                   (f (- l n))
                   (one (aref faces (+ base n))))
              (nl-webgl2--filter one (funcall at one) wraps linear reference compare out)
              (when (and (> f 0.0) (< (+ base n) top))
                (let ((two (aref faces (+ base n 1)))
                      (other (vector 0.0 0.0 0.0 0.0)))
                  (nl-webgl2--filter two (funcall at two) wraps linear reference compare other)
                  (dotimes (c 4)
                    (unless (integerp (aref out c))
                      (aset out c (+ (* (- 1.0 f) (aref out c)) (* f (aref other c)))))))))))
        ;; A shadow sampler without a comparison reads the depth.
        (when (and shadow (not compare))
          (aset out 1 0.0) (aset out 2 0.0)))))))

(provide 'nl-webgl2-texture)
;;; nl-webgl2-texture.el ends here
