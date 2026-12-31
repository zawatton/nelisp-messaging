;;; nl-webgl-core.el --- context, errors and fixed state -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; The context object, the WebGL error flags, the fixed function state, typed
;; arrays, `clear' and `get-parameter'.
;;
;; The drawing buffer is a vector of #xRRGGBBAA fixnums, row 0 at the top (the
;; pixel vector of an nl-canvas picture).  Textures, renderbuffers, depth and
;; stencil are stored row 0 at the bottom, as GL counts.

;;; Code:

(require 'cl-lib)
(require 'nl-webgl-const)

(define-error 'nl-webgl-error "Invalid argument to nl-webgl")

(defconst nl-webgl-max-size 4096
  "Largest side of a drawing buffer, texture, renderbuffer or viewport.")
(defconst nl-webgl--max-array (ash 1 24)
  "Largest number of elements of a typed array or bytes of a buffer.")
(defconst nl-webgl-max-attribs 16 "Value of MAX_VERTEX_ATTRIBS.")
(defconst nl-webgl-max-units 8 "Number of texture units.")

(defun nl-webgl--fail (format &rest args)
  "Signal `nl-webgl-error' with FORMAT and ARGS as the message."
  (signal 'nl-webgl-error (list (apply #'format format args))))

(defun nl-webgl--num (x)
  "Return the number X as a float; signal if it is not a number."
  (unless (numberp x) (nl-webgl--fail "number expected, got %S" (type-of x)))
  (float x))

(defun nl-webgl--int (x)
  "Return the number X truncated to an integer of at most 2^31."
  (cond ((integerp x) (max -2147483648 (min 4294967295 x)))
        ((floatp x) (if (and (< x 2147483648.0) (> x -2147483648.0)) (truncate x) 0))
        (t (nl-webgl--fail "integer expected, got %S" (type-of x)))))

(defun nl-webgl--unit (x)
  "Clamp the number X into [0,1]; not-a-number gives 0."
  (let ((f (nl-webgl--num x)))
    (cond ((>= f 1.0) 1.0) ((> f 0.0) f) (t 0.0))))

;;;; Typed arrays.

(cl-defstruct (nl-webgl--array (:constructor nl-webgl--array-make)
                               (:predicate nl-webgl-array-p))
  "A typed array: TYPE is a GL type constant, DATA a vector of numbers."
  type data)

(defun nl-webgl-array-data (array)
  "Return the vector of numbers of the typed ARRAY (shared, not a copy)."
  (nl-webgl--array-data array))

(defun nl-webgl-array-type (array)
  "Return the GL type constant of the typed ARRAY."
  (nl-webgl--array-type array))

(defun nl-webgl--convert (type x)
  "Convert the number X to the element TYPE, as a JavaScript typed array does."
  (unless (numberp x) (nl-webgl--fail "typed array element is not a number"))
  (if (= type nl-webgl-FLOAT) (float x)
    (let* ((n (if (integerp x) x
                (if (and (< x 9.0e15) (> x -9.0e15)) (truncate x) 0)))
           (bits (cond ((or (= type nl-webgl-BYTE) (= type nl-webgl-UNSIGNED_BYTE)) 8)
                       ((or (= type nl-webgl-SHORT) (= type nl-webgl-UNSIGNED_SHORT)) 16)
                       (t 32)))
           (m (logand n (1- (ash 1 bits)))))
      (if (and (or (= type nl-webgl-BYTE) (= type nl-webgl-SHORT) (= type nl-webgl-INT))
               (>= m (ash 1 (1- bits))))
          (- m (ash 1 bits))
        m))))

(defun nl-webgl--array (type source)
  "Make a typed array of TYPE from SOURCE: a length, a list or a vector."
  (let* ((n (cond ((and (integerp source) (>= source 0)) source)
                  ((or (vectorp source) (listp source)) (length source))
                  (t (nl-webgl--fail "typed array source must be a length, list or vector"))))
         (data nil))
    (when (> n nl-webgl--max-array) (nl-webgl--fail "typed array too long: %d" n))
    (setq data (make-vector n (if (= type nl-webgl-FLOAT) 0.0 0)))
    (unless (integerp source)
      (let ((i 0))
        (if (listp source)
            (dolist (x source)
              (aset data i (nl-webgl--convert type x))
              (setq i (1+ i)))
          (while (< i n)
            (aset data i (nl-webgl--convert type (aref source i)))
            (setq i (1+ i))))))
    (nl-webgl--array-make :type type :data data)))

(defun nl-webgl-float32-array (source)
  "Return a Float32Array of SOURCE (a length, list or vector)."
  (nl-webgl--array nl-webgl-FLOAT source))
(defun nl-webgl-uint8-array (source)
  "Return a Uint8Array of SOURCE (a length, list or vector)."
  (nl-webgl--array nl-webgl-UNSIGNED_BYTE source))
(defun nl-webgl-int8-array (source)
  "Return an Int8Array of SOURCE (a length, list or vector)."
  (nl-webgl--array nl-webgl-BYTE source))
(defun nl-webgl-uint16-array (source)
  "Return a Uint16Array of SOURCE (a length, list or vector)."
  (nl-webgl--array nl-webgl-UNSIGNED_SHORT source))
(defun nl-webgl-int16-array (source)
  "Return an Int16Array of SOURCE (a length, list or vector)."
  (nl-webgl--array nl-webgl-SHORT source))
(defun nl-webgl-uint32-array (source)
  "Return a Uint32Array of SOURCE (a length, list or vector)."
  (nl-webgl--array nl-webgl-UNSIGNED_INT source))
(defun nl-webgl-int32-array (source)
  "Return an Int32Array of SOURCE (a length, list or vector)."
  (nl-webgl--array nl-webgl-INT source))

;;;; The context and its objects.

(cl-defstruct (nl-webgl--context (:constructor nl-webgl--context-make)
                                 (:predicate nl-webgl-context-p)
                                 (:copier nil))
  "A WebGL 1 rendering context."
  width height attributes color depth stencil
  (spans nil)
  (vertex-array nil) (default-array nil)
  (samples nil)                         ; vector of 4 [COLOR DEPTH STENCIL]
  (unresolved nil)                      ; non-nil when COLOR is behind SAMPLES
  (extensions nil)
  (errors nil)
  (backend nil)                         ; nil or a `nl-webgl--backend'
  cull blend depth-test stencil-test scissor-test (dither t) offset-fill a2c sample-cov
  viewport scissor clear-color (clear-depth 1.0) (clear-stencil 0)
  color-mask (depth-mask t) stencil-front stencil-back
  blend-state blend-color (depth-func nl-webgl-LESS) depth-range
  (poly-factor 0.0) (poly-units 0.0) (cull-mode nl-webgl-BACK)
  (front-face nl-webgl-CCW) (line-width 1.0) (mipmap-hint nl-webgl-DONT_CARE)
  (coverage-value 1.0) coverage-invert
  (pack-alignment 4) (unpack-alignment 4) flip-y premultiply
  (colorspace nl-webgl-BROWSER_DEFAULT_WEBGL)
  array-buffer element-buffer attribs program
  (active-unit 0) units2d unitscube framebuffer renderbuffer
  zero-2d zero-cube
  (es3 nil))                            ; the state of a WebGL 2 context, or nil

(cl-defstruct (nl-webgl--buffer (:constructor nl-webgl--buffer-make) (:copier nil))
  "A buffer object.  RAW is a vector of bytes or nil while only VIEWS exist."
  owner (deleted nil) target (size 0) raw views (usage nl-webgl-STATIC_DRAW))

(cl-defstruct (nl-webgl--attrib (:constructor nl-webgl--attrib-make) (:copier nil))
  "The state of one vertex attribute location."
  enabled (size 4) (type nl-webgl-FLOAT) normalized (stride 0) (offset 0) buffer current
  (divisor 0))

(cl-defstruct (nl-webgl--texture (:constructor nl-webgl--texture-make) (:copier nil))
  "A texture object.  FACES is a vector of 1 or 6 vectors of levels."
  owner deleted target faces
  (min-filter nl-webgl-NEAREST_MIPMAP_LINEAR) (mag-filter nl-webgl-LINEAR)
  (wrap-s nl-webgl-REPEAT) (wrap-t nl-webgl-REPEAT) cache
  es3)                                  ; plist of WebGL 2 parameters

(cl-defstruct (nl-webgl--renderbuffer (:constructor nl-webgl--renderbuffer-make) (:copier nil))
  "A renderbuffer object."
  owner deleted bound (format nl-webgl-RGBA4) (width 0) (height 0) color depth stencil es3)

(cl-defstruct (nl-webgl--framebuffer (:constructor nl-webgl--framebuffer-make) (:copier nil))
  "A framebuffer object; each attachment is nil or [OBJECT TEXTARGET LEVEL]."
  owner deleted bound color depth stencil depth-stencil es3)

;;;; The back end.

;; As in nl-canvas, a context may hand its drawing to something else.  A
;; function of the back end returns non-nil when it has done the work; else
;; the Lisp vectors are brought up to date and the CPU does it.
;;
;; OBJECT below is the symbol `drawing-buffer' (colour, depth, stencil and
;; samples of the canvas), or a texture, renderbuffer or buffer object.

(cl-defstruct (nl-webgl--backend (:constructor nl-webgl--backend-make) (:copier nil))
  draw          ; (gl call): one draw call, a `nl-webgl--call'
  blit          ; (gl mask src dst): a checked blitFramebuffer
  clear         ; (gl target mask color depth stencil)
  sync          ; (gl object write): make the Lisp vectors of OBJECT current,
                ;   in place; when WRITE, they are about to be changed
  discard       ; (gl object): replaced entirely in Lisp, nothing to read back
  release       ; (gl object): deleted
  finish        ; (gl)
  present       ; (gl out): write the shown picture, straight alpha, into the
                ;   pixel vector OUT and do what compositing does
  present-bytes ; (gl): (BYTES . OPAQUE) of the shown picture, see
                ;   `nl-webgl-present-bytes', and do what compositing does;
                ;   or nil
  data)

(defvar nl-webgl--instances nil
  "The instance count of an instanced draw call, or nil.")

(defsubst nl-webgl--sync (gl object write)
  "Have the back end of GL bring OBJECT up to date; WRITE if it will change."
  (let ((b (nl-webgl--context-backend gl)))
    (when (and b (nl-webgl--backend-sync b))
      (funcall (nl-webgl--backend-sync b) gl object write))))

(defun nl-webgl--discard (gl object)
  "Tell the back end of GL that OBJECT was replaced."
  (let ((b (nl-webgl--context-backend gl)))
    (when (and b (nl-webgl--backend-discard b))
      (funcall (nl-webgl--backend-discard b) gl object))))

(defun nl-webgl--release (gl object)
  "Tell the back end of GL that OBJECT was deleted."
  (let ((b (nl-webgl--context-backend gl)))
    (when (and b (nl-webgl--backend-release b))
      (funcall (nl-webgl--backend-release b) gl object))))

(defun nl-webgl-set-backend (gl backend)
  "Let BACKEND, a `nl-webgl--backend' or nil, draw for GL.
A back end being replaced is first asked to bring the drawing buffer up to
date."
  (nl-webgl--check gl)
  (nl-webgl--sync gl 'drawing-buffer t)
  (setf (nl-webgl--context-backend gl) backend)
  nil)

(defun nl-webgl--check (gl)
  "Signal unless GL is a context."
  (unless (nl-webgl-context-p gl) (nl-webgl--fail "not an nl-webgl context")))

(defun nl-webgl--error (gl code)
  "Record the error CODE in context GL and return nil."
  (unless (memq code (nl-webgl--context-errors gl))
    (setf (nl-webgl--context-errors gl)
          (append (nl-webgl--context-errors gl) (list code))))
  nil)

(defun nl-webgl-get-error (gl)
  "Return and clear the oldest recorded error of GL, or NO_ERROR."
  (nl-webgl--check gl)
  (let ((errors (nl-webgl--context-errors gl)))
    (if (null errors) nl-webgl-NO_ERROR
      (setf (nl-webgl--context-errors gl) (cdr errors))
      (car errors))))

(defvar nl-webgl-context-functions nil
  "Functions called with each new context.")

(defun nl-webgl-create-context (width height &optional attributes)
  "Return a context with a WIDTH by HEIGHT drawing buffer.
ATTRIBUTES is a plist of :alpha :depth :stencil :antialias
:premultiplied-alpha and :preserve-drawing-buffer, with the defaults of
WebGL except :antialias, which is on only when asked for: every fragment is
then shaded 4 times."
  (unless (and (integerp width) (integerp height)
               (<= 1 width nl-webgl-max-size) (<= 1 height nl-webgl-max-size))
    (nl-webgl--fail "bad drawing buffer size"))
  (let* ((get (lambda (key default)
                (if (plist-member attributes key) (and (plist-get attributes key) t) default)))
         (alpha (funcall get :alpha t))
         (depth (funcall get :depth t))
         (stencil (funcall get :stencil nil))
         (antialias (funcall get :antialias nil))
         (n (* width height))
         (units2d (make-vector nl-webgl-max-units nil))
         (unitscube (make-vector nl-webgl-max-units nil))
         (attribs (make-vector nl-webgl-max-attribs nil))
         (i 0))
    (while (< i nl-webgl-max-attribs)
      (aset attribs i (nl-webgl--attrib-make :current (vector 0.0 0.0 0.0 1.0)))
      (setq i (1+ i)))
    (let ((gl (nl-webgl--context-make
     :width width :height height
     :attributes (list :alpha alpha :depth depth :stencil stencil :antialias antialias
                       :premultiplied-alpha (funcall get :premultiplied-alpha t)
                       :preserve-drawing-buffer (funcall get :preserve-drawing-buffer nil))
     :color (make-vector n (if alpha 0 255))
     :samples (and antialias
                   (let ((planes (make-vector 4 nil)))
                     (dotimes (k 4)
                       (aset planes k (vector (make-vector n (if alpha 0 255))
                                              (and depth (make-vector n #xffffff))
                                              (and stencil (make-vector n 0)))))
                     planes))
     :depth (and depth (make-vector n #xffffff))
     :stencil (and stencil (make-vector n 0))
     :viewport (vector 0 0 width height)
     :scissor (vector 0 0 width height)
     :clear-color (vector 0.0 0.0 0.0 0.0)
     :color-mask (vector t t t t)
     :stencil-front (vector nl-webgl-ALWAYS 0 #xffffffff #xffffffff
                            nl-webgl-KEEP nl-webgl-KEEP nl-webgl-KEEP)
     :stencil-back (vector nl-webgl-ALWAYS 0 #xffffffff #xffffffff
                           nl-webgl-KEEP nl-webgl-KEEP nl-webgl-KEEP)
     :blend-state (vector nl-webgl-FUNC_ADD nl-webgl-FUNC_ADD nl-webgl-ONE nl-webgl-ZERO
                          nl-webgl-ONE nl-webgl-ZERO)
     :blend-color (vector 0.0 0.0 0.0 0.0)
     :depth-range (vector 0.0 1.0)
     :attribs attribs :units2d units2d :unitscube unitscube)))
      (run-hook-with-args 'nl-webgl-context-functions gl)
      gl)))

(defun nl-webgl-resize-drawing-buffer (gl width height)
  "Give GL a new cleared drawing buffer of WIDTH by HEIGHT, as a canvas does.
The state of GL, the viewport and the scissor box included, stays."
  (nl-webgl--check gl)
  (unless (and (integerp width) (integerp height)
               (<= 1 width nl-webgl-max-size) (<= 1 height nl-webgl-max-size))
    (nl-webgl--fail "bad drawing buffer size"))
  (let* ((attributes (nl-webgl--context-attributes gl))
         (empty (if (plist-get attributes :alpha) 0 255))
         (n (* width height))
         (depth (plist-get attributes :depth))
         (stencil (plist-get attributes :stencil)))
    (setf (nl-webgl--context-width gl) width
          (nl-webgl--context-height gl) height
          (nl-webgl--context-color gl) (make-vector n empty)
          (nl-webgl--context-depth gl) (and depth (make-vector n #xffffff))
          (nl-webgl--context-stencil gl) (and stencil (make-vector n 0))
          (nl-webgl--context-unresolved gl) nil)
    (when (nl-webgl--context-samples gl)
      (let ((planes (make-vector 4 nil)))
        (dotimes (k 4)
          (aset planes k (vector (make-vector n empty)
                                 (and depth (make-vector n #xffffff))
                                 (and stencil (make-vector n 0)))))
        (setf (nl-webgl--context-samples gl) planes))))
  (nl-webgl--discard gl 'drawing-buffer))

(defun nl-webgl-get-context-attributes (gl)
  "Return a copy of the attribute plist of GL."
  (nl-webgl--check gl)
  (copy-sequence (nl-webgl--context-attributes gl)))

(defun nl-webgl-is-context-lost (gl)
  "Return nil: a software context is never lost."
  (nl-webgl--check gl)
  nil)

(defun nl-webgl-drawing-buffer-width (gl)
  "Return the width of the drawing buffer of GL."
  (nl-webgl--check gl)
  (nl-webgl--context-width gl))

(defun nl-webgl-drawing-buffer-height (gl)
  "Return the height of the drawing buffer of GL."
  (nl-webgl--check gl)
  (nl-webgl--context-height gl))

(defvar nl-webgl-mirror-sample-depth nil
  "Non-nil to take the depth of a sample at its position mirrored in x.
SwiftShader does so; a comparison with it sets this.")

(defvar nl-webgl--sample nil "The sample being rendered, 0 to 3, or nil.")

;; Where the four samples are, in 1/256 pixel from the centre of the pixel:
;; the standard pattern of 4x multisampling.
(defconst nl-webgl--sample-x [-32 96 -96 32])
(defconst nl-webgl--sample-y [-96 -32 32 96])

(declare-function nl-webgl2--multisample-p "nl-webgl2-fbo" (gl))

(defun nl-webgl--multisample-p (gl)
  "Return non-nil when GL draws into multisampled planes."
  (if (nl-webgl--context-es3 gl)
      (nl-webgl2--multisample-p gl)
    (and (nl-webgl--context-samples gl) (not (nl-webgl--context-framebuffer gl)))))

(defun nl-webgl--resolve (gl)
  "Average the samples of GL into its pixel vector when it is behind."
  (when (nl-webgl--context-unresolved gl)
    (setf (nl-webgl--context-unresolved gl) nil)
    (let* ((planes (nl-webgl--context-samples gl))
           (a (aref (aref planes 0) 0)) (b (aref (aref planes 1) 0))
           (c (aref (aref planes 2) 0)) (d (aref (aref planes 3) 0))
           (out (nl-webgl--context-color gl))
           (i (length out)))
      (while (> i 0)
        (setq i (1- i))
        (let ((p (aref a i)) (q (aref b i)) (r (aref c i)) (s (aref d i)))
          (aset out i
                (if (and (= p q) (= p r) (= p s))
                    p
                  (let ((value 0) (shift 0))
                    (while (< shift 32)
                      (setq value (logior value
                                          (ash (ash (+ (logand (ash p (- shift)) 255)
                                                       (logand (ash q (- shift)) 255)
                                                       (logand (ash r (- shift)) 255)
                                                       (logand (ash s (- shift)) 255)
                                                       2)
                                                    -2)
                                               shift))
                            shift (+ shift 8)))
                    value))))))))

(defun nl-webgl-pixels (gl)
  "Return the live pixel vector of the drawing buffer of GL.
It holds #xRRGGBBAA values, row 0 at the top, premultiplied by alpha when
the context attribute :premultiplied-alpha is on."
  (nl-webgl--check gl)
  ;; The vector is live: the caller may write to it.
  (nl-webgl--sync gl 'drawing-buffer t)
  (nl-webgl--resolve gl)
  (nl-webgl--context-color gl))

(defun nl-webgl-present (gl &optional out)
  "Return the picture shown by GL as an nl-canvas pixel vector.
The colours are straight (not premultiplied) alpha.  Unless the context
preserves its drawing buffer, the buffer and the depth and stencil planes
are cleared afterwards, as a browser does after compositing.  OUT, when
given, is a vector of one element per pixel that takes the picture."
  (nl-webgl--check gl)
  (let ((out (or out (make-vector (length (nl-webgl--context-color gl)) 0)))
        (b (nl-webgl--context-backend gl)))
    (unless (and b (nl-webgl--backend-present b)
                 (funcall (nl-webgl--backend-present b) gl out))
      (nl-webgl--present-cpu gl out))
    out))

(defun nl-webgl-present-bytes (gl)
  "Show the picture of GL as ARGB32 bytes, when its back end has them.
Return nil otherwise, having done nothing; then use `nl-webgl-present'.
The result is (BYTES . OPAQUE): BYTES are B G R A per pixel, top row first,
premultiplied by alpha when the context attributes say so; OPAQUE is non-nil
when every alpha byte is 255."
  (nl-webgl--check gl)
  (let ((b (nl-webgl--context-backend gl)))
    (and b (nl-webgl--backend-present-bytes b)
         (funcall (nl-webgl--backend-present-bytes b) gl))))

(defun nl-webgl--present-cpu (gl out)
  "Do `nl-webgl-present' for GL into OUT from the Lisp buffers."
  (nl-webgl--sync gl 'drawing-buffer t)
  (nl-webgl--resolve gl)
  (let* ((src (nl-webgl--context-color gl))
         (n (length src))
         (attributes (nl-webgl--context-attributes gl))
         (un (and (plist-get attributes :premultiplied-alpha)
                  (plist-get attributes :alpha)))
         (i 0))
    (while (< i n)
      (let* ((p (aref src i))
             (a (logand p 255)))
        (when (and un (< a 255))
          (if (= a 0)
              (setq p 0)
            (let ((half (ash a -1)))
              (setq p (logior
                       (ash (min 255 (/ (+ (* (ash p -24) 255) half) a)) 24)
                       (ash (min 255 (/ (+ (* (logand (ash p -16) 255) 255) half) a)) 16)
                       (ash (min 255 (/ (+ (* (logand (ash p -8) 255) 255) half) a)) 8)
                       a)))))
        (aset out i p))
      (setq i (1+ i)))
    (unless (plist-get attributes :preserve-drawing-buffer)
      (fillarray src (if (plist-get attributes :alpha) 0 255))
      (when (nl-webgl--context-depth gl) (fillarray (nl-webgl--context-depth gl) #xffffff))
      (when (nl-webgl--context-stencil gl) (fillarray (nl-webgl--context-stencil gl) 0))
      (when (nl-webgl--context-samples gl)
        (dotimes (k 4)
          (let ((plane (aref (nl-webgl--context-samples gl) k)))
            (fillarray (aref plane 0) (if (plist-get attributes :alpha) 0 255))
            (when (aref plane 1) (fillarray (aref plane 1) #xffffff))
            (when (aref plane 2) (fillarray (aref plane 2) 0)))))
      (nl-webgl--discard gl 'drawing-buffer))))

;;;; Capabilities and state.

(defun nl-webgl--set-cap (gl cap value)
  "Set the capability CAP of GL to VALUE."
  (nl-webgl--check gl)
  (cond ((eql cap nl-webgl-CULL_FACE) (setf (nl-webgl--context-cull gl) value))
        ((eql cap nl-webgl-BLEND) (setf (nl-webgl--context-blend gl) value))
        ((eql cap nl-webgl-DEPTH_TEST) (setf (nl-webgl--context-depth-test gl) value))
        ((eql cap nl-webgl-STENCIL_TEST) (setf (nl-webgl--context-stencil-test gl) value))
        ((eql cap nl-webgl-SCISSOR_TEST) (setf (nl-webgl--context-scissor-test gl) value))
        ((eql cap nl-webgl-DITHER) (setf (nl-webgl--context-dither gl) value))
        ((eql cap nl-webgl-POLYGON_OFFSET_FILL) (setf (nl-webgl--context-offset-fill gl) value))
        ((eql cap nl-webgl-SAMPLE_ALPHA_TO_COVERAGE) (setf (nl-webgl--context-a2c gl) value))
        ((eql cap nl-webgl-SAMPLE_COVERAGE) (setf (nl-webgl--context-sample-cov gl) value))
        (t (nl-webgl--error gl nl-webgl-INVALID_ENUM))))

(defun nl-webgl-enable (gl cap)
  "Enable the capability CAP."
  (nl-webgl--set-cap gl cap t))

(defun nl-webgl-disable (gl cap)
  "Disable the capability CAP."
  (nl-webgl--set-cap gl cap nil))

(defun nl-webgl-is-enabled (gl cap)
  "Return non-nil when the capability CAP is enabled."
  (nl-webgl--check gl)
  (cond ((eql cap nl-webgl-CULL_FACE) (nl-webgl--context-cull gl))
        ((eql cap nl-webgl-BLEND) (nl-webgl--context-blend gl))
        ((eql cap nl-webgl-DEPTH_TEST) (nl-webgl--context-depth-test gl))
        ((eql cap nl-webgl-STENCIL_TEST) (nl-webgl--context-stencil-test gl))
        ((eql cap nl-webgl-SCISSOR_TEST) (nl-webgl--context-scissor-test gl))
        ((eql cap nl-webgl-DITHER) (nl-webgl--context-dither gl))
        ((eql cap nl-webgl-POLYGON_OFFSET_FILL) (nl-webgl--context-offset-fill gl))
        ((eql cap nl-webgl-SAMPLE_ALPHA_TO_COVERAGE) (nl-webgl--context-a2c gl))
        ((eql cap nl-webgl-SAMPLE_COVERAGE) (nl-webgl--context-sample-cov gl))
        (t (nl-webgl--error gl nl-webgl-INVALID_ENUM))))

(defun nl-webgl--rect (gl vector x y width height)
  "Store the rectangle X Y WIDTH HEIGHT into VECTOR of GL, if it is valid."
  (setq x (nl-webgl--int x) y (nl-webgl--int y)
        width (nl-webgl--int width) height (nl-webgl--int height))
  (if (or (< width 0) (< height 0))
      (nl-webgl--error gl nl-webgl-INVALID_VALUE)
    (aset vector 0 (max -32768 (min 32767 x)))
    (aset vector 1 (max -32768 (min 32767 y)))
    (aset vector 2 (min width nl-webgl-max-size))
    (aset vector 3 (min height nl-webgl-max-size))))

(defun nl-webgl-viewport (gl x y width height)
  "Map normalized device coordinates to the rectangle X Y WIDTH HEIGHT."
  (nl-webgl--check gl)
  (nl-webgl--rect gl (nl-webgl--context-viewport gl) x y width height))

(defun nl-webgl-scissor (gl x y width height)
  "Set the scissor box to X Y WIDTH HEIGHT, counted from the lower left."
  (nl-webgl--check gl)
  (nl-webgl--rect gl (nl-webgl--context-scissor gl) x y width height))

(defun nl-webgl-clear-color (gl r g b a)
  "Set the colour R G B A used by `nl-webgl-clear'."
  (nl-webgl--check gl)
  ;; Not clamped, as a float colour buffer takes the values as they are; a
  ;; not-a-number gives 0.
  (let ((v (nl-webgl--context-clear-color gl))
        (channels (list r g b a)))
    (dotimes (i 4)
      (let ((f (nl-webgl--num (nth i channels))))
        (aset v i (if (= f f) f 0.0)))))
  nil)

(defun nl-webgl-clear-depth (gl depth)
  "Set the DEPTH used by `nl-webgl-clear'."
  (nl-webgl--check gl)
  (setf (nl-webgl--context-clear-depth gl) (nl-webgl--unit depth))
  nil)

(defun nl-webgl-clear-stencil (gl s)
  "Set the stencil value S used by `nl-webgl-clear'."
  (nl-webgl--check gl)
  (setf (nl-webgl--context-clear-stencil gl) (nl-webgl--int s))
  nil)

(defun nl-webgl-color-mask (gl r g b a)
  "Allow or forbid writing each of the channels R G B A."
  (nl-webgl--check gl)
  (let ((v (nl-webgl--context-color-mask gl)))
    (aset v 0 (and r t)) (aset v 1 (and g t)) (aset v 2 (and b t)) (aset v 3 (and a t)))
  nil)

(defun nl-webgl-depth-mask (gl flag)
  "Allow or forbid writing the depth buffer according to FLAG."
  (nl-webgl--check gl)
  (setf (nl-webgl--context-depth-mask gl) (and flag t))
  nil)

(defun nl-webgl--comparison-p (func)
  "Non-nil when FUNC is one of the eight comparison functions."
  (and (integerp func) (<= nl-webgl-NEVER func nl-webgl-ALWAYS)))

(defun nl-webgl-depth-func (gl func)
  "Set the depth comparison FUNC."
  (nl-webgl--check gl)
  (if (nl-webgl--comparison-p func)
      (progn (setf (nl-webgl--context-depth-func gl) func) nil)
    (nl-webgl--error gl nl-webgl-INVALID_ENUM)))

(defun nl-webgl-depth-range (gl near far)
  "Map device depth to window depths NEAR to FAR."
  (nl-webgl--check gl)
  (setq near (nl-webgl--unit near) far (nl-webgl--unit far))
  (if (> near far)
      (nl-webgl--error gl nl-webgl-INVALID_OPERATION)
    (let ((v (nl-webgl--context-depth-range gl)))
      (aset v 0 near) (aset v 1 far) nil)))

(defun nl-webgl--faces (gl face)
  "Return the stencil state vectors of GL selected by FACE, or record an error."
  (cond ((eql face nl-webgl-FRONT) (list (nl-webgl--context-stencil-front gl)))
        ((eql face nl-webgl-BACK) (list (nl-webgl--context-stencil-back gl)))
        ((eql face nl-webgl-FRONT_AND_BACK)
         (list (nl-webgl--context-stencil-front gl) (nl-webgl--context-stencil-back gl)))
        (t (nl-webgl--error gl nl-webgl-INVALID_ENUM))))

(defun nl-webgl-stencil-func-separate (gl face func ref mask)
  "Set the stencil comparison FUNC, REF and value MASK of FACE."
  (nl-webgl--check gl)
  (setq ref (nl-webgl--int ref) mask (logand (nl-webgl--int mask) #xffffffff))
  (let ((faces (nl-webgl--faces gl face)))
    (cond ((null faces) nil)
          ((not (nl-webgl--comparison-p func)) (nl-webgl--error gl nl-webgl-INVALID_ENUM))
          (t (dolist (v faces)
               (aset v 0 func) (aset v 1 (max 0 ref)) (aset v 2 mask))))))

(defun nl-webgl-stencil-func (gl func ref mask)
  "Set the stencil comparison FUNC, REF and value MASK of both faces."
  (nl-webgl-stencil-func-separate gl nl-webgl-FRONT_AND_BACK func ref mask))

(defun nl-webgl-stencil-mask-separate (gl face mask)
  "Set the stencil write MASK of FACE."
  (nl-webgl--check gl)
  (setq mask (logand (nl-webgl--int mask) #xffffffff))
  (dolist (v (nl-webgl--faces gl face))
    (aset v 3 mask)))

(defun nl-webgl-stencil-mask (gl mask)
  "Set the stencil write MASK of both faces."
  (nl-webgl-stencil-mask-separate gl nl-webgl-FRONT_AND_BACK mask))

(defun nl-webgl--stencil-op-p (op)
  "Non-nil when OP is a stencil operation."
  (memql op (list nl-webgl-KEEP nl-webgl-ZERO nl-webgl-REPLACE nl-webgl-INCR nl-webgl-DECR
                  nl-webgl-INVERT nl-webgl-INCR_WRAP nl-webgl-DECR_WRAP)))

(defun nl-webgl-stencil-op-separate (gl face fail zfail zpass)
  "Set the stencil operations FAIL, ZFAIL and ZPASS of FACE."
  (nl-webgl--check gl)
  (let ((faces (nl-webgl--faces gl face)))
    (cond ((null faces) nil)
          ((not (and (nl-webgl--stencil-op-p fail) (nl-webgl--stencil-op-p zfail)
                     (nl-webgl--stencil-op-p zpass)))
           (nl-webgl--error gl nl-webgl-INVALID_ENUM))
          (t (dolist (v faces)
               (aset v 4 fail) (aset v 5 zfail) (aset v 6 zpass))))))

(defun nl-webgl-stencil-op (gl fail zfail zpass)
  "Set the stencil operations FAIL, ZFAIL and ZPASS of both faces."
  (nl-webgl-stencil-op-separate gl nl-webgl-FRONT_AND_BACK fail zfail zpass))

(defun nl-webgl-blend-color (gl r g b a)
  "Set the constant blend colour R G B A."
  (nl-webgl--check gl)
  (let ((v (nl-webgl--context-blend-color gl)))
    (aset v 0 (nl-webgl--unit r)) (aset v 1 (nl-webgl--unit g))
    (aset v 2 (nl-webgl--unit b)) (aset v 3 (nl-webgl--unit a)))
  nil)

(defun nl-webgl--equation-p (mode)
  "Non-nil when MODE is a blend equation."
  (memql mode (list nl-webgl-FUNC_ADD nl-webgl-FUNC_SUBTRACT nl-webgl-FUNC_REVERSE_SUBTRACT)))

(defun nl-webgl-blend-equation-separate (gl rgb alpha)
  "Set the blend equations of the colour channels RGB and of ALPHA."
  (nl-webgl--check gl)
  (if (and (nl-webgl--equation-p rgb) (nl-webgl--equation-p alpha))
      (let ((v (nl-webgl--context-blend-state gl)))
        (aset v 0 rgb) (aset v 1 alpha) nil)
    (nl-webgl--error gl nl-webgl-INVALID_ENUM)))

(defun nl-webgl-blend-equation (gl mode)
  "Set both blend equations to MODE."
  (nl-webgl-blend-equation-separate gl mode mode))

(defun nl-webgl--factor-p (factor source)
  "Non-nil when FACTOR is a blend factor, valid as a SOURCE factor or not."
  (or (memql factor (list nl-webgl-ZERO nl-webgl-ONE nl-webgl-SRC_COLOR
                          nl-webgl-ONE_MINUS_SRC_COLOR nl-webgl-SRC_ALPHA
                          nl-webgl-ONE_MINUS_SRC_ALPHA nl-webgl-DST_ALPHA
                          nl-webgl-ONE_MINUS_DST_ALPHA nl-webgl-DST_COLOR
                          nl-webgl-ONE_MINUS_DST_COLOR nl-webgl-CONSTANT_COLOR
                          nl-webgl-ONE_MINUS_CONSTANT_COLOR nl-webgl-CONSTANT_ALPHA
                          nl-webgl-ONE_MINUS_CONSTANT_ALPHA))
      (and source (eql factor nl-webgl-SRC_ALPHA_SATURATE))))

(defun nl-webgl-blend-func-separate (gl src-rgb dst-rgb src-alpha dst-alpha)
  "Set the factors SRC-RGB DST-RGB SRC-ALPHA DST-ALPHA."
  (nl-webgl--check gl)
  (cond
   ((not (and (nl-webgl--factor-p src-rgb t) (nl-webgl--factor-p dst-rgb nil)
              (nl-webgl--factor-p src-alpha t) (nl-webgl--factor-p dst-alpha nil)))
    (nl-webgl--error gl nl-webgl-INVALID_ENUM))
   ;; WebGL forbids mixing constant colour and constant alpha.
   ((or (and (memql src-rgb (list nl-webgl-CONSTANT_COLOR nl-webgl-ONE_MINUS_CONSTANT_COLOR))
             (memql dst-rgb (list nl-webgl-CONSTANT_ALPHA nl-webgl-ONE_MINUS_CONSTANT_ALPHA)))
        (and (memql dst-rgb (list nl-webgl-CONSTANT_COLOR nl-webgl-ONE_MINUS_CONSTANT_COLOR))
             (memql src-rgb (list nl-webgl-CONSTANT_ALPHA nl-webgl-ONE_MINUS_CONSTANT_ALPHA))))
    (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
   (t (let ((v (nl-webgl--context-blend-state gl)))
        (aset v 2 src-rgb) (aset v 3 dst-rgb) (aset v 4 src-alpha) (aset v 5 dst-alpha)
        nil))))

(defun nl-webgl-blend-func (gl source destination)
  "Set the SOURCE and DESTINATION blend factors of all channels."
  (nl-webgl-blend-func-separate gl source destination source destination))

(defun nl-webgl-polygon-offset (gl factor units)
  "Set the depth offset of polygons from FACTOR and UNITS."
  (nl-webgl--check gl)
  (setq factor (nl-webgl--num factor) units (nl-webgl--num units))
  (let ((bounded (lambda (v) (cond ((> v 1.0e6) 1.0e6) ((< v -1.0e6) -1.0e6)
                                   ((= v v) v) (t 0.0)))))
    (setf (nl-webgl--context-poly-factor gl) (funcall bounded factor))
    (setf (nl-webgl--context-poly-units gl) (funcall bounded units)))
  nil)


(defun nl-webgl-cull-face (gl mode)
  "Cull the faces of MODE: FRONT, BACK or FRONT_AND_BACK."
  (nl-webgl--check gl)
  (if (memql mode (list nl-webgl-FRONT nl-webgl-BACK nl-webgl-FRONT_AND_BACK))
      (progn (setf (nl-webgl--context-cull-mode gl) mode) nil)
    (nl-webgl--error gl nl-webgl-INVALID_ENUM)))

(defun nl-webgl-front-face (gl mode)
  "Say that front faces wind as MODE: CW or CCW."
  (nl-webgl--check gl)
  (if (memql mode (list nl-webgl-CW nl-webgl-CCW))
      (progn (setf (nl-webgl--context-front-face gl) mode) nil)
    (nl-webgl--error gl nl-webgl-INVALID_ENUM)))

(defun nl-webgl-line-width (gl width)
  "Set the line WIDTH.  Only width 1 is rasterized, the required minimum."
  (nl-webgl--check gl)
  (setq width (nl-webgl--num width))
  (if (> width 0.0)
      (progn (setf (nl-webgl--context-line-width gl) width) nil)
    (nl-webgl--error gl nl-webgl-INVALID_VALUE)))

(defconst nl-webgl-extensions
  '("ANGLE_instanced_arrays" "OES_element_index_uint" "OES_standard_derivatives"
    "OES_texture_float" "OES_texture_float_linear" "OES_vertex_array_object"
    "WEBGL_depth_texture")
  "The extensions a context can enable.")

(defvar nl-webgl2-extensions)

(defun nl-webgl--extension-names (gl)
  "Return the names of the extensions GL can enable."
  (if (nl-webgl--context-es3 gl) nl-webgl2-extensions nl-webgl-extensions))

(defun nl-webgl-enable-extension (gl name)
  "Enable the extension NAME of GL.  Return nil when there is no such one."
  (nl-webgl--check gl)
  (when (member name (nl-webgl--extension-names gl))
    (unless (member name (nl-webgl--context-extensions gl))
      (push name (nl-webgl--context-extensions gl)))
    t))

(defun nl-webgl-hint (gl target mode)
  "Record the hint MODE for TARGET."
  (nl-webgl--check gl)
  (if (and (or (eql target nl-webgl-GENERATE_MIPMAP_HINT)
               ;; FRAGMENT_SHADER_DERIVATIVE_HINT_OES
               (and (eql target #x8B8B)
                    (member "OES_standard_derivatives" (nl-webgl--context-extensions gl))))
           (memql mode (list nl-webgl-FASTEST nl-webgl-NICEST nl-webgl-DONT_CARE)))
      (progn (setf (nl-webgl--context-mipmap-hint gl) mode) nil)
    (nl-webgl--error gl nl-webgl-INVALID_ENUM)))

(defun nl-webgl-sample-coverage (gl value invert)
  "Record the sample coverage VALUE and INVERT flag (no multisampling)."
  (nl-webgl--check gl)
  (setf (nl-webgl--context-coverage-value gl) (nl-webgl--unit value))
  (setf (nl-webgl--context-coverage-invert gl) (and invert t))
  nil)

(defun nl-webgl-flush (gl)
  "Let the back end of GL finish; on the CPU every call already has."
  (nl-webgl-finish gl))

(defun nl-webgl-finish (gl)
  "Let the back end of GL finish; on the CPU every call already has."
  (nl-webgl--check gl)
  (let ((b (nl-webgl--context-backend gl)))
    (when (and b (nl-webgl--backend-finish b))
      (funcall (nl-webgl--backend-finish b) gl)))
  nil)

(provide 'nl-webgl-core)
;;; nl-webgl-core.el ends here
