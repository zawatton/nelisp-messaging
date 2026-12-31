;;; nl-webgl-js.el --- WebGL 1 for scripts run by nl-js -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; `nl-webgl-js-canvas' gives the scripts of a realm a canvas whose
;; getContext("webgl") is a WebGLRenderingContext over an nl-webgl context:
;; the methods and constants of WebGL 1, WebGL objects as objects of their own
;; classes, typed arrays in and out.  `nl-webgl-js-document' adds the few
;; parts of `document' that tutorial code uses to find the canvas.
;;
;; Extensions: OES_element_index_uint and OES_standard_derivatives.
;; Float textures are filtered and, when RGBA, can be drawn to.
;;
;; The drawing buffer is made at the first getContext, with the size the canvas
;; has then; later changes of canvas.width and height are not followed.  Read
;; the picture with `nl-webgl-pixels' of `nl-webgl-js-context'.

;;; Code:

(require 'cl-lib)
(require 'nl-js)
(require 'cl-lib)

(declare-function nl-js-dom-install "nl-js-dom")
(declare-function nl-image-decode "nl-image")
(declare-function nl-image-size "nl-image")
(declare-function nl-image-type "nl-image")
(declare-function nl-canvas-read-png "nl-canvas")
(declare-function nl-canvas-put-image-data "nl-canvas-data")
(declare-function nl-canvas--image-data-make "nl-canvas-data")
(declare-function nl-image-picture-width "nl-image")
(declare-function nl-image-picture-height "nl-image")
(declare-function nl-image-picture-data "nl-image")
(declare-function nl-canvas-create "nl-canvas")
(declare-function nl-canvas-width "nl-canvas")
(declare-function nl-canvas-height "nl-canvas")
(declare-function nl-canvas-get-image-data "nl-canvas-data")
(declare-function nl-canvas-image-data-data "nl-canvas-data")
(declare-function nl-webgl-js-2d-context "nl-webgl-js-2d")
(declare-function nl-webgl2-create-context "nl-webgl2")
(declare-function nl-webgl2--slice "nl-webgl2")
(declare-function nl-webgl2-get-buffer-sub-data "nl-webgl2")
(require 'nl-webgl)
(defvar nl-webgl2--constant-names)

(defvar nl-webgl-enable-webgl2 'gpu
  "Whether `getContext' of \"webgl2\" makes a WebGL 2 context.
`gpu' (the default): only where a GPU back end draws new contexts, as the CPU
rasterizer needs seconds per frame and libraries that find WebGL 2 choose it
over WebGL 1.  nil: never.  Any other value: always.  Set it before the canvas
or the document is made.")

(defvar nl-webgl-webgl2-gpu-functions nil
  "Functions returning non-nil when a GPU back end will draw new contexts.")

(defun nl-webgl-webgl2-enabled-p ()
  "Return non-nil when pages get WebGL 2, by `nl-webgl-enable-webgl2'."
  (if (eq nl-webgl-enable-webgl2 'gpu)
      (run-hook-with-args-until-success 'nl-webgl-webgl2-gpu-functions)
    nl-webgl-enable-webgl2))

(cl-defstruct (nl-webgl-js--canvas (:constructor nl-webgl-js--canvas-make) (:copier nil))
  realm object width height gl context wrappers prototypes (extensions nil) on-draw source-function
  (kind nil))                           ; "webgl" or "webgl2"

(defvar nl-webgl-js-source-function nil
  "Function (OBJECT) returning the nl-canvas of an element of the host, or nil.
`texImage2D' asks it before reading OBJECT itself.")

(defconst nl-webgl-js--methods
  '(("activeTexture" 1) ("attachShader" 2) ("bindAttribLocation" 3) ("bindBuffer" 2)
    ("bindFramebuffer" 2) ("bindRenderbuffer" 2) ("bindTexture" 2) ("blendColor" 4)
    ("blendEquation" 1) ("blendEquationSeparate" 2) ("blendFunc" 2) ("blendFuncSeparate" 4)
    ("bufferData" 3) ("bufferSubData" 3) ("checkFramebufferStatus" 1) ("clear" 1)
    ("clearColor" 4) ("clearDepth" 1) ("clearStencil" 1) ("colorMask" 4) ("compileShader" 1)
    ("compressedTexImage2D" 7) ("compressedTexSubImage2D" 8) ("copyTexImage2D" 8)
    ("copyTexSubImage2D" 8) ("createBuffer" 0) ("createFramebuffer" 0) ("createProgram" 0)
    ("createRenderbuffer" 0) ("createShader" 1) ("createTexture" 0) ("cullFace" 1)
    ("deleteBuffer" 1) ("deleteFramebuffer" 1) ("deleteProgram" 1) ("deleteRenderbuffer" 1)
    ("deleteShader" 1) ("deleteTexture" 1) ("depthFunc" 1) ("depthMask" 1) ("depthRange" 2)
    ("detachShader" 2) ("disable" 1) ("disableVertexAttribArray" 1) ("drawArrays" 3)
    ("drawElements" 4) ("enable" 1) ("enableVertexAttribArray" 1) ("finish" 0) ("flush" 0)
    ("framebufferRenderbuffer" 4) ("framebufferTexture2D" 5) ("frontFace" 1)
    ("generateMipmap" 1) ("getActiveAttrib" 2) ("getActiveUniform" 2) ("getAttachedShaders" 1)
    ("getAttribLocation" 2) ("getBufferParameter" 2) ("getContextAttributes" 0) ("getError" 0)
    ("getFramebufferAttachmentParameter" 3) ("getParameter" 1) ("getProgramInfoLog" 1)
    ("getProgramParameter" 2) ("getRenderbufferParameter" 2) ("getShaderInfoLog" 1)
    ("getShaderParameter" 2) ("getShaderPrecisionFormat" 2) ("getShaderSource" 1)
    ("getTexParameter" 2) ("getUniform" 2) ("getUniformLocation" 2) ("getVertexAttrib" 2)
    ("getVertexAttribOffset" 2) ("hint" 2) ("isBuffer" 1) ("isContextLost" 0) ("isEnabled" 1)
    ("isFramebuffer" 1) ("isProgram" 1) ("isRenderbuffer" 1) ("isShader" 1) ("isTexture" 1)
    ("lineWidth" 1) ("linkProgram" 1) ("pixelStorei" 2) ("polygonOffset" 2) ("readPixels" 7)
    ("renderbufferStorage" 4) ("sampleCoverage" 2) ("scissor" 4) ("shaderSource" 2)
    ("stencilFunc" 3) ("stencilFuncSeparate" 4) ("stencilMask" 1) ("stencilMaskSeparate" 2)
    ("stencilOp" 3) ("stencilOpSeparate" 4) ("texImage2D" nil) ("texParameterf" 3)
    ("texParameteri" 3) ("texSubImage2D" nil) ("uniform1f" 2) ("uniform1fv" 2) ("uniform1i" 2)
    ("uniform1iv" 2) ("uniform2f" 3) ("uniform2fv" 2) ("uniform2i" 3) ("uniform2iv" 2)
    ("uniform3f" 4) ("uniform3fv" 2) ("uniform3i" 4) ("uniform3iv" 2) ("uniform4f" 5)
    ("uniform4fv" 2) ("uniform4i" 5) ("uniform4iv" 2) ("uniformMatrix2fv" 3)
    ("uniformMatrix3fv" 3) ("uniformMatrix4fv" 3) ("useProgram" 1) ("validateProgram" 1)
    ("vertexAttrib1f" 2) ("vertexAttrib1fv" 2) ("vertexAttrib2f" 3) ("vertexAttrib2fv" 2)
    ("vertexAttrib3f" 4) ("vertexAttrib3fv" 2) ("vertexAttrib4f" 5) ("vertexAttrib4fv" 2)
    ("vertexAttribPointer" 6) ("viewport" 4))
  "The methods of WebGL 1 and how many arguments each takes (nil: it varies).")

(defconst nl-webgl-js--methods2
  '(("beginQuery" 2) ("beginTransformFeedback" 1) ("bindBufferBase" 3) ("bindBufferRange" 5)
    ("bindSampler" 2) ("bindTransformFeedback" 2) ("bindVertexArray" 1) ("blitFramebuffer" 10)
    ("bufferData" 5) ("bufferSubData" 5) ("clearBufferfi" 4) ("clearBufferfv" 3)
    ("clearBufferiv" 3) ("clearBufferuiv" 3) ("clientWaitSync" 3) ("copyBufferSubData" 5)
    ("copyTexSubImage3D" 9) ("createQuery" 0) ("createSampler" 0) ("createTransformFeedback" 0)
    ("createVertexArray" 0) ("deleteQuery" 1) ("deleteSampler" 1) ("deleteSync" 1)
    ("deleteTransformFeedback" 1) ("deleteVertexArray" 1) ("drawArraysInstanced" 4)
    ("drawBuffers" 1) ("drawElementsInstanced" 5) ("drawRangeElements" 6) ("endQuery" 1)
    ("endTransformFeedback" 0) ("fenceSync" 2) ("framebufferTextureLayer" 5)
    ("getActiveUniformBlockName" 2) ("getActiveUniformBlockParameter" 3)
    ("getActiveUniforms" 3) ("getBufferSubData" 5) ("getIndexedParameter" 2)
    ("getInternalformatParameter" 3) ("getQuery" 2) ("getQueryParameter" 2)
    ("getSamplerParameter" 2) ("getSyncParameter" 2) ("getTransformFeedbackVarying" 2)
    ("getUniformBlockIndex" 2) ("getUniformIndices" 2) ("invalidateFramebuffer" 2)
    ("invalidateSubFramebuffer" 6) ("isQuery" 1) ("isSampler" 1) ("isSync" 1)
    ("isTransformFeedback" 1) ("isVertexArray" 1) ("pauseTransformFeedback" 0)
    ("readBuffer" 1) ("renderbufferStorageMultisample" 5) ("resumeTransformFeedback" 0)
    ("samplerParameterf" 3) ("samplerParameteri" 3) ("texImage3D" nil) ("texStorage2D" 5)
    ("texStorage3D" 6) ("texSubImage3D" nil) ("transformFeedbackVaryings" 3)
    ("uniform1fv" 4) ("uniform2fv" 4) ("uniform3fv" 4) ("uniform4fv" 4) ("uniform1iv" 4)
    ("uniform2iv" 4) ("uniform3iv" 4) ("uniform4iv" 4) ("uniform1ui" 2) ("uniform2ui" 3)
    ("uniform3ui" 4) ("uniform4ui" 5) ("uniform1uiv" 4) ("uniform2uiv" 4)
    ("uniform3uiv" 4) ("uniform4uiv" 4) ("uniformBlockBinding" 3) ("uniformMatrix2fv" 5)
    ("uniformMatrix3fv" 5) ("uniformMatrix4fv" 5) ("uniformMatrix2x3fv" 5)
    ("uniformMatrix3x2fv" 5) ("uniformMatrix2x4fv" 5) ("uniformMatrix4x2fv" 5)
    ("uniformMatrix3x4fv" 5) ("uniformMatrix4x3fv" 5) ("vertexAttribDivisor" 2)
    ("vertexAttribI4i" 5) ("vertexAttribI4iv" 2) ("vertexAttribI4ui" 5)
    ("vertexAttribI4uiv" 2) ("vertexAttribIPointer" 5) ("waitSync" 3))
  "What WebGL 2 adds to `nl-webgl-js--methods', or takes more arguments for.")

(defconst nl-webgl-js--classes2
  '("WebGLSampler" "WebGLQuery" "WebGLSync" "WebGLTransformFeedback" "WebGLVertexArrayObject")
  "The object classes WebGL 2 adds.")

(defconst nl-webgl-js--classes
  '("WebGLBuffer" "WebGLFramebuffer" "WebGLProgram" "WebGLRenderbuffer" "WebGLShader"
    "WebGLTexture" "WebGLUniformLocation" "WebGLVertexArrayObjectOES"))

(defun nl-webgl-js--lisp-name (name)
  "Return the nl-webgl function of the WebGL method NAME."
  (let ((case-fold-search nil))
    (intern (concat "nl-webgl-"
                    (downcase (replace-regexp-in-string
                               "\\([A-Z]\\)" "-\\1"
                               (replace-regexp-in-string
                                "3D" "-3d" (replace-regexp-in-string "2D" "-2d" name t t)
                                t t)))))))

(defun nl-webgl-js--function (name kind)
  "Return the Lisp function of the method NAME of a context of KIND."
  (let ((plain (nl-webgl-js--lisp-name name)))
    (or (and (equal kind "webgl2")
             (let ((two (intern (concat "nl-webgl2-" (substring (symbol-name plain) 9)))))
               (and (fboundp two) two)))
        plain)))

;;;; Values from JavaScript.

(defun nl-webgl-js--property (object name)
  "Return the property NAME of the JavaScript OBJECT."
  (nl-js--get object (nl-js-to-utf16 name)))

(defun nl-webgl-js--typed (object)
  "Return the typed array or buffer OBJECT as an nl-webgl typed array."
  (if (eq (aref object 3) 'ArrayBuffer)
      (nl-webgl-uint8-array (append (nl-js--buffer-bytes (aref object 6)) nil))
    (let ((values (nl-js--typed-values object)))
      (funcall (pcase (aref (aref object 6) 0)
                 ('Float32Array #'nl-webgl-float32-array)
                 ('Float64Array #'nl-webgl-float32-array)
                 ('Int8Array #'nl-webgl-int8-array)
                 ('Int16Array #'nl-webgl-int16-array)
                 ('Uint16Array #'nl-webgl-uint16-array)
                 ('Int32Array #'nl-webgl-int32-array)
                 ('Uint32Array #'nl-webgl-uint32-array)
                 (_ #'nl-webgl-uint8-array))
               values))))

(defvar nl-webgl-js--sources (make-hash-table :test 'eq :weakness 'key)
  "Image and canvas elements to what they hold.
An image maps to (image . PICTURE), a canvas to (2d . NL-CANVAS) or
\(webgl . HANDLE).")

(defun nl-webgl-js--unpremultiplied (pixels)
  "Return a copy of PIXELS as a 2D canvas gives them back.
It keeps them premultiplied, so translucent colours lose precision."
  (let ((out (copy-sequence pixels))
        (i 0))
    (while (< i (length out))
      (let* ((p (aref out i))
             (a (logand p 255)))
        (unless (= a 255)
          (let ((value a))
            (when (> a 0)
              (dolist (shift '(8 16 24))
                (let ((c (/ (+ (* (logand (ash p (- shift)) 255) a) 127) 255)))
                  (setq value (logior value
                                      (ash (min 255 (/ (+ (* c 255) (/ a 2)) a)) shift))))))
            (aset out i value))))
      (setq i (1+ i)))
    out))

(defun nl-webgl-js--element-size (element name)
  "The NAME, \"width\" or \"height\", of ELEMENT as a whole number."
  (let ((n (nl-js--to-number (nl-webgl-js--property element name))))
    (if (and (= n n) (<= 0 n 4096)) (truncate n) 0)))

(defun nl-webgl-js--surface (element)
  "Return the nl-canvas of the canvas ELEMENT, of its present size."
  (require 'nl-canvas)
  (let* ((width (max 1 (nl-webgl-js--element-size element "width")))
         (height (max 1 (nl-webgl-js--element-size element "height")))
         (entry (gethash element nl-webgl-js--sources)))
    (unless (and (eq (car entry) '2d)
                 (= (nl-canvas-width (cdr entry)) width)
                 (= (nl-canvas-height (cdr entry)) height))
      (setq entry (cons '2d (nl-canvas-create width height)))
      (puthash element entry nl-webgl-js--sources))
    (cdr entry)))

(defun nl-webgl-js--canvas-source (value)
  "Return the nl-canvas that drawImage takes for the element VALUE, or nil."
  (let ((entry (and (nl-js--objectp value) (gethash value nl-webgl-js--sources))))
    (pcase (car entry)
      ('2d (cdr entry))
      ('image
       (or (nth 2 entry)
           (let* ((image (nth 1 entry))
                  (width (nl-webgl--image-width image))
                  (height (nl-webgl--image-height image))
                  (pixels (nl-webgl--image-pixels image))
                  (bytes (make-vector (* width height 4) 0)))
             (require 'nl-canvas)
             (dotimes (i (* width height))
               (dotimes (k 4)
                 (aset bytes (+ (* i 4) k)
                       (logand (ash (aref pixels i) (- (* 8 (- 3 k)))) 255))))
             (let ((canvas (nl-canvas-create width height)))
               (nl-canvas-put-image-data
                canvas (nl-canvas--image-data-make :width width :height height :data bytes)
                0 0)
               (setcdr (cdr entry) (list canvas))
               canvas)))))))

(defun nl-webgl-js--image (object)
  "Return the image, canvas or ImageData OBJECT as an image source."
  (let ((entry (gethash object nl-webgl-js--sources))
        (host (and nl-webgl-js-source-function
                   (funcall nl-webgl-js-source-function object))))
    (when host
      (setq entry (cons '2d host)))
    (pcase (car entry)
      ('image (nth 1 entry))
      ('2d
       (let ((image (nl-webgl-js--canvas-image
                     (or host (nl-webgl-js--surface object)))))
         (nl-webgl-image (nl-webgl--image-width image) (nl-webgl--image-height image)
                         (nl-webgl-js--unpremultiplied (nl-webgl--image-pixels image)))))
      ('webgl
       (let* ((gl (nl-webgl-js--canvas-gl (cdr entry))))
         (nl-webgl-image (nl-webgl-js--canvas-width (cdr entry))
                         (nl-webgl-js--canvas-height (cdr entry))
                         (nl-webgl-js--straight (nl-webgl-pixels gl)))))
      (_
       (let* ((width (nl-webgl-js--element-size object "width"))
              (height (nl-webgl-js--element-size object "height"))
              (data (nl-webgl-js--property object "data")))
         (cond
          ((nl-js--objectp data)
           (unless (and (> width 0) (> height 0))
             (nl-js--throw-error "TypeError" "bad image source"))
           (let ((pixels (make-vector (* width height) 0)))
             (dotimes (i (* width height))
               (let ((at (* i 4)))
                 (aset pixels i
                       (logior (logior (ash (truncate (nl-js--typed-get-impl data at)) 24)
                                       (ash (truncate (nl-js--typed-get-impl data (+ at 1))) 16))
                               (logior (ash (truncate (nl-js--typed-get-impl data (+ at 2))) 8)
                                       (truncate (nl-js--typed-get-impl data (+ at 3))))))))
             (nl-webgl-image width height pixels)))
          ;; A canvas nothing was drawn on is transparent; an image that is
          ;; not loaded has nothing to upload.
          ((equal (nl-webgl-js--tag object) "CANVAS")
           (nl-webgl-image (max 1 width) (max 1 height)
                           (make-vector (* (max 1 width) (max 1 height)) 0)))
          ((equal (nl-webgl-js--tag object) "IMG") (nl-webgl--image-make :width 0 :height 0))
          (t (nl-js--throw-error "TypeError" "bad image source"))))))))

(defun nl-webgl-js--tag (object)
  "Return the tagName of OBJECT, or nil."
  (let ((tag (nl-webgl-js--property object "tagName")))
    (and (stringp tag) (nl-js-from-utf16 tag))))

(defun nl-webgl-js--straight (pixels)
  "Return PIXELS of a drawing buffer with their alpha divided out."
  (let ((out (copy-sequence pixels))
        (i 0))
    (while (< i (length out))
      (let* ((p (aref out i))
             (a (logand p 255)))
        (when (< 0 a 255)
          (let ((value a))
            (dolist (shift '(8 16 24))
              (setq value (logior value
                                  (ash (min 255 (/ (+ (* (logand (ash p (- shift)) 255) 255)
                                                      (/ a 2))
                                                   a))
                                       shift))))
            (aset out i value))))
      (setq i (1+ i)))
    out))

(defun nl-webgl-js--value (v)
  "Return the Lisp argument for the JavaScript value V."
  (cond ((floatp v) (if (and (< (abs v) 1.0e15) (= v (ftruncate v))) (truncate v) v))
        ((integerp v) v)
        ((stringp v) (nl-js-from-utf16 v))
        ((eq v t) t)
        ((or (null v) (memq v '(:null :undefined))) nil)
        ((not (nl-js--objectp v)) v)
        ((memq (aref v 3) '(TypedArray ArrayBuffer)) (nl-webgl-js--typed v))
        ((eq (aref v 3) 'Array)
         (vconcat (mapcar #'nl-webgl-js--value (nl-js--like-list v))))
        ((nl-js-host-data v))
        (t (nl-webgl-js--image v))))

;;;; Values to JavaScript.

(defun nl-webgl-js--class-of (value)
  "Return the class name of the WebGL object VALUE, or nil."
  (cond ((nl-webgl--buffer-p value) "WebGLBuffer")
        ((nl-webgl--framebuffer-p value) "WebGLFramebuffer")
        ((nl-webgl--program-p value) "WebGLProgram")
        ((nl-webgl--renderbuffer-p value) "WebGLRenderbuffer")
        ((nl-webgl--shader-p value) "WebGLShader")
        ((nl-webgl--texture-p value) "WebGLTexture")
        ((nl-webgl--location-p value) "WebGLUniformLocation")
        ((nl-webgl--vertex-array-p value) "WebGLVertexArrayObjectOES")
        ;; The predicates of nl-webgl2, which only a WebGL 2 page has loaded.
        ((and (recordp value)
              (cdr (assq (aref value 0) '((nl-webgl2--sampler . "WebGLSampler")
                                          (nl-webgl2--query . "WebGLQuery")
                                          (nl-webgl2--sync-object . "WebGLSync")
                                          (nl-webgl2--feedback . "WebGLTransformFeedback"))))))))

(defun nl-webgl-js--wrap (canvas value)
  "Return the JavaScript object of the WebGL object VALUE of CANVAS."
  (or (gethash value (nl-webgl-js--canvas-wrappers canvas))
      (let ((object (nl-js--make
                     (cdr (assoc (let ((class (nl-webgl-js--class-of value)))
                                   (if (and (equal class "WebGLVertexArrayObjectOES")
                                            (equal (nl-webgl-js--canvas-kind canvas) "webgl2"))
                                       "WebGLVertexArrayObject"
                                     class))
                                 (nl-webgl-js--canvas-prototypes canvas)))
                     'Object)))
        (nl-js-set-host-data object value)
        (puthash value object (nl-webgl-js--canvas-wrappers canvas)))))

(defun nl-webgl-js--record (plist)
  "Return the object with the camel case names of the keys of PLIST."
  (let ((object (nl-js--new-object)))
    (while plist
      (let* ((parts (split-string (substring (symbol-name (pop plist)) 1) "-"))
             (name (apply #'concat (car parts) (mapcar #'capitalize (cdr parts))))
             (value (pop plist)))
        (nl-js--define object (nl-js-to-utf16 name)
                       (if (stringp value) (nl-js-to-utf16 value) value) t t t)))
    object))

(defun nl-webgl-js--array-kind (method pname values)
  "Return the typed array kind for VALUES returned by METHOD for PNAME, or nil."
  (cond ((equal method "getParameter")
         (cond ((memql pname (list nl-webgl-VIEWPORT nl-webgl-SCISSOR_BOX
                                   nl-webgl-MAX_VIEWPORT_DIMS))
                'Int32Array)
               ((eql pname nl-webgl-COMPRESSED_TEXTURE_FORMATS) 'Uint32Array)
               ((eql pname nl-webgl-COLOR_WRITEMASK) nil)
               (t 'Float32Array)))
        ((equal method "getVertexAttrib") 'Float32Array)
        ((equal method "getUniform")
         (cond ((floatp (aref values 0)) 'Float32Array)
               ((integerp (aref values 0)) 'Int32Array)))))

(defconst nl-webgl-js--boolean-names
  '(BLEND CULL_FACE DEPTH_TEST DEPTH_WRITEMASK DITHER POLYGON_OFFSET_FILL SAMPLE_COVERAGE_INVERT
          SCISSOR_TEST STENCIL_TEST UNPACK_FLIP_Y_WEBGL UNPACK_PREMULTIPLY_ALPHA_WEBGL
          COMPILE_STATUS DELETE_STATUS LINK_STATUS VALIDATE_STATUS
          VERTEX_ATTRIB_ARRAY_ENABLED VERTEX_ATTRIB_ARRAY_NORMALIZED)
  "The parameters whose value is a boolean.")

(defconst nl-webgl-js--boolean-names2
  '(RASTERIZER_DISCARD TRANSFORM_FEEDBACK_ACTIVE TRANSFORM_FEEDBACK_PAUSED
                       QUERY_RESULT_AVAILABLE TEXTURE_IMMUTABLE_FORMAT)
  "The further boolean parameters of WebGL 2.")

(defun nl-webgl-js--result (canvas method value arguments)
  "Return for CANVAS the JavaScript result VALUE of METHOD with ARGUMENTS."
  (cond
   ((string-prefix-p "is" method) (and value t))
   ((not (or (string-prefix-p "get" method) (string-prefix-p "create" method)
             (member method '("checkFramebufferStatus" "fenceSync" "clientWaitSync"))))
    :undefined)
   ((null value)
    (let ((pname (car (last arguments))))
      (cond ((and (integerp pname)
                  (or (string-suffix-p "Parameter" method) (equal method "getVertexAttrib"))
                  (cl-some (lambda (n)
                             (eql pname (symbol-value (intern (format "nl-webgl-%s" n)))))
                           (if (equal (nl-webgl-js--canvas-kind canvas) "webgl2")
                               (append nl-webgl-js--boolean-names nl-webgl-js--boolean-names2)
                             nl-webgl-js--boolean-names)))
             nil)
            ((member method '("getAttachedShaders")) (nl-js--array nil))
            (t :null))))
   ((nl-webgl-js--class-of value) (nl-webgl-js--wrap canvas value))
   ((stringp value) (nl-js-to-utf16 value))
   ((vectorp value)
    (let ((kind (and (> (length value) 0)
                     (nl-webgl-js--array-kind method (car arguments) value)))
          (list (append value nil)))
      (cond ((and (not kind) (equal method "getParameter")
                  (eql (car arguments) nl-webgl-COMPRESSED_TEXTURE_FORMATS))
             (nl-js--typed-from-list 'Uint32Array list))
            (kind (nl-js--typed-from-list kind list))
            (t (nl-js--array list)))))
   ((keywordp (car-safe value)) (nl-webgl-js--record value))
   ((consp value)
    (nl-js--array (mapcar (lambda (v)
                            (if (nl-webgl-js--class-of v) (nl-webgl-js--wrap canvas v) v))
                          value)))
   (t value)))

;;;; The context object.

(defun nl-webgl-js--read-pixels (gl arguments)
  "Run readPixels on GL with the JavaScript ARGUMENTS."
  (let* ((target (nth 6 arguments))
         (converted (mapcar #'nl-webgl-js--value (butlast arguments (- (length arguments) 6)))))
    (unless (and (nl-js--objectp target) (eq (aref target 3) 'TypedArray))
      (nl-js--throw-error "TypeError" "readPixels needs a typed array"))
    (let* ((array (nl-webgl-js--typed target))
           (data (nl-webgl-array-data array)))
      (apply #'nl-webgl-read-pixels gl (append converted (list array)))
      (dotimes (i (length data))
        (nl-js--typed-set-impl target i (aref data i))))
    :undefined))

(defun nl-webgl-js--get-buffer-sub-data (gl arguments)
  "Run getBufferSubData on GL with the JavaScript ARGUMENTS."
  (let ((target (nth 2 arguments)))
    (unless (and (nl-js--objectp target) (eq (aref target 3) 'TypedArray))
      (nl-js--throw-error "TypeError" "getBufferSubData needs a typed array"))
    (let* ((array (nl-webgl-js--typed target))
           (data (nl-webgl-array-data array)))
      (apply #'nl-webgl2-get-buffer-sub-data gl
             (nl-webgl-js--value (car arguments)) (nl-webgl-js--value (cadr arguments))
             array (mapcar #'nl-webgl-js--value (nthcdr 3 arguments)))
      (dotimes (i (length data))
        (nl-js--typed-set-impl target i (aref data i))))
    :undefined))

(defun nl-webgl-js--ranged (name arguments)
  "Apply the source offset and length of the uniform call NAME to ARGUMENTS."
  (let* ((at (if (string-prefix-p "uniformMatrix" name) 2 1))
         (more (nthcdr (1+ at) arguments)))
    (if (not more)
        arguments
      (let* ((data (nth at arguments))
             (start (car more))
             (length (or (cadr more) 0))
             (cut (if (vectorp data)
                      (let ((end (if (= length 0) (length data) (+ start length))))
                        (unless (<= 0 start end (length data))
                          (nl-js--throw-error "TypeError" "%s: range outside the data" name))
                        (cl-subseq data start end))
                    (nl-webgl2--slice data start length))))
        (append (cl-subseq arguments 0 at) (list cut))))))

(defun nl-webgl-js--method (canvas name count &optional lisp)
  "Return the function of the method NAME of CANVAS taking COUNT arguments.
LISP is the function to call when it is not the one NAME gives."
  (let* ((kind (nl-webgl-js--canvas-kind canvas))
         (function (or lisp (nl-webgl-js--function name kind)))
         (ranged (and (equal kind "webgl2")
                      (string-match-p "\\`uniform\\(?:Matrix.+\\|[1-4]u?[fi]\\)v\\'" name)))
         (gl (nl-webgl-js--canvas-gl canvas)))
    (lambda (_this &rest arguments)
      (when (and count (> (length arguments) count))
        (setq arguments (butlast arguments (- (length arguments) count))))
      ;; Throw outside the handler: NeLisp loses the handler's variable when
      ;; the handler itself throws to a script.
      (let* ((problem nil)
             (result
              (condition-case err
                  (cond
                   ((equal name "readPixels")
                    (nl-webgl-js--read-pixels gl arguments))
                   ((equal name "getBufferSubData")
                    (nl-webgl-js--get-buffer-sub-data gl arguments))
                   (t
                    (let* ((nl-webgl-js-source-function
                            (or (nl-webgl-js--canvas-source-function canvas)
                                nl-webgl-js-source-function))
                           (converted (mapcar #'nl-webgl-js--value arguments)))
                      ;; A script's true, false and null are numbers to GL.
                      (when (and converted
                                 (string-match-p "\\`\\(?:uniform[1-4]u?[fi]\\|vertexAttrib[1-4]f\\)\\'" name))
                        (setcdr converted (mapcar (lambda (v) (pcase v ('t 1) ('nil 0) (_ v)))
                                                  (cdr converted))))
                      (when ranged
                        (setq converted (nl-webgl-js--ranged name converted)))
                      (nl-webgl-js--result canvas name (apply function gl converted) converted))))
                (nl-webgl-error (setq problem (format "%s" (car (cdr err)))) nil)
                (wrong-number-of-arguments (setq problem "wrong number of arguments") nil)
                (wrong-type-argument (setq problem "bad argument") nil))))
        (if problem
            (nl-js--throw-error "TypeError" "%s: %s" name problem)
          (when (and (nl-webgl-js--canvas-on-draw canvas)
                     (string-match-p "\\`\\(?:clear\\'\\|draw\\)" name))
            (funcall (nl-webgl-js--canvas-on-draw canvas)))
          result)))))

(defconst nl-webgl-js--extensions
  '(("OES_standard_derivatives"
     (("FRAGMENT_SHADER_DERIVATIVE_HINT_OES" . #x8B8B)) nil)
    ("OES_vertex_array_object"
     (("VERTEX_ARRAY_BINDING_OES" . #x85B5))
     (("createVertexArrayOES" nl-webgl-create-vertex-array 0)
      ("bindVertexArrayOES" nl-webgl-bind-vertex-array 1)
      ("deleteVertexArrayOES" nl-webgl-delete-vertex-array 1)
      ("isVertexArrayOES" nl-webgl-is-vertex-array 1)))
    ("ANGLE_instanced_arrays"
     (("VERTEX_ATTRIB_ARRAY_DIVISOR_ANGLE" . #x88FE))
     (("vertexAttribDivisorANGLE" nl-webgl-vertex-attrib-divisor 2)
      ("drawArraysInstancedANGLE" nl-webgl-draw-arrays-instanced 4)
      ("drawElementsInstancedANGLE" nl-webgl-draw-elements-instanced 5)))
    ("WEBGL_depth_texture" (("UNSIGNED_INT_24_8_WEBGL" . #x84FA)) nil)
    ("OES_texture_float" nil nil)
    ("OES_texture_float_linear" nil nil))
  "Extension objects: (NAME CONSTANTS METHODS), a method (NAME FUNCTION COUNT).")

(defun nl-webgl-js--extension-object (canvas name)
  "Return a new object for the extension NAME of CANVAS."
  (let ((object (nl-js--new-object))
        (entry (assoc name nl-webgl-js--extensions)))
    (dolist (c (nth 1 entry))
      (nl-js--define object (car c) (cdr c) nil t nil))
    (dolist (m (nth 2 entry))
      (nl-js--define object (car m)
                     (nl-js--closure
                      (nl-webgl-js--method canvas (car m) (nth 2 m) (nth 1 m))
                      (car m) (nth 2 m))
                     t nil t))
    object))

(defun nl-webgl-js--extension (canvas name)
  "Return the extension object NAME of CANVAS, or :null."
  (let ((gl (nl-webgl-js--canvas-gl canvas)))
    (if (not (nl-webgl-enable-extension gl name)) :null
      ;; Asking again gives the same object.
      (let ((made (assoc name (nl-webgl-js--canvas-extensions canvas))))
        (unless made
          (setq made (cons name (nl-webgl-js--extension-object canvas name)))
          (push made (nl-webgl-js--canvas-extensions canvas)))
        (cdr made)))))

(defun nl-webgl-js--constants (object &optional two)
  "Define the WebGL constants on the JavaScript OBJECT, those of WebGL 2 when TWO."
  (dolist (n (if two
                 (append nl-webgl--constant-names nl-webgl2--constant-names)
               nl-webgl--constant-names))
    (nl-js--define object (nl-js-to-utf16 (symbol-name n))
                   (symbol-value (intern (format "nl-webgl-%s" n))) nil t nil)))

(defun nl-webgl-js--kind (kind)
  "Return the context kind that getContext of KIND makes, or nil."
  (cond ((member kind '("webgl" "experimental-webgl")) "webgl")
        ((and (equal kind "webgl2") (nl-webgl-webgl2-enabled-p)) "webgl2")))

(defun nl-webgl-js--get-context (canvas kind attributes)
  "Return the context of CANVAS for getContext of KIND with ATTRIBUTES, or :null."
  (let ((kind (nl-webgl-js--kind kind)))
    (cond ((not kind) :null)
          ((not (nl-webgl-js--canvas-context canvas))
           (nl-webgl-js--new-context canvas attributes kind))
          ((equal kind (nl-webgl-js--canvas-kind canvas))
           (nl-webgl-js--canvas-context canvas))
          (t :null))))

(defun nl-webgl-js--new-context (canvas attributes &optional kind)
  "Make the context of CANVAS with the JavaScript ATTRIBUTES, of KIND."
  (let ((plist nil))
    (when (nl-js--objectp attributes)
      (dolist (a '(("alpha" . :alpha) ("depth" . :depth) ("stencil" . :stencil)
                   ("antialias" . :antialias) ("premultipliedAlpha" . :premultiplied-alpha)
                   ("preserveDrawingBuffer" . :preserve-drawing-buffer)))
        (let ((v (nl-webgl-js--property attributes (car a))))
          (unless (eq v :undefined)
            (setq plist (cons (cdr a) (cons (nl-js--truthy v) plist)))))))
    (unless (plist-member plist :antialias)
      (setq plist (cons :antialias (cons t plist))))
    (let* ((two (equal kind "webgl2"))
           (gl (progn
                 (when two (require 'nl-webgl2))
                 (funcall (if two #'nl-webgl2-create-context #'nl-webgl-create-context)
                          (nl-webgl-js--canvas-width canvas)
                          (nl-webgl-js--canvas-height canvas) plist)))
           (context (nl-js--make
                     (cdr (assoc (if two "WebGL2RenderingContext" "WebGLRenderingContext")
                                 (nl-webgl-js--canvas-prototypes canvas)))
                     'Object)))
      (setf (nl-webgl-js--canvas-gl canvas) gl
            (nl-webgl-js--canvas-context canvas) context
            (nl-webgl-js--canvas-kind canvas) (if two "webgl2" "webgl"))
      (nl-webgl-js--constants context two)
      ;; A later entry of the same name replaces the WebGL 1 one.
      (dolist (m (if two
                     (append nl-webgl-js--methods nl-webgl-js--methods2)
                   nl-webgl-js--methods))
        (nl-js--define context (nl-js-to-utf16 (car m))
                       (nl-js--closure
                        (let ((f (nl-webgl-js--method canvas (car m) (cadr m))))
                          f)
                        (car m) (or (cadr m) 0))
                       t nil t))
      (nl-js--define context "getExtension"
                     (nl-js--closure
                      (lambda (_this &rest a)
                        (nl-webgl-js--extension canvas (nl-webgl-js--value (car a))))
                      "getExtension" 1)
                     t nil t)
      (nl-js--define context "getSupportedExtensions"
                     (nl-js--closure
                      (lambda (_this &rest _)
                        (nl-js--array (mapcar #'nl-js-to-utf16
                                              (nl-webgl--extension-names gl))))
                      "getSupportedExtensions" 0)
                     t nil t)
      (nl-js--define context "canvas" (nl-webgl-js--canvas-object canvas) nil t nil)
      (nl-js--define context "drawingBufferWidth" (nl-webgl-js--canvas-width canvas) nil t nil)
      (nl-js--define context "drawingBufferHeight" (nl-webgl-js--canvas-height canvas) nil t nil)
      context)))

;;;; A canvas element of a host that has its own document.

(defun nl-webgl-js--class-names ()
  "Return the names of the classes a realm gets, the context class first."
  (let ((one (cons "WebGLRenderingContext" nl-webgl-js--classes)))
    (if (nl-webgl-webgl2-enabled-p)
        (progn (require 'nl-webgl2)
               (append one (cons "WebGL2RenderingContext" nl-webgl-js--classes2)))
      one)))

(defun nl-webgl-js--class-constants (classes)
  "Put the constants on the context classes among CLASSES."
  (nl-webgl-js--constants (cdr (car classes)))
  (let ((two (assoc "WebGL2RenderingContext" classes)))
    (when two (nl-webgl-js--constants (cdr two) t))))

(defun nl-webgl-js--classes-of (realm)
  "Define the WebGL classes in REALM and return the alist of their prototypes."
  (let ((classes (mapcar (lambda (name) (cons name (nl-js-define-class realm name)))
                         (nl-webgl-js--class-names))))
    (nl-js--call-in
     realm
     (lambda ()
       (nl-webgl-js--class-constants classes)
       (mapcar (lambda (c)
                 (let ((prototype (nl-js--get (cdr c) "prototype")))
                   (nl-js--define prototype nl-js--sym-to-string-tag
                                  (nl-js-to-utf16 (car c)) nil nil t)
                   (cons (car c) prototype)))
               classes)))))

(defun nl-webgl-js-attach (realm element width height attributes
                                 &optional prototypes on-draw source kind)
  "Make the WebGL context of ELEMENT, a canvas object of REALM.
WIDTH and HEIGHT size the drawing buffer and ATTRIBUTES is the JavaScript
argument of getContext.  PROTOTYPES is `nl-webgl-js-prototypes' of an earlier
handle of REALM, so that the classes are defined once.  ON-DRAW is called
after each call that draws or clears.  SOURCE is used as
`nl-webgl-js-source-function` in the calls of this context.  KIND is the
first argument of getContext, \"webgl\" when nil; the caller checks it with
`nl-webgl-js--kind'.
Return a handle."
  (let ((canvas (nl-webgl-js--canvas-make
                 :realm realm :object element :width width :height height
                 :wrappers (make-hash-table :test 'eq :weakness 'key)
                 :on-draw on-draw :source-function source
                 :prototypes (or prototypes (nl-webgl-js--classes-of realm)))))
    (nl-js--call-in realm (lambda ()
                            (nl-webgl-js--new-context canvas attributes
                                                      (nl-webgl-js--kind (or kind "webgl")))))
    canvas))

(defun nl-webgl-js-define-classes (realm)
  "Define the WebGL classes in REALM before any context of it exists.
Return what `nl-webgl-js-attach' takes as PROTOTYPES."
  (nl-webgl-js--classes-of realm))

(defun nl-webgl-js-prototypes (handle)
  "The class prototypes of HANDLE, for `nl-webgl-js-attach'."
  (nl-webgl-js--canvas-prototypes handle))

(defun nl-webgl-js-context-object (handle)
  "The JavaScript context object of HANDLE."
  (nl-webgl-js--canvas-context handle))

(defun nl-webgl-js-resize (handle width height)
  "Give the drawing buffer of HANDLE the new WIDTH and HEIGHT, cleared."
  (nl-webgl-resize-drawing-buffer (nl-webgl-js--canvas-gl handle) width height)
  (setf (nl-webgl-js--canvas-width handle) width
        (nl-webgl-js--canvas-height handle) height)
  (let ((context (nl-webgl-js--canvas-context handle)))
    (nl-js--call-in
     (nl-webgl-js--canvas-realm handle)
     (lambda ()
       (nl-js--define context "drawingBufferWidth" width nil t nil)
       (nl-js--define context "drawingBufferHeight" height nil t nil)))))

(defun nl-webgl-js-picture (handle &optional composite dest)
  "The drawing buffer of HANDLE as an nl-canvas.
With COMPOSITE non-nil, clear the buffer afterwards unless the context
preserves it, as a browser does when it shows the canvas.  DEST, an earlier
picture, is overwritten and returned when it has the size of the buffer."
  (require 'nl-canvas)
  (require 'nl-canvas-data)
  (let* ((gl (nl-webgl-js--canvas-gl handle))
         (width (nl-webgl-js--canvas-width handle))
         (height (nl-webgl-js--canvas-height handle))
         (canvas (if (and dest
                          (= (nl-canvas--canvas-width dest) width)
                          (= (nl-canvas--canvas-height dest) height)
                          (not (nl-canvas--canvas-backend dest)))
                     dest
                   (nl-canvas-create width height))))
    (let ((ready (and composite
                      (not (nl-canvas--canvas-backend canvas))
                      (nl-webgl-present-bytes gl))))
      (cond
       (ready
        (let* ((attributes (nl-webgl--context-attributes gl))
               (alpha (plist-get attributes :alpha)))
          (nl-canvas--set-frame
           canvas (car ready)
           (and alpha (plist-get attributes :premultiplied-alpha) t)
           (if (or (not alpha) (cdr ready)) t 'no))))
       ((nl-canvas--canvas-backend canvas)
        ;; Its pixels live elsewhere: hand them over as image data.
        (nl-webgl-js--put-picture canvas (nl-webgl-js--shown gl composite) width height))
       (t
        ;; All of it is replaced, so an older frame need not be unpacked.
        (nl-canvas--drop-frame canvas)
        (if composite
            (nl-webgl-present gl (nl-canvas--canvas-pixels canvas))
          (cl-replace (nl-canvas--canvas-pixels canvas) (nl-webgl-js--shown gl nil))))))
    canvas))

(defun nl-webgl-js--shown (gl composite)
  "Return the straight pixels of GL, composited when COMPOSITE."
  (if composite
      (nl-webgl-present gl)
    (let ((live (nl-webgl-pixels gl)))
      (if (plist-get (nl-webgl--context-attributes gl) :premultiplied-alpha)
          (nl-webgl-js--straight live)
        live))))

(defun nl-webgl-js--put-picture (canvas pixels width height)
  "Put the packed PIXELS of WIDTH by HEIGHT on CANVAS."
  (let ((bytes (make-vector (* width height 4) 0))
        (i 0) (at 0) (n (* width height)))
    (while (< i n)
      (let ((p (aref pixels i)))
        (aset bytes at (ash p -24))
        (aset bytes (+ at 1) (logand (ash p -16) 255))
        (aset bytes (+ at 2) (logand (ash p -8) 255))
        (aset bytes (+ at 3) (logand p 255)))
      (setq i (1+ i) at (+ at 4)))
    (nl-canvas-put-image-data
     canvas (nl-canvas--image-data-make :width width :height height :data bytes) 0 0)))

;;;; The host side.

(defun nl-webgl-js--realm-setup (canvas)
  "Give the realm of CANVAS the WebGL classes and constants."
  (let* ((realm (nl-webgl-js--canvas-realm canvas))
         (names (nl-webgl-js--class-names))
         (classes (mapcar (lambda (name) (cons name (nl-js-define-class realm name)))
                          names)))
    ;; Libraries tell the objects apart by their class tags.
    (nl-js-run realm (format "[%s].forEach(function (c) {
  Object.defineProperty(c.prototype, Symbol.toStringTag, { value: c.name, configurable: true });
});" (mapconcat #'identity names ",")))
    (nl-js--call-in
     realm
     (lambda ()
       (nl-webgl-js--class-constants classes)
       (setf (nl-webgl-js--canvas-prototypes canvas)
             (mapcar (lambda (c) (cons (car c) (nl-js--get (cdr c) "prototype")))
                     classes))))))

(defun nl-webgl-js-canvas (realm name &optional width height)
  "Define in REALM the global canvas NAME of WIDTH by HEIGHT (300 by 150).
Return a handle for `nl-webgl-js-context' and `nl-webgl-js-document'."
  (let* ((canvas (nl-webgl-js--canvas-make
                  :realm realm :width (or width 300) :height (or height 150)
                  :wrappers (make-hash-table :test 'eq :weakness 'key)))
         (size (lambda (slot)
                 (list (lambda (_this) (if (eq slot 'width) (nl-webgl-js--canvas-width canvas)
                                         (nl-webgl-js--canvas-height canvas)))
                       (lambda (_this v)
                         (let ((n (nl-webgl-js--value v)))
                           (when (and (integerp n) (< 0 n 4097)
                                      (not (nl-webgl-js--canvas-gl canvas)))
                             (if (eq slot 'width)
                                 (setf (nl-webgl-js--canvas-width canvas) n)
                               (setf (nl-webgl-js--canvas-height canvas) n)))))))))
    (setf (nl-webgl-js--canvas-object canvas)
          (nl-js-define-object
           realm name
           :accessors (list (cons "width" (funcall size 'width))
                            (cons "height" (funcall size 'height))
                            (cons "clientWidth" (list (car (funcall size 'width)) nil))
                            (cons "clientHeight" (list (car (funcall size 'height)) nil)))
           :methods (list (cons "getContext"
                                (lambda (_this &rest a)
                                  (nl-webgl-js--get-context
                                   canvas (and a (nl-webgl-js--value (car a))) (cadr a)))))))
    (nl-webgl-js--realm-setup canvas)
    canvas))

(defun nl-webgl-js-context (canvas)
  "Return the nl-webgl context of CANVAS, or nil before getContext."
  (nl-webgl-js--canvas-gl canvas))

(defun nl-webgl-js-document (canvas)
  "Define `document' in the realm of CANVAS, with CANVAS as its one element."
  (let ((object (nl-webgl-js--canvas-object canvas)))
    (nl-js-define-object
     (nl-webgl-js--canvas-realm canvas) "document"
     :methods (mapcar (lambda (name) (cons name (lambda (_this &rest _) object)))
                      '("getElementById" "querySelector" "createElement")))))

;;;; In the browser objects of nl-js-dom.

(defconst nl-webgl-js--image-data-source "
globalThis.ImageData = class ImageData {
  constructor(a, b, c) {
    let data = null, width = a, height = b;
    if (typeof a === 'object') { data = a; width = b; height = c; }
    width = Math.floor(Number(width));
    if (data && height === undefined) height = data.length / 4 / width;
    height = Math.floor(Number(height));
    if (!(width > 0 && height > 0 && width <= 4096 && height <= 4096))
      throw new RangeError('bad ImageData size');
    if (data && data.length !== width * height * 4) throw new RangeError('bad ImageData data');
    this.width = width;
    this.height = height;
    this.data = data || new Uint8ClampedArray(width * height * 4);
  }
};
"
  "The ImageData class, which nl-js-dom does not have.")

(defun nl-webgl-js--data-url (url)
  "Return the bytes of the data URL, or nil."
  (and (string-match "\\`data:[^,]*;base64," url)
       (condition-case nil
           (base64-decode-string (substring url (match-end 0)))
         (error nil))))

(defun nl-webgl-js--decode (bytes)
  "Return the picture in BYTES as an `nl-webgl--image', or nil.
PNG is read by nl-canvas and the other formats by nl-image."
  (require 'nl-image)
  (condition-case nil
      (let ((size (nl-image-size bytes)))
        (when (and size (<= 1 (car size) 4096) (<= 1 (cdr size) 4096))
          (if (eq (nl-image-type bytes) 'png)
              (progn (require 'nl-canvas)
                     (nl-webgl-js--canvas-image (nl-canvas-read-png bytes)))
            (let ((picture (nl-image-decode bytes :max-pixels (* 4096 4096))))
              (nl-webgl-image (nl-image-picture-width picture)
                              (nl-image-picture-height picture)
                              (nl-image-picture-data picture))))))
    (error nil)))

(defun nl-webgl-js--canvas-image (canvas)
  "Return the pixels of the nl-canvas CANVAS as an `nl-webgl--image'."
  (let* ((width (nl-canvas-width canvas))
         (height (nl-canvas-height canvas))
         (bytes (nl-canvas-image-data-data
                 (nl-canvas-get-image-data canvas 0 0 width height)))
         (pixels (make-vector (* width height) 0)))
    (dotimes (i (* width height))
      (let ((at (* i 4)))
        (aset pixels i (logior (ash (aref bytes at) 24) (ash (aref bytes (+ at 1)) 16)
                               (ash (aref bytes (+ at 2)) 8) (aref bytes (+ at 3))))))
    (nl-webgl-image width height pixels)))

(defun nl-webgl-js--load (element src read)
  "Decode SRC for the image ELEMENT with READ; return (WIDTH . HEIGHT) or nil."
  (remhash element nl-webgl-js--sources)
  (let* ((bytes (or (nl-webgl-js--data-url src)
                    (and read (funcall read src))))
         (image (and (stringp bytes) (nl-webgl-js--decode bytes))))
    (when image
      (puthash element (list 'image image) nl-webgl-js--sources)
      (cons (nl-webgl--image-width image) (nl-webgl--image-height image)))))

(cl-defun nl-webgl-js-install (realm &rest options &key read &allow-other-keys)
  "Give REALM a browser with WebGL and 2D canvases, and return REALM.
READ is called with the address of an image, other than a base64 data URL,
and returns its bytes as a unibyte string, or nil.  The other OPTIONS are
those of `nl-js-dom-install'."
  (require 'nl-js-dom)
  (let ((plist nil)
        (shared nil))
    (while options
      (unless (eq (car options) :read)
        (setq plist (append plist (list (car options) (cadr options)))))
      (setq options (cddr options)))
    (apply
     #'nl-js-dom-install realm
     :image-loader (lambda (image src) (nl-webgl-js--load image src read))
     :canvas-context
     (lambda (element type attributes)
       (cond
        ((equal type "2d")
         (require 'nl-webgl-js-2d)
         (nl-webgl-js--surface element)
         (nl-webgl-js-2d-context realm element
                                 (lambda () (nl-webgl-js--surface element))
                                 #'nl-webgl-js--canvas-source))
        ((nl-webgl-js--kind type)
         (let ((canvas (nl-webgl-js--canvas-make
                        :realm realm
                        :width (max 1 (nl-webgl-js--element-size element "width"))
                        :height (max 1 (nl-webgl-js--element-size element "height"))
                        :object element
                        :prototypes (nl-webgl-js--canvas-prototypes shared)
                        :wrappers (make-hash-table :test 'eq :weakness 'key))))
           (puthash element (cons 'webgl canvas) nl-webgl-js--sources)
           (nl-webgl-js--new-context canvas (or attributes :undefined)
                                     (nl-webgl-js--kind type))))))
     plist)
    (setq shared (nl-webgl-js--canvas-make :realm realm))
    (nl-webgl-js--realm-setup shared)
    (nl-js-run realm nl-webgl-js--image-data-source)
    realm))

(defun nl-webgl-js-element-context (element)
  "Return the nl-webgl context of the canvas ELEMENT, or nil."
  (let ((entry (gethash element nl-webgl-js--sources)))
    (and (eq (car entry) 'webgl) (nl-webgl-js--canvas-gl (cdr entry)))))

(provide 'nl-webgl-js)
;;; nl-webgl-js.el ends here
