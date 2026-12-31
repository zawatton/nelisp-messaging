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
;; OES_texture_float is not there: textures are stored as bytes.
;;
;; The drawing buffer is made at the first getContext, with the size the canvas
;; has then; later changes of canvas.width and height are not followed.  Read
;; the picture with `nl-webgl-pixels' of `nl-webgl-js-context'.

;;; Code:

(require 'cl-lib)
(require 'nl-js)
(require 'nl-webgl)

(cl-defstruct (nl-webgl-js--canvas (:constructor nl-webgl-js--canvas-make) (:copier nil))
  realm object width height gl context wrappers prototypes)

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

(defconst nl-webgl-js--classes
  '("WebGLBuffer" "WebGLFramebuffer" "WebGLProgram" "WebGLRenderbuffer" "WebGLShader"
    "WebGLTexture" "WebGLUniformLocation"))

(defun nl-webgl-js--lisp-name (name)
  "Return the nl-webgl function of the WebGL method NAME."
  (let ((case-fold-search nil))
    (intern (concat "nl-webgl-"
                    (downcase (replace-regexp-in-string
                               "\\([A-Z]\\)" "-\\1"
                               (replace-regexp-in-string "2D" "-2d" name t t)))))))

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

(defun nl-webgl-js--image (object)
  "Return the ImageData like OBJECT as an image source."
  (let* ((width (truncate (nl-webgl-js--property object "width")))
         (height (truncate (nl-webgl-js--property object "height")))
         (data (nl-webgl-js--property object "data")))
    (unless (and (< 0 width 4097) (< 0 height 4097) (nl-js--objectp data))
      (nl-js--throw-error "TypeError" "bad image source"))
    (let ((pixels (make-vector (* width height) 0)))
      (dotimes (i (* width height))
        (let ((at (* i 4)))
          (aset pixels i
                (logior (logior (ash (nl-js--typed-get-impl data at) 24)
                                (ash (nl-js--typed-get-impl data (+ at 1)) 16))
                        (logior (ash (nl-js--typed-get-impl data (+ at 2)) 8)
                                (nl-js--typed-get-impl data (+ at 3)))))))
      (nl-webgl-image width height pixels))))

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
        ((nl-webgl--location-p value) "WebGLUniformLocation")))

(defun nl-webgl-js--wrap (canvas value)
  "Return the JavaScript object of the WebGL object VALUE of CANVAS."
  (or (gethash value (nl-webgl-js--canvas-wrappers canvas))
      (let ((object (nl-js--make (cdr (assoc (nl-webgl-js--class-of value)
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

(defun nl-webgl-js--result (canvas method value arguments)
  "Return for CANVAS the JavaScript result VALUE of METHOD with ARGUMENTS."
  (cond
   ((string-prefix-p "is" method) (and value t))
   ((not (or (string-prefix-p "get" method) (string-prefix-p "create" method)
             (equal method "checkFramebufferStatus")))
    :undefined)
   ((null value)
    (let ((pname (car (last arguments))))
      (cond ((and (integerp pname)
                  (string-suffix-p "Parameter" method)
                  (cl-some (lambda (n)
                             (eql pname (symbol-value (intern (format "nl-webgl-%s" n)))))
                           nl-webgl-js--boolean-names))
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
    (nl-js--array (mapcar (lambda (v) (nl-webgl-js--wrap canvas v)) value)))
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

(defun nl-webgl-js--method (canvas name count)
  "Return the function of the method NAME of CANVAS taking COUNT arguments."
  (let ((function (nl-webgl-js--lisp-name name))
        (gl (nl-webgl-js--canvas-gl canvas)))
    (lambda (_this &rest arguments)
      (when (and count (> (length arguments) count))
        (setq arguments (butlast arguments (- (length arguments) count))))
      ;; Throw outside the handler: NeLisp loses the handler's variable when
      ;; the handler itself throws to a script.
      (let* ((problem nil)
             (result
              (condition-case err
                  (if (equal name "readPixels")
                      (nl-webgl-js--read-pixels gl arguments)
                    (let ((converted (mapcar #'nl-webgl-js--value arguments)))
                      (nl-webgl-js--result canvas name (apply function gl converted) converted)))
                (nl-webgl-error (setq problem (format "%s" (car (cdr err)))) nil)
                (wrong-number-of-arguments (setq problem "wrong number of arguments") nil)
                (wrong-type-argument (setq problem "bad argument") nil))))
        (if problem
            (nl-js--throw-error "TypeError" "%s: %s" name problem)
          result)))))

(defun nl-webgl-js--extension (canvas name)
  "Return the extension object NAME of CANVAS, or :null."
  (let ((gl (nl-webgl-js--canvas-gl canvas)))
    (cond ((nl-webgl-enable-extension gl name)
           (nl-webgl-js--record
            (if (equal name "OES_standard_derivatives")
                (list :FRAGMENT_SHADER_DERIVATIVE_HINT_OES #x8B8B)
              nil)))
          (t :null))))

(defun nl-webgl-js--constants (object)
  "Define the WebGL constants on the JavaScript OBJECT."
  (dolist (n nl-webgl--constant-names)
    (nl-js--define object (nl-js-to-utf16 (symbol-name n))
                   (symbol-value (intern (format "nl-webgl-%s" n))) nil t nil)))

(defun nl-webgl-js--new-context (canvas attributes)
  "Make the context of CANVAS with the JavaScript ATTRIBUTES."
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
    (let ((gl (nl-webgl-create-context (nl-webgl-js--canvas-width canvas)
                                       (nl-webgl-js--canvas-height canvas) plist))
          (context (nl-js--new-object)))
      (setf (nl-webgl-js--canvas-gl canvas) gl
            (nl-webgl-js--canvas-context canvas) context)
      (nl-webgl-js--constants context)
      (dolist (m nl-webgl-js--methods)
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
                        (nl-js--array (mapcar #'nl-js-to-utf16 nl-webgl-extensions)))
                      "getSupportedExtensions" 0)
                     t nil t)
      (nl-js--define context "canvas" (nl-webgl-js--canvas-object canvas) nil t nil)
      (nl-js--define context "drawingBufferWidth" (nl-webgl-js--canvas-width canvas) nil t nil)
      (nl-js--define context "drawingBufferHeight" (nl-webgl-js--canvas-height canvas) nil t nil)
      context)))

;;;; The host side.

(defun nl-webgl-js-canvas (realm name &optional width height)
  "Define in REALM the global canvas NAME of WIDTH by HEIGHT (300 by 150).
Return a handle for `nl-webgl-js-context' and `nl-webgl-js-document'."
  ;; nl-js takes `byte-compile' being bound to mean that it works; on a NeLisp
  ;; started without its editor image it is bound and cannot load.
  (unless (require 'bytecomp nil t)
    (setq nl-js-byte-compile nil))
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
    (dolist (class nl-webgl-js--classes)
      (let ((constructor (nl-js-define-class realm class)))
        (push (cons class constructor) (nl-webgl-js--canvas-prototypes canvas))))
    (setf (nl-webgl-js--canvas-object canvas)
          (nl-js-define-object
           realm name
           :accessors (list (cons "width" (funcall size 'width))
                            (cons "height" (funcall size 'height))
                            (cons "clientWidth" (list (car (funcall size 'width)) nil))
                            (cons "clientHeight" (list (car (funcall size 'height)) nil)))
           :methods (list (cons "getContext"
                                (lambda (_this &rest a)
                                  (let ((kind (and a (nl-webgl-js--value (car a)))))
                                    (if (not (member kind '("webgl" "experimental-webgl")))
                                        :null
                                      (or (nl-webgl-js--canvas-context canvas)
                                          (nl-webgl-js--new-context canvas (cadr a))))))))))
    (nl-js--call-in
     realm
     (lambda ()
       (setf (nl-webgl-js--canvas-prototypes canvas)
             (mapcar (lambda (c) (cons (car c) (nl-js--get (cdr c) "prototype")))
                     (nl-webgl-js--canvas-prototypes canvas)))
       (let ((global (nl-js--new-object)))
         (nl-webgl-js--constants global)
         (set (nl-js--global-cell "WebGLRenderingContext") global))))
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

(provide 'nl-webgl-js)
;;; nl-webgl-js.el ends here
