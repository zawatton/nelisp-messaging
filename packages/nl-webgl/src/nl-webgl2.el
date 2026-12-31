;;; nl-webgl2.el --- WebGL 2 over the WebGL 1 rasterizer -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; A WebGL 2 context is a WebGL 1 context with more state, held in its `es3'
;; slot; the WebGL 1 code looks at that slot where the two differ, and is
;; unchanged for a context without it.  This file has the context, buffers,
;; uniform blocks, linking of GLSL ES 3.00 programs, draws, transform
;; feedback, queries and sync objects.  Textures and samplers are in
;; nl-webgl2-texture.el, framebuffers in nl-webgl2-fbo.el.
;;
;; docs/webgl2.md says what is left out.

;;; Code:

(require 'cl-lib)
(require 'nl-webgl)
(require 'nl-webgl2-const)
(require 'nl-glsl)
(require 'nl-webgl-glsl)

(defconst nl-webgl2--max-bindings 24 "Uniform buffer binding points.")
(defconst nl-webgl2--max-draw-buffers 4 "Colour attachments and draw buffers.")

(cl-defstruct (nl-webgl2--state (:constructor nl-webgl2--state-make) (:copier nil))
  "What a WebGL 2 context holds beyond a WebGL 1 context."
  read-framebuffer
  (buffers nil)                         ; alist of generic buffer target to buffer
  (uniform-buffers (make-vector nl-webgl2--max-bindings nil)) ; [BUFFER OFFSET SIZE]
  (units3d (make-vector nl-webgl-max-units nil))
  (units-array (make-vector nl-webgl-max-units nil))
  (samplers (make-vector nl-webgl-max-units nil))
  (row-length 0) (skip-rows 0) (skip-pixels 0) (image-height 0) (skip-images 0)
  (pack-row-length 0) (pack-skip-rows 0) (pack-skip-pixels 0)
  (queries nil)                         ; alist of target to active query
  default-feedback feedback             ; transform feedback objects
  discard
  (draw-buffer nl-webgl-BACK)           ; of the drawing buffer
  (read-buffer nl-webgl-BACK))

(cl-defstruct (nl-webgl2--link (:constructor nl-webgl2--link-make) (:copier nil))
  "What a linked GLSL ES 3.00 program holds beyond a program."
  blocks                                ; vector of (NAME SIZE MEMBERS STAGES)
  block-bindings                        ; vector of binding points
  floats                                ; the uniform vector the functions read
  flat                                  ; list of flat varying slots
  varyings                              ; nl-glsl varying entries
  captured                              ; (NAME . ENTRY) for transform feedback
  capture-mode
  outputs                               ; alist of output name to location
  output)                               ; cell: the location a pass writes

(cl-defstruct (nl-webgl2--feedback (:constructor nl-webgl2--feedback-make) (:copier nil))
  owner deleted
  (buffers (make-vector 4 nil))         ; [BUFFER OFFSET SIZE]
  active paused mode program
  (offsets (make-vector 4 0)))

(cl-defstruct (nl-webgl2--query (:constructor nl-webgl2--query-make) (:copier nil))
  owner deleted target active (count 0) done)

(cl-defstruct (nl-webgl2--sync-object (:constructor nl-webgl2--sync-object-make) (:copier nil))
  owner deleted)

(defvar nl-webgl2--passed nil "Set when a fragment passed, for occlusion queries.")

(defconst nl-webgl2-extensions
  '("EXT_color_buffer_float" "EXT_color_buffer_half_float" "OES_texture_float_linear")
  "The extensions a WebGL 2 context can enable.")

(defconst nl-webgl2--builtin-extensions
  '("ANGLE_instanced_arrays" "OES_element_index_uint" "OES_standard_derivatives"
    "OES_texture_float" "OES_texture_float_linear" "OES_vertex_array_object"
    "WEBGL_depth_texture")
  "Extensions of WebGL 1 that are part of WebGL 2.")

(defun nl-webgl2-create-context (width height &optional attributes)
  "Return a WebGL 2 context with a WIDTH by HEIGHT drawing buffer.
ATTRIBUTES is as for `nl-webgl-create-context'."
  (let ((gl (nl-webgl-create-context width height attributes)))
    (setf (nl-webgl--context-es3 gl) (nl-webgl2--state-make))
    (setf (nl-webgl--context-extensions gl) (copy-sequence nl-webgl2--builtin-extensions))
    gl))

(defun nl-webgl2--state (gl)
  "Return the WebGL 2 state of GL; signal when GL is a WebGL 1 context."
  (nl-webgl--check gl)
  (or (nl-webgl--context-es3 gl) (nl-webgl--fail "not a WebGL 2 context")))

;;;; What the WebGL 1 code asks for.

(setq nl-webgl--more-shapes
      (list (cons nl-webgl-UNSIGNED_INT '(1 . 1))
            (cons nl-webgl-UNSIGNED_INT_VEC2 '(1 . 2))
            (cons nl-webgl-UNSIGNED_INT_VEC3 '(1 . 3))
            (cons nl-webgl-UNSIGNED_INT_VEC4 '(1 . 4))
            (cons nl-webgl-FLOAT_MAT2x3 '(2 . 3)) (cons nl-webgl-FLOAT_MAT2x4 '(2 . 4))
            (cons nl-webgl-FLOAT_MAT3x2 '(3 . 2)) (cons nl-webgl-FLOAT_MAT3x4 '(3 . 4))
            (cons nl-webgl-FLOAT_MAT4x2 '(4 . 2)) (cons nl-webgl-FLOAT_MAT4x3 '(4 . 3))))

(setq nl-webgl--more-float-types
      (list nl-webgl-FLOAT_MAT2x3 nl-webgl-FLOAT_MAT2x4 nl-webgl-FLOAT_MAT3x2
            nl-webgl-FLOAT_MAT3x4 nl-webgl-FLOAT_MAT4x2 nl-webgl-FLOAT_MAT4x3))

(setq nl-webgl--unsigned-types
      (list nl-webgl-UNSIGNED_INT nl-webgl-UNSIGNED_INT_VEC2 nl-webgl-UNSIGNED_INT_VEC3
            nl-webgl-UNSIGNED_INT_VEC4))

(setq nl-webgl--more-samplers
      (list nl-webgl-SAMPLER_3D nl-webgl-SAMPLER_2D_ARRAY nl-webgl-SAMPLER_2D_SHADOW
            nl-webgl-SAMPLER_CUBE_SHADOW nl-webgl-SAMPLER_2D_ARRAY_SHADOW
            nl-webgl-INT_SAMPLER_2D nl-webgl-INT_SAMPLER_3D nl-webgl-INT_SAMPLER_CUBE
            nl-webgl-INT_SAMPLER_2D_ARRAY nl-webgl-UNSIGNED_INT_SAMPLER_2D
            nl-webgl-UNSIGNED_INT_SAMPLER_3D nl-webgl-UNSIGNED_INT_SAMPLER_CUBE
            nl-webgl-UNSIGNED_INT_SAMPLER_2D_ARRAY))
(mapc (lambda (type) (push (cons type '(1 . 1)) nl-webgl--more-shapes))
      nl-webgl--more-samplers)

(defun nl-webgl2--bind-buffer (gl target buffer)
  "Bind BUFFER to TARGET when that is a target WebGL 2 adds.
Return non-nil when this has dealt with the call."
  (when (memql target nl-webgl2--buffer-targets)
    (when (or (not buffer) (nl-webgl--owned gl buffer #'nl-webgl--buffer-p))
      ;; Element indices stay apart from other data.
      (if (and buffer (eql (nl-webgl--buffer-target buffer) nl-webgl-ELEMENT_ARRAY_BUFFER)
               (not (memql target (list nl-webgl-COPY_READ_BUFFER
                                        nl-webgl-COPY_WRITE_BUFFER))))
          (nl-webgl--error gl nl-webgl-INVALID_OPERATION)
        (when (and buffer (not (nl-webgl--buffer-target buffer)))
          (setf (nl-webgl--buffer-target buffer) nl-webgl-ARRAY_BUFFER))
        (nl-webgl2--set-buffer gl target buffer)))
    t))

;;;; Primitive restart, always on: the largest index of a type ends a strip.

(defun nl-webgl2--restart-index (type)
  "Return the index of TYPE that ends a primitive."
  (cond ((eql type nl-webgl-UNSIGNED_BYTE) 255)
        ((eql type nl-webgl-UNSIGNED_SHORT) 65535)
        (t 4294967295)))

(defun nl-webgl2--restart-p (indices first count type)
  "Non-nil when the COUNT INDICES of TYPE from FIRST hold the restart index."
  (let ((restart (nl-webgl2--restart-index type))
        (i 0))
    (while (and (< i count) (/= (aref indices (+ first i)) restart))
      (setq i (1+ i)))
    (< i count)))

(defun nl-webgl2--draw-restarted (gl mode indices first count type)
  "Draw as MODE each run of the COUNT INDICES from FIRST between restarts."
  (let ((restart (nl-webgl2--restart-index type))
        (start first)
        (end (+ first count)))
    (cl-loop
     for i from first to end do
     (when (or (= i end) (= (aref indices i) restart))
       (when (> i start)
         (let ((max-index 0))
           (cl-loop for k from start below i
                    do (setq max-index (max max-index (aref indices k))))
           (unless (< max-index nl-webgl--max-vertices)
             (nl-webgl--fail "index too large"))
           (nl-webgl--run gl mode indices start (- i start) max-index)))
       (setq start (1+ i))))))

(defun nl-webgl2-draw-range-elements (gl mode start end count type offset)
  "`nl-webgl-draw-elements' with the indices said to lie between START and END."
  (nl-webgl2--state gl)
  (if (< end start)
      (nl-webgl--error gl nl-webgl-INVALID_VALUE)
    (nl-webgl-draw-elements gl mode count type offset)))

;;;; Buffers.

(defconst nl-webgl2--buffer-targets
  (list nl-webgl-UNIFORM_BUFFER nl-webgl-COPY_READ_BUFFER nl-webgl-COPY_WRITE_BUFFER
        nl-webgl-TRANSFORM_FEEDBACK_BUFFER nl-webgl-PIXEL_PACK_BUFFER
        nl-webgl-PIXEL_UNPACK_BUFFER)
  "The buffer targets WebGL 2 adds.")

(defun nl-webgl2--buffer-at (gl target)
  "Return the buffer of GL bound to TARGET, one of the new targets."
  (cdr (assq target (nl-webgl2--state-buffers (nl-webgl--context-es3 gl)))))

(defun nl-webgl2--set-buffer (gl target buffer)
  "Bind BUFFER to the new TARGET of GL."
  (let ((state (nl-webgl--context-es3 gl)))
    (setf (nl-webgl2--state-buffers state)
          (cons (cons target buffer)
                (assq-delete-all target (nl-webgl2--state-buffers state))))))

(defun nl-webgl2--unbind-buffer (gl buffer)
  "Forget the deleted BUFFER in the WebGL 2 bindings of GL."
  (let ((state (nl-webgl--context-es3 gl)))
    (setf (nl-webgl2--state-buffers state)
          (cl-remove buffer (nl-webgl2--state-buffers state) :key #'cdr))
    (let ((ubo (nl-webgl2--state-uniform-buffers state)))
      (dotimes (i (length ubo))
        (when (and (aref ubo i) (eq (aref (aref ubo i) 0) buffer))
          (aset ubo i nil))))))

(defun nl-webgl2--indexed (gl target index)
  "Return the vector of indexed bindings of TARGET, checking INDEX."
  (let* ((state (nl-webgl--context-es3 gl))
         (v (cond ((eql target nl-webgl-UNIFORM_BUFFER)
                   (nl-webgl2--state-uniform-buffers state))
                  ((eql target nl-webgl-TRANSFORM_FEEDBACK_BUFFER)
                   (nl-webgl2--feedback-buffers (nl-webgl2--feedback-of gl))))))
    (cond ((not v) (nl-webgl--error gl nl-webgl-INVALID_ENUM))
          ((not (< -1 index (length v))) (nl-webgl--error gl nl-webgl-INVALID_VALUE))
          (t v))))

(defun nl-webgl2-bind-buffer-base (gl target index buffer)
  "Bind all of BUFFER to binding point INDEX of TARGET."
  (nl-webgl2--state gl)
  (nl-webgl2-bind-buffer-range gl target index buffer 0 nil))

(defun nl-webgl2-bind-buffer-range (gl target index buffer offset size)
  "Bind SIZE bytes of BUFFER from OFFSET to binding point INDEX of TARGET.
SIZE nil means the whole buffer, whatever it becomes."
  (nl-webgl2--state gl)
  (setq index (nl-webgl--int index) offset (nl-webgl--int offset)
        size (and size (nl-webgl--int size)))
  (let ((v (nl-webgl2--indexed gl target index)))
    (cond
     ((not v) nil)
     ((and buffer (not (nl-webgl--owned gl buffer #'nl-webgl--buffer-p))) nil)
     ((and buffer size (or (<= size 0) (< offset 0)
                           (and (eql target nl-webgl-UNIFORM_BUFFER) (/= (% offset 256) 0))
                           (/= (% offset 4) 0)))
      (nl-webgl--error gl nl-webgl-INVALID_VALUE))
     (t (aset v index (and buffer (vector buffer offset size)))
        (nl-webgl2--set-buffer gl target buffer)
        nil))))

(defun nl-webgl2-copy-buffer-sub-data (gl read write read-offset write-offset size)
  "Copy SIZE bytes of the buffer at READ into the buffer at WRITE."
  (nl-webgl2--state gl)
  (setq read-offset (nl-webgl--int read-offset) write-offset (nl-webgl--int write-offset)
        size (nl-webgl--int size))
  (let ((from (nl-webgl--bound-buffer gl read))
        (to (nl-webgl--bound-buffer gl write)))
    (cond
     ((not (and from to)))
     ((not (eq (eql (nl-webgl--buffer-target from) nl-webgl-ELEMENT_ARRAY_BUFFER)
               (eql (nl-webgl--buffer-target to) nl-webgl-ELEMENT_ARRAY_BUFFER)))
      (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
     (t
      (if (or (< size 0) (< read-offset 0) (< write-offset 0)
              (> (+ read-offset size) (nl-webgl--buffer-size from))
              (> (+ write-offset size) (nl-webgl--buffer-size to))
              (and (eq from to) (< (abs (- read-offset write-offset)) size)))
          (nl-webgl--error gl nl-webgl-INVALID_VALUE)
        (nl-webgl2--write-bytes gl to write-offset
                                (cl-subseq (nl-webgl--buffer-bytes from)
                                           read-offset (+ read-offset size))))))))

(defun nl-webgl2--write-bytes (gl buffer offset bytes)
  "Store BYTES into BUFFER of GL at OFFSET."
  (let ((raw (nl-webgl--buffer-bytes buffer)))
    (cl-replace raw bytes :start1 offset)
    (setf (nl-webgl--buffer-views buffer) nil)
    (nl-webgl--discard gl buffer)
    nil))

(defun nl-webgl2-get-buffer-sub-data (gl target offset array &optional dest-offset length)
  "Read the bytes at OFFSET of the buffer at TARGET into the typed ARRAY.
DEST-OFFSET and LENGTH count elements of ARRAY."
  (nl-webgl2--state gl)
  (setq offset (nl-webgl--int offset)
        dest-offset (nl-webgl--int (or dest-offset 0)))
  (let ((buffer (nl-webgl--bound-buffer gl target)))
    (when buffer
      (let* ((type (nl-webgl-array-type array))
             (data (nl-webgl-array-data array))
             (unit (nl-webgl--type-size type))
             (n (if (and length (/= (nl-webgl--int length) 0))
                    (nl-webgl--int length)
                  (- (length data) dest-offset))))
        (if (or (< offset 0) (< dest-offset 0) (< n 0) (> (+ dest-offset n) (length data))
                (> (+ offset (* n unit)) (nl-webgl--buffer-size buffer)))
            (nl-webgl--error gl nl-webgl-INVALID_VALUE)
          (cl-replace data (nl-webgl--decode
                            type (cl-subseq (nl-webgl--buffer-bytes buffer)
                                            offset (+ offset (* n unit))))
                      :start1 dest-offset)
          nil)))))

(defun nl-webgl2--slice (data start length)
  "Return LENGTH elements (nil or 0: the rest) of the typed array DATA from START."
  (let* ((v (nl-webgl-array-data data))
         (start (nl-webgl--int start))
         (length (and length (nl-webgl--int length)))
         (end (if (and length (/= length 0)) (+ start length) (length v))))
    (unless (<= 0 start end (length v)) (nl-webgl--fail "range outside the data"))
    (nl-webgl--array-make :type (nl-webgl-array-type data) :data (cl-subseq v start end))))

(defun nl-webgl2-buffer-data (gl target data usage &optional start length)
  "`nl-webgl-buffer-data', from element START of DATA for LENGTH elements."
  (nl-webgl-buffer-data gl target
                        (if start (nl-webgl2--slice data start length) data)
                        usage))

(defun nl-webgl2-buffer-sub-data (gl target offset data &optional start length)
  "`nl-webgl-buffer-sub-data', from element START of DATA for LENGTH elements."
  (nl-webgl-buffer-sub-data gl target offset
                            (if start (nl-webgl2--slice data start length) data)))

(defun nl-webgl2-vertex-attrib-i-pointer (gl index size type stride offset)
  "Describe where the integer attribute INDEX is read."
  (nl-webgl2--state gl)
  (if (not (memql type (list nl-webgl-BYTE nl-webgl-UNSIGNED_BYTE nl-webgl-SHORT
                             nl-webgl-UNSIGNED_SHORT nl-webgl-INT nl-webgl-UNSIGNED_INT)))
      (nl-webgl--error gl nl-webgl-INVALID_ENUM)
    (nl-webgl-vertex-attrib-pointer gl index size type nil stride offset)))

(defun nl-webgl2-vertex-attrib-i4i (gl index x y z w)
  "Set the constant value of the integer attribute INDEX."
  (nl-webgl2--state gl)
  (nl-webgl-vertex-attrib4f gl index x y z w))
(defalias 'nl-webgl2-vertex-attrib-i4ui #'nl-webgl2-vertex-attrib-i4i)
(defun nl-webgl2-vertex-attrib-i4iv (gl index values)
  "Like `nl-webgl2-vertex-attrib-i4i' with VALUES in a sequence."
  (let ((v (nl-webgl--vector values 4)))
    (nl-webgl2-vertex-attrib-i4i gl index (aref v 0) (aref v 1) (aref v 2) (aref v 3))))
(defalias 'nl-webgl2-vertex-attrib-i4uiv #'nl-webgl2-vertex-attrib-i4iv)

;;;; Uniforms.

(defun nl-webgl2--unsigned (gl location values components)
  "Set the unsigned uniform at LOCATION from VALUES, COMPONENTS a time."
  (nl-webgl2--state gl)
  (nl-webgl--set-uniform gl location values 'uint components nil))

(defun nl-webgl2-uniform1ui (gl location x)
  "Set a uint uniform." (nl-webgl2--unsigned gl location (vector x) 1))
(defun nl-webgl2-uniform2ui (gl location x y)
  "Set a uvec2 uniform." (nl-webgl2--unsigned gl location (vector x y) 2))
(defun nl-webgl2-uniform3ui (gl location x y z)
  "Set a uvec3 uniform." (nl-webgl2--unsigned gl location (vector x y z) 3))
(defun nl-webgl2-uniform4ui (gl location x y z w)
  "Set a uvec4 uniform." (nl-webgl2--unsigned gl location (vector x y z w) 4))
(defun nl-webgl2-uniform1uiv (gl location values)
  "Set uint uniforms." (nl-webgl2--unsigned gl location (nl-webgl--vector values 0) 1))
(defun nl-webgl2-uniform2uiv (gl location values)
  "Set uvec2 uniforms." (nl-webgl2--unsigned gl location (nl-webgl--vector values 0) 2))
(defun nl-webgl2-uniform3uiv (gl location values)
  "Set uvec3 uniforms." (nl-webgl2--unsigned gl location (nl-webgl--vector values 0) 3))
(defun nl-webgl2-uniform4uiv (gl location values)
  "Set uvec4 uniforms." (nl-webgl2--unsigned gl location (nl-webgl--vector values 0) 4))

(defun nl-webgl2-uniform-matrix2x3fv (gl location transpose values)
  "Set mat2x3 uniforms." (nl-webgl--matrix gl location transpose values 6 '(2 . 3)))
(defun nl-webgl2-uniform-matrix3x2fv (gl location transpose values)
  "Set mat3x2 uniforms." (nl-webgl--matrix gl location transpose values 6 '(3 . 2)))
(defun nl-webgl2-uniform-matrix2x4fv (gl location transpose values)
  "Set mat2x4 uniforms." (nl-webgl--matrix gl location transpose values 8 '(2 . 4)))
(defun nl-webgl2-uniform-matrix4x2fv (gl location transpose values)
  "Set mat4x2 uniforms." (nl-webgl--matrix gl location transpose values 8 '(4 . 2)))
(defun nl-webgl2-uniform-matrix3x4fv (gl location transpose values)
  "Set mat3x4 uniforms." (nl-webgl--matrix gl location transpose values 12 '(3 . 4)))
(defun nl-webgl2-uniform-matrix4x3fv (gl location transpose values)
  "Set mat4x3 uniforms." (nl-webgl--matrix gl location transpose values 12 '(4 . 3)))

(defun nl-webgl2--transpose (values shape)
  "Return the row major VALUES of matrices of SHAPE (COLUMNS . ROWS) by columns."
  (let* ((columns (car shape))
         (rows (cdr shape))
         (n (* columns rows))
         (count (length values))
         (out (make-vector count 0.0)))
    (dotimes (i count)
      (let* ((base (* n (/ i n)))
             (k (% i n))
             (column (/ k rows))
             (row (% k rows))
             (from (+ base (* row columns) column)))
        (aset out i (if (< from count) (aref values from) 0.0))))
    out))

;;;; Uniform blocks.

(defun nl-webgl2--link-data (gl program)
  "Return the WebGL 2 data of the linked PROGRAM of GL, or nil."
  (nl-webgl2--state gl)
  (when (nl-webgl--owned gl program #'nl-webgl--program-p)
    (or (and (nl-webgl--program-linked program) (nl-webgl--program-es3 program))
        (nl-webgl--error gl nl-webgl-INVALID_OPERATION))))

(defun nl-webgl2-get-uniform-block-index (gl program name)
  "Return the index of the uniform block NAME of PROGRAM, or INVALID_INDEX."
  (let ((data (nl-webgl2--link-data gl program)))
    (or (and data (cl-position name (nl-webgl2--link-blocks data) :key #'car :test #'equal))
        nl-webgl-INVALID_INDEX)))

(defun nl-webgl2-uniform-block-binding (gl program index binding)
  "Read the block INDEX of PROGRAM from the binding point BINDING."
  (let ((data (nl-webgl2--link-data gl program)))
    (when data
      (if (not (and (< -1 (nl-webgl--int index) (length (nl-webgl2--link-blocks data)))
                    (< -1 (nl-webgl--int binding) nl-webgl2--max-bindings)))
          (nl-webgl--error gl nl-webgl-INVALID_VALUE)
        (aset (nl-webgl2--link-block-bindings data) (nl-webgl--int index)
              (nl-webgl--int binding))
        nil))))

(defun nl-webgl2--block-members (program block)
  "Return the indices of the uniforms of PROGRAM in the block number BLOCK."
  (let ((uniforms (nl-webgl--program-uniforms program))
        (out nil))
    (dotimes (i (length uniforms))
      (let ((u (aref uniforms i)))
        (when (and (> (length u) 6) (= (aref (aref u 6) 0) block))
          (push i out))))
    (nreverse out)))

(defun nl-webgl2-get-active-uniform-block-parameter (gl program index pname)
  "Return the property PNAME of the uniform block INDEX of PROGRAM."
  (let ((data (nl-webgl2--link-data gl program)))
    (when data
      (if (not (< -1 (nl-webgl--int index) (length (nl-webgl2--link-blocks data))))
          (nl-webgl--error gl nl-webgl-INVALID_VALUE)
        (let ((block (aref (nl-webgl2--link-blocks data) index)))
          (cond
           ((eql pname nl-webgl-UNIFORM_BLOCK_BINDING)
            (aref (nl-webgl2--link-block-bindings data) index))
           ((eql pname nl-webgl-UNIFORM_BLOCK_DATA_SIZE) (nth 1 block))
           ((eql pname nl-webgl-UNIFORM_BLOCK_ACTIVE_UNIFORMS)
            (length (nl-webgl2--block-members program index)))
           ((eql pname nl-webgl-UNIFORM_BLOCK_ACTIVE_UNIFORM_INDICES)
            (vconcat (nl-webgl2--block-members program index)))
           ((eql pname nl-webgl-UNIFORM_BLOCK_REFERENCED_BY_VERTEX_SHADER)
            (and (memq 'vertex (nth 3 block)) t))
           ((eql pname nl-webgl-UNIFORM_BLOCK_REFERENCED_BY_FRAGMENT_SHADER)
            (and (memq 'fragment (nth 3 block)) t))
           (t (nl-webgl--error gl nl-webgl-INVALID_ENUM))))))))

(defun nl-webgl2-get-active-uniform-block-name (gl program index)
  "Return the name of the uniform block INDEX of PROGRAM."
  (let ((data (nl-webgl2--link-data gl program)))
    (and data (< -1 (nl-webgl--int index) (length (nl-webgl2--link-blocks data)))
         (car (aref (nl-webgl2--link-blocks data) index)))))

(defun nl-webgl2-get-uniform-indices (gl program names)
  "Return the indices of the uniforms NAMES of PROGRAM."
  (when (nl-webgl2--link-data gl program)
    (let ((uniforms (nl-webgl--program-uniforms program)))
      (vconcat
       (mapcar (lambda (name)
                 (or (cl-position-if
                      (lambda (u) (or (equal name (aref u 0))
                                      (and (aref u 5) (equal name (concat (aref u 0) "[0]")))))
                      uniforms)
                     nl-webgl-INVALID_INDEX))
               (append names nil))))))

(defun nl-webgl2-get-active-uniforms (gl program indices pname)
  "Return the property PNAME of each uniform of INDICES of PROGRAM."
  (when (nl-webgl2--link-data gl program)
    (let ((uniforms (nl-webgl--program-uniforms program)))
      (vconcat
       (mapcar
        (lambda (i)
          (if (not (< -1 (nl-webgl--int i) (length uniforms)))
              (nl-webgl--fail "no such uniform")
            (let* ((u (aref uniforms i))
                   (info (and (> (length u) 6) (aref u 6))))
              (cond ((eql pname nl-webgl-UNIFORM_TYPE) (aref u 1))
                    ((eql pname nl-webgl-UNIFORM_SIZE) (aref u 2))
                    ((eql pname nl-webgl-UNIFORM_BLOCK_INDEX) (if info (aref info 0) -1))
                    ((eql pname nl-webgl-UNIFORM_OFFSET) (if info (aref info 1) -1))
                    ((eql pname nl-webgl-UNIFORM_ARRAY_STRIDE) (if info (aref info 2) -1))
                    ((eql pname nl-webgl-UNIFORM_MATRIX_STRIDE) (if info (aref info 3) -1))
                    ((eql pname nl-webgl-UNIFORM_IS_ROW_MAJOR) (and info (aref info 4)))
                    (t (nl-webgl--fail "bad uniform property"))))))
        (append indices nil))))))

(defun nl-webgl2--word (bytes at)
  "Return the 32 bit word of BYTES at AT."
  (logior (aref bytes at) (ash (aref bytes (+ at 1)) 8)
          (ash (aref bytes (+ at 2)) 16) (ash (aref bytes (+ at 3)) 24)))

(defun nl-webgl2--fill-block (floats members bytes base)
  "Copy the MEMBERS of a block from BYTES at BASE into FLOATS."
  (dolist (m members)
    (pcase-let ((`[,_ ,type ,count ,at ,byte ,stride ,matrix-stride ,row-major] m))
      (let* ((kind (nl-glsl--base type))
             (matrix (nl-glsl--matrix-p type))
             (rows (nl-glsl--rows type))
             (columns (if matrix (nl-glsl--cols type) 1))
             (size (* rows columns)))
        (dotimes (i count)
          (dotimes (column columns)
            (dotimes (row rows)
              (let* ((from (+ base byte (* i stride)
                              (cond ((not matrix) (* 4 row))
                                    (row-major (+ (* row matrix-stride) (* 4 column)))
                                    (t (+ (* column matrix-stride) (* 4 row))))))
                     (word (nl-webgl2--word bytes from)))
                (aset floats (+ at (* i size) (* column rows) row)
                      (pcase kind
                        ('float (nl-webgl--bits-float word))
                        ('int (float (if (>= word #x80000000) (- word #x100000000) word)))
                        ('uint (float word))
                        (_ (if (= word 0) 0.0 1.0))))))))))))

(defun nl-webgl2--fill-blocks (gl data)
  "Copy the uniform buffers of GL into the uniform vector of DATA.
Return nil, having recorded the error, when a block has no buffer large enough."
  (let ((blocks (nl-webgl2--link-blocks data))
        (ok t))
    (dotimes (i (length blocks))
      (when ok
        (let* ((block (aref blocks i))
               (binding (aref (nl-webgl2--state-uniform-buffers (nl-webgl--context-es3 gl))
                              (aref (nl-webgl2--link-block-bindings data) i)))
               (buffer (and binding (aref binding 0)))
               (offset (and binding (aref binding 1))))
          (if (or (not buffer) (nl-webgl--buffer-deleted buffer)
                  (< (min (or (aref binding 2) (nl-webgl--buffer-size buffer))
                          (- (nl-webgl--buffer-size buffer) offset))
                     (nth 1 block)))
              (progn (nl-webgl--error gl nl-webgl-INVALID_OPERATION)
                     (setq ok nil))
            (nl-webgl2--fill-block (nl-webgl2--link-floats data) (nth 2 block)
                                   (nl-webgl--buffer-bytes buffer) offset)))))
    ok))

;;;; Linking.

(defun nl-webgl2--type (type)
  "Return the WebGL constant of the nl-glsl TYPE."
  (pcase type
    ('uint nl-webgl-UNSIGNED_INT) ('uvec2 nl-webgl-UNSIGNED_INT_VEC2)
    ('uvec3 nl-webgl-UNSIGNED_INT_VEC3) ('uvec4 nl-webgl-UNSIGNED_INT_VEC4)
    ('mat2x3 nl-webgl-FLOAT_MAT2x3) ('mat2x4 nl-webgl-FLOAT_MAT2x4)
    ('mat3x2 nl-webgl-FLOAT_MAT3x2) ('mat3x4 nl-webgl-FLOAT_MAT3x4)
    ('mat4x2 nl-webgl-FLOAT_MAT4x2) ('mat4x3 nl-webgl-FLOAT_MAT4x3)
    ('sampler3D nl-webgl-SAMPLER_3D) ('sampler2DArray nl-webgl-SAMPLER_2D_ARRAY)
    ('sampler2DShadow nl-webgl-SAMPLER_2D_SHADOW)
    ('samplerCubeShadow nl-webgl-SAMPLER_CUBE_SHADOW)
    ('sampler2DArrayShadow nl-webgl-SAMPLER_2D_ARRAY_SHADOW)
    ('isampler2D nl-webgl-INT_SAMPLER_2D) ('isampler3D nl-webgl-INT_SAMPLER_3D)
    ('isamplerCube nl-webgl-INT_SAMPLER_CUBE)
    ('isampler2DArray nl-webgl-INT_SAMPLER_2D_ARRAY)
    ('usampler2D nl-webgl-UNSIGNED_INT_SAMPLER_2D)
    ('usampler3D nl-webgl-UNSIGNED_INT_SAMPLER_3D)
    ('usamplerCube nl-webgl-UNSIGNED_INT_SAMPLER_CUBE)
    ('usampler2DArray nl-webgl-UNSIGNED_INT_SAMPLER_2D_ARRAY)
    (_ (nl-webgl--glsl-type type))))

(defun nl-webgl2--uniforms (linked blocks)
  "Return the uniform vector of LINKED whose uniform BLOCKS are a vector.
A member of a block has a seventh element,
\[BLOCK OFFSET ARRAY-STRIDE MATRIX-STRIDE ROW-MAJOR]."
  (let ((members (make-hash-table :test 'eql)))
    ;; The blocks of an array of blocks share their uniforms: the first wins.
    (dotimes (i (length blocks))
      (dolist (m (nth 2 (aref blocks i)))
        (unless (gethash (aref m 3) members)
          (puthash (aref m 3) (vector i (aref m 4) (aref m 5) (aref m 6) (aref m 7)) members))))
    (vconcat
     (mapcar (lambda (e)
               (let* ((name (aref e 0))
                      (type (nl-webgl2--type (aref e 1)))
                      (shape (nl-webgl--type-shape type))
                      (array (string-suffix-p "[0]" name))
                      (info (gethash (aref e 3) members)))
                 (apply #'vector (if array (substring name 0 -3) name)
                        type (aref e 2) (* (car shape) (cdr shape)) (aref e 3) array
                        (and info (list info)))))
             (nl-glsl-program-uniforms linked)))))

(defun nl-webgl2--attributes (linked)
  "Return the attribute vector of LINKED."
  (vconcat
   (mapcar (lambda (e)
             (let* ((type (nl-webgl2--type (aref e 1)))
                    (shape (nl-webgl--type-shape type))
                    (location (aref e 3)))
               (unless (<= (+ location (car shape)) nl-webgl-max-attribs)
                 (nl-webgl--fail "too many attributes"))
               (vector (aref e 0) type (car shape) (cdr shape) (* 4 location) location)))
           (nl-glsl-program-attributes linked))))

(defun nl-webgl2--functions (linked data cell)
  "Return (VERTEX . FRAGMENT) for LINKED with DATA; CELL gets the environment."
  (let* ((samplers (append (nl-webgl--glsl-samplers cell)
                           (list :texture
                                 (lambda (function sampler unit x y z w lod out)
                                   (nl-webgl2--texture (aref (car cell) 0) function sampler
                                                       (truncate unit) x y z w lod out)))))
         (fs (nl-glsl-program-fragment linked))
         (old (< (nl-glsl-shader-version fs) 300))
         (derivatives (nl-webgl--glsl-mentions
                       fs (lambda (x) (and (eq (car x) 'builtin)
                                           (member (nth 2 x) '("dFdx" "dFdy" "fwidth"))))))
         (point (nl-webgl--glsl-uses-var fs "gl_PointCoord"))
         (mode (cons nil nil))
         (step (vector 1.0 1.0))
         (right (make-vector 1024 0.0))
         (above (make-vector 1024 0.0))
         (floats (nl-webgl2--link-floats data))
         (flat (nl-webgl2--link-flat data))
         (output (nl-webgl2--link-output data))
         (vertex (apply #'nl-glsl-function linked 'vertex samplers))
         (fragment (apply #'nl-glsl-function linked 'fragment
                          (append samplers
                                  (list :derivative
                                        (lambda (site axis value)
                                          (let ((i (logand site 1023)))
                                            (if (car mode)
                                                (progn (aset (car mode) i value) 0.0)
                                              (let ((other (aref (if (= axis 0) right above) i)))
                                                (if (> (aref step axis) 0)
                                                    (- other value)
                                                  (- value other))))))))))
         (nv (nl-glsl-program-varying-size linked))
         (size (nl-glsl-program-attribute-size linked))
         (ids (plist-get (nl-glsl-program-plan linked) :vertex-id))
         (vin (make-vector (max size 1) 0.0))
         (vvary (make-vector nv 0.0))
         (vout (make-vector 8 0.0))
         (moved (make-vector nv 0.0))
         (input (make-vector 7 0.0))
         (color (make-vector 17 0.0))
         (spare (make-vector 17 0.0)))
    (cons
     (lambda (_uniforms attributes out env)
       (setcar cell env)
       (dotimes (i (min size (length attributes))) (aset vin i (aref attributes i)))
       (when ids
         (aset vin ids (float nl-webgl--vertex-index))
         (aset vin (1+ ids) (float nl-webgl--instance)))
       (aset vout 0 0.0) (aset vout 1 0.0) (aset vout 2 0.0) (aset vout 3 1.0)
       (aset vout 4 1.0)
       (funcall vertex vin floats vvary vout)
       (dotimes (i 5) (aset out i (aref vout i)))
       (dotimes (i nv) (aset out (+ i 5) (aref vvary i))))
     (lambda (_uniforms varyings out env)
       (setcar cell env)
       (dolist (k flat) (aset varyings k (fround (aref varyings k))))
       (nl-webgl--glsl-inputs input env point)
       (when derivatives
         (let ((dx (if (= (logand (aref env 1) 1) 0) 1.0 -1.0))
               (dy (if (= (logand (aref env 2) 1) 0) 1.0 -1.0)))
           (aset step 0 dx)
           (aset step 1 dy)
           (nl-webgl--glsl-moved env varyings moved 12 dx)
           (aset input 0 (+ (aref input 0) dx))
           (setcar mode right)
           (funcall fragment input floats moved spare)
           (nl-webgl--glsl-moved env varyings moved 13 dy)
           (aset input 0 (- (aref input 0) dx))
           (aset input 1 (+ (aref input 1) dy))
           (setcar mode above)
           (funcall fragment input floats moved spare)
           (aset input 1 (- (aref input 1) dy)))
         (setcar mode nil))
       (when (funcall fragment input floats varyings color)
         ;; The pass takes the output of its draw buffer.
         (let ((at (if old 0 (* 4 (car output)))))
           (dotimes (c 4) (aset out c (aref color (+ at c)))))
         (setq nl-webgl2--passed t)
         t)))))

(defun nl-webgl2--link (program vertex fragment)
  "Link the compiled shaders VERTEX and FRAGMENT into the WebGL 2 PROGRAM."
  (condition-case err
      (let* ((wanted (nl-webgl--program-feedback-names program))
             (linked (nl-glsl-link vertex fragment (nl-webgl--program-bindings program)
                                   (car wanted)))
             (blocks (vconcat (nl-glsl-program-blocks linked)))
             (uniforms (nl-webgl2--uniforms linked blocks))
             (nv (nl-glsl-program-varying-size linked))
             (varyings (nl-glsl-program-varyings linked))
             (size (nl-glsl-program-uniform-size linked)))
        (when (> size (* 4 nl-webgl--max-uniforms))
          (signal 'nl-glsl-error (list "ERROR: link: too many uniforms\n")))
        (when (> nv nl-webgl--max-varyings)
          (signal 'nl-glsl-error (list "ERROR: link: too many varyings\n")))
        (when (plist-get (nl-glsl-program-plan linked) :frag-depth)
          (signal 'nl-glsl-error (list "ERROR: link: gl_FragDepth is not supported\n")))
        (let* ((floats (make-vector size 0.0))
               (data (nl-webgl2--link-make
                      :blocks blocks
                      :block-bindings (make-vector (length blocks) 0)
                      :floats floats
                      :varyings varyings
                      :capture-mode (cdr wanted)
                      :captured
                      (mapcar (lambda (name)
                                (cons name
                                      (cond ((member name '("gl_Position" "gl_PointSize")) nil)
                                            ((cl-find name varyings :test #'equal
                                                      :key (lambda (e) (aref e 0))))
                                            (t (signal 'nl-glsl-error
                                                       (list (format
                                                              "ERROR: link: no output '%s'\n"
                                                              name)))))))
                              (car wanted))
                      :flat (cl-loop for v across (vconcat varyings)
                                     when (aref v 4)
                                     append (let ((n (* (aref v 2)
                                                        (nl-glsl--size (aref v 1)))))
                                              (cl-loop for k below n
                                                       collect (+ (aref v 3) k))))
                      :outputs (plist-get (nl-glsl-program-plan linked) :outputs)
                      :output (list 0)))
               (functions (nl-webgl2--functions linked data (cons nil nil))))
          (setf (nl-webgl--program-attributes program) (nl-webgl2--attributes linked)
                (nl-webgl--program-uniforms program) uniforms
                (nl-webgl--program-values program) (nl-webgl--initial-values uniforms)
                (nl-webgl--program-nvaryings program) nv
                (nl-webgl--program-vertex program) (car functions)
                (nl-webgl--program-fragment program) (cdr functions)
                (nl-webgl--program-shape program) nil
                (nl-webgl--program-linked program) t
                (nl-webgl--program-ir program) linked
                (nl-webgl--program-log program) ""
                (nl-webgl--program-es3 program) data
                (nl-webgl--program-prepare program)
                (lambda (values)
                  (let ((offset 0))
                    (dotimes (i (length uniforms))
                      (let* ((u (aref uniforms i))
                             (n (* (aref u 2) (aref u 3))))
                        ;; The members of blocks come from buffers.
                        (unless (> (length u) 6)
                          (dotimes (k n)
                            (aset floats (+ (aref u 4) k) (float (aref values (+ offset k))))))
                        (setq offset (+ offset n)))))))))
    (nl-glsl-error
     (setf (nl-webgl--program-linked program) nil
           (nl-webgl--program-ir program) nil
           (nl-webgl--program-es3 program) nil
           (nl-webgl--program-log program) (format "%s" (cadr err))))))

;;;; Transform feedback.

(defun nl-webgl2--feedback-of (gl)
  "Return the transform feedback object of GL."
  (let ((state (nl-webgl--context-es3 gl)))
    (or (nl-webgl2--state-feedback state)
        (nl-webgl2--state-default-feedback state)
        (setf (nl-webgl2--state-default-feedback state)
              (nl-webgl2--feedback-make :owner gl)))))

(defun nl-webgl2-create-transform-feedback (gl)
  "Return a new transform feedback object."
  (nl-webgl2--state gl)
  (nl-webgl2--feedback-make :owner gl))

(defun nl-webgl2-bind-transform-feedback (gl target object)
  "Make OBJECT, or the default, the transform feedback object of GL."
  (let ((state (nl-webgl2--state gl)))
    (cond ((not (eql target nl-webgl-TRANSFORM_FEEDBACK))
           (nl-webgl--error gl nl-webgl-INVALID_ENUM))
          ((and object (not (nl-webgl--owned gl object #'nl-webgl2--feedback-p))) nil)
          (t (let ((now (nl-webgl2--feedback-of gl)))
               (if (and (nl-webgl2--feedback-active now) (not (nl-webgl2--feedback-paused now)))
                   (nl-webgl--error gl nl-webgl-INVALID_OPERATION)
                 (setf (nl-webgl2--state-feedback state) object)
                 nil))))))

(defun nl-webgl2-delete-transform-feedback (gl object)
  "Delete the transform feedback OBJECT."
  (let ((state (nl-webgl2--state gl)))
    (when (and (nl-webgl2--feedback-p object) (eq (nl-webgl2--feedback-owner object) gl))
      (setf (nl-webgl2--feedback-deleted object) t)
      (when (eq (nl-webgl2--state-feedback state) object)
        (setf (nl-webgl2--state-feedback state) nil))
      nil)))

(defun nl-webgl2-is-transform-feedback (gl object)
  "Non-nil when OBJECT is a transform feedback object of GL."
  (nl-webgl2--state gl)
  (and (nl-webgl2--feedback-p object) (eq (nl-webgl2--feedback-owner object) gl)
       (not (nl-webgl2--feedback-deleted object))))

(defun nl-webgl2-transform-feedback-varyings (gl program names mode)
  "Capture the outputs NAMES of PROGRAM, as MODE says, from the next link."
  (nl-webgl2--state gl)
  (when (nl-webgl--owned gl program #'nl-webgl--program-p)
    (let ((names (append names nil)))
      (cond ((not (memql mode (list nl-webgl-INTERLEAVED_ATTRIBS nl-webgl-SEPARATE_ATTRIBS)))
             (nl-webgl--error gl nl-webgl-INVALID_ENUM))
            ((or (> (length names) 16)
                 (and (eql mode nl-webgl-SEPARATE_ATTRIBS) (> (length names) 4)))
             (nl-webgl--error gl nl-webgl-INVALID_VALUE))
            (t (unless (cl-every #'stringp names) (nl-webgl--fail "names must be strings"))
               (setf (nl-webgl--program-feedback-names program) (cons names mode))
               nil)))))

(defun nl-webgl2-get-transform-feedback-varying (gl program index)
  "Return the name, type and size of the captured output INDEX of PROGRAM."
  (let* ((data (nl-webgl2--link-data gl program))
         (entry (and data (nth (nl-webgl--int index) (nl-webgl2--link-captured data)))))
    (when entry
      (list :name (car entry)
            :type (if (cdr entry) (nl-webgl2--type (aref (cdr entry) 1))
                    (if (equal (car entry) "gl_PointSize") nl-webgl-FLOAT nl-webgl-FLOAT_VEC4))
            :size (if (cdr entry) (aref (cdr entry) 2) 1)))))

(defun nl-webgl2-begin-transform-feedback (gl mode)
  "Start capturing primitives of MODE."
  (nl-webgl2--state gl)
  (let ((object (nl-webgl2--feedback-of gl))
        (program (nl-webgl--context-program gl)))
    (cond ((not (memql mode (list nl-webgl-POINTS nl-webgl-LINES nl-webgl-TRIANGLES)))
           (nl-webgl--error gl nl-webgl-INVALID_ENUM))
          ((or (nl-webgl2--feedback-active object) (not program)
               (not (nl-webgl--program-es3 program))
               (not (nl-webgl2--link-captured (nl-webgl--program-es3 program))))
           (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
          (t (setf (nl-webgl2--feedback-active object) t
                   (nl-webgl2--feedback-paused object) nil
                   (nl-webgl2--feedback-mode object) mode
                   (nl-webgl2--feedback-program object) program)
             (fillarray (nl-webgl2--feedback-offsets object) 0)
             nil))))

(defun nl-webgl2--feedback-change (gl from-paused to-active to-paused)
  "Move the active feedback of GL out of FROM-PAUSED into TO-ACTIVE, TO-PAUSED."
  (nl-webgl2--state gl)
  (let ((object (nl-webgl2--feedback-of gl)))
    (if (or (not (nl-webgl2--feedback-active object))
            (and from-paused (not (eq (nl-webgl2--feedback-paused object)
                                      (eq from-paused 'paused)))))
        (nl-webgl--error gl nl-webgl-INVALID_OPERATION)
      (setf (nl-webgl2--feedback-active object) to-active
            (nl-webgl2--feedback-paused object) to-paused)
      nil)))

(defun nl-webgl2-end-transform-feedback (gl)
  "Stop capturing."
  (nl-webgl2--feedback-change gl nil nil nil))
(defun nl-webgl2-pause-transform-feedback (gl)
  "Pause capturing."
  (nl-webgl2--feedback-change gl 'running t t))
(defun nl-webgl2-resume-transform-feedback (gl)
  "Resume capturing."
  (nl-webgl2--feedback-change gl 'paused t nil))

(defun nl-webgl2--primitives (mode count)
  "Return the vertex numbers of the primitives of MODE with COUNT vertices."
  (cond
   ((= mode nl-webgl-POINTS) (cl-loop for i below count collect (list i)))
   ((= mode nl-webgl-LINES) (cl-loop for i from 1 below count by 2 collect (list (1- i) i)))
   ((= mode nl-webgl-LINE_STRIP)
    (cl-loop for i from 1 below count collect (list (1- i) i)))
   ((= mode nl-webgl-LINE_LOOP)
    (and (> count 1) (append (cl-loop for i from 1 below count collect (list (1- i) i))
                             (list (list (1- count) 0)))))
   ((= mode nl-webgl-TRIANGLES)
    (cl-loop for i from 2 below count by 3 collect (list (- i 2) (1- i) i)))
   ((= mode nl-webgl-TRIANGLE_STRIP)
    (cl-loop for i from 2 below count
             collect (if (= (logand i 1) 0) (list (- i 2) (1- i) i)
                       (list (1- i) (- i 2) i))))
   (t (cl-loop for i from 2 below count collect (list 0 (1- i) i)))))

(defun nl-webgl2--output-words (entry name out)
  "Return the words that capturing NAME, a varying ENTRY, reads from OUT."
  (cond ((equal name "gl_Position")
         (cl-loop for c below 4 collect (nl-webgl--float-bits (aref out c))))
        ((equal name "gl_PointSize") (list (nl-webgl--float-bits (aref out 4))))
        (t (let ((float (eq (nl-glsl--base (aref entry 1)) 'float)))
             (cl-loop for k below (* (aref entry 2) (nl-glsl--size (aref entry 1)))
                      collect (let ((v (aref out (+ 5 (aref entry 3) k))))
                                (if float (nl-webgl--float-bits v)
                                  (logand (round v) #xffffffff))))))))

(defun nl-webgl2--capture (gl program object plan input mode indices first count)
  "Write the captured outputs of a draw of GL into the buffers of OBJECT."
  (let* ((data (nl-webgl--program-es3 program))
         (size (+ 5 (nl-webgl--program-nvaryings program)))
         (env (make-vector 16 0))
         (separate (eql (nl-webgl2--link-capture-mode data) nl-webgl-SEPARATE_ATTRIBS))
         (captured (nl-webgl2--link-captured data))
         (buffers (nl-webgl2--feedback-buffers object))
         (offsets (nl-webgl2--feedback-offsets object))
         (written 0)
         (full nil))
    (aset env 0 gl)
    (dolist (primitive (nl-webgl2--primitives mode count))
      (unless full
        (let ((vertices
               (mapcar (lambda (i)
                         (nl-webgl--vertex (nl-webgl--program-vertex program) nil plan input
                                           (if indices (aref indices (+ first i)) (+ first i))
                                           size env))
                       primitive))
              (chunks (make-vector 4 nil)))
          (dolist (out vertices)
            (let ((k 0))
              (dolist (c captured)
                (let ((slot (if separate k 0)))
                  (aset chunks slot (append (aref chunks slot)
                                            (nl-webgl2--output-words (cdr c) (car c) out))))
                (setq k (1+ k)))))
          ;; A primitive is written only when all of it fits.
          (dotimes (slot 4)
            (when (aref chunks slot)
              (let ((b (aref buffers slot)))
                (unless (and b (<= (+ (aref b 1) (aref offsets slot) (* 4 (length (aref chunks slot))))
                                   (if (aref b 2) (+ (aref b 1) (aref b 2))
                                     (nl-webgl--buffer-size (aref b 0)))))
                  (setq full t)))))
          (unless full
            (dotimes (slot 4)
              (when (aref chunks slot)
                (let* ((b (aref buffers slot))
                       (words (aref chunks slot))
                       (bytes (make-vector (* 4 (length words)) 0))
                       (at 0))
                  (dolist (word words)
                    (dotimes (j 4)
                      (aset bytes (+ at j) (logand (ash word (* -8 j)) 255)))
                    (setq at (+ at 4)))
                  (nl-webgl2--write-bytes gl (aref b 0) (+ (aref b 1) (aref offsets slot)) bytes)
                  (aset offsets slot (+ (aref offsets slot) at)))))
            (setq written (1+ written))))))
    (let ((query (cdr (assq nl-webgl-TRANSFORM_FEEDBACK_PRIMITIVES_WRITTEN
                            (nl-webgl2--state-queries (nl-webgl--context-es3 gl))))))
      (when query (cl-incf (nl-webgl2--query-count query) written)))))

;;;; Draws.

(defun nl-webgl2--flat-assemble (flat p mode count get)
  "`nl-webgl--assemble' with the slots FLAT taken from the last vertex."
  (dolist (primitive (nl-webgl2--primitives mode count))
    (let* ((vertices (mapcar get primitive))
           (last (car (last vertices))))
      (setq vertices (mapcar (lambda (v)
                               (let ((copy (copy-sequence v)))
                                 (dolist (k flat)
                                   (aset copy (+ 5 k) (aref last (+ 5 k))))
                                 copy))
                             vertices))
      (pcase vertices
        (`(,a) (nl-webgl--draw-point p a))
        (`(,a ,b) (nl-webgl--draw-line p a b))
        (`(,a ,b ,c) (nl-webgl--draw-triangle p a b c))))))

(defun nl-webgl2--draw (gl program mode indices first count max-index instances)
  "Draw for the WebGL 2 context GL what `nl-webgl--run' has checked."
  (let* ((state (nl-webgl--context-es3 gl))
         (data (nl-webgl--program-es3 program))
         (feedback (nl-webgl2--feedback-of gl))
         (capture (and (nl-webgl2--feedback-active feedback)
                       (not (nl-webgl2--feedback-paused feedback))))
         (queries (nl-webgl2--state-queries state))
         (nl-webgl2--passed nil))
    (cond
     ((and data (not (nl-webgl2--fill-blocks gl data))) nil)
     ((and capture (not (eq program (nl-webgl2--feedback-program feedback))))
      (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
     (t
      (when capture
        (dotimes (instance (or instances 1))
          (let* ((input (make-vector (* 4 nl-webgl-max-attribs) 0.0))
                 (nl-webgl--instance instance)
                 (plan (nl-webgl--fetch-plan gl program max-index input)))
            (unless (eq plan 'error)
              (when (nl-webgl--program-prepare program)
                (funcall (nl-webgl--program-prepare program) (nl-webgl--program-values program)))
              (nl-webgl2--capture gl program feedback plan input mode indices first count)))))
      (unless (nl-webgl2--state-discard state)
        (let ((target (nl-webgl2--draw-target gl))
              (nl-webgl--assembler
               (if (and data (nl-webgl2--link-flat data))
                   (apply-partially #'nl-webgl2--flat-assemble (nl-webgl2--link-flat data))
                 nl-webgl--assembler)))
          (when target
            (nl-webgl2--passes
             gl program
             (lambda ()
               (nl-webgl--run-cpu gl program (nl-webgl2--draw-target gl) mode indices first
                                  count max-index instances))))))
      (when nl-webgl2--passed
        (dolist (q queries)
          (unless (eql (car q) nl-webgl-TRANSFORM_FEEDBACK_PRIMITIVES_WRITTEN)
            (setf (nl-webgl2--query-count (cdr q)) 1))))))
    nil))

;;;; Queries and sync objects.

(defconst nl-webgl2--query-targets
  (list nl-webgl-ANY_SAMPLES_PASSED nl-webgl-ANY_SAMPLES_PASSED_CONSERVATIVE
        nl-webgl-TRANSFORM_FEEDBACK_PRIMITIVES_WRITTEN))

(defun nl-webgl2-create-query (gl)
  "Return a new query object."
  (nl-webgl2--state gl)
  (nl-webgl2--query-make :owner gl))

(defun nl-webgl2-delete-query (gl query)
  "Delete QUERY."
  (let ((state (nl-webgl2--state gl)))
    (when (and (nl-webgl2--query-p query) (eq (nl-webgl2--query-owner query) gl))
      (setf (nl-webgl2--query-deleted query) t
            (nl-webgl2--state-queries state)
            (cl-remove query (nl-webgl2--state-queries state) :key #'cdr))
      nil)))

(defun nl-webgl2-is-query (gl query)
  "Non-nil when QUERY is a query of GL that has begun once."
  (nl-webgl2--state gl)
  (and (nl-webgl2--query-p query) (eq (nl-webgl2--query-owner query) gl)
       (not (nl-webgl2--query-deleted query)) (nl-webgl2--query-target query) t))

(defun nl-webgl2-begin-query (gl target query)
  "Start QUERY for TARGET."
  (let ((state (nl-webgl2--state gl)))
    (cond ((not (memql target nl-webgl2--query-targets))
           (nl-webgl--error gl nl-webgl-INVALID_ENUM))
          ((not (nl-webgl--owned gl query #'nl-webgl2--query-p)) nil)
          ((or (assq target (nl-webgl2--state-queries state))
               (nl-webgl2--query-active query)
               (and (nl-webgl2--query-target query)
                    (/= (nl-webgl2--query-target query) target)))
           (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
          (t (setf (nl-webgl2--query-target query) target
                   (nl-webgl2--query-active query) t
                   (nl-webgl2--query-done query) nil
                   (nl-webgl2--query-count query) 0)
             (push (cons target query) (nl-webgl2--state-queries state))
             nil))))

(defun nl-webgl2-end-query (gl target)
  "Stop the active query of TARGET."
  (let* ((state (nl-webgl2--state gl))
         (entry (assq target (nl-webgl2--state-queries state))))
    (if (not entry)
        (nl-webgl--error gl nl-webgl-INVALID_OPERATION)
      (setf (nl-webgl2--query-active (cdr entry)) nil
            (nl-webgl2--query-done (cdr entry)) t
            (nl-webgl2--state-queries state) (delq entry (nl-webgl2--state-queries state)))
      nil)))

(defun nl-webgl2-get-query (gl target pname)
  "Return the active query of TARGET when PNAME is CURRENT_QUERY."
  (let ((state (nl-webgl2--state gl)))
    (if (eql pname nl-webgl-CURRENT_QUERY)
        (cdr (assq target (nl-webgl2--state-queries state)))
      (nl-webgl--error gl nl-webgl-INVALID_ENUM))))

(defun nl-webgl2-get-query-parameter (gl query pname)
  "Return the QUERY_RESULT or QUERY_RESULT_AVAILABLE of QUERY."
  (nl-webgl2--state gl)
  (when (nl-webgl--owned gl query #'nl-webgl2--query-p)
    (cond ((not (nl-webgl2--query-done query)) (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
          ((eql pname nl-webgl-QUERY_RESULT_AVAILABLE) t)
          ((eql pname nl-webgl-QUERY_RESULT) (nl-webgl2--query-count query))
          (t (nl-webgl--error gl nl-webgl-INVALID_ENUM)))))

(defun nl-webgl2-fence-sync (gl condition flags)
  "Return a sync object; every command has already finished."
  (nl-webgl2--state gl)
  (cond ((not (eql condition nl-webgl-SYNC_GPU_COMMANDS_COMPLETE))
         (nl-webgl--error gl nl-webgl-INVALID_ENUM))
        ((not (eql flags 0)) (nl-webgl--error gl nl-webgl-INVALID_VALUE))
        (t (nl-webgl2--sync-object-make :owner gl))))

(defun nl-webgl2-client-wait-sync (gl sync _flags _timeout)
  "Return ALREADY_SIGNALED for SYNC."
  (nl-webgl2--state gl)
  (if (nl-webgl--owned gl sync #'nl-webgl2--sync-object-p)
      nl-webgl-ALREADY_SIGNALED
    nl-webgl-WAIT_FAILED))

(defun nl-webgl2-wait-sync (gl sync _flags _timeout)
  "Do nothing for SYNC."
  (nl-webgl2--state gl)
  (nl-webgl--owned gl sync #'nl-webgl2--sync-object-p)
  nil)

(defun nl-webgl2-get-sync-parameter (gl sync pname)
  "Return the property PNAME of SYNC."
  (nl-webgl2--state gl)
  (when (nl-webgl--owned gl sync #'nl-webgl2--sync-object-p)
    (cond ((eql pname nl-webgl-OBJECT_TYPE) nl-webgl-SYNC_FENCE)
          ((eql pname nl-webgl-SYNC_STATUS) nl-webgl-SIGNALED)
          ((eql pname nl-webgl-SYNC_CONDITION) nl-webgl-SYNC_GPU_COMMANDS_COMPLETE)
          ((eql pname nl-webgl-SYNC_FLAGS) 0)
          (t (nl-webgl--error gl nl-webgl-INVALID_ENUM)))))

(defun nl-webgl2-delete-sync (gl sync)
  "Delete SYNC."
  (nl-webgl2--state gl)
  (when (and (nl-webgl2--sync-object-p sync) (eq (nl-webgl2--sync-object-owner sync) gl))
    (setf (nl-webgl2--sync-object-deleted sync) t))
  nil)

(defun nl-webgl2-is-sync (gl sync)
  "Non-nil when SYNC is a sync object of GL."
  (nl-webgl2--state gl)
  (and (nl-webgl2--sync-object-p sync) (eq (nl-webgl2--sync-object-owner sync) gl)
       (not (nl-webgl2--sync-object-deleted sync))))

;;;; Parameters.

(defun nl-webgl2--parameter (gl pname)
  "Return (VALUE) of the state PNAME that WebGL 2 adds or changes, else nil."
  (let ((state (nl-webgl--context-es3 gl))
        (unit (nl-webgl--context-active-unit gl)))
    (cl-flet ((is (&rest names) (memql pname names)))
      (cond
       ((is nl-webgl-VERSION) (list "WebGL 2.0 (nl-webgl)"))
       ((is nl-webgl-SHADING_LANGUAGE_VERSION) (list "WebGL GLSL ES 3.00 (nl-webgl)"))
       ((is nl-webgl-MAX_3D_TEXTURE_SIZE) (list 512))
       ((is nl-webgl-MAX_ARRAY_TEXTURE_LAYERS) (list 256))
       ((is nl-webgl-MAX_DRAW_BUFFERS nl-webgl-MAX_COLOR_ATTACHMENTS)
        (list nl-webgl2--max-draw-buffers))
       ((is nl-webgl-MAX_SAMPLES) (list 4))
       ((is nl-webgl-MAX_UNIFORM_BUFFER_BINDINGS) (list nl-webgl2--max-bindings))
       ((is nl-webgl-MAX_UNIFORM_BLOCK_SIZE) (list 16384))
       ((is nl-webgl-MAX_VERTEX_UNIFORM_BLOCKS nl-webgl-MAX_FRAGMENT_UNIFORM_BLOCKS) (list 12))
       ((is nl-webgl-MAX_COMBINED_UNIFORM_BLOCKS) (list 24))
       ((is nl-webgl-UNIFORM_BUFFER_OFFSET_ALIGNMENT) (list 256))
       ((is nl-webgl-MAX_VERTEX_UNIFORM_COMPONENTS nl-webgl-MAX_FRAGMENT_UNIFORM_COMPONENTS)
        (list 1024))
       ((is nl-webgl-MAX_COMBINED_VERTEX_UNIFORM_COMPONENTS
            nl-webgl-MAX_COMBINED_FRAGMENT_UNIFORM_COMPONENTS)
        (list (+ 1024 (* 12 4096))))
       ((is nl-webgl-MAX_VERTEX_OUTPUT_COMPONENTS nl-webgl-MAX_FRAGMENT_INPUT_COMPONENTS
            nl-webgl-MAX_VARYING_COMPONENTS)
        (list 120))
       ((is nl-webgl-MAX_ELEMENTS_VERTICES nl-webgl-MAX_ELEMENTS_INDICES) (list 1048576))
       ((is nl-webgl-MAX_ELEMENT_INDEX) (list 1048575))
       ((is nl-webgl-MAX_TEXTURE_LOD_BIAS) (list 2.0))
       ((is nl-webgl-MIN_PROGRAM_TEXEL_OFFSET) (list -8))
       ((is nl-webgl-MAX_PROGRAM_TEXEL_OFFSET) (list 7))
       ((is nl-webgl-MAX_TRANSFORM_FEEDBACK_SEPARATE_ATTRIBS
            nl-webgl-MAX_TRANSFORM_FEEDBACK_SEPARATE_COMPONENTS)
        (list 4))
       ((is nl-webgl-MAX_TRANSFORM_FEEDBACK_INTERLEAVED_COMPONENTS) (list 64))
       ((is nl-webgl-MAX_SERVER_WAIT_TIMEOUT nl-webgl-MAX_CLIENT_WAIT_TIMEOUT_WEBGL) (list 0))
       ((is nl-webgl-VERTEX_ARRAY_BINDING) (list (nl-webgl--context-vertex-array gl)))
       ((is nl-webgl-TEXTURE_BINDING_3D) (list (aref (nl-webgl2--state-units3d state) unit)))
       ((is nl-webgl-TEXTURE_BINDING_2D_ARRAY)
        (list (aref (nl-webgl2--state-units-array state) unit)))
       ((is nl-webgl-SAMPLER_BINDING) (list (aref (nl-webgl2--state-samplers state) unit)))
       ((is nl-webgl-READ_FRAMEBUFFER_BINDING)
        (list (nl-webgl2--state-read-framebuffer state)))
       ((is nl-webgl-DRAW_BUFFER0 nl-webgl-DRAW_BUFFER1 nl-webgl-DRAW_BUFFER2
            nl-webgl-DRAW_BUFFER3)
        (list (nl-webgl2--draw-buffer gl (- pname nl-webgl-DRAW_BUFFER0))))
       ((is nl-webgl-READ_BUFFER) (list (nl-webgl2--read-buffer gl)))
       ((is nl-webgl-UNIFORM_BUFFER_BINDING) (list (nl-webgl2--buffer-at
                                                    gl nl-webgl-UNIFORM_BUFFER)))
       ((is nl-webgl-COPY_READ_BUFFER) (list (nl-webgl2--buffer-at gl pname)))
       ((is nl-webgl-COPY_WRITE_BUFFER) (list (nl-webgl2--buffer-at gl pname)))
       ((is nl-webgl-TRANSFORM_FEEDBACK_BINDING) (list (nl-webgl2--state-feedback state)))
       ((is nl-webgl-TRANSFORM_FEEDBACK_ACTIVE)
        (list (and (nl-webgl2--feedback-active (nl-webgl2--feedback-of gl)) t)))
       ((is nl-webgl-TRANSFORM_FEEDBACK_PAUSED)
        (list (and (nl-webgl2--feedback-paused (nl-webgl2--feedback-of gl)) t)))
       ((is nl-webgl-RASTERIZER_DISCARD) (list (nl-webgl2--state-discard state)))
       ((is nl-webgl-UNPACK_ROW_LENGTH) (list (nl-webgl2--state-row-length state)))
       ((is nl-webgl-UNPACK_SKIP_ROWS) (list (nl-webgl2--state-skip-rows state)))
       ((is nl-webgl-UNPACK_SKIP_PIXELS) (list (nl-webgl2--state-skip-pixels state)))
       ((is nl-webgl-UNPACK_IMAGE_HEIGHT) (list (nl-webgl2--state-image-height state)))
       ((is nl-webgl-UNPACK_SKIP_IMAGES) (list (nl-webgl2--state-skip-images state)))
       ((is nl-webgl-PACK_ROW_LENGTH) (list (nl-webgl2--state-pack-row-length state)))
       ((is nl-webgl-PACK_SKIP_ROWS) (list (nl-webgl2--state-pack-skip-rows state)))
       ((is nl-webgl-PACK_SKIP_PIXELS) (list (nl-webgl2--state-pack-skip-pixels state)))))))

(defun nl-webgl2-get-indexed-parameter (gl target index)
  "Return the binding INDEX of the indexed TARGET."
  (let ((state (nl-webgl2--state gl)))
    (setq index (nl-webgl--int index))
    (let ((kind (cond ((memql target (list nl-webgl-UNIFORM_BUFFER_BINDING
                                           nl-webgl-UNIFORM_BUFFER_START
                                           nl-webgl-UNIFORM_BUFFER_SIZE))
                       (nl-webgl2--state-uniform-buffers state))
                      ((memql target (list nl-webgl-TRANSFORM_FEEDBACK_BUFFER_BINDING
                                           nl-webgl-TRANSFORM_FEEDBACK_BUFFER_START
                                           nl-webgl-TRANSFORM_FEEDBACK_BUFFER_SIZE))
                       (nl-webgl2--feedback-buffers (nl-webgl2--feedback-of gl))))))
      (cond ((not kind) (nl-webgl--error gl nl-webgl-INVALID_ENUM))
            ((not (< -1 index (length kind))) (nl-webgl--error gl nl-webgl-INVALID_VALUE))
            (t (let ((b (aref kind index)))
                 (cond ((memql target (list nl-webgl-UNIFORM_BUFFER_BINDING
                                            nl-webgl-TRANSFORM_FEEDBACK_BUFFER_BINDING))
                        (and b (aref b 0)))
                       ((memql target (list nl-webgl-UNIFORM_BUFFER_START
                                            nl-webgl-TRANSFORM_FEEDBACK_BUFFER_START))
                        (if b (aref b 1) 0))
                       (t (or (and b (aref b 2)) 0)))))))))

(provide 'nl-webgl2)

;; These two require this file, so it is provided first.
(require 'nl-webgl2-texture)
(require 'nl-webgl2-fbo)
;;; nl-webgl2.el ends here
