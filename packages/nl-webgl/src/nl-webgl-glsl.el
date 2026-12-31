;;; nl-webgl-glsl.el --- run programs compiled by nl-glsl -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; Fits what nl-glsl links into an nl-webgl program object.
;;
;; The functions of nl-glsl read attributes at four times their location and
;; uniforms as packed floats; the program's own value vector holds integers for
;; int, bool and sampler uniforms, so it is copied into a float vector before
;; each draw.
;;
;; nl-glsl gives no level of detail and takes derivatives from a hook:
;; - a lookup whose coordinates are two (or three) varyings unchanged gets the
;;   level from how those varyings change; any other lookup is at its bias or
;;   explicit level, 0 without one;
;; - a fragment shader with derivatives runs three times per fragment: at the
;;   other pixel of its 2x2 quad across and up or down, with the varyings
;;   interpolated there, then at the pixel; dFdx and dFdy are the differences.
;;
;; A fragment shader of one assignment to gl_FragColor of a uniform, of a
;; varying, of vec4(varying vec3, 1.0) or of texture2D(sampler, varying vec2)
;; declares its shape, so that the generated span loops can draw it.

;;; Code:

(require 'cl-lib)
(require 'nl-glsl)
(require 'nl-webgl-core)
(require 'nl-webgl-program)
(require 'nl-webgl-texture)
(require 'nl-webgl-raster)

(defvar nl-webgl--glsl-es3 nil "Non-nil while compiling for a WebGL 2 context.")

(defun nl-webgl--glsl-compile (source stage)
  "Compile SOURCE for STAGE.  Return (SHADER . \"\") or (nil . LOG)."
  (condition-case err
      (let ((shader (nl-glsl-compile source stage)))
        (if (and (>= (nl-glsl-shader-version shader) 300) (not nl-webgl--glsl-es3))
            (cons nil "ERROR: 0:1: '#version' : version not supported by WebGL 1\n")
          (cons shader "")))
    (nl-glsl-error (cons nil (format "%s" (cadr err))))))

(defun nl-webgl--glsl-type (type)
  "Return the WebGL constant of the nl-glsl TYPE."
  (pcase type
    ('float nl-webgl-FLOAT) ('vec2 nl-webgl-FLOAT_VEC2) ('vec3 nl-webgl-FLOAT_VEC3)
    ('vec4 nl-webgl-FLOAT_VEC4) ('int nl-webgl-INT) ('ivec2 nl-webgl-INT_VEC2)
    ('ivec3 nl-webgl-INT_VEC3) ('ivec4 nl-webgl-INT_VEC4) ('bool nl-webgl-BOOL)
    ('bvec2 nl-webgl-BOOL_VEC2) ('bvec3 nl-webgl-BOOL_VEC3) ('bvec4 nl-webgl-BOOL_VEC4)
    ('mat2 nl-webgl-FLOAT_MAT2) ('mat3 nl-webgl-FLOAT_MAT3) ('mat4 nl-webgl-FLOAT_MAT4)
    ('sampler2D nl-webgl-SAMPLER_2D) ('samplerCube nl-webgl-SAMPLER_CUBE)
    (_ (nl-webgl--fail "a type that WebGL 1 does not have"))))

;;;; The typed form.

(defun nl-webgl--glsl-mentions (shader test)
  "Non-nil when some node of a function body of SHADER satisfies TEST."
  (let ((seen (make-hash-table :test 'eq))
        (found nil))
    (cl-labels ((walk (x)
                  (cond (found nil)
                        ((nl-glsl-function-p x)
                         (unless (gethash x seen)
                           (puthash x t seen)
                           (walk (nl-glsl-function-body x))))
                        ((consp x)
                         (when (funcall test x) (setq found t))
                         (while (consp x)
                           (walk (car x))
                           (setq x (cdr x)))))))
      (walk (nl-glsl-shader-main shader)))
    found))

(defun nl-webgl--glsl-uses-var (shader name)
  "Non-nil when SHADER mentions the built-in variable NAME."
  (nl-webgl--glsl-mentions
   shader (lambda (x) (and (eq (car x) 'var)
                           (nl-glsl-var-p (nth 2 x))
                           (equal (nl-glsl-var-name (nth 2 x)) name)))))

(defun nl-webgl--glsl-statements (statement)
  "Return the statements of STATEMENT with blocks opened."
  (if (memq (car-safe statement) '(block splice))
      (apply #'append (mapcar #'nl-webgl--glsl-statements (cdr statement)))
    (list statement)))

(defun nl-webgl--glsl-var (node storage type)
  "Return the name of NODE when it is a variable of STORAGE and TYPE."
  (and (eq (car-safe node) 'var)
       (let ((v (nth 2 node)))
         (and (eq (nl-glsl-var-storage v) storage)
              (eq (nl-glsl-var-type v) type)
              (nl-glsl-var-name v)))))

(defun nl-webgl--glsl-shape (shader varyings)
  "Return the fragment shape of SHADER for the linked VARYINGS, or nil."
  (let* ((statements (nl-webgl--glsl-statements
                      (nl-glsl-function-body (nl-glsl-shader-main shader))))
         (assign (and (= (length statements) 1)
                      (eq (car (car statements)) 'expr)
                      (nth 1 (car statements))))
         (place (and (eq (car-safe assign) 'assign) (nth 2 assign)))
         (value (and place (nth 3 assign))))
    (when (and place (equal (nl-webgl--glsl-var place 'builtin-out 'vec4) "gl_FragColor"))
      (let ((offset (lambda (node type)
                      (let* ((name (nl-webgl--glsl-var node 'varying type))
                             (entry (and name (cl-find name varyings :test #'equal
                                                       :key (lambda (e) (aref e 0))))))
                        (and entry (aref entry 3)))))
            (name nil) (at nil))
        (cond
         ((setq name (nl-webgl--glsl-var value 'uniform 'vec4))
          (list 'uniform name))
         ((setq at (funcall offset value 'vec4))
          (list 'varying at 4))
         ((and (eq (car value) 'construct)
               (= (length (nth 2 value)) 2)
               (setq at (funcall offset (nth 0 (nth 2 value)) 'vec3))
               (let ((one (nth 1 (nth 2 value))))
                 (and (eq (car one) 'const) (equal (aref (nth 2 one) 0) 1.0))))
          (list 'varying at 3))
         ((and (eq (car value) 'builtin)
               (equal (nth 2 value) "texture2D")
               (= (length (nth 3 value)) 2)
               (setq name (nl-webgl--glsl-var (nth 0 (nth 3 value)) 'uniform 'sampler2D))
               (setq at (funcall offset (nth 1 (nth 3 value)) 'vec2)))
          (list 'texture name at)))))))

;;;; The functions of the two stages.

(defun nl-webgl--glsl-find (varyings values)
  "Return the offset in VARYINGS whose floats equal VALUES in order, or nil."
  (let ((n (length varyings))
        (m (length values))
        (k 0)
        (found nil))
    (while (and (not found) (<= (+ k m) n))
      (let ((i 0))
        (while (and (< i m) (eql (aref varyings (+ k i)) (aref values i)))
          (setq i (1+ i)))
        (if (= i m) (setq found k) (setq k (1+ k)))))
    found))

(defun nl-webgl--glsl-samplers (cell)
  "Return the options of the texture hooks, reading the environment from CELL."
  (list
   :sampler
   (lambda (unit s tt lod out)
     (let* ((env (car cell))
            (unit (truncate unit))
            (d (nl-webgl--sampler (aref env 0) nil unit))
            (at (and d (nl-webgl--needs-lod d) (aref env 14)
                     (nl-webgl--glsl-find (aref env 14) (vector s tt)))))
       (if at
           (nl-webgl-texture2d-varying env unit at out 0 lod)
         (nl-webgl-texture2d env unit (float s) (float tt) out 0 lod))))
   :cube-sampler
   (lambda (unit x y z lod out)
     (let* ((env (car cell))
            (unit (truncate unit))
            (d (nl-webgl--sampler (aref env 0) t unit))
            (at (and d (nl-webgl--needs-lod d) (aref env 14)
                     (nl-webgl--glsl-find (aref env 14) (vector x y z)))))
       (if at
           (nl-webgl-texture-cube-varying env unit at out 0 lod)
         (nl-webgl-texture-cube env unit x y z out 0 lod))))))

(defun nl-webgl--glsl-inputs (input env front-or-point)
  "Fill the fragment INPUT from ENV; the point fields when FRONT-OR-POINT."
  (aset input 0 (nl-webgl-frag-coord-x env))
  (aset input 1 (nl-webgl-frag-coord-y env))
  (aset input 2 (nl-webgl-frag-coord-z env))
  (aset input 3 (nl-webgl-frag-coord-w env))
  (aset input 4 (if (nl-webgl-front-facing env) 1.0 0.0))
  (when front-or-point
    (aset input 5 (nl-webgl-point-coord-x env))
    (aset input 6 (nl-webgl-point-coord-y env))))

(defun nl-webgl--glsl-moved (env varyings moved axis step)
  "Store into MOVED the VARYINGS of ENV moved STEP pixels along AXIS (12 or 13).
The interpolation is that of the rasterizer, with perspective when it has it."
  (let ((w (aref env 5))
        (wx (aref env (- axis 2))))
    (dotimes (k (length varyings))
      (let ((v (aref varyings k))
            (q (aref (aref env axis) k)))
        (aset moved k (if (aref env 15)
                          (/ (+ (* v w) (* q step)) (+ w (* wx step)))
                        (+ v (* q step))))))))

(defun nl-webgl--glsl-functions (linked floats cell)
  "Return (VERTEX . FRAGMENT) in nl-webgl's calling convention for LINKED.
FLOATS is the uniform vector the functions read, CELL a cons whose car gets the
environment."
  (let* ((samplers (nl-webgl--glsl-samplers cell))
         (fs (nl-glsl-program-fragment linked))
         (derivatives (nl-webgl--glsl-mentions
                       fs (lambda (x) (and (eq (car x) 'builtin)
                                           (member (nth 2 x) '("dFdx" "dFdy" "fwidth"))))))
         (point (nl-webgl--glsl-uses-var fs "gl_PointCoord"))
         (mode (cons nil nil))          ; nil, or the vector being recorded
         (step (vector 1.0 1.0))        ; towards the other pixel of the quad
         (right (make-vector 1024 0.0))
         (above (make-vector 1024 0.0))
         (vertex (apply #'nl-glsl-function linked 'vertex samplers))
         (fragment (apply #'nl-glsl-function linked 'fragment
                          (append samplers
                                  (list :derivative
                                        (lambda (site axis value)
                                          (let ((i (logand site 1023)))
                                            (if (car mode)
                                                (progn (aset (car mode) i value) 0.0)
                                              ;; The pixel is the first or the
                                              ;; second of its 2x2 quad.
                                              (let ((other (aref (if (= axis 0) right above) i)))
                                                (if (> (aref step axis) 0)
                                                    (- other value)
                                                  (- value other))))))))))
         (nv (nl-glsl-program-varying-size linked))
         (vvary (make-vector nv 0.0))
         (vout (make-vector 5 0.0))
         (moved (make-vector nv 0.0))
         (input (make-vector 7 0.0))
         (color (make-vector 4 0.0)))
    (cons
     (lambda (_uniforms attributes out env)
       (setcar cell env)
       (aset vout 0 0.0) (aset vout 1 0.0) (aset vout 2 0.0) (aset vout 3 1.0)
       (aset vout 4 1.0)
       (funcall vertex attributes floats vvary vout)
       (dotimes (i 5) (aset out i (aref vout i)))
       (dotimes (i nv) (aset out (+ i 5) (aref vvary i))))
     (if (not derivatives)
         (lambda (_uniforms varyings out env)
           (setcar cell env)
           (nl-webgl--glsl-inputs input env point)
           (funcall fragment input floats varyings out))
       (lambda (_uniforms varyings out env)
         (setcar cell env)
         (nl-webgl--glsl-inputs input env point)
         (let ((dx (if (= (logand (aref env 1) 1) 0) 1.0 -1.0))
               (dy (if (= (logand (aref env 2) 1) 0) 1.0 -1.0)))
           (aset step 0 dx)
           (aset step 1 dy)
           (nl-webgl--glsl-moved env varyings moved 12 dx)
           (aset input 0 (+ (aref input 0) dx))
           (setcar mode right)
           (funcall fragment input floats moved color)
           (nl-webgl--glsl-moved env varyings moved 13 dy)
           (aset input 0 (- (aref input 0) dx))
           (aset input 1 (+ (aref input 1) dy))
           (setcar mode above)
           (funcall fragment input floats moved color)
           (aset input 1 (- (aref input 1) dy)))
         (setcar mode nil)
         (funcall fragment input floats varyings out))))))

;;;; Linking.

(defun nl-webgl--glsl-uniforms (linked)
  "Return the nl-webgl uniform vector of LINKED, offsets as nl-glsl's."
  (vconcat
   (mapcar (lambda (e)
             (let* ((name (aref e 0))
                    (type (nl-webgl--glsl-type (aref e 1)))
                    (shape (nl-webgl--type-shape type))
                    (array (string-suffix-p "[0]" name)))
               (vector (if array (substring name 0 -3) name)
                       type (aref e 2) (* (car shape) (cdr shape)) (aref e 3) array)))
           (nl-glsl-program-uniforms linked))))

(defun nl-webgl--glsl-attributes (linked)
  "Return the nl-webgl attribute vector of LINKED."
  (vconcat
   (mapcar (lambda (e)
             (let* ((type (nl-webgl--glsl-type (aref e 1)))
                    (shape (nl-webgl--type-shape type))
                    (location (aref e 3)))
               (unless (<= (+ location (car shape)) nl-webgl-max-attribs)
                 (nl-webgl--fail "too many attributes"))
               (vector (aref e 0) type (car shape) (cdr shape) (* 4 location) location)))
           (nl-glsl-program-attributes linked))))

(defun nl-webgl--glsl-link (program vertex fragment)
  "Link the compiled shaders VERTEX and FRAGMENT into PROGRAM."
  (condition-case err
      (let* ((linked (nl-glsl-link vertex fragment (nl-webgl--program-bindings program)))
             (uniforms (nl-webgl--glsl-uniforms linked))
             (nv (nl-glsl-program-varying-size linked)))
        (when (> (nl-glsl-program-uniform-size linked) nl-webgl--max-uniforms)
          (signal 'nl-glsl-error (list "ERROR: link: too many uniforms\n")))
        (when (> nv nl-webgl--max-varyings)
          (signal 'nl-glsl-error (list "ERROR: link: too many varyings\n")))
        (let* ((floats (make-vector (nl-glsl-program-uniform-size linked) 0.0))
               (cell (cons nil nil))
               (functions (nl-webgl--glsl-functions linked floats cell))
               (shape (nl-webgl--glsl-shape (nl-glsl-program-fragment linked)
                                            (nl-glsl-program-varyings linked))))
          (setf (nl-webgl--program-attributes program) (nl-webgl--glsl-attributes linked)
                (nl-webgl--program-uniforms program) uniforms
                (nl-webgl--program-values program) (nl-webgl--initial-values uniforms)
                (nl-webgl--program-nvaryings program) nv
                (nl-webgl--program-vertex program) (car functions)
                (nl-webgl--program-fragment program) (cdr functions)
                (nl-webgl--program-shape program) nil
                (nl-webgl--program-linked program) t
                (nl-webgl--program-ir program) linked
                (nl-webgl--program-log program) ""
                (nl-webgl--program-prepare program)
                (lambda (values)
                  (dotimes (i (length floats))
                    (aset floats i (float (aref values i))))))
          (when shape
            (setf (nl-webgl--program-shape program)
                  (nl-webgl--resolve-shape program shape)))))
    (nl-glsl-error
     (setf (nl-webgl--program-linked program) nil
           (nl-webgl--program-ir program) nil
           (nl-webgl--program-log program) (format "%s" (cadr err))))))

(provide 'nl-webgl-glsl)
;;; nl-webgl-glsl.el ends here
