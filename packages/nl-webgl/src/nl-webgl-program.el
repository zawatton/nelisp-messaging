;;; nl-webgl-program.el --- program objects and uniforms -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; This package does not compile GLSL.  A program is a pair of Lisp functions
;; with declared attributes, uniforms and varyings, made by `nl-webgl-program'
;; (by hand, or by a shader compiler).
;;
;; (VERTEX UNIFORMS ATTRIBS OUT ENV)
;;   UNIFORMS: flat vector.  Each uniform occupies components * size slots, in
;;     the order of declaration, without padding; matrices are column-major.
;;     Float uniforms hold floats, int, bool and sampler uniforms integers.
;;     See `nl-webgl-uniform-offset'.
;;   ATTRIBS: flat vector, four floats per attribute column, in the order of
;;     declaration (whatever locations they are bound to); missing
;;     components read 0, 0, 0, 1.
;;   OUT: [x y z w point-size v0 v1 ...] to be filled; (x y z w) is
;;     gl_Position, the rest the varyings as one flat vector.
;; (FRAGMENT UNIFORMS VARYINGS OUT ENV)
;;   VARYINGS: the interpolated v0 v1 ...; OUT: [r g b a] (gl_FragColor).
;;   Return non-nil to keep the fragment, nil to discard it.
;;
;; OUT of either function is reused between calls, ENV too: read what is
;; needed and do not keep them.  ENV is read with `nl-webgl-frag-coord-x' and
;; its relatives, and passed to the texture functions.

;;; Code:

(require 'nl-webgl-core)
(require 'nl-webgl-buffer)

(defconst nl-webgl--max-varyings 128 "Largest number of varying floats.")
(declare-function nl-webgl--link-shaders "nl-webgl-shader" (program))

(defconst nl-webgl--max-uniforms 4096 "Largest number of uniform slots.")

(cl-defstruct (nl-webgl--program (:constructor nl-webgl--program-make) (:copier nil))
  "A program object.
ATTRIBUTES is a vector of [name type columns rows slot location]; UNIFORMS a
vector of [name type size components offset array-p]."
  owner deleted vertex fragment attributes uniforms nvaryings varyings
  values (generation 0) (linked t) bindings validated shape shaders log prepare
  ;; The linked `nl-glsl-program', or nil for a program of Lisp functions.
  ir
  ;; What WebGL 2 adds: the data of a link and the transform feedback names.
  es3 feedback-names)

(defvar nl-webgl--more-shapes nil "Alist of the further uniform types to shapes.")
(defvar nl-webgl--more-float-types nil "The further uniform types holding floats.")
(defvar nl-webgl--more-samplers nil "The further sampler types.")
(defvar nl-webgl--unsigned-types nil "The uniform types holding unsigned integers.")
(declare-function nl-webgl2--transpose "nl-webgl2" (values shape))

(cl-defstruct (nl-webgl--location (:constructor nl-webgl--location-make) (:copier nil))
  "A uniform location."
  program uniform element generation)

(defun nl-webgl--type-shape (type)
  "Return (COLUMNS . ROWS) of the GLSL TYPE constant, or nil."
  (cond ((or (eql type nl-webgl-FLOAT) (eql type nl-webgl-INT) (eql type nl-webgl-BOOL)
             (eql type nl-webgl-SAMPLER_2D) (eql type nl-webgl-SAMPLER_CUBE))
         '(1 . 1))
        ((memql type (list nl-webgl-FLOAT_VEC2 nl-webgl-INT_VEC2 nl-webgl-BOOL_VEC2)) '(1 . 2))
        ((memql type (list nl-webgl-FLOAT_VEC3 nl-webgl-INT_VEC3 nl-webgl-BOOL_VEC3)) '(1 . 3))
        ((memql type (list nl-webgl-FLOAT_VEC4 nl-webgl-INT_VEC4 nl-webgl-BOOL_VEC4)) '(1 . 4))
        ((eql type nl-webgl-FLOAT_MAT2) '(2 . 2))
        ((eql type nl-webgl-FLOAT_MAT3) '(3 . 3))
        ((eql type nl-webgl-FLOAT_MAT4) '(4 . 4))
        (t (cdr (assq type nl-webgl--more-shapes)))))

(defun nl-webgl--float-type-p (type)
  "Non-nil when the uniform TYPE holds floats."
  (or (memql type (list nl-webgl-FLOAT nl-webgl-FLOAT_VEC2 nl-webgl-FLOAT_VEC3
                        nl-webgl-FLOAT_VEC4 nl-webgl-FLOAT_MAT2 nl-webgl-FLOAT_MAT3
                        nl-webgl-FLOAT_MAT4))
      (memql type nl-webgl--more-float-types)))

(defun nl-webgl--bool-type-p (type)
  "Non-nil when the uniform TYPE holds booleans."
  (memql type (list nl-webgl-BOOL nl-webgl-BOOL_VEC2 nl-webgl-BOOL_VEC3 nl-webgl-BOOL_VEC4)))

(defun nl-webgl--build-attributes (list)
  "Return the attribute vector described by LIST of (NAME TYPE)."
  (let ((slot 0) (out nil))
    (dolist (a list)
      (let* ((name (car a))
             (type (cadr a))
             (shape (nl-webgl--type-shape type)))
        (unless (and (stringp name) shape (nl-webgl--float-type-p type))
          (nl-webgl--fail "bad attribute declaration"))
        (push (vector name type (car shape) (cdr shape) slot nil) out)
        (setq slot (+ slot (* 4 (car shape))))
        (when (> slot (* 4 nl-webgl-max-attribs)) (nl-webgl--fail "too many attributes"))))
    (vconcat (nreverse out))))

(defun nl-webgl--build-uniforms (list)
  "Return the uniform vector described by LIST of (NAME TYPE [SIZE])."
  (let ((offset 0) (out nil))
    (dolist (u list)
      (let* ((name (car u))
             (type (cadr u))
             (array (cddr u))
             (size (if array (car array) 1))
             (shape (nl-webgl--type-shape type)))
        (unless (and (stringp name) shape (integerp size) (< 0 size 1025))
          (nl-webgl--fail "bad uniform declaration"))
        (let ((components (* (car shape) (cdr shape))))
          (push (vector name type size components offset (and array t)) out)
          (setq offset (+ offset (* components size)))
          (when (> offset nl-webgl--max-uniforms) (nl-webgl--fail "too many uniforms")))))
    (vconcat (nreverse out))))

(defun nl-webgl--count-varyings (spec)
  "Return the number of floats of the varying declaration SPEC."
  (let ((n (cond ((and (integerp spec) (>= spec 0)) spec)
                 ((listp spec)
                  (let ((sum 0))
                    (dolist (v spec)
                      (let ((shape (nl-webgl--type-shape (cadr v))))
                        (unless shape (nl-webgl--fail "bad varying declaration"))
                        (setq sum (+ sum (* (car shape) (cdr shape))))))
                    sum))
                 (t (nl-webgl--fail "bad varyings")))))
    (when (> n nl-webgl--max-varyings) (nl-webgl--fail "too many varyings"))
    n))

(defun nl-webgl--initial-values (uniforms)
  "Return a fresh zero value vector for the UNIFORMS vector."
  (let* ((total 0)
         (n (length uniforms)))
    (dotimes (i n)
      (let ((u (aref uniforms i)))
        (setq total (+ total (* (aref u 2) (aref u 3))))))
    (let ((values (make-vector total 0)))
      (dotimes (i n)
        (let ((u (aref uniforms i)))
          (when (nl-webgl--float-type-p (aref u 1))
            (let ((at (aref u 4))
                  (end (+ (aref u 4) (* (aref u 2) (aref u 3)))))
              (while (< at end)
                (aset values at 0.0)
                (setq at (1+ at)))))))
      values)))

(defun nl-webgl--assign-locations (program)
  "Give every attribute of PROGRAM its location, honouring the bindings."
  (let ((used (make-vector nl-webgl-max-attribs nil))
        (attributes (nl-webgl--program-attributes program))
        (ok t))
    (dotimes (i (length attributes))
      (let* ((a (aref attributes i))
             (bound (cdr (assoc (aref a 0) (nl-webgl--program-bindings program)))))
        (aset a 5 nil)
        (when bound
          (if (> (+ bound (aref a 2)) nl-webgl-max-attribs) (setq ok nil)
            (aset a 5 bound)
            (dotimes (c (aref a 2)) (aset used (+ bound c) t))))))
    (dotimes (i (length attributes))
      (let ((a (aref attributes i)))
        (unless (aref a 5)
          (let ((at 0) (found nil))
            (while (and (not found) (<= (+ at (aref a 2)) nl-webgl-max-attribs))
              (let ((free t))
                (dotimes (c (aref a 2))
                  (when (aref used (+ at c)) (setq free nil)))
                (if free (setq found at) (setq at (1+ at)))))
            (if (not found) (setq ok nil)
              (aset a 5 found)
              (dotimes (c (aref a 2)) (aset used (+ found c) t)))))))
    ok))

(defun nl-webgl--shape-uniform (program name type)
  "Return the value index of the uniform NAME of PROGRAM, which has TYPE."
  (let ((found nil))
    (dolist (u (append (nl-webgl--program-uniforms program) nil))
      (when (and (equal (aref u 0) name) (= (aref u 1) type) (not (aref u 5)))
        (setq found (aref u 4))))
    (or found (nl-webgl--fail "the shape names no such uniform"))))

(defun nl-webgl--resolve-shape (program shape)
  "Check the fragment SHAPE of PROGRAM and replace its names by indices."
  (let ((nv (nl-webgl--program-nvaryings program)))
    (pcase shape
      (`(uniform ,name)
       (list 'uniform (nl-webgl--shape-uniform program name nl-webgl-FLOAT_VEC4)))
      (`(varying ,(and at (pred natnump)) ,(and n (or 3 4)))
       (unless (<= (+ at n) nv) (nl-webgl--fail "the shape exceeds the varyings"))
       (list 'varying at n))
      (`(texture ,name ,(and at (pred natnump)))
       (unless (<= (+ at 2) nv) (nl-webgl--fail "the shape exceeds the varyings"))
       (list 'texture (nl-webgl--shape-uniform program name nl-webgl-SAMPLER_2D) at))
      (_ (nl-webgl--fail "bad fragment shape")))))

(cl-defun nl-webgl-program (gl &key attributes uniforms (varyings 0) vertex fragment shape)
  "Return a linked program of the Lisp shaders VERTEX and FRAGMENT for GL.
ATTRIBUTES is a list of (NAME TYPE), UNIFORMS a list of (NAME TYPE [SIZE]),
TYPE being FLOAT, FLOAT_VEC2..4, FLOAT_MAT2..4, INT, INT_VEC2..4, BOOL,
BOOL_VEC2..4, SAMPLER_2D or SAMPLER_CUBE.  VARYINGS is the number of varying
floats or a list of (NAME TYPE).  See the commentary of this file for how the
functions are called."
  (nl-webgl--check gl)
  (unless (and (functionp vertex) (functionp fragment))
    (nl-webgl--fail "a program needs a vertex and a fragment function"))
  (let* ((us (nl-webgl--build-uniforms uniforms))
         (program (nl-webgl--program-make
                   :owner gl :vertex vertex :fragment fragment
                   :attributes (nl-webgl--build-attributes attributes)
                   :uniforms us :values (nl-webgl--initial-values us)
                   :nvaryings (nl-webgl--count-varyings varyings) :varyings varyings)))
    (nl-webgl--assign-locations program)
    (when shape
      (setf (nl-webgl--program-shape program) (nl-webgl--resolve-shape program shape)))
    program))

(defun nl-webgl-bind-attrib-location (gl program index name)
  "Bind the attribute NAME of PROGRAM to location INDEX at the next link."
  (nl-webgl--check gl)
  (when (nl-webgl--owned gl program #'nl-webgl--program-p)
    (if (not (and (integerp index) (< -1 index nl-webgl-max-attribs)))
        (nl-webgl--error gl nl-webgl-INVALID_VALUE)
      (unless (stringp name) (nl-webgl--fail "attribute name must be a string"))
      (setf (nl-webgl--program-bindings program)
            (cons (cons name index)
                  (assoc-delete-all name (nl-webgl--program-bindings program))))
      nil)))

(defun nl-webgl-link-program (gl program)
  "Link PROGRAM again: assign locations and reset the uniforms."
  (nl-webgl--check gl)
  (when (nl-webgl--owned gl program #'nl-webgl--program-p)
    (if (or (nl-webgl--program-shaders program) (not (nl-webgl--program-vertex program)))
        (nl-webgl--link-shaders program)
      (setf (nl-webgl--program-linked program) (nl-webgl--assign-locations program))
      (setf (nl-webgl--program-values program)
            (nl-webgl--initial-values (nl-webgl--program-uniforms program)))
      (setf (nl-webgl--program-generation program)
            (1+ (nl-webgl--program-generation program))))
    nil))

(defun nl-webgl-validate-program (gl program)
  "Mark PROGRAM validated."
  (nl-webgl--check gl)
  (when (nl-webgl--owned gl program #'nl-webgl--program-p)
    (setf (nl-webgl--program-validated program) t)
    nil))

(defun nl-webgl-use-program (gl program)
  "Make PROGRAM, or nil, the current program."
  (nl-webgl--check gl)
  (cond ((null program) (setf (nl-webgl--context-program gl) nil) nil)
        ((not (nl-webgl--owned gl program #'nl-webgl--program-p)) nil)
        ((not (nl-webgl--program-linked program))
         (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
        (t (setf (nl-webgl--context-program gl) program) nil)))

(defun nl-webgl-delete-program (gl program)
  "Delete PROGRAM.  It stays usable while it is current."
  (nl-webgl--check gl)
  (when (and program (nl-webgl--program-p program) (eq (nl-webgl--program-owner program) gl))
    (setf (nl-webgl--program-deleted program) t)
    nil))

(defun nl-webgl-is-program (gl program)
  "Non-nil when PROGRAM is a program of GL that is not deleted."
  (nl-webgl--check gl)
  (and (nl-webgl--program-p program) (eq (nl-webgl--program-owner program) gl)
       (not (nl-webgl--program-deleted program))))

(defun nl-webgl-get-program-parameter (gl program pname)
  "Return the property PNAME of PROGRAM."
  (nl-webgl--check gl)
  (when (nl-webgl--owned gl program #'nl-webgl--program-p)
    (cond ((eql pname nl-webgl-LINK_STATUS) (nl-webgl--program-linked program))
          ((eql pname nl-webgl-DELETE_STATUS) (nl-webgl--program-deleted program))
          ((eql pname nl-webgl-VALIDATE_STATUS) (nl-webgl--program-validated program))
          ((eql pname nl-webgl-ATTACHED_SHADERS)
           (if (nl-webgl--program-shaders program)
               (length (nl-webgl--program-shaders program))
             (if (nl-webgl--program-vertex program) 2 0)))
          ((eql pname nl-webgl-ACTIVE_ATTRIBUTES) (length (nl-webgl--program-attributes program)))
          ((eql pname nl-webgl-ACTIVE_UNIFORMS) (length (nl-webgl--program-uniforms program)))
          (t (nl-webgl--error gl nl-webgl-INVALID_ENUM)))))

(defun nl-webgl-get-attrib-location (gl program name)
  "Return the location of the attribute NAME of PROGRAM, or -1."
  (nl-webgl--check gl)
  (let ((result -1))
    (when (nl-webgl--owned gl program #'nl-webgl--program-p)
      (let ((attributes (nl-webgl--program-attributes program)))
        (dotimes (i (length attributes))
          (when (equal (aref (aref attributes i) 0) name)
            (setq result (or (aref (aref attributes i) 5) -1))))))
    result))

(defun nl-webgl-get-active-attrib (gl program index)
  "Return (:name NAME :type TYPE :size 1) of attribute number INDEX."
  (nl-webgl--check gl)
  (when (nl-webgl--owned gl program #'nl-webgl--program-p)
    (let ((attributes (nl-webgl--program-attributes program)))
      (if (and (integerp index) (< -1 index (length attributes)))
          (let ((a (aref attributes index)))
            (list :name (aref a 0) :type (aref a 1) :size 1))
        (nl-webgl--error gl nl-webgl-INVALID_VALUE)))))

(defun nl-webgl-get-active-uniform (gl program index)
  "Return (:name NAME :type TYPE :size SIZE) of uniform number INDEX."
  (nl-webgl--check gl)
  (when (nl-webgl--owned gl program #'nl-webgl--program-p)
    (let ((uniforms (nl-webgl--program-uniforms program)))
      (if (and (integerp index) (< -1 index (length uniforms)))
          (let ((u (aref uniforms index)))
            (list :name (if (aref u 5) (concat (aref u 0) "[0]") (aref u 0))
                  :type (aref u 1) :size (aref u 2)))
        (nl-webgl--error gl nl-webgl-INVALID_VALUE)))))

(defun nl-webgl--find-uniform (program name)
  "Return (UNIFORM . ELEMENT) of NAME in PROGRAM, or nil."
  (let ((element 0)
        (base name)
        (indexed nil))
    (when (string-match "\\`\\(.+\\)\\[\\([0-9]+\\)\\]\\'" name)
      (setq base (match-string 1 name)
            element (string-to-number (match-string 2 name))
            indexed t))
    (let ((uniforms (nl-webgl--program-uniforms program))
          (found nil))
      (dotimes (i (length uniforms))
        (let ((u (aref uniforms i)))
          (when (and (equal (aref u 0) base) (< element (aref u 2))
                     (or (aref u 5) (not indexed)))
            (setq found (cons u element)))))
      found)))

(defun nl-webgl-uniform-offset (program name)
  "Return the slot of uniform NAME in the uniform vector of PROGRAM, or nil."
  (let ((found (and (stringp name) (nl-webgl--find-uniform program name))))
    (and found (+ (aref (car found) 4) (* (cdr found) (aref (car found) 3))))))

(defun nl-webgl-get-uniform-location (gl program name)
  "Return the location of the uniform NAME of PROGRAM, or nil."
  (nl-webgl--check gl)
  (when (nl-webgl--owned gl program #'nl-webgl--program-p)
    (unless (stringp name) (nl-webgl--fail "uniform name must be a string"))
    (let ((found (nl-webgl--find-uniform program name)))
      ;; The members of uniform blocks have no location.
      (and found (not (> (length (car found)) 6))
           (nl-webgl--location-make :program program :uniform (car found) :element (cdr found)
                                    :generation (nl-webgl--program-generation program))))))

(defun nl-webgl-get-uniform (gl program location)
  "Return the value at LOCATION of PROGRAM: a number, boolean or vector."
  (nl-webgl--check gl)
  (when (nl-webgl--owned gl program #'nl-webgl--program-p)
    (unless (nl-webgl--location-p location) (nl-webgl--fail "not a uniform location"))
    (if (not (and (eq (nl-webgl--location-program location) program)
                  (= (nl-webgl--location-generation location)
                     (nl-webgl--program-generation program))))
        (nl-webgl--error gl nl-webgl-INVALID_OPERATION)
      (let* ((u (nl-webgl--location-uniform location))
             (n (aref u 3))
             (at (+ (aref u 4) (* n (nl-webgl--location-element location))))
             (values (nl-webgl--program-values program))
             (bool (nl-webgl--bool-type-p (aref u 1)))
             (out (make-vector n nil)))
        (dotimes (i n)
          (let ((v (aref values (+ at i))))
            (aset out i (if bool (/= v 0) v))))
        (if (= n 1) (aref out 0) out)))))

(defun nl-webgl--set-uniform (gl location values kind components matrix)
  "Store VALUES at LOCATION of the current program of GL.
KIND is `float', `int' or `uint', COMPONENTS the size of one element, MATRIX
non-nil for the matrix calls: the shape (COLUMNS . ROWS)."
  (nl-webgl--check gl)
  (when location
    (unless (nl-webgl--location-p location) (nl-webgl--fail "not a uniform location"))
    (let* ((program (nl-webgl--location-program location))
           (u (nl-webgl--location-uniform location))
           (type (aref u 1))
           (count (length values)))
      (cond
       ((not (and (eq program (nl-webgl--context-program gl))
                  (= (nl-webgl--location-generation location)
                     (nl-webgl--program-generation program))))
        (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
       ((or (/= (aref u 3) components)
            (not (eq (and matrix t) (and (> (car (nl-webgl--type-shape type)) 1) t)))
            (and matrix (not (equal matrix (nl-webgl--type-shape type))))
            (and nl-webgl--unsigned-types (not (nl-webgl--bool-type-p type))
                 (not (eq (eq kind 'uint)
                          (and (memql type nl-webgl--unsigned-types) t))))
            (not (cond ((nl-webgl--bool-type-p type) t)
                       ((eq kind 'float) (nl-webgl--float-type-p type))
                       (t (not (nl-webgl--float-type-p type))))))
        (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
       ((or (< count components) (/= (% count components) 0))
        (nl-webgl--error gl nl-webgl-INVALID_VALUE))
       ((and (not (aref u 5)) (> count components))
        (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
       (t
        (let ((store (nl-webgl--program-values program))
              (at (+ (aref u 4) (* components (nl-webgl--location-element location))))
              (n (min count (* components (- (aref u 2) (nl-webgl--location-element location))))))
          (if (and (or (memql type (list nl-webgl-SAMPLER_2D nl-webgl-SAMPLER_CUBE))
                       (memql type nl-webgl--more-samplers))
                   (let ((bad nil))
                     (dotimes (i n)
                       (unless (< -1 (nl-webgl--int (aref values i)) nl-webgl-max-units)
                         (setq bad t)))
                     bad))
              (nl-webgl--error gl nl-webgl-INVALID_VALUE)
            (dotimes (i n)
              (let ((v (aref values i)))
                (aset store (+ at i)
                      (cond ((nl-webgl--bool-type-p type) (if (= (nl-webgl--num v) 0.0) 0 1))
                            ((eq kind 'float) (nl-webgl--num v))
                            (t (nl-webgl--int v)))))))
          nil))))))

(defun nl-webgl-uniform1f (gl location x)
  "Set a float uniform to X."
  (nl-webgl--set-uniform gl location (vector x) 'float 1 nil))
(defun nl-webgl-uniform2f (gl location x y)
  "Set a vec2 uniform to X Y."
  (nl-webgl--set-uniform gl location (vector x y) 'float 2 nil))
(defun nl-webgl-uniform3f (gl location x y z)
  "Set a vec3 uniform to X Y Z."
  (nl-webgl--set-uniform gl location (vector x y z) 'float 3 nil))
(defun nl-webgl-uniform4f (gl location x y z w)
  "Set a vec4 uniform to X Y Z W."
  (nl-webgl--set-uniform gl location (vector x y z w) 'float 4 nil))
(defun nl-webgl-uniform1i (gl location x)
  "Set an int, bool or sampler uniform to X."
  (nl-webgl--set-uniform gl location (vector x) 'int 1 nil))
(defun nl-webgl-uniform2i (gl location x y)
  "Set an ivec2 uniform to X Y."
  (nl-webgl--set-uniform gl location (vector x y) 'int 2 nil))
(defun nl-webgl-uniform3i (gl location x y z)
  "Set an ivec3 uniform to X Y Z."
  (nl-webgl--set-uniform gl location (vector x y z) 'int 3 nil))
(defun nl-webgl-uniform4i (gl location x y z w)
  "Set an ivec4 uniform to X Y Z W."
  (nl-webgl--set-uniform gl location (vector x y z w) 'int 4 nil))

(defun nl-webgl-uniform1fv (gl location values)
  "Set a float uniform or array from VALUES."
  (nl-webgl--set-uniform gl location (nl-webgl--vector values 0) 'float 1 nil))
(defun nl-webgl-uniform2fv (gl location values)
  "Set a vec2 uniform or array from VALUES."
  (nl-webgl--set-uniform gl location (nl-webgl--vector values 0) 'float 2 nil))
(defun nl-webgl-uniform3fv (gl location values)
  "Set a vec3 uniform or array from VALUES."
  (nl-webgl--set-uniform gl location (nl-webgl--vector values 0) 'float 3 nil))
(defun nl-webgl-uniform4fv (gl location values)
  "Set a vec4 uniform or array from VALUES."
  (nl-webgl--set-uniform gl location (nl-webgl--vector values 0) 'float 4 nil))
(defun nl-webgl-uniform1iv (gl location values)
  "Set an int uniform or array from VALUES."
  (nl-webgl--set-uniform gl location (nl-webgl--vector values 0) 'int 1 nil))
(defun nl-webgl-uniform2iv (gl location values)
  "Set an ivec2 uniform or array from VALUES."
  (nl-webgl--set-uniform gl location (nl-webgl--vector values 0) 'int 2 nil))
(defun nl-webgl-uniform3iv (gl location values)
  "Set an ivec3 uniform or array from VALUES."
  (nl-webgl--set-uniform gl location (nl-webgl--vector values 0) 'int 3 nil))
(defun nl-webgl-uniform4iv (gl location values)
  "Set an ivec4 uniform or array from VALUES."
  (nl-webgl--set-uniform gl location (nl-webgl--vector values 0) 'int 4 nil))

(defun nl-webgl--matrix (gl location transpose values components &optional shape)
  "Set matrix uniforms of COMPONENTS slots and of SHAPE, square when nil.
TRANSPOSE must be nil but in WebGL 2."
  (nl-webgl--check gl)
  (unless shape
    (setq shape (cond ((= components 4) '(2 . 2)) ((= components 9) '(3 . 3)) (t '(4 . 4)))))
  (if (and transpose location (not (nl-webgl--context-es3 gl)))
      (nl-webgl--error gl nl-webgl-INVALID_VALUE)
    (setq values (nl-webgl--vector values 0))
    (when (and transpose (not (eql transpose 0)) (nl-webgl--context-es3 gl))
      (setq values (nl-webgl2--transpose values shape)))
    (nl-webgl--set-uniform gl location values 'float components shape)))

(defun nl-webgl-uniform-matrix2fv (gl location transpose values)
  "Set mat2 uniforms from column-major VALUES; TRANSPOSE must be nil."
  (nl-webgl--matrix gl location transpose values 4))
(defun nl-webgl-uniform-matrix3fv (gl location transpose values)
  "Set mat3 uniforms from column-major VALUES; TRANSPOSE must be nil."
  (nl-webgl--matrix gl location transpose values 9))
(defun nl-webgl-uniform-matrix4fv (gl location transpose values)
  "Set mat4 uniforms from column-major VALUES; TRANSPOSE must be nil."
  (nl-webgl--matrix gl location transpose values 16))

(provide 'nl-webgl-program)
;;; nl-webgl-program.el ends here
