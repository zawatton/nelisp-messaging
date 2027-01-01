;;; nl-canvas-3d.el --- 3D scenes drawn directly from Lisp -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; A small layer over the engine functions of nl-webgl: meshes are placed in a
;; scene, lit by one light and seen by one camera.  Vertex data goes to GL
;; buffers once; a frame only sets uniforms and draws.  The lighting is done
;; per vertex, so the fragment shader is the colour varying and the CPU uses a
;; span loop.  The GPU draws when nl-webgl-gpu has been loaded by the caller.
;;
;; The camera looks at :target from :eye; Y is up unless :up says otherwise.
;; Matrices are column-major vectors of 16 floats, as in OpenGL.  Triangles
;; wound counterclockwise, seen from outside, have outward normals.

;;; Code:

(require 'cl-lib)
(require 'nl-canvas)
(require 'nl-canvas-window)
(require 'nl-webgl)
(require 'nl-webgl-canvas)
;; Optional: computes the vertices of a mesh at once (NeLisp, x86-64, AVX2).
(require 'nl-ndarray-packed nil t)

(defvar nl-ndarray-packed-force-lisp)
(declare-function nl-ndarray-packed-available-p "nl-ndarray-packed")
(declare-function nl-ndarray-packed-compile "nl-ndarray-packed")
(declare-function nl-ndarray-packed-make "nl-ndarray-packed")
(declare-function nl-ndarray-packed-from-vector "nl-ndarray-packed")
(declare-function nl-ndarray-packed-copy-to-vector "nl-ndarray-packed")
(declare-function nl-ndarray-packed-mul "nl-ndarray-packed")
(declare-function nl-ndarray-packed-div "nl-ndarray-packed")
(declare-function nl-ndarray-packed-free "nl-ndarray-packed")
(declare-function nl-webgl--view "nl-webgl-buffer")

(declare-function nl-webgl-gpu-attach "nl-webgl-gpu")
(declare-function nl-webgl-gpu-end-frame "nl-webgl-gpu")

;; NeLisp does not always have `float-pi'.
(defconst nl-canvas-3d--pi (* 4 (atan 1.0)))

(define-error 'nl-canvas-3d-error "nl-canvas-3d")

(defun nl-canvas-3d--error (format &rest args)
  (signal 'nl-canvas-3d-error (list (apply #'format format args))))

(defun nl-canvas-3d--options (options allowed)
  "Check that OPTIONS is a plist with keys of ALLOWED only, and return it."
  (let ((o options))
    (while o
      (unless (memq (car o) allowed)
        (nl-canvas-3d--error "unknown option %s" (car o)))
      (unless (cdr o)
        (nl-canvas-3d--error "option %s has no value" (car o)))
      (setq o (cddr o))))
  options)

(defun nl-canvas-3d--bad (option value)
  (nl-canvas-3d--error "bad value for %s: %S" option value))

(defun nl-canvas-3d--number (option value)
  (unless (numberp value) (nl-canvas-3d--bad option value))
  (float value))

(defun nl-canvas-3d--vec (option value)
  "VALUE, a list or vector of three numbers, as a vector of floats."
  (unless (and (or (consp value) (vectorp value)) (= (length value) 3)
               (numberp (elt value 0)) (numberp (elt value 1)) (numberp (elt value 2)))
    (nl-canvas-3d--bad option value))
  (vector (float (elt value 0)) (float (elt value 1)) (float (elt value 2))))

(defun nl-canvas-3d--color (option value)
  "The CSS colour VALUE as a vector of three floats."
  (let ((c (condition-case nil (nl-canvas-parse-color value)
             (error (nl-canvas-3d--bad option value)))))
    (vector (/ (logand (ash c -24) 255) 255.0)
            (/ (logand (ash c -16) 255) 255.0)
            (/ (logand (ash c -8) 255) 255.0))))

;;;; Vectors and matrices

(defun nl-canvas-3d--sub (a b)
  (vector (- (aref a 0) (aref b 0)) (- (aref a 1) (aref b 1)) (- (aref a 2) (aref b 2))))

(defun nl-canvas-3d--cross (a b)
  (vector (- (* (aref a 1) (aref b 2)) (* (aref a 2) (aref b 1)))
          (- (* (aref a 2) (aref b 0)) (* (aref a 0) (aref b 2)))
          (- (* (aref a 0) (aref b 1)) (* (aref a 1) (aref b 0)))))

(defun nl-canvas-3d--dot (a b)
  (+ (* (aref a 0) (aref b 0)) (* (aref a 1) (aref b 1)) (* (aref a 2) (aref b 2))))

(defun nl-canvas-3d--normalize (a)
  "A scaled to length 1, or A itself when it has none."
  (let ((n (sqrt (nl-canvas-3d--dot a a))))
    (if (< n 1e-12) a
      (vector (/ (aref a 0) n) (/ (aref a 1) n) (/ (aref a 2) n)))))

(defun nl-canvas-3d--mat (&rest rows)
  "A column-major matrix from 16 numbers ROWS written row by row."
  (let ((v (vconcat rows))
        (m (make-vector 16 0.0)))
    (dotimes (r 4)
      (dotimes (c 4)
        (aset m (+ (* c 4) r) (float (aref v (+ (* r 4) c))))))
    m))

(defun nl-canvas-3d--mul (a b)
  "The product A B of two column-major matrices."
  (let ((m (make-vector 16 0.0)))
    (dotimes (c 4)
      (dotimes (r 4)
        (let ((s 0.0))
          (dotimes (k 4)
            (setq s (+ s (* (aref a (+ (* k 4) r)) (aref b (+ (* c 4) k))))))
          (aset m (+ (* c 4) r) s))))
    m))

(defun nl-canvas-3d--perspective (fov aspect near far)
  "The projection of a vertical FOV in degrees."
  (let ((f (/ 1.0 (tan (/ (* fov nl-canvas-3d--pi) 360.0))))
        (d (- near far)))
    (nl-canvas-3d--mat (/ f aspect) 0 0 0
                       0 f 0 0
                       0 0 (/ (+ far near) d) (/ (* 2.0 far near) d)
                       0 0 -1 0)))

(defun nl-canvas-3d--look-at (eye target up)
  "The view matrix of a camera at EYE looking at TARGET, UP upwards."
  (let* ((f (nl-canvas-3d--normalize (nl-canvas-3d--sub target eye)))
         (s (nl-canvas-3d--cross f up)))
    ;; UP along the view: any other axis will do.
    (when (< (nl-canvas-3d--dot s s) 1e-12)
      (setq s (nl-canvas-3d--cross f (if (< (abs (aref f 0)) 0.9) [1.0 0.0 0.0] [0.0 1.0 0.0]))))
    (setq s (nl-canvas-3d--normalize s))
    (let ((u (nl-canvas-3d--cross s f)))
      (nl-canvas-3d--mat
       (aref s 0) (aref s 1) (aref s 2) (- (nl-canvas-3d--dot s eye))
       (aref u 0) (aref u 1) (aref u 2) (- (nl-canvas-3d--dot u eye))
       (- (aref f 0)) (- (aref f 1)) (- (aref f 2)) (nl-canvas-3d--dot f eye)
       0 0 0 1))))

(defun nl-canvas-3d--rotation (degrees)
  "Rotate about X, then Y, then Z by DEGREES, a vector."
  (let* ((a (/ (* (aref degrees 0) nl-canvas-3d--pi) 180.0))
         (b (/ (* (aref degrees 1) nl-canvas-3d--pi) 180.0))
         (c (/ (* (aref degrees 2) nl-canvas-3d--pi) 180.0))
         (rx (nl-canvas-3d--mat 1 0 0 0  0 (cos a) (- (sin a)) 0
                                0 (sin a) (cos a) 0  0 0 0 1))
         (ry (nl-canvas-3d--mat (cos b) 0 (sin b) 0  0 1 0 0
                                (- (sin b)) 0 (cos b) 0  0 0 0 1))
         (rz (nl-canvas-3d--mat (cos c) (- (sin c)) 0 0  (sin c) (cos c) 0 0
                                0 0 1 0  0 0 0 1)))
    (nl-canvas-3d--mul rz (nl-canvas-3d--mul ry rx))))

(defun nl-canvas-3d--model (position rotation scale)
  "Return (MODEL . NORMAL) of an object: scale, rotate, then move."
  (let* ((r (nl-canvas-3d--rotation rotation))
         (sx (aref scale 0)) (sy (aref scale 1)) (sz (aref scale 2))
         (m (nl-canvas-3d--mul r (nl-canvas-3d--mat sx 0 0 0  0 sy 0 0  0 0 sz 0  0 0 0 1)))
         ;; The inverse transpose of rotation times scale.
         (n (nl-canvas-3d--mul r (nl-canvas-3d--mat (/ 1.0 sx) 0 0 0  0 (/ 1.0 sy) 0 0
                                                    0 0 (/ 1.0 sz) 0  0 0 0 1))))
    (aset m 12 (aref position 0))
    (aset m 13 (aref position 1))
    (aset m 14 (aref position 2))
    (cons m n)))

;;;; Meshes

(cl-defstruct (nl-canvas-3d-mesh-data (:constructor nl-canvas-3d--mesh-make)
                                      (:copier nil))
  data                  ; vector of X Y Z R G B NX NY NZ per corner
  count                 ; corners
  lines                 ; non-nil: pairs of corners are segments
  two-sided)            ; non-nil: lit from the side which is seen

(defun nl-canvas-3d--points (option value)
  (unless (or (consp value) (vectorp value) (null value))
    (nl-canvas-3d--bad option value))
  (vconcat (mapcar (lambda (p) (nl-canvas-3d--vec option p)) value)))

(defun nl-canvas-3d--colors (options count default)
  "One colour vector per vertex of COUNT from OPTIONS :color and :colors."
  (let ((colors (plist-get options :colors)))
    (if colors
        (progn
          (unless (= (length colors) count)
            (nl-canvas-3d--error ":colors needs %d colours, got %d" count (length colors)))
          (vconcat (mapcar (lambda (c) (nl-canvas-3d--color :colors c)) colors)))
      (make-vector count (nl-canvas-3d--color
                          :color (or (plist-get options :color) default))))))

(defun nl-canvas-3d--vertex-normals (points faces)
  "The area weighted average of the normals of FACES at each of POINTS."
  (let ((normals (make-vector (length points) nil)))
    (dotimes (i (length points)) (aset normals i (vector 0.0 0.0 0.0)))
    (dolist (f faces)
      (let ((n (nl-canvas-3d--face-normal points f)))
        (dolist (i f)
          (let ((sum (aref normals i)))
            (dotimes (k 3) (aset sum k (+ (aref sum k) (aref n k))))))))
    (dotimes (i (length points))
      (aset normals i (nl-canvas-3d--normalize (aref normals i))))
    normals))

(defun nl-canvas-3d--face-normal (points face)
  "The normal of FACE, of length twice its area."
  (let ((a (aref points (nth 0 face))))
    (nl-canvas-3d--cross (nl-canvas-3d--sub (aref points (nth 1 face)) a)
                         (nl-canvas-3d--sub (aref points (nth 2 face)) a))))

(defun nl-canvas-3d--corners (points colors normals indices)
  "The buffer data of the corners INDICES; NORMALS is a function of an index."
  (let ((data (make-vector (* 9 (length indices)) 0.0))
        (at 0)
        (corner 0))
    (dolist (i indices data)
      (let ((p (aref points i))
            (c (aref colors i))
            (n (funcall normals i corner)))
        (dotimes (k 3)
          (aset data (+ at k) (aref p k))
          (aset data (+ at 3 k) (aref c k))
          (aset data (+ at 6 k) (aref n k))))
      (setq at (+ at 9) corner (1+ corner)))))

(defun nl-canvas-3d-mesh (vertices triangles &rest options)
  "A mesh of VERTICES, lists or vectors (X Y Z), and TRIANGLES of indices.
OPTIONS are :color, :colors one per vertex, :normals one per vertex, :smooth
to average the face normals at each vertex (else each face is flat) and
:two-sided (default t) to light the side which is seen."
  (nl-canvas-3d--options options '(:color :colors :normals :smooth :two-sided))
  (let* ((points (nl-canvas-3d--points 'vertices vertices))
         (n (length points))
         (faces (mapcar (lambda (f)
                          (let ((f (append f nil)))
                            (unless (and (= (length f) 3)
                                         (cl-every (lambda (i) (and (integerp i) (< -1 i n))) f))
                              (nl-canvas-3d--bad 'triangles f))
                            f))
                        (append triangles nil)))
         (indices (apply #'append faces))
         (colors (nl-canvas-3d--colors options n "#7799dd"))
         (given (plist-get options :normals))
         (per-vertex
          (cond (given
                 (unless (= (length given) n)
                   (nl-canvas-3d--error ":normals needs %d vectors, got %d" n (length given)))
                 (vconcat (mapcar #'nl-canvas-3d--normalize
                                  (append (nl-canvas-3d--points :normals given) nil))))
                ((plist-get options :smooth)
                 (nl-canvas-3d--vertex-normals points faces))))
         (flat (and (not per-vertex)
                    (vconcat (mapcar (lambda (f) (nl-canvas-3d--normalize
                                                  (nl-canvas-3d--face-normal points f)))
                                     faces)))))
    (nl-canvas-3d--mesh-make
     :data (nl-canvas-3d--corners
            points colors
            (if per-vertex
                (lambda (i _) (aref per-vertex i))
              (lambda (_ corner) (aref flat (/ corner 3))))
            indices)
     :count (length indices)
     :two-sided (if (plist-member options :two-sided) (plist-get options :two-sided) t))))

(defun nl-canvas-3d-lines (points &rest options)
  "Line segments from POINTS, two by two, or joined in order with :strip.
OPTIONS are :color, :colors one per point and :strip."
  (nl-canvas-3d--options options '(:color :colors :strip))
  (let* ((points (nl-canvas-3d--points 'points points))
         (n (length points))
         (strip (plist-get options :strip))
         indices)
    (when (and (not strip) (= 1 (% n 2)))
      (nl-canvas-3d--error "points: an odd number without :strip"))
    (if strip
        (dotimes (i (max 0 (1- n))) (push i indices) (push (1+ i) indices))
      (dotimes (i n) (push i indices)))
    (setq indices (nreverse indices))
    (nl-canvas-3d--mesh-make
     :data (nl-canvas-3d--corners points (nl-canvas-3d--colors options n "#333333")
                                  (lambda (_ _) [0.0 0.0 0.0]) indices)
     :count (length indices)
     :lines t)))

(defun nl-canvas-3d--shape (points triangles normals two-sided options)
  "A mesh of a ready shape: NORMALS and TWO-SIDED unless OPTIONS say else."
  (nl-canvas-3d--options options '(:color :colors :normals :smooth :two-sided))
  (apply #'nl-canvas-3d-mesh points triangles
         (append options
                 (and normals (not (plist-member options :normals))
                      (not (plist-member options :smooth))
                      (list :normals normals))
                 (and (not (plist-member options :two-sided))
                      (list :two-sided two-sided)))))

(defun nl-canvas-3d--size (name value)
  (unless (and (numberp value) (> value 0)) (nl-canvas-3d--bad name value))
  (float value))

(defun nl-canvas-3d--count (name args default least)
  "Take an optional integer NAME off the front of ARGS: (VALUE . REST)."
  (if (or (null args) (keywordp (car args)))
      (cons default args)
    (unless (and (integerp (car args)) (>= (car args) least))
      (nl-canvas-3d--bad name (car args)))
    (cons (car args) (cdr args))))

(defun nl-canvas-3d-box (width height depth &rest options)
  "A box of WIDTH, HEIGHT and DEPTH about the origin, with mesh OPTIONS."
  (let ((x (/ (nl-canvas-3d--size 'width width) 2))
        (y (/ (nl-canvas-3d--size 'height height) 2))
        (z (/ (nl-canvas-3d--size 'depth depth) 2))
        points normals faces)
    ;; Normal, and two edges with normal = first x second.
    (dolist (side '(((1 0 0) (0 0 -1) (0 1 0)) ((-1 0 0) (0 0 1) (0 1 0))
                    ((0 1 0) (1 0 0) (0 0 -1)) ((0 -1 0) (1 0 0) (0 0 1))
                    ((0 0 1) (1 0 0) (0 1 0)) ((0 0 -1) (-1 0 0) (0 1 0))))
      (let ((n (nth 0 side)) (u (nth 1 side)) (v (nth 2 side))
            (base (length points)))
        (dolist (c '((-1 -1) (1 -1) (1 1) (-1 1)))
          (let ((p (cl-mapcar (lambda (a b d s) (* s (+ a (* (car c) b) (* (cadr c) d))))
                              n u v (list x y z))))
            (setq points (append points (list p))
                  normals (append normals (list n)))))
        (push (list base (+ base 1) (+ base 2)) faces)
        (push (list base (+ base 2) (+ base 3)) faces)))
    (nl-canvas-3d--shape points (nreverse faces) normals nil options)))

(defun nl-canvas-3d--grid (nx ny)
  "Triangles of a grid of NX by NY cells whose vertices run along X first."
  (let (faces)
    (dotimes (j ny)
      (dotimes (i nx)
        (let* ((a (+ i (* j (1+ nx))))
               (c (+ a (1+ nx))))
          (push (list a (1+ a) (1+ c)) faces)
          (push (list a (1+ c) c) faces))))
    (nreverse faces)))

(defun nl-canvas-3d-sphere (radius &rest args)
  "A sphere of RADIUS about the origin, its poles on the Y axis.
ARGS is an optional number of SEGMENTS around, then mesh options."
  (let* ((r (nl-canvas-3d--size 'radius radius))
         (a (nl-canvas-3d--count 'segments args 24 3))
         (n (car a))
         (m (max 2 (/ n 2)))
         points normals)
    (dotimes (j (1+ m))
      (let ((lat (- (/ (* nl-canvas-3d--pi j) m) (/ nl-canvas-3d--pi 2))))
        (dotimes (i (1+ n))
          (let* ((lon (/ (* -2 nl-canvas-3d--pi i) n))
                 (u (list (* (cos lat) (cos lon)) (sin lat) (* (cos lat) (sin lon)))))
            (push u normals)
            (push (mapcar (lambda (c) (* r c)) u) points)))))
    (nl-canvas-3d--shape (nreverse points) (nl-canvas-3d--grid n m) (nreverse normals)
                         nil (cdr a))))

(defun nl-canvas-3d-cylinder (radius height &rest args)
  "A closed cylinder of RADIUS and HEIGHT about the origin, along Y.
ARGS is an optional number of SEGMENTS around, then mesh options."
  (let* ((r (nl-canvas-3d--size 'radius radius))
         (h (/ (nl-canvas-3d--size 'height height) 2))
         (a (nl-canvas-3d--count 'segments args 24 3))
         (n (car a))
         points normals faces)
    (cl-flet ((add (p u) (push p points) (push u normals) (1- (length points))))
      ;; The side: two rings.
      (dolist (y (list (- h) h))
        (dotimes (i (1+ n))
          (let* ((t1 (/ (* -2 nl-canvas-3d--pi i) n))
                 (c (cos t1)) (s (sin t1)))
            (add (list (* r c) y (* r s)) (list c 0 s)))))
      (setq faces (nreverse (nl-canvas-3d--grid n 1)))
      ;; The caps.
      (dolist (y (list (- h) h))
        (let* ((up (list 0 (if (< y 0) -1 1) 0))
               (centre (add (list 0 y 0) up))
               (first (length points)))
          (dotimes (i (1+ n))
            (let ((t1 (/ (* -2 nl-canvas-3d--pi i) n)))
              (add (list (* r (cos t1)) y (* r (sin t1))) up)))
          (dotimes (i n)
            (push (if (< y 0)
                      (list centre (+ first i 1) (+ first i))
                    (list centre (+ first i) (+ first i 1)))
                  faces)))))
    (nl-canvas-3d--shape (nreverse points) (nreverse faces) (nreverse normals) nil (cdr a))))

(defun nl-canvas-3d-plane (width depth &rest options)
  "A WIDTH by DEPTH rectangle in the XZ plane facing up, with mesh OPTIONS."
  (let ((x (/ (nl-canvas-3d--size 'width width) 2))
        (z (/ (nl-canvas-3d--size 'depth depth) 2)))
    (nl-canvas-3d--shape (list (list (- x) 0 z) (list x 0 z) (list x 0 (- z)) (list (- x) 0 (- z)))
                         '((0 1 2) (0 2 3))
                         (make-list 4 '(0 1 0))
                         t options)))

(defun nl-canvas-3d-surface (function x0 x1 y0 y1 &rest args)
  "The surface z = (FUNCTION x y) over X0..X1 and Y0..Y1.
ARGS is optional numbers of cells NX and NY (32), then mesh options; :colors
has one colour per grid point, X running fastest.  It is smooth unless
:smooth is nil."
  (let* ((x0 (nl-canvas-3d--number 'x0 x0)) (x1 (nl-canvas-3d--number 'x1 x1))
         (y0 (nl-canvas-3d--number 'y0 y0)) (y1 (nl-canvas-3d--number 'y1 y1))
         (a (nl-canvas-3d--count 'nx args 32 1))
         (b (nl-canvas-3d--count 'ny (cdr a) (car a) 1))
         (nx (car a)) (ny (car b))
         (options (cdr b))
         points)
    (dotimes (j (1+ ny))
      (let ((y (+ y0 (/ (* (- y1 y0) j) ny))))
        (dotimes (i (1+ nx))
          (let* ((x (+ x0 (/ (* (- x1 x0) i) nx)))
                 (z (funcall function x y)))
            (push (list x y (nl-canvas-3d--number 'function z)) points)))))
    (nl-canvas-3d--shape (nreverse points) (nl-canvas-3d--grid nx ny) nil t
                         (if (plist-member options :smooth) options
                           (append options '(:smooth t))))))

;;;; Scenes

(cl-defstruct (nl-canvas-3d-scene (:constructor nl-canvas-3d--scene-make)
                                  (:copier nil))
  width height background ambient light
  eye target up fov near far
  objects               ; in the order of adding
  gl canvas
  programs              ; (LIT . LINES), each (PROGRAM . LOCATIONS)
  buffers               ; mesh -> GL buffer
  packed                ; mesh -> packed arrays of the vertex stage
  (dirty t)
  (version 0)           ; pictures drawn
  (reported 0))         ; the version `nl-canvas-3d-draw' returned last

(cl-defstruct (nl-canvas-3d-object (:constructor nl-canvas-3d--object-make)
                                   (:copier nil))
  scene mesh position rotation scale)

(defun nl-canvas-3d--camera (scene keys)
  "Change the camera of SCENE by the plist KEYS, all checked first."
  (nl-canvas-3d--options keys '(:eye :target :up :fov :near :far))
  (let ((eye (if (plist-member keys :eye)
                 (nl-canvas-3d--vec :eye (plist-get keys :eye))
               (nl-canvas-3d-scene-eye scene)))
        (target (if (plist-member keys :target)
                    (nl-canvas-3d--vec :target (plist-get keys :target))
                  (nl-canvas-3d-scene-target scene)))
        (up (if (plist-member keys :up)
                (nl-canvas-3d--vec :up (plist-get keys :up))
              (nl-canvas-3d-scene-up scene)))
        (fov (if (plist-member keys :fov)
                 (nl-canvas-3d--number :fov (plist-get keys :fov))
               (nl-canvas-3d-scene-fov scene)))
        (near (if (plist-member keys :near)
                  (nl-canvas-3d--number :near (plist-get keys :near))
                (nl-canvas-3d-scene-near scene)))
        (far (if (plist-member keys :far)
                 (nl-canvas-3d--number :far (plist-get keys :far))
               (nl-canvas-3d-scene-far scene))))
    (unless (< 0 fov 180) (nl-canvas-3d--bad :fov fov))
    (unless (> near 0) (nl-canvas-3d--bad :near near))
    (unless (> far near) (nl-canvas-3d--bad :far far))
    (when (equal eye target) (nl-canvas-3d--bad :eye eye))
    (when (equal up [0.0 0.0 0.0]) (nl-canvas-3d--bad :up up))
    (setf (nl-canvas-3d-scene-eye scene) eye
          (nl-canvas-3d-scene-target scene) target
          (nl-canvas-3d-scene-up scene) up
          (nl-canvas-3d-scene-fov scene) fov
          (nl-canvas-3d-scene-near scene) near
          (nl-canvas-3d-scene-far scene) far
          (nl-canvas-3d-scene-dirty scene) t)))

(defun nl-canvas-3d-create (width height &rest options)
  "A scene drawn as a WIDTH by HEIGHT picture.
OPTIONS are :background colour (white), :ambient 0..1 (0.3), :light the
direction (X Y Z) towards the light, and :camera a plist of :eye :target
:up :fov (degrees) :near :far."
  (nl-canvas-3d--options options '(:background :ambient :light :camera))
  (unless (and (integerp width) (< 0 width)) (nl-canvas-3d--bad 'width width))
  (unless (and (integerp height) (< 0 height)) (nl-canvas-3d--bad 'height height))
  (let ((ambient (nl-canvas-3d--number :ambient (or (plist-get options :ambient) 0.3)))
        (light (nl-canvas-3d--vec :light (or (plist-get options :light) '(0.4 0.7 0.6))))
        scene)
    (unless (<= 0 ambient 1) (nl-canvas-3d--bad :ambient ambient))
    (when (equal light [0.0 0.0 0.0]) (nl-canvas-3d--bad :light light))
    (setq scene (nl-canvas-3d--scene-make
                 :width width :height height
                 :background (nl-canvas-3d--color
                              :background (or (plist-get options :background) "#ffffff"))
                 :ambient ambient
                 :light (nl-canvas-3d--normalize light)
                 :eye [0.0 0.0 5.0] :target [0.0 0.0 0.0] :up [0.0 1.0 0.0]
                 :fov 45.0 :near 0.1 :far 100.0
                 :buffers (make-hash-table :test 'eq)
                 :packed (make-hash-table :test 'eq)))
    (nl-canvas-3d--camera scene (plist-get options :camera))
    scene))

(defun nl-canvas-3d-set-camera (scene &rest keys)
  "Change the camera of SCENE: KEYS :eye :target :up :fov :near :far."
  (nl-canvas-3d--camera scene keys))

(defun nl-canvas-3d--place (object keys)
  (nl-canvas-3d--options keys '(:position :rotation :scale))
  (let ((position (if (plist-member keys :position)
                      (nl-canvas-3d--vec :position (plist-get keys :position))
                    (nl-canvas-3d-object-position object)))
        (rotation (if (plist-member keys :rotation)
                      (nl-canvas-3d--vec :rotation (plist-get keys :rotation))
                    (nl-canvas-3d-object-rotation object)))
        (scale (if (plist-member keys :scale)
                   (let ((s (plist-get keys :scale)))
                     (nl-canvas-3d--vec :scale (if (numberp s) (list s s s) s)))
                 (nl-canvas-3d-object-scale object))))
    (dotimes (i 3)
      (when (= (aref scale i) 0) (nl-canvas-3d--bad :scale scale)))
    (setf (nl-canvas-3d-object-position object) position
          (nl-canvas-3d-object-rotation object) rotation
          (nl-canvas-3d-object-scale object) scale)))

(defun nl-canvas-3d-add (scene mesh &rest keys)
  "Put MESH into SCENE and return the object.
KEYS are :position (X Y Z), :rotation degrees about X Y Z and :scale, a
number or (X Y Z)."
  (unless (nl-canvas-3d-mesh-data-p mesh) (nl-canvas-3d--bad 'mesh mesh))
  (let ((object (nl-canvas-3d--object-make :scene scene :mesh mesh
                                           :position [0.0 0.0 0.0]
                                           :rotation [0.0 0.0 0.0]
                                           :scale [1.0 1.0 1.0])))
    (nl-canvas-3d--place object keys)
    (setf (nl-canvas-3d-scene-objects scene)
          (append (nl-canvas-3d-scene-objects scene) (list object))
          (nl-canvas-3d-scene-dirty scene) t)
    object))

(defun nl-canvas-3d-move (object &rest keys)
  "Change the place of OBJECT: KEYS as in `nl-canvas-3d-add'."
  (let ((scene (nl-canvas-3d-object-scene object)))
    (unless scene (nl-canvas-3d--error "object: it was removed"))
    (nl-canvas-3d--place object keys)
    (setf (nl-canvas-3d-scene-dirty scene) t)
    object))

(defun nl-canvas-3d-remove (scene object)
  "Take OBJECT out of SCENE."
  (when (memq object (nl-canvas-3d-scene-objects scene))
    (setf (nl-canvas-3d-scene-objects scene)
          (delq object (nl-canvas-3d-scene-objects scene))
          (nl-canvas-3d-object-scene object) nil
          (nl-canvas-3d-scene-dirty scene) t)
    (let* ((mesh (nl-canvas-3d-object-mesh object))
           (buffer (gethash mesh (nl-canvas-3d-scene-buffers scene))))
      (when (and buffer
                 (not (cl-some (lambda (o) (eq (nl-canvas-3d-object-mesh o) mesh))
                               (nl-canvas-3d-scene-objects scene))))
        (nl-webgl-delete-buffer (nl-canvas-3d-scene-gl scene) buffer)
        (remhash mesh (nl-canvas-3d-scene-buffers scene))
        (nl-canvas-3d--packed-drop scene mesh)))))

;;;; Drawing

(defconst nl-canvas-3d--lit-shaders
  (cons "attribute vec3 a_pos; attribute vec3 a_color; attribute vec3 a_normal;
uniform mat4 u_mvp; uniform mat4 u_model; uniform mat4 u_normal;
uniform vec3 u_eye; uniform vec3 u_light; uniform float u_ambient; uniform float u_two;
varying vec3 v_color;
void main() {
  vec3 n = normalize((u_normal * vec4(a_normal, 0.0)).xyz);
  vec3 p = (u_model * vec4(a_pos, 1.0)).xyz;
  if (u_two > 0.5 && dot(n, u_eye - p) < 0.0) n = -n;
  v_color = a_color * (u_ambient + (1.0 - u_ambient) * max(dot(n, u_light), 0.0));
  gl_Position = u_mvp * vec4(a_pos, 1.0);
}"
        "precision mediump float; varying vec3 v_color;
void main() { gl_FragColor = vec4(v_color, 1.0); }"))

(defconst nl-canvas-3d--line-shaders
  (cons "attribute vec3 a_pos; attribute vec3 a_color;
uniform mat4 u_mvp; varying vec3 v_color;
void main() { v_color = a_color; gl_Position = u_mvp * vec4(a_pos, 1.0); }"
        (cdr nl-canvas-3d--lit-shaders)))

(defun nl-canvas-3d--program (gl shaders uniforms)
  "Link SHADERS for GL: (PROGRAM . ALIST-OF-UNIFORMS)."
  (let ((program (nl-webgl-create-program gl)))
    (dolist (part (list (cons nl-webgl-VERTEX_SHADER (car shaders))
                        (cons nl-webgl-FRAGMENT_SHADER (cdr shaders))))
      (let ((shader (nl-webgl-create-shader gl (car part))))
        (nl-webgl-shader-source gl shader (cdr part))
        (nl-webgl-compile-shader gl shader)
        (unless (nl-webgl-get-shader-parameter gl shader nl-webgl-COMPILE_STATUS)
          (nl-canvas-3d--error "shader: %s" (nl-webgl-get-shader-info-log gl shader)))
        (nl-webgl-attach-shader gl program shader)))
    (nl-webgl-bind-attrib-location gl program 0 "a_pos")
    (nl-webgl-bind-attrib-location gl program 1 "a_color")
    (nl-webgl-bind-attrib-location gl program 2 "a_normal")
    (nl-webgl-link-program gl program)
    (unless (nl-webgl-get-program-parameter gl program nl-webgl-LINK_STATUS)
      (nl-canvas-3d--error "program: %s" (nl-webgl-get-program-info-log gl program)))
    (cons program
          (mapcar (lambda (name) (cons name (nl-webgl-get-uniform-location gl program name)))
                  uniforms))))

(defun nl-canvas-3d--context (scene)
  "The GL context of SCENE, made with its programs when there is none."
  (or (nl-canvas-3d-scene-gl scene)
      (let ((gl (nl-webgl-create-context
                 (nl-canvas-3d-scene-width scene) (nl-canvas-3d-scene-height scene)
                 '(:alpha nil :antialias nil))))
        (when (fboundp 'nl-webgl-gpu-attach) (nl-webgl-gpu-attach gl))
        (setf (nl-canvas-3d-scene-programs scene)
              (cons (nl-canvas-3d--program gl nl-canvas-3d--lit-shaders
                                           '("u_mvp" "u_model" "u_normal" "u_eye"
                                             "u_light" "u_ambient" "u_two"))
                    (nl-canvas-3d--program gl nl-canvas-3d--line-shaders '("u_mvp")))
              (nl-canvas-3d-scene-gl scene) gl))))

(defun nl-canvas-3d--buffer (scene gl mesh)
  "Bind the buffer of MESH, filled when it is new."
  (let ((buffer (gethash mesh (nl-canvas-3d-scene-buffers scene))))
    (if buffer
        (nl-webgl-bind-buffer gl nl-webgl-ARRAY_BUFFER buffer)
      (setq buffer (nl-webgl-create-buffer gl))
      (nl-webgl-bind-buffer gl nl-webgl-ARRAY_BUFFER buffer)
      (nl-webgl-buffer-data gl nl-webgl-ARRAY_BUFFER
                            (nl-webgl-float32-array (nl-canvas-3d-mesh-data-data mesh))
                            nl-webgl-STATIC_DRAW)
      (puthash mesh buffer (nl-canvas-3d-scene-buffers scene)))))

;;;;; The packed vertex stage

;; The same arithmetic, in the same order, as the code generated from
;; `nl-canvas-3d--lit-shaders', for all vertices of a mesh at once.  Uniform
;; values are parameters, so that a moving object compiles no new code.

;; Below this number of corners the present path is as fast (measured).
(defconst nl-canvas-3d--packed-threshold 24)

(cl-defstruct (nl-canvas-3d--packed (:constructor nl-canvas-3d--packed-make)
                                    (:copier nil))
  columns               ; X Y Z R G B NX NY NZ
  normals               ; 3 work arrays
  points                ; 3 work arrays
  length dot toward light
  out                   ; X Y Z W R G B
  vectors)              ; OUT as Lisp vectors

(defvar nl-canvas-3d--kernels nil
  "The fused functions: [ROW ROW0 LENGTH DOT TOWARD LIGHT TWO-SIDED-LIGHT].")

(defun nl-canvas-3d--kernels ()
  (or nl-canvas-3d--kernels
      (setq nl-canvas-3d--kernels
            (vector
             ;; A matrix row times (x y z 1).
             (nl-ndarray-packed-compile
              '(x y z a b c d) '(+ (+ (+ (* a x) (* b y)) (* c z)) (* d 1.0)))
             ;; A matrix row times (x y z 0).
             (nl-ndarray-packed-compile
              '(x y z a b c d) '(+ (+ (+ (* a x) (* b y)) (* c z)) (* d 0.0)))
             (nl-ndarray-packed-compile
              '(x y z) '(sqrt (+ (+ (* x x) (* y y)) (* z z))))
             (nl-ndarray-packed-compile
              '(x y z a b c) '(+ (+ (* x a) (* y b)) (* z c)))
             ;; dot(n, eye - p)
             (nl-ndarray-packed-compile
              '(x y z p q r a b c)
              '(+ (+ (* x (- a p)) (* y (- b q))) (* z (- c r))))
             ;; (max dot 0.0) keeps -0.0 and NaN as the shader's clamp does.
             (nl-ndarray-packed-compile
              '(dot ambient rest) '(+ ambient (* rest (max dot 0.0))))
             ;; The factor is -1 where TOWARD < 0, else 1: negating the dot
             ;; product is negating the normal.  A NaN TOWARD (a non-finite
             ;; position or eye, which is not drawn anyway) gives NaN.
             (nl-ndarray-packed-compile
              '(dot toward ambient rest)
              '(+ ambient
                  (* rest
                     (max (* dot (+ 1.0 (* 2.0 (max -1.0 (* (* (min 0.0 toward) 1e300)
                                                          1e300)))))
                          0.0))))))))

(defun nl-canvas-3d--packed-usable-p (count)
  (and (>= count nl-canvas-3d--packed-threshold)
       (featurep 'nl-ndarray-packed)
       (not nl-ndarray-packed-force-lisp)
       (nl-ndarray-packed-available-p)))

(defun nl-canvas-3d--packed-arrays (work)
  (delq nil (append (nl-canvas-3d--packed-columns work)
                    (nl-canvas-3d--packed-normals work)
                    (nl-canvas-3d--packed-points work)
                    (list (nl-canvas-3d--packed-length work)
                          (nl-canvas-3d--packed-dot work)
                          (nl-canvas-3d--packed-toward work)
                          (nl-canvas-3d--packed-light work))
                    (nl-canvas-3d--packed-out work)
                    nil)))

(defun nl-canvas-3d--packed-drop (scene mesh)
  "Free the packed arrays of MESH in SCENE."
  (let ((work (gethash mesh (nl-canvas-3d-scene-packed scene))))
    (when work
      (remhash mesh (nl-canvas-3d-scene-packed scene))
      (mapc #'nl-ndarray-packed-free (nl-canvas-3d--packed-arrays work)))))

(defun nl-canvas-3d--packed-work (scene mesh buffer)
  "The packed arrays of MESH, whose GL buffer is BUFFER, made once."
  (or (gethash mesh (nl-canvas-3d-scene-packed scene))
      ;; The values as the buffer holds them: rounded to 32 bit floats.
      (let* ((data (nl-webgl--view buffer nl-webgl-FLOAT))
             (n (nl-canvas-3d-mesh-data-count mesh))
             (column (make-vector n 0.0))
             (work (nl-canvas-3d--packed-make
                    :columns (make-list 9 nil) :normals (make-list 3 nil)
                    :points (make-list 3 nil) :out (make-list 7 nil)))
             (done nil))
        (unwind-protect
            (let ((new (lambda () (nl-ndarray-packed-make n)))
                  (cell (nl-canvas-3d--packed-columns work)))
              (dotimes (k 9)
                (dotimes (i n) (aset column i (aref data (+ (* i 9) k))))
                (setcar cell (nl-ndarray-packed-from-vector column))
                (setq cell (cdr cell)))
              (dolist (list (list (nl-canvas-3d--packed-normals work)
                                  (nl-canvas-3d--packed-points work)
                                  (nl-canvas-3d--packed-out work)))
                (while list
                  (setcar list (funcall new))
                  (setq list (cdr list))))
              (setf (nl-canvas-3d--packed-length work) (funcall new)
                    (nl-canvas-3d--packed-dot work) (funcall new)
                    (nl-canvas-3d--packed-toward work) (funcall new)
                    (nl-canvas-3d--packed-light work) (funcall new)
                    (nl-canvas-3d--packed-vectors work)
                    (mapcar (lambda (_) (make-vector n 0.0))
                            (nl-canvas-3d--packed-out work)))
              (setq done t))
          (unless done
            (mapc #'nl-ndarray-packed-free (nl-canvas-3d--packed-arrays work))))
        (puthash mesh work (nl-canvas-3d-scene-packed scene)))))

(defun nl-canvas-3d--packed-stage (scene mesh buffer mvp model normal two)
  "Compute the lit vertices of MESH and return the function of a vertex number.
MVP, MODEL and NORMAL are the matrices set as uniforms; TWO is non-nil for
a mesh lit from the side which is seen."
  (let* ((work (nl-canvas-3d--packed-work scene mesh buffer))
         (k (nl-canvas-3d--kernels))
         (columns (nl-canvas-3d--packed-columns work))
         (x (nth 0 columns)) (y (nth 1 columns)) (z (nth 2 columns))
         (nx (nth 6 columns)) (ny (nth 7 columns)) (nz (nth 8 columns))
         (out (nl-canvas-3d--packed-out work))
         (n0 (nth 0 (nl-canvas-3d--packed-normals work)))
         (n1 (nth 1 (nl-canvas-3d--packed-normals work)))
         (n2 (nth 2 (nl-canvas-3d--packed-normals work)))
         (len (nl-canvas-3d--packed-length work))
         (dot (nl-canvas-3d--packed-dot work))
         (light (nl-canvas-3d--packed-light work))
         (eye (nl-canvas-3d-scene-eye scene))
         (lamp (nl-canvas-3d-scene-light scene))
         (ambient (float (nl-canvas-3d-scene-ambient scene)))
         (rest (- 1.0 ambient)))
    (dotimes (r 4)
      (funcall (aref k 0) x y z (aref mvp r) (aref mvp (+ r 4)) (aref mvp (+ r 8))
               (aref mvp (+ r 12)) (nth r out)))
    (dotimes (r 3)
      (funcall (aref k 1) nx ny nz (aref normal r) (aref normal (+ r 4))
               (aref normal (+ r 8)) (aref normal (+ r 12))
               (nth r (nl-canvas-3d--packed-normals work))))
    (funcall (aref k 2) n0 n1 n2 len)
    (nl-ndarray-packed-div n0 len n0)
    (nl-ndarray-packed-div n1 len n1)
    (nl-ndarray-packed-div n2 len n2)
    (funcall (aref k 3) n0 n1 n2 (aref lamp 0) (aref lamp 1) (aref lamp 2) dot)
    (if (not two)
        (funcall (aref k 5) dot ambient rest light)
      (let ((points (nl-canvas-3d--packed-points work))
            (toward (nl-canvas-3d--packed-toward work)))
        (dotimes (r 3)
          (funcall (aref k 0) x y z (aref model r) (aref model (+ r 4))
                   (aref model (+ r 8)) (aref model (+ r 12)) (nth r points)))
        (funcall (aref k 4) n0 n1 n2 (nth 0 points) (nth 1 points) (nth 2 points)
                 (aref eye 0) (aref eye 1) (aref eye 2) toward)
        (funcall (aref k 6) dot toward ambient rest light)))
    (dotimes (c 3)
      (nl-ndarray-packed-mul (nth (+ 3 c) columns) light (nth (+ 4 c) out)))
    (let ((packed out)
          (vectors (nl-canvas-3d--packed-vectors work)))
      (while packed
        (nl-ndarray-packed-copy-to-vector (car packed) (car vectors))
        (setq packed (cdr packed) vectors (cdr vectors))))
    (let* ((v (nl-canvas-3d--packed-vectors work))
           (vx (nth 0 v)) (vy (nth 1 v)) (vz (nth 2 v)) (vw (nth 3 v))
           (vr (nth 4 v)) (vg (nth 5 v)) (vb (nth 6 v)))
      (lambda (i)
        ;; Slot 4, gl_PointSize, stays 0.0 as the shader leaves it.
        (let ((vertex (make-vector 8 0.0)))
          (aset vertex 0 (aref vx i))
          (aset vertex 1 (aref vy i))
          (aset vertex 2 (aref vz i))
          (aset vertex 3 (aref vw i))
          (aset vertex 5 (aref vr i))
          (aset vertex 6 (aref vg i))
          (aset vertex 7 (aref vb i))
          vertex)))))

(defun nl-canvas-3d--draw-object (scene gl view object)
  "Draw OBJECT of SCENE with the matrix VIEW of projection times view."
  (let* ((mesh (nl-canvas-3d-object-mesh object))
         (lines (nl-canvas-3d-mesh-data-lines mesh))
         (program (if lines (cdr (nl-canvas-3d-scene-programs scene))
                    (car (nl-canvas-3d-scene-programs scene))))
         (at (lambda (name) (cdr (assoc name (cdr program)))))
         (model (nl-canvas-3d--model (nl-canvas-3d-object-position object)
                                     (nl-canvas-3d-object-rotation object)
                                     (nl-canvas-3d-object-scale object)))
         (mvp (nl-canvas-3d--mul view (car model))))
    (nl-webgl-use-program gl (car program))
    (nl-webgl-uniform-matrix4fv gl (funcall at "u_mvp") nil mvp)
    (unless lines
      (let ((eye (nl-canvas-3d-scene-eye scene))
            (light (nl-canvas-3d-scene-light scene)))
        (nl-webgl-uniform-matrix4fv gl (funcall at "u_model") nil (car model))
        (nl-webgl-uniform-matrix4fv gl (funcall at "u_normal") nil (cdr model))
        (nl-webgl-uniform3f gl (funcall at "u_eye") (aref eye 0) (aref eye 1) (aref eye 2))
        (nl-webgl-uniform3f gl (funcall at "u_light") (aref light 0) (aref light 1) (aref light 2))
        (nl-webgl-uniform1f gl (funcall at "u_ambient") (nl-canvas-3d-scene-ambient scene))
        (nl-webgl-uniform1f gl (funcall at "u_two")
                            (if (nl-canvas-3d-mesh-data-two-sided mesh) 1.0 0.0))))
    (nl-canvas-3d--buffer scene gl mesh)
    (dotimes (i 3)
      (if (and lines (= i 2))
          (nl-webgl-disable-vertex-attrib-array gl i)
        (nl-webgl-enable-vertex-attrib-array gl i)
        (nl-webgl-vertex-attrib-pointer gl i 3 nl-webgl-FLOAT nil 36 (* 12 i))))
    (let* ((count (nl-canvas-3d-mesh-data-count mesh))
           (nl-webgl-vertex-stage-function
            (and (not lines)
                 (nl-canvas-3d--packed-usable-p count)
                 ;; Only a draw on the CPU calls this.
                 (lambda (drawn first n)
                   (and (eq drawn (car program)) (= first 0) (= n count)
                        (nl-canvas-3d--packed-stage
                         scene mesh (gethash mesh (nl-canvas-3d-scene-buffers scene))
                         mvp (car model) (cdr model)
                         (nl-canvas-3d-mesh-data-two-sided mesh)))))))
      (nl-webgl-draw-arrays gl (if lines nl-webgl-LINES nl-webgl-TRIANGLES)
                            0 count))))

(defun nl-canvas-3d--render (scene)
  "Draw SCENE into its canvas if it changed, and return the canvas."
  (when (nl-canvas-3d-scene-dirty scene)
    (let* ((gl (nl-canvas-3d--context scene))
           (width (nl-canvas-3d-scene-width scene))
           (height (nl-canvas-3d-scene-height scene))
           (bg (nl-canvas-3d-scene-background scene))
           (view (nl-canvas-3d--mul
                  (nl-canvas-3d--perspective (nl-canvas-3d-scene-fov scene)
                                             (/ (float width) height)
                                             (nl-canvas-3d-scene-near scene)
                                             (nl-canvas-3d-scene-far scene))
                  (nl-canvas-3d--look-at (nl-canvas-3d-scene-eye scene)
                                         (nl-canvas-3d-scene-target scene)
                                         (nl-canvas-3d-scene-up scene)))))
      ;; A second picture: more will follow, so the loops are worth compiling.
      (when (= (nl-canvas-3d-scene-version scene) 1)
        (nl-webgl--compile-span-loops gl))
      (nl-webgl-enable gl nl-webgl-DEPTH_TEST)
      (nl-webgl-clear-color gl (aref bg 0) (aref bg 1) (aref bg 2) 1.0)
      (nl-webgl-clear gl (logior nl-webgl-COLOR_BUFFER_BIT nl-webgl-DEPTH_BUFFER_BIT))
      (dolist (object (nl-canvas-3d-scene-objects scene))
        (when (> (nl-canvas-3d-mesh-data-count (nl-canvas-3d-object-mesh object)) 0)
          (nl-canvas-3d--draw-object scene gl view object)))
      (when (fboundp 'nl-webgl-gpu-end-frame) (nl-webgl-gpu-end-frame gl))
      (unless (nl-canvas-3d-scene-canvas scene)
        (setf (nl-canvas-3d-scene-canvas scene) (nl-canvas-create width height)))
      (nl-webgl-canvas-present gl (nl-canvas-3d-scene-canvas scene))
      (setf (nl-canvas-3d-scene-dirty scene) nil)
      (cl-incf (nl-canvas-3d-scene-version scene))))
  (nl-canvas-3d-scene-canvas scene))

(defun nl-canvas-3d-draw (scene)
  "The picture of SCENE, an nl-canvas, or nil when it did not change.
The same canvas is returned every time."
  (let ((canvas (nl-canvas-3d--render scene)))
    (unless (= (nl-canvas-3d-scene-reported scene) (nl-canvas-3d-scene-version scene))
      (setf (nl-canvas-3d-scene-reported scene) (nl-canvas-3d-scene-version scene))
      canvas)))

(defun nl-canvas-3d-write-png (scene file)
  "Write the picture of SCENE to FILE as a PNG."
  (nl-canvas-write-png (nl-canvas-3d--render scene) file))

(defun nl-canvas-3d-release (scene)
  "Free the GL objects of SCENE; the next picture makes them again."
  (let ((gl (nl-canvas-3d-scene-gl scene)))
    (when gl
      (maphash (lambda (_ buffer) (nl-webgl-delete-buffer gl buffer))
               (nl-canvas-3d-scene-buffers scene))
      (clrhash (nl-canvas-3d-scene-buffers scene))
      (dolist (mesh (let (meshes)
                      (maphash (lambda (mesh _) (push mesh meshes))
                               (nl-canvas-3d-scene-packed scene))
                      meshes))
        (nl-canvas-3d--packed-drop scene mesh))
      (nl-webgl-delete-program gl (car (car (nl-canvas-3d-scene-programs scene))))
      (nl-webgl-delete-program gl (car (cdr (nl-canvas-3d-scene-programs scene))))
      (setf (nl-canvas-3d-scene-programs scene) nil
            (nl-canvas-3d-scene-gl scene) nil
            (nl-canvas-3d-scene-dirty scene) t))))

;;;; The window

(defun nl-canvas-3d--orbit (scene dx dy)
  "Turn the camera of SCENE about its target by DX and DY pixels of dragging."
  (let* ((target (nl-canvas-3d-scene-target scene))
         (up (nl-canvas-3d--normalize (nl-canvas-3d-scene-up scene)))
         (offset (nl-canvas-3d--sub (nl-canvas-3d-scene-eye scene) target))
         (radius (sqrt (nl-canvas-3d--dot offset offset)))
         ;; Two axes across UP.
         (a (nl-canvas-3d--normalize
             (nl-canvas-3d--cross up (if (< (abs (aref up 2)) 0.9) [0.0 0.0 1.0] [1.0 0.0 0.0]))))
         (b (nl-canvas-3d--cross a up))
         (height (/ (nl-canvas-3d--dot offset up) radius))
         (elevation (asin (max -1.0 (min 1.0 height))))
         (azimuth (atan (nl-canvas-3d--dot offset b) (nl-canvas-3d--dot offset a))))
    (setq azimuth (+ azimuth (* dx 0.01))
          elevation (max -1.5 (min 1.5 (+ elevation (* dy 0.01)))))
    (let (eye)
      (setq eye (cl-map 'vector
                        (lambda (tg u x y)
                          (+ tg (* radius (+ (* (sin elevation) u)
                                             (* (cos elevation)
                                                (+ (* (cos azimuth) x) (* (sin azimuth) y)))))))
                        target up a b))
      (nl-canvas-3d--camera scene (list :eye eye)))))

(defun nl-canvas-3d--zoom (scene factor)
  "Multiply the distance of the camera of SCENE from its target by FACTOR."
  (let* ((target (nl-canvas-3d-scene-target scene))
         (offset (nl-canvas-3d--sub (nl-canvas-3d-scene-eye scene) target))
         (radius (sqrt (nl-canvas-3d--dot offset offset)))
         (new (max (* 2 (nl-canvas-3d-scene-near scene))
                   (min (* 0.9 (nl-canvas-3d-scene-far scene)) (* radius factor)))))
    (nl-canvas-3d--camera
     scene (list :eye (cl-map 'vector (lambda (tg o) (+ tg (* o (/ new radius))))
                              target offset)))))

(defun nl-canvas-3d--mouse (scene)
  "The mouse function of the orbit of SCENE."
  (let (last)
    (lambda (type x y &optional button &rest _)
      (pcase type
        ('down (when (eql button 0) (setq last (cons x y))))
        ('up (setq last nil))
        ('move (when last
                 (let ((dx (- x (car last))) (dy (- y (cdr last))))
                   (unless (and (= dx 0) (= dy 0))
                     ;; Dragging right turns the scene right, down shows it from above.
                     (nl-canvas-3d--orbit scene dx dy)
                     (setq last (cons x y))))))
        ('wheel (nl-canvas-3d--zoom scene (if (< button 0) (/ 1.0 1.1) 1.1)))))))

(defun nl-canvas-3d--client (scene options)
  "The window client of SCENE with the OPTIONS of `nl-canvas-3d-show'."
  (nl-canvas-3d--options options '(:update :orbit))
  (let ((update (plist-get options :update))
        (orbit (if (plist-member options :orbit) (plist-get options :orbit) t))
        (shown 0))
    (unless (or (null update) (functionp update)) (nl-canvas-3d--bad :update update))
    (make-nl-canvas-window-client
     ;; Always there: its ticks also show what the mouse changed.
     :advance (lambda (time) (when update (funcall update scene time)))
     :picture (lambda ()
                (let ((canvas (nl-canvas-3d--render scene))
                      (old shown))
                  (setq shown (nl-canvas-3d-scene-version scene))
                  (list :picture canvas
                        :width (nl-canvas-3d-scene-width scene)
                        :height (nl-canvas-3d-scene-height scene)
                        :changed (/= old shown))))
     :mouse (and orbit (nl-canvas-3d--mouse scene))
     :close (lambda () (nl-canvas-3d-release scene)))))

(defun nl-canvas-3d-show (name scene &rest options)
  "Show SCENE in a new buffer for NAME and return the buffer.
OPTIONS are :update, a function called with SCENE and the time in
milliseconds before every frame, and :orbit (default t): dragging turns the
camera about the target and the wheel changes its distance."
  (nl-canvas-window-open name (nl-canvas-3d--client scene options)))

(provide 'nl-canvas-3d)
;;; nl-canvas-3d.el ends here
