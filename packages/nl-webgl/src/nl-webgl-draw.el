;;; nl-webgl-draw.el --- vertex processing, clipping and draw calls -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; `draw-arrays' and `draw-elements': read the attributes, run the vertex
;; function (once per index of an element draw), assemble the primitives, clip
;; them against the view volume and hand them to the rasterizer.
;;
;; Triangles are clipped exactly against the near and far planes; against the
;; sides only beyond a guard band, the pixels outside the viewport being
;; left out by the bounds given to the rasterizer.  Both give the same
;; pixels.

;;; Code:

(require 'nl-webgl-core)
(require 'nl-webgl-buffer)
(require 'nl-webgl-program)
(require 'nl-webgl-fbo)
(require 'nl-webgl-raster)
(require 'nl-webgl-fast)
(require 'nl-webgl-backend)

(defconst nl-webgl--max-vertices (ash 1 20)
  "Largest number of vertices of one draw call.")
(defconst nl-webgl--guard 8.0 "Guard band, in multiples of w.")

;;;; Attribute fetch.

(defvar nl-webgl--instance 0 "The instance being drawn.")
(defvar nl-webgl--vertex-index 0 "The number of the vertex being shaded.")

(declare-function nl-webgl2--draw "nl-webgl2")
(declare-function nl-webgl2--draw-restarted "nl-webgl2")
(declare-function nl-webgl2--restart-index "nl-webgl2")
(declare-function nl-webgl2--sample-planes "nl-webgl2-fbo" (gl))

(defun nl-webgl--fetch-plan (gl program max-index input)
  "Return how to read the attributes of PROGRAM, filling constants into INPUT.
A plan is a list of [DATA BASE STRIDE SIZE SCALE SLOT].  Return `error' after
recording it when a buffer is missing or too short for MAX-INDEX."
  (let ((attributes (nl-webgl--program-attributes program))
        (plan nil)
        (bad nil))
    (dotimes (i (length attributes))
      (let ((decl (aref attributes i)))
        (dotimes (column (aref decl 2))
          (let* ((a (aref (nl-webgl--context-attribs gl) (+ (aref decl 5) column)))
                 (slot (+ (aref decl 4) (* 4 column))))
            (if (not (nl-webgl--attrib-enabled a))
                (let ((v (nl-webgl--attrib-current a)))
                  (dotimes (c 4) (aset input (+ slot c) (aref v c))))
              (aset input slot 0.0)
              (aset input (+ slot 1) 0.0)
              (aset input (+ slot 2) 0.0)
              (aset input (+ slot 3) 1.0)
              (let ((buffer (nl-webgl--attrib-buffer a))
                    (type (nl-webgl--attrib-type a))
                    (size (nl-webgl--attrib-size a))
                    (divisor (nl-webgl--attrib-divisor a))
                    (max-index max-index))
                (when (> divisor 0)
                  (setq max-index (/ nl-webgl--instance divisor)))
                (if (or (not buffer) (nl-webgl--buffer-deleted buffer)
                        (and (= (nl-webgl--buffer-size buffer) 0)))
                    (setq bad t)
                  (let* ((unit (nl-webgl--type-size type))
                         (stride (let ((s (nl-webgl--attrib-stride a)))
                                   (if (= s 0) size (/ s unit))))
                         (base (/ (nl-webgl--attrib-offset a) unit)))
                    (if (> (* unit (+ base (* max-index stride) size))
                           (nl-webgl--buffer-size buffer))
                        (setq bad t)
                      (let ((data (nl-webgl--view buffer type))
                            (scale (and (nl-webgl--attrib-normalized a)
                                        (/= type nl-webgl-FLOAT)
                                        (/= type #x140B) ; HALF_FLOAT
                                        (cond ((= type nl-webgl-UNSIGNED_BYTE) 255.0)
                                              ((= type nl-webgl-UNSIGNED_SHORT) 65535.0)
                                              ((= type nl-webgl-BYTE) 127.0)
                                              ((= type nl-webgl-INT) 2147483647.0)
                                              ((= type nl-webgl-UNSIGNED_INT) 4294967295.0)
                                              (t 32767.0)))))
                        (if (= divisor 0)
                            (push (vector data base stride size scale slot) plan)
                          ;; The same for every vertex of the instance.
                          (dotimes (c size)
                            (let ((v (aref data (+ base (* max-index stride) c))))
                              (aset input (+ slot c)
                                    (if scale (max -1.0 (/ v scale)) (float v))))))))))))))))
    (if (not bad) plan
      (nl-webgl--error gl nl-webgl-INVALID_OPERATION)
      'error)))

(defun nl-webgl--vertex (vertex uniforms plan input index size env)
  "Run VERTEX on vertex number INDEX and return its output of SIZE slots."
  (let ((rest plan))
    (while rest
      (let* ((p (car rest))
             (data (aref p 0))
             (at (+ (aref p 1) (* index (aref p 2))))
             (n (aref p 3))
             (scale (aref p 4))
             (slot (aref p 5))
             (c 0))
        (while (< c n)
          (let ((v (aref data (+ at c))))
            (aset input (+ slot c)
                  (if scale (max -1.0 (/ v scale)) (float v))))
          (setq c (1+ c))))
      (setq rest (cdr rest))))
  (setq nl-webgl--vertex-index index)
  (let ((out (make-vector size 0.0)))
    (aset out 3 1.0)
    (aset out 4 1.0)
    (funcall vertex uniforms input out env)
    out))

;;;; Clipping.

(defun nl-webgl--distance (v plane)
  "Return the signed distance of the vertex V to clip PLANE (inside is >= 0)."
  (let ((w (aref v 3)))
    (cond ((= plane 0) (- w 1.0e-9))
          ((= plane 1) (+ (aref v 2) w))
          ((= plane 2) (- w (aref v 2)))
          ((= plane 3) (+ (* nl-webgl--guard w) (aref v 0)))
          ((= plane 4) (- (* nl-webgl--guard w) (aref v 0)))
          ((= plane 5) (+ (* nl-webgl--guard w) (aref v 1)))
          (t (- (* nl-webgl--guard w) (aref v 1))))))

(defun nl-webgl--between (a b s)
  "Return the vertex at parameter S of the way from A to B."
  (let* ((n (length a))
         (v (make-vector n 0.0))
         (i 0))
    (while (< i n)
      (let ((p (aref a i)))
        (aset v i (+ p (* s (- (aref b i) p)))))
      (setq i (1+ i)))
    v))

(defun nl-webgl--cut (inside outside di do)
  "Return where the edge from INSIDE to OUTSIDE leaves a plane (distances DI DO).
Always computed from the inside vertex, so two triangles sharing the edge get
the same point."
  (nl-webgl--between inside outside (/ di (- di do))))

(defun nl-webgl--clip-polygon (polygon plane)
  "Return the part of the vertex list POLYGON inside clip PLANE."
  (let ((out nil)
        (prev (car (last polygon)))
        (dp nil))
    (setq dp (nl-webgl--distance prev plane))
    (dolist (v polygon)
      (let ((d (nl-webgl--distance v plane)))
        (cond ((>= d 0)
               (when (< dp 0) (push (nl-webgl--cut v prev d dp) out))
               (push v out))
              ((>= dp 0)
               (push (nl-webgl--cut prev v dp d) out)))
        (setq prev v dp d)))
    (nreverse out)))

(defun nl-webgl--finite-vertex-p (v)
  "Non-nil when the position of V is made of usable numbers."
  (and (< (abs (aref v 0)) 1.0e18) (< (abs (aref v 1)) 1.0e18)
       (< (abs (aref v 2)) 1.0e18) (< (abs (aref v 3)) 1.0e18)))

(defsubst nl-webgl--outcode (v)
  "Return the bits of the planes of the view volume that V is outside of."
  (let ((w (aref v 3)) (x (aref v 0)) (y (aref v 1)) (z (aref v 2)))
    (logior (logior (logior (if (< x (- w)) 1 0) (if (> x w) 2 0))
                    (logior (if (< y (- w)) 4 0) (if (> y w) 8 0)))
            (logior (logior (if (< z (- w)) 16 0) (if (> z w) 32 0))
                    (if (< w 1.0e-9) 64 0)))))

(defsubst nl-webgl--guarded-p (v)
  "Non-nil when V needs no clipping at all."
  (let* ((w (aref v 3))
         (g (* nl-webgl--guard w))
         (x (aref v 0)) (y (aref v 1)) (z (aref v 2)))
    (and (>= w 1.0e-9) (>= (+ z w) 0.0) (>= (- w z) 0.0)
         (<= x g) (>= x (- g)) (<= y g) (>= y (- g)))))

;;;; Primitives.

;; A pipeline is [STATE BOUNDS VIEWPORT ZNEAR ZSPAN ZSCALE CULL CCW OFFSET
;; STENCIL-FRONT STENCIL-BACK].

(defsubst nl-webgl--inside-p (v)
  "Non-nil when V is finite and within the guard band."
  (let* ((w (aref v 3))
         (g (* nl-webgl--guard w))
         (x (aref v 0)) (y (aref v 1)) (z (aref v 2)))
    ;; Every comparison is false for a NaN.
    (and (>= w 1.0e-9) (< w 1.0e15) (<= x g) (>= x (- g)) (<= y g) (>= y (- g))
         (<= z w) (>= z (- w)))))

(defsubst nl-webgl--window-x (p v iw)
  "Return the window x of V, whose 1/w is IW, in pipeline P."
  (let ((vp (aref p 2)))
    (+ (aref vp 0) (* (* 0.5 (aref vp 2)) (+ 1.0 (* (aref v 0) iw))))))

(defsubst nl-webgl--window-y (p v iw)
  "Return the window y of V, whose 1/w is IW, in pipeline P."
  (let ((vp (aref p 2)))
    (+ (aref vp 1) (* (* 0.5 (aref vp 3)) (+ 1.0 (* (aref v 1) iw))))))

(defsubst nl-webgl--window-z (p v iw)
  "Return the depth of V in depth buffer units."
  (* (aref p 5) (+ (aref p 3) (* (* (aref p 4) 0.5) (+ 1.0 (* (aref v 2) iw))))))

(defvar nl-webgl--planes nil
  "The sample planes of a multisampled draw call, or nil.")

(defmacro nl-webgl--each-sample (st &rest body)
  "Run BODY, which rasterizes a primitive with the state ST, for every sample."
  (declare (indent 1) (debug t))
  `(if (not nl-webgl--planes)
       (progn ,@body)
     (let ((k 0))
       (while (< k 4)
         (let ((plane (aref nl-webgl--planes k))
               (nl-webgl--sample k))
           ;; A buffer the state does not use (its test is off) stays nil.
           (when (aref ,st 0) (aset ,st 0 (aref plane 0)))
           (when (aref ,st 1) (aset ,st 1 (aref plane 1)))
           (when (aref ,st 2) (aset ,st 2 (aref plane 2)))
           ,@body)
         (setq k (1+ k))))))

(defun nl-webgl--emit (p a b c)
  "Project and rasterize the clipped triangle A B C in pipeline P."
  ;; The window functions written out: this runs for every triangle.
  (let* ((st (aref p 0))
         (wa (/ 1.0 (aref a 3))) (wb (/ 1.0 (aref b 3))) (wc (/ 1.0 (aref c 3)))
         (vp (aref p 2))
         (left (aref vp 0)) (top (aref vp 1))
         (half-w (* 0.5 (aref vp 2))) (half-h (* 0.5 (aref vp 3)))
         (scale (aref p 5)) (near (aref p 3)) (half-d (* (aref p 4) 0.5))
         (ax (+ left (* half-w (+ 1.0 (* (aref a 0) wa)))))
         (ay (+ top (* half-h (+ 1.0 (* (aref a 1) wa)))))
         (bx (+ left (* half-w (+ 1.0 (* (aref b 0) wb)))))
         (by (+ top (* half-h (+ 1.0 (* (aref b 1) wb)))))
         (cx (+ left (* half-w (+ 1.0 (* (aref c 0) wc)))))
         (cy (+ top (* half-h (+ 1.0 (* (aref c 1) wc)))))
         ;; The stencil state depends on the facing.
         (facing (eq (> (- (* (- bx ax) (- cy ay)) (* (- cx ax) (- by ay))) 0.0) (aref p 7))))
    (when (aref st 2)
      (aset st 6 (aref p (if facing 9 10))))
    (nl-webgl--each-sample st
      (nl-webgl--triangle st ax ay (* scale (+ near (* half-d (+ 1.0 (* (aref a 2) wa))))) wa a
                          bx by (* scale (+ near (* half-d (+ 1.0 (* (aref b 2) wb))))) wb b
                          cx cy (* scale (+ near (* half-d (+ 1.0 (* (aref c 2) wc))))) wc c
                          (aref p 11) (aref p 6) (aref p 7) (aref p 8)))))

(defun nl-webgl--draw-triangle (p a b c)
  "Clip and rasterize the triangle of vertex outputs A B C."
  ;; Most triangles need neither rejection nor clipping: one test a vertex.
  ;; (One outside the view but within the guard band draws nothing, for the
  ;; rasterizer keeps to the viewport.)
  (if (and (nl-webgl--inside-p a) (nl-webgl--inside-p b) (nl-webgl--inside-p c))
      (nl-webgl--emit p a b c)
    (nl-webgl--draw-clipped p a b c)))

(defun nl-webgl--draw-clipped (p a b c)
  "Reject or clip the triangle A B C, then rasterize what is left."
  (when (and (nl-webgl--finite-vertex-p a) (nl-webgl--finite-vertex-p b)
             (nl-webgl--finite-vertex-p c))
    (when (= 0 (logand (logand (nl-webgl--outcode a) (nl-webgl--outcode b))
                       (nl-webgl--outcode c)))
      (if (and (nl-webgl--guarded-p a) (nl-webgl--guarded-p b) (nl-webgl--guarded-p c))
          (nl-webgl--emit p a b c)
        (let ((polygon (list a b c))
              (plane 0))
          (while (and polygon (< plane 7))
            (setq polygon (nl-webgl--clip-polygon polygon plane)
                  plane (1+ plane)))
          (when (cddr polygon)
            (let ((first (car polygon))
                  (rest (cdr polygon)))
              (while (cdr rest)
                (nl-webgl--emit p first (car rest) (cadr rest))
                (setq rest (cdr rest))))))))))

(defun nl-webgl--draw-line (p a b)
  "Clip and rasterize the line from vertex output A to B."
  (when (and (nl-webgl--finite-vertex-p a) (nl-webgl--finite-vertex-p b)
             (= 0 (logand (nl-webgl--outcode a) (nl-webgl--outcode b))))
    ;; Clip exactly: width 1 lines end at the view volume.
    (let ((plane 0)
          (ok t))
      (while (and ok (< plane 7))
        (let* ((w-a (aref a 3))
               (w-b (aref b 3))
               (da (cond ((= plane 0) (- w-a 1.0e-9))
                         ((< plane 3) (nl-webgl--distance a plane))
                         ((= plane 3) (+ w-a (aref a 0)))
                         ((= plane 4) (- w-a (aref a 0)))
                         ((= plane 5) (+ w-a (aref a 1)))
                         (t (- w-a (aref a 1)))))
               (db (cond ((= plane 0) (- w-b 1.0e-9))
                         ((< plane 3) (nl-webgl--distance b plane))
                         ((= plane 3) (+ w-b (aref b 0)))
                         ((= plane 4) (- w-b (aref b 0)))
                         ((= plane 5) (+ w-b (aref b 1)))
                         (t (- w-b (aref b 1))))))
          (cond ((and (< da 0) (< db 0)) (setq ok nil))
                ((< da 0) (setq a (nl-webgl--cut b a db da)))
                ((< db 0) (setq b (nl-webgl--cut a b da db)))))
        (setq plane (1+ plane)))
      (when ok
        (let ((wa (/ 1.0 (aref a 3)))
              (wb (/ 1.0 (aref b 3)))
              (st (aref p 0)))
          (when (aref st 2) (aset st 6 (aref p 9)))
          (nl-webgl--each-sample st
            (nl-webgl--line st (nl-webgl--window-x p a wa) (nl-webgl--window-y p a wa)
                            (nl-webgl--window-z p a wa) wa a
                            (nl-webgl--window-x p b wb) (nl-webgl--window-y p b wb)
                            (nl-webgl--window-z p b wb) wb b (aref p 1))))))))

(defun nl-webgl--draw-point (p a)
  "Rasterize the point of vertex output A if its centre is in the view volume."
  (when (and (nl-webgl--finite-vertex-p a) (= 0 (nl-webgl--outcode a)))
    (let ((iw (/ 1.0 (aref a 3)))
          (size (float (aref a 4)))
          (st (aref p 0)))
      (when (aref st 2) (aset st 6 (aref p 9)))
      (nl-webgl--each-sample st
        (nl-webgl--point st (nl-webgl--window-x p a iw) (nl-webgl--window-y p a iw)
                         (nl-webgl--window-z p a iw) iw a
                         (cond ((not (> size 1.0)) 1.0) ((< size 1024.0) size) (t 1024.0))
                         (aref p 1))))))

;;;; The pipeline.

(defun nl-webgl--feedback-p (gl program)
  "Non-nil when PROGRAM samples the colour texture of the bound framebuffer."
  (let* ((fb (nl-webgl--context-framebuffer gl))
         (a (and fb (nl-webgl--framebuffer-color fb)))
         (texture (and a (nl-webgl--texture-p (aref a 0)) (aref a 0)))
         (found nil))
    (when texture
      (let ((uniforms (nl-webgl--program-uniforms program))
            (values (nl-webgl--program-values program)))
        (dotimes (i (length uniforms))
          (let* ((u (aref uniforms i))
                 (units (cond ((= (aref u 1) nl-webgl-SAMPLER_2D) (nl-webgl--context-units2d gl))
                              ((= (aref u 1) nl-webgl-SAMPLER_CUBE)
                               (nl-webgl--context-unitscube gl)))))
            (when units
              (dotimes (k (aref u 2))
                (when (eq (aref units (aref values (+ (aref u 4) k))) texture)
                  (setq found t))))))))
    found))

(defun nl-webgl--within-viewport (gl bounds)
  "Return BOUNDS cut to the viewport of GL, where triangles end.
Points and lines keep the whole of BOUNDS."
  (let ((v (nl-webgl--context-viewport gl)))
    (let ((x0 (max (nth 0 bounds) (aref v 0)))
          (y0 (max (nth 1 bounds) (aref v 1))))
      (list x0 y0
            (max x0 (min (nth 2 bounds) (+ (aref v 0) (aref v 2))))
            (max y0 (min (nth 3 bounds) (+ (aref v 1) (aref v 3))))))))

(defun nl-webgl--pipeline (gl program target)
  "Build the pipeline vector for drawing with PROGRAM into TARGET."
  (let* ((nv (nl-webgl--program-nvaryings program))
         (dbits (aref target 6))
         (depth (and (or (nl-webgl--context-depth-test gl))
                     (aref target 5)))
         (stencil (and (nl-webgl--context-stencil-test gl) (aref target 7)))
         (zmax (1- (ash 1 dbits)))
         (blend (and (nl-webgl--context-blend gl)
                     (let ((s (nl-webgl--context-blend-state gl))
                           (c (nl-webgl--context-blend-color gl)))
                       (vector (aref s 0) (aref s 1) (aref s 2) (aref s 3) (aref s 4) (aref s 5)
                               (nl-webgl--byte (aref c 0)) (nl-webgl--byte (aref c 1))
                               (nl-webgl--byte (aref c 2)) (nl-webgl--byte (aref c 3))))))
         (var (make-vector nv 0.0))
         (qx (make-vector nv 0.0))
         (qy (make-vector nv 0.0))
         (env (vector gl 0 0 0 zmax 1.0 t 0.0 0.0 1.0 0.0 0.0 qx qy var nil))
         (st (make-vector nl-webgl--state-size nil))
         (range (nl-webgl--context-depth-range gl))
         (dfunc (and depth (logand (nl-webgl--context-depth-func gl) 7)))
         (i 0))
    (dolist (value (list (aref target 0) depth stencil dfunc
                         (and depth (nl-webgl--context-depth-mask gl)) zmax
                         nil blend (nl-webgl--channel-mask gl t) (aref target 9)
                         (aref target 8) (nl-webgl--program-fragment program)
                         (nl-webgl--program-values program) var (make-vector 4 0.0) env nv
                         (aref target 1) (aref target 2) (aref target 3)
                         0.0 0.0 1.0 0.0 0.0 (make-vector nv 0.0) qx qy nil
                         0.0 0.0 0.0 nl-webgl-max-draw-fragments 0 (make-vector nv 0.0)))
      (aset st i value)
      (setq i (1+ i)))
    (when (nl-webgl--program-prepare program)
      (funcall (nl-webgl--program-prepare program) (nl-webgl--program-values program)))
    (aset st 35 #'nl-webgl--span)
    (nl-webgl--specialize gl program st)
    (vector st (nl-webgl--bounds gl target) (nl-webgl--context-viewport gl)
            (aref range 0) (- (aref range 1) (aref range 0)) (float zmax)
            (and (nl-webgl--context-cull gl)
                 (let ((mode (nl-webgl--context-cull-mode gl)))
                   (cond ((= mode nl-webgl-FRONT) 'front)
                         ((= mode nl-webgl-BACK) 'back)
                         (t 'both))))
            (= (nl-webgl--context-front-face gl) nl-webgl-CCW)
            (and (nl-webgl--context-offset-fill gl)
                 (cons (nl-webgl--context-poly-factor gl)
                       (nl-webgl--context-poly-units gl)))
            (nl-webgl--context-stencil-front gl)
            (nl-webgl--context-stencil-back gl)
            (nl-webgl--within-viewport gl (nl-webgl--bounds gl target)))))

(defun nl-webgl--mode-p (mode)
  "Non-nil when MODE is a primitive type."
  (and (integerp mode) (<= 0 mode nl-webgl-TRIANGLE_FAN)))

(defvar nl-webgl--assembler #'nl-webgl--assemble
  "The function that makes primitives.")

(defun nl-webgl--run (gl mode indices first count max-index)
  "Draw COUNT vertices as MODE: INDICES[first...] or first... when nil."
  (let ((program (nl-webgl--context-program gl)))
    (if (not program)
        (nl-webgl--error gl nl-webgl-INVALID_OPERATION)
      ;; A multisampled buffer: the state is made for the first sample and
      ;; each primitive is then drawn into all four.
      (let ((target (let ((nl-webgl--sample (and (nl-webgl--multisample-p gl) 0)))
                      (nl-webgl--target gl)))
            (instances nl-webgl--instances))
        (cond
         ((not target) nil)
         ((nl-webgl--feedback-p gl program) (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
         ((nl-webgl--context-es3 gl)
          (nl-webgl2--draw gl program mode indices first count max-index instances))
         (t (nl-webgl--run-cpu gl program target mode indices first count max-index
                               instances)))))))

(defvar nl-webgl-vertex-stage-function nil
  "Nil, or a function supplying a precomputed vertex stage to CPU draws.
It is called once for each draw call (and instance) with PROGRAM, FIRST and
COUNT: the vertex numbers of the draw are FIRST to FIRST + COUNT - 1 (for an
indexed draw FIRST is 0 and COUNT one more than the largest index).  It
returns nil, and the vertex shader runs as usual, or a function of a vertex
number that returns the output vector of that vertex: slots 0 to 3 are
gl_Position, slot 4 is gl_PointSize and the varyings follow.  The caller owns
the exactness of those values; the attributes have been checked already.")

(defun nl-webgl--run-cpu (gl program target mode indices first count max-index instances)
  "Draw INSTANCES (nil: not instanced) of PROGRAM into TARGET."
  ;; The attributes of the last instance are the furthest read.
  (let* ((input (make-vector (* 4 nl-webgl-max-attribs) 0.0))
         (nl-webgl--instance (1- (or instances 1)))
         (plan (nl-webgl--fetch-plan gl program max-index input)))
    (unless (or (eq plan 'error)
                (and (nl-webgl--context-backend gl)
                     (nl-webgl--backend-draws gl program mode indices first count
                                              max-index instances)))
      (dotimes (instance (or instances 1))
        (setq nl-webgl--instance instance)
        (when instances
          (setq plan (nl-webgl--fetch-plan gl program max-index input)))
        (nl-webgl--rasterize gl program target plan input mode indices first count
                             max-index)))))

(defun nl-webgl--rasterize (gl program target plan input mode indices first count max-index)
  "Draw on the CPU what `nl-webgl--run' has checked."
              (let* ((p (nl-webgl--pipeline gl program target))
                     (env (aref (aref p 0) 15))
                     (vertex (nl-webgl--program-vertex program))
                     (uniforms (nl-webgl--program-values program))
                     (size (+ 5 (nl-webgl--program-nvaryings program)))
                     (cache (and indices (make-vector (1+ max-index) nil)))
                     (stage (and nl-webgl-vertex-stage-function
                                 (funcall nl-webgl-vertex-stage-function program
                                          (if indices 0 first)
                                          (if indices (1+ max-index) count))))
                     (get (if stage
                              (lambda (i)
                                (funcall stage (if indices (aref indices (+ first i))
                                                 (+ first i))))
                            (lambda (i)
                              (if indices
                                  (let ((index (aref indices (+ first i))))
                                    (or (aref cache index)
                                        (aset cache index
                                              (nl-webgl--vertex vertex uniforms plan input index
                                                                size env))))
                                (nl-webgl--vertex vertex uniforms plan input (+ first i)
                                                  size env))))))
                (let ((nl-webgl--planes (and (nl-webgl--multisample-p gl)
                                             (if (nl-webgl--context-es3 gl)
                                                 (nl-webgl2--sample-planes gl)
                                               (nl-webgl--context-samples gl)))))
                  (when nl-webgl--planes
                    (unless (nl-webgl--context-framebuffer gl)
                      (setf (nl-webgl--context-unresolved gl) t))
                    (aset (aref p 0) 32 (* 4 (aref (aref p 0) 32))))
                  (if (not (nl-webgl--program-prepare program))
                      (funcall nl-webgl--assembler p mode count get)
                    ;; A compiled shader signals when it runs too long.
                    (condition-case err
                        (funcall nl-webgl--assembler p mode count get)
                      (nl-glsl-error
                       (nl-webgl--fail (format "shader: %s" (cadr err)))))))))

(defun nl-webgl--assemble (p mode count get)
  "Make primitives of MODE from COUNT vertices returned by GET."
  (cond
   ((= mode nl-webgl-TRIANGLES)
    (let ((i 0))
      (while (<= (+ i 3) count)
        (nl-webgl--draw-triangle p (funcall get i) (funcall get (+ i 1)) (funcall get (+ i 2)))
        (setq i (+ i 3)))))
   ((= mode nl-webgl-TRIANGLE_STRIP)
    (when (>= count 3)
      (let ((a (funcall get 0))
            (b (funcall get 1))
            (i 2))
        (while (< i count)
          (let ((c (funcall get i)))
            (if (= (logand i 1) 0)
                (nl-webgl--draw-triangle p a b c)
              (nl-webgl--draw-triangle p b a c))
            (setq a b b c i (1+ i)))))))
   ((= mode nl-webgl-TRIANGLE_FAN)
    (when (>= count 3)
      (let ((a (funcall get 0))
            (b (funcall get 1))
            (i 2))
        (while (< i count)
          (let ((c (funcall get i)))
            (nl-webgl--draw-triangle p a b c)
            (setq b c i (1+ i)))))))
   ((= mode nl-webgl-LINES)
    (let ((i 0))
      (while (<= (+ i 2) count)
        (nl-webgl--draw-line p (funcall get i) (funcall get (1+ i)))
        (setq i (+ i 2)))))
   ((or (= mode nl-webgl-LINE_STRIP) (= mode nl-webgl-LINE_LOOP))
    (when (>= count 2)
      (let* ((start (funcall get 0))
             (a start)
             (i 1))
        (while (< i count)
          (let ((b (funcall get i)))
            (nl-webgl--draw-line p a b)
            (setq a b i (1+ i))))
        (when (= mode nl-webgl-LINE_LOOP)
          (nl-webgl--draw-line p a start)))))
   (t (let ((i 0))
        (while (< i count)
          (nl-webgl--draw-point p (funcall get i))
          (setq i (1+ i)))))))

(defun nl-webgl-draw-arrays (gl mode first count)
  "Draw COUNT vertices from vertex FIRST as primitives of MODE."
  (nl-webgl--check gl)
  (setq first (nl-webgl--int first) count (nl-webgl--int count))
  (cond ((not (nl-webgl--mode-p mode)) (nl-webgl--error gl nl-webgl-INVALID_ENUM))
        ((or (< first 0) (< count 0)) (nl-webgl--error gl nl-webgl-INVALID_VALUE))
        ((= count 0) nil)
        ((> count nl-webgl--max-vertices) (nl-webgl--fail "too many vertices"))
        (t (nl-webgl--run gl mode nil first count (+ first count -1))))
  nil)

(defun nl-webgl-draw-elements (gl mode count type offset)
  "Draw COUNT indices of TYPE at byte OFFSET of the element array buffer."
  (nl-webgl--check gl)
  (setq count (nl-webgl--int count) offset (nl-webgl--int offset))
  (let ((buffer (nl-webgl--context-element-buffer gl)))
    (cond
     ((not (nl-webgl--mode-p mode)) (nl-webgl--error gl nl-webgl-INVALID_ENUM))
     ((not (or (memql type (list nl-webgl-UNSIGNED_BYTE nl-webgl-UNSIGNED_SHORT))
               (and (eql type nl-webgl-UNSIGNED_INT)
                    (member "OES_element_index_uint" (nl-webgl--context-extensions gl)))))
      (nl-webgl--error gl nl-webgl-INVALID_ENUM))
     ((or (< count 0) (< offset 0)) (nl-webgl--error gl nl-webgl-INVALID_VALUE))
     ((not buffer) (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
     ((/= 0 (% offset (nl-webgl--type-size type)))
      (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
     ((= count 0) nil)
     ((> count nl-webgl--max-vertices) (nl-webgl--fail "too many vertices"))
     ((> (+ offset (* count (nl-webgl--type-size type))) (nl-webgl--buffer-size buffer))
      (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
     (t (let ((indices (nl-webgl--view buffer type))
              (first (/ offset (nl-webgl--type-size type)))
              (max-index 0)
              (i 0))
          (while (< i count)
            (setq max-index (max max-index (aref indices (+ first i)))
                  i (1+ i)))
          ;; The vertex cache has one place per index.
          (unless (< max-index nl-webgl--max-vertices)
            (nl-webgl--fail "index too large"))
          (if (and (nl-webgl--context-es3 gl)
                   ;; The restart index is the largest of its type, so the
                   ;; scan above has found it if it is there.
                   (= max-index (nl-webgl2--restart-index type)))
              (nl-webgl2--draw-restarted gl mode indices first count type)
            (nl-webgl--run gl mode indices first count max-index))))))
  nil)

(provide 'nl-webgl-draw)
;;; nl-webgl-draw.el ends here
