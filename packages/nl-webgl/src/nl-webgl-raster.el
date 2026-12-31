;;; nl-webgl-raster.el --- rasterization and fragment operations -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; Triangles are scanned with integer edge functions on a 1/256 pixel grid and
;; the top-left rule (left and bottom edges in GL coordinates, as browsers do), so two triangles sharing an edge cover every pixel of it
;; exactly once.  Each row becomes one span, computed by division, not by
;; testing pixels.  Depth and stencil are tested in integers before the
;; fragment function runs, and written only if it keeps the fragment.
;;
;; The draw state is one vector (see `nl-webgl--state-size'), the fragment
;; environment another.

;;; Code:

(require 'nl-webgl-core)
(require 'nl-webgl-texture)

(defvar nl-webgl-max-draw-fragments (ash 1 26)
  "Largest number of pixels one draw call may cover before it signals.")

(defvar nl-webgl-subpixel-bits 8
  "Bits of the fraction of a pixel that triangle vertices are snapped to, 0..8.
Chromium with SwiftShader uses 4.")

(defconst nl-webgl--state-size 38
  "Length of the draw state.
0 COLOR  1 DEPTH  2 STENCIL  3 DEPTH-FUNC(3 bits) 4 DEPTH-WRITE  5 DEPTH-MAX
6 STENCIL-SIDE  7 BLEND  8 WRITE-BITS  9 ALPHA  10 QUANT  11 FRAGMENT
12 UNIFORMS  13 VARYINGS  14 OUT  15 ENV  16 NV  17 C0  18 CSTRIDE  19 WIDTH
20 X0  21 Y0  22 W0  23 WX  24 WY  25 Q0  26 QX  27 QY  28 PERSPECTIVE
29 Z0  30 ZX  31 ZY  32 FRAGMENTS-LEFT  33 ZX-FIXED  34 FRAGMENT-USED")

;; Environment: 0 GL  1 X  2 Y  3 Z  4 ZMAX  5 W  6 FRONT  7 POINT-X
;; 8 POINT-Y  9 POINT-SIZE  10 WX  11 WY  12 QX  13 QY  14 VARYINGS  15 PERSP

(defun nl-webgl-frag-coord-x (env)
  "Return gl_FragCoord.x of the fragment of ENV."
  (+ (aref env 1) 0.5))
(defun nl-webgl-frag-coord-y (env)
  "Return gl_FragCoord.y of the fragment of ENV."
  (+ (aref env 2) 0.5))
(defun nl-webgl-frag-coord-z (env)
  "Return gl_FragCoord.z of the fragment of ENV."
  (/ (float (aref env 3)) (aref env 4)))
(defun nl-webgl-frag-coord-w (env)
  "Return gl_FragCoord.w (1/w) of the fragment of ENV."
  (aref env 5))
(defun nl-webgl-front-facing (env)
  "Return gl_FrontFacing of the fragment of ENV."
  (aref env 6))
(defun nl-webgl-point-coord-x (env)
  "Return gl_PointCoord.x, 0 at the left of the point."
  (+ 0.5 (/ (- (+ (aref env 1) 0.5) (aref env 7)) (aref env 9))))
(defun nl-webgl-point-coord-y (env)
  "Return gl_PointCoord.y, 0 at the top of the point."
  (- 0.5 (/ (- (+ (aref env 2) 0.5) (aref env 8)) (aref env 9))))

;;;; Texture functions for shaders.

(defun nl-webgl--derivative (env k axis)
  "Return the derivative of varying K of ENV along AXIS (12 for x, 13 for y)."
  (let ((q (aref (aref env axis) k)))
    (if (not (aref env 15)) q
      (/ (- q (* (aref (aref env 14) k) (aref env (- axis 2)))) (aref env 5)))))

(defun nl-webgl--needs-lod (d)
  "Non-nil when the sampler description D filters differently when far away."
  (or (> (aref d 2) 0) (not (eq (aref d 0) (aref d 1)))))

(defun nl-webgl--rho-lod (ax ay bx by)
  "Return the level of detail of the texel derivatives AX AY (x) and BX BY (y)."
  (let ((rho (max (+ (* ax ax) (* ay ay)) (+ (* bx bx) (* by by)))))
    (if (> rho 0.0) (* 0.5 (/ (log rho) 0.6931471805599453)) -100.0)))

(defun nl-webgl-texture2d (env unit s tt out o &optional lod)
  "Sample the 2D texture of texture UNIT at S, TT into OUT from index O.
LOD is the level of detail; nil means the base level, magnified."
  (let ((d (nl-webgl--sampler (aref env 0) nil unit)))
    (if d (nl-webgl--sample d 0 s tt lod out o)
      (nl-webgl--sample-none out o))))

(defun nl-webgl-texture2d-varying (env unit off out o &optional bias)
  "Sample texture UNIT at the two varyings from OFF into OUT from O.
The level of detail follows from how fast these varyings change between
pixels, plus BIAS."
  (let ((d (nl-webgl--sampler (aref env 0) nil unit))
        (v (aref env 14)))
    (if (not d) (nl-webgl--sample-none out o)
      (let ((lod nil))
        (when (nl-webgl--needs-lod d)
          (let* ((base (aref (aref (aref d 5) 0) 0))
                 (w (aref base 0))
                 (h (aref base 1)))
            (setq lod (+ (nl-webgl--rho-lod
                          (* w (nl-webgl--derivative env off 12))
                          (* h (nl-webgl--derivative env (1+ off) 12))
                          (* w (nl-webgl--derivative env off 13))
                          (* h (nl-webgl--derivative env (1+ off) 13)))
                         (or bias 0.0)))))
        (nl-webgl--sample d 0 (aref v off) (aref v (1+ off)) lod out o)))))

(defun nl-webgl-texture-cube (env unit x y z out o &optional lod)
  "Sample the cube texture of UNIT in direction X Y Z into OUT from O."
  (let ((d (nl-webgl--sampler (aref env 0) t unit)))
    (if (not d) (nl-webgl--sample-none out o)
      (let ((face (nl-webgl--cube-face x y z))
            (st (vector 0.0 0.0)))
        (nl-webgl--cube-coords face x y z st)
        (nl-webgl--sample-cube d face (aref st 0) (aref st 1) lod out o)))))

(defun nl-webgl--sample-cube (d face s tt lod out o)
  "Sample FACE of the cube description D, clamping at the face edges."
  (let ((ws (aref d 3))
        (wt (aref d 4)))
    (aset d 3 33071)
    (aset d 4 33071)
    (nl-webgl--sample d face s tt lod out o)
    (aset d 3 ws)
    (aset d 4 wt)))

(defun nl-webgl-texture-cube-varying (env unit off out o &optional bias)
  "Sample the cube texture of UNIT in the direction of three varyings at OFF."
  (let ((d (nl-webgl--sampler (aref env 0) t unit))
        (v (aref env 14)))
    (if (not d) (nl-webgl--sample-none out o)
      (let* ((x (aref v off)) (y (aref v (+ off 1))) (z (aref v (+ off 2)))
             (face (nl-webgl--cube-face x y z))
             (st (vector 0.0 0.0))
             (lod nil))
        (nl-webgl--cube-coords face x y z st)
        (when (nl-webgl--needs-lod d)
          (let ((n (aref (aref (aref (aref d 5) face) 0) 0))
                (s (aref st 0))
                (tt (aref st 1))
                (dx (vector 0.0 0.0))
                (dy (vector 0.0 0.0)))
            (nl-webgl--cube-coords face (+ x (nl-webgl--derivative env off 12))
                                   (+ y (nl-webgl--derivative env (+ off 1) 12))
                                   (+ z (nl-webgl--derivative env (+ off 2) 12)) dx)
            (nl-webgl--cube-coords face (+ x (nl-webgl--derivative env off 13))
                                   (+ y (nl-webgl--derivative env (+ off 1) 13))
                                   (+ z (nl-webgl--derivative env (+ off 2) 13)) dy)
            (setq lod (+ (nl-webgl--rho-lod (* n (- (aref dx 0) s)) (* n (- (aref dx 1) tt))
                                            (* n (- (aref dy 0) s)) (* n (- (aref dy 1) tt)))
                         (or bias 0.0)))))
        (nl-webgl--sample-cube d face (aref st 0) (aref st 1) lod out o)))))

;;;; Per fragment operations.

(defsubst nl-webgl--compare (func a b)
  "Apply the comparison FUNC (the low three bits of the constant) to A and B."
  (/= 0 (logand func (cond ((< a b) 1) ((= a b) 2) (t 4)))))

(defun nl-webgl--stencil-apply (stencil i side op)
  "Apply the operation OP of the stencil state SIDE to index I of STENCIL."
  (let* ((old (aref stencil i))
         (new (cond ((= op 7680) old)                        ; KEEP
                    ((= op 0) 0)                             ; ZERO
                    ((= op 7681) (max 0 (min 255 (aref side 1)))) ; REPLACE
                    ((= op 7682) (min 255 (1+ old)))         ; INCR
                    ((= op 7683) (max 0 (1- old)))           ; DECR
                    ((= op 5386) (logxor old 255))           ; INVERT
                    ((= op 34055) (logand (1+ old) 255))     ; INCR_WRAP
                    (t (logand (1- old) 255))))              ; DECR_WRAP
         (mask (logand (aref side 3) 255)))
    (aset stencil i (logior (logand old (logxor mask 255)) (logand new mask)))))

(defsubst nl-webgl--to-byte (f)
  "Return the colour component F clamped to 0..255."
  (cond ((>= f 1.0) 255) ((> f 0.0) (round (* f 255.0))) (t 0)))

(defun nl-webgl--quantized (f max)
  "Return the colour F, rounded to multiples of 1/MAX, as a byte."
  (if (= max 0) 255
    (/ (+ (* (cond ((>= f 1.0) max) ((> f 0.0) (round (* f max))) (t 0)) 255) (/ max 2))
       max)))

(defun nl-webgl--factor (f s d c sa da ca)
  "Return the blend factor F (0..255) for a channel.
S and D are the source and destination values of this channel, C the constant
one, SA, DA and CA the three alphas.  F -1 is SRC_ALPHA_SATURATE of a colour."
  (cond ((= f 1) 255)
        ((= f 0) 0)
        ((= f 770) sa)                  ; SRC_ALPHA
        ((= f 771) (- 255 sa))
        ((= f 768) s)                   ; SRC_COLOR
        ((= f 769) (- 255 s))
        ((= f 772) da)                  ; DST_ALPHA
        ((= f 773) (- 255 da))
        ((= f 774) d)                   ; DST_COLOR
        ((= f 775) (- 255 d))
        ((= f 776) (min sa (- 255 da))) ; SRC_ALPHA_SATURATE
        ((= f 32769) c)                 ; CONSTANT_COLOR
        ((= f 32770) (- 255 c))
        ((= f 32771) ca)                ; CONSTANT_ALPHA
        (t (- 255 ca))))

(defun nl-webgl--float-factor (f s d c sa da ca)
  "Like `nl-webgl--factor' for channels that are floats around 0..1."
  (cond ((= f 1) 1.0)
        ((= f 0) 0.0)
        ((= f 770) sa)
        ((= f 771) (- 1.0 sa))
        ((= f 768) s)
        ((= f 769) (- 1.0 s))
        ((= f 772) da)
        ((= f 773) (- 1.0 da))
        ((= f 774) d)
        ((= f 775) (- 1.0 d))
        ((= f 776) (min sa (- 1.0 da)))
        ((= f 32769) c)
        ((= f 32770) (- 1.0 c))
        ((= f 32771) ca)
        (t (- 1.0 ca))))

(defun nl-webgl--float-combine (eq s sf d df)
  "Blend the float channel values S and D, which are not clamped."
  (cond ((= eq 32774) (+ (* s sf) (* d df)))
        ((= eq 32778) (- (* s sf) (* d df)))
        (t (- (* d df) (* s sf)))))

(defun nl-webgl--store-float (color i out blend bits)
  "Write the fragment colour OUT to pixel I of the float buffer COLOR.
BLEND is the blend state or nil, BITS the colour mask as packed bytes.  A
texel is never changed in place: pixels may share one."
  (let ((r (float (aref out 0))) (g (float (aref out 1)))
        (b (float (aref out 2))) (a (float (aref out 3)))
        (old (aref color i)))
    (when blend
      (let ((eq (aref blend 0)) (eqa (aref blend 1))
            (fs (aref blend 2)) (fd (aref blend 3)) (fsa (aref blend 4)) (fda (aref blend 5))
            (cr (/ (aref blend 6) 255.0)) (cg (/ (aref blend 7) 255.0))
            (cb (/ (aref blend 8) 255.0)) (ca (/ (aref blend 9) 255.0))
            (dr (aref old 0)) (dg (aref old 1)) (db (aref old 2)) (da (aref old 3))
            (sa a))
        (setq r (nl-webgl--float-combine eq r (nl-webgl--float-factor fs r dr cr sa da ca)
                                         dr (nl-webgl--float-factor fd r dr cr sa da ca))
              g (nl-webgl--float-combine eq g (nl-webgl--float-factor fs g dg cg sa da ca)
                                         dg (nl-webgl--float-factor fd g dg cg sa da ca))
              b (nl-webgl--float-combine eq b (nl-webgl--float-factor fs b db cb sa da ca)
                                         db (nl-webgl--float-factor fd b db cb sa da ca))
              a (nl-webgl--float-combine
                 eqa sa (if (= fsa 776) 1.0 (nl-webgl--float-factor fsa sa da ca sa da ca))
                 da (nl-webgl--float-factor fda sa da ca sa da ca)))))
    (unless (= bits #xffffffff)
      (when (= 0 (logand bits #xff000000)) (setq r (aref old 0)))
      (when (= 0 (logand bits #xff0000)) (setq g (aref old 1)))
      (when (= 0 (logand bits #xff00)) (setq b (aref old 2)))
      (when (= 0 (logand bits #xff)) (setq a (aref old 3))))
    (aset color i (vector r g b a))))

(defsubst nl-webgl--combine (eq s sf d df)
  "Blend the channel values S and D with factors SF and DF under equation EQ."
  (let ((v (cond ((= eq 32774) (+ (* s sf) (* d df)))     ; FUNC_ADD
                 ((= eq 32778) (- (* s sf) (* d df)))     ; FUNC_SUBTRACT
                 (t (- (* d df) (* s sf))))))
    (cond ((<= v 0) 0) ((>= v 65025) 255) (t (/ (+ v 127) 255)))))

(defun nl-webgl--blend (b r g bb a dst)
  "Return the pixel of source R G BB A blended over DST with the state B."
  (let* ((eq (aref b 0)) (eqa (aref b 1))
         (fs (aref b 2)) (fd (aref b 3)) (fsa (aref b 4)) (fda (aref b 5))
         (cr (aref b 6)) (cg (aref b 7)) (cb (aref b 8)) (ca (aref b 9))
         (dr (ash dst -24)) (dg (logand (ash dst -16) 255))
         (db (logand (ash dst -8) 255)) (da (logand dst 255)))
    ;; Two at a time: NeLisp runs a longer `logior' slowly.
    (logior
     (logior
     (ash (nl-webgl--combine eq r (nl-webgl--factor fs r dr cr a da ca)
                             dr (nl-webgl--factor fd r dr cr a da ca))
          24)
     (ash (nl-webgl--combine eq g (nl-webgl--factor fs g dg cg a da ca)
                             dg (nl-webgl--factor fd g dg cg a da ca))
          16))
     (logior
     (ash (nl-webgl--combine eq bb (nl-webgl--factor fs bb db cb a da ca)
                             db (nl-webgl--factor fd bb db cb a da ca))
          8)
     (nl-webgl--combine eqa a (if (= fsa 776) 255 (nl-webgl--factor fsa a da ca a da ca))
                        da (nl-webgl--factor fda a da ca a da ca))))))

;;;; Spans.

(defun nl-webgl--span (st y xl xr)
  "Run the fragment pipeline of the state ST on pixels XL..XR-1 of GL row Y."
  (let ((left (- (aref st 32) (- xr xl))))
    (when (< left 0) (nl-webgl--fail "draw call covers too many pixels"))
    (aset st 32 left))
  (let* ((color (aref st 0))
         (depth (aref st 1))
         (stencil (aref st 2))
         (dfunc (aref st 3))
         (dwrite (aref st 4))
         (zmax (aref st 5))
         (side (aref st 6))
         (blend (aref st 7))
         (bits (aref st 8))
         (keepbits (logxor bits #xffffffff))
         (alpha (aref st 9))
         (quant (aref st 10))
         (frag (aref st 11))
         (uniforms (aref st 12))
         (out (aref st 14))
         (env (aref st 15))
         (nv (aref st 16))
         (persp (aref st 28))
         (w (aref st 19))
         (ci (+ (+ (aref st 17) (* y (aref st 18))) xl))
         (di (+ (* y w) xl))
         (dx (- (+ xl 0.5) (aref st 20)))
         (dy (- (+ y 0.5) (aref st 21)))
         (q0 (aref st 25))
         (qx (aref st 26))
         (qy (aref st 27))
         ;; Depth as a 20 bit fixed point number of depth buffer units.
         (zfix (if depth
                   (round (* 1048576.0 (+ (aref st 29) (* (aref st 30) dx)
                                          (* (aref st 31) dy))))
                 0))
         (zstep (aref st 33))
         (wx (aref st 23))
         (wrow (if persp (+ (+ (aref st 22) (* wx dx)) (* (aref st 24) dy)) 1.0))
         (row (aref st 34))
         (var (aref st 13))
         (x xl)
         (n 0))
    ;; ROW holds the varying planes at the first pixel of this span.
    (let ((k 0))
      (while (< k nv)
        (aset row k (+ (+ (aref q0 k) (* (aref qx k) dx)) (* (aref qy k) dy)))
        (setq k (1+ k))))
    (aset env 2 y)
    (while (< x xr)
      (let ((pass t)
            (z 0))
        (when depth
          (setq z (ash (+ zfix 524288) -20))
          (cond ((< z 0) (setq z 0))
                ((> z zmax) (setq z zmax))))
        (when stencil
          (let ((s (aref stencil di))
                (mask (aref side 2)))
            (unless (nl-webgl--compare (logand (aref side 0) 7)
                                       (logand (max 0 (min 255 (aref side 1))) mask)
                                       (logand s mask))
              (setq pass 'stencil))))
        (when (and (eq pass t) dfunc)
          (unless (nl-webgl--compare dfunc z (aref depth di))
            (setq pass 'depth)))
        ;; A fragment that fails changes nothing unless a stencil operation
        ;; does, and then only if the shader would not discard it.
        (when (or (eq pass t)
                  (and stencil
                       (/= (aref side (if (eq pass 'stencil) 4 5)) 7680)))
          (aset env 1 x)
          (aset env 3 z)
          (if persp
              (let* ((iw (+ wrow (* wx n)))
                     (pw (/ 1.0 iw))
                     (k 0))
                (aset env 5 iw)
                (while (< k nv)
                  (aset var k (* (+ (aref row k) (* (aref qx k) n)) pw))
                  (setq k (1+ k))))
            (let ((k 0))
              (while (< k nv)
                (aset var k (+ (aref row k) (* (aref qx k) n)))
                (setq k (1+ k)))))
          (when (funcall frag uniforms var out env)
            (if (not (eq pass t))
                (nl-webgl--stencil-apply stencil di side (aref side (if (eq pass 'stencil) 4 5)))
              (when stencil
                (nl-webgl--stencil-apply stencil di side (aref side 6)))
              (when dwrite
                (aset depth di z))
              (cond
               ((not color))
               ((eq quant 'float) (nl-webgl--store-float color ci out blend bits))
               (t
                (let ((r (nl-webgl--to-byte (aref out 0)))
                      (g (nl-webgl--to-byte (aref out 1)))
                      (b (nl-webgl--to-byte (aref out 2)))
                      (a (nl-webgl--to-byte (aref out 3)))
                      p)
                  (if blend
                      (setq p (nl-webgl--blend blend r g b a (aref color ci)))
                    (setq p (logior (logior (ash r 24) (ash g 16)) (logior (ash b 8) a))))
                  (when quant
                    ;; Without blending, round once, from the float colour.
                    (setq p (if blend
                                (logior (ash (aref (aref quant 0) (ash p -24)) 24)
                                        (ash (aref (aref quant 1) (logand (ash p -16) 255)) 16)
                                        (ash (aref (aref quant 2) (logand (ash p -8) 255)) 8)
                                        (aref (aref quant 3) (logand p 255)))
                              (logior
                               (ash (nl-webgl--quantized (aref out 0) (aref quant 4)) 24)
                               (ash (nl-webgl--quantized (aref out 1) (aref quant 5)) 16)
                               (ash (nl-webgl--quantized (aref out 2) (aref quant 6)) 8)
                               (nl-webgl--quantized (aref out 3) (aref quant 7))))))
                  (unless alpha
                    (setq p (logior p 255)))
                  (if (= bits #xffffffff)
                      (aset color ci p)
                    (aset color ci (logior (logand (aref color ci) keepbits)
                                           (logand p bits))))))))))
        (setq x (1+ x)
              n (1+ n)
              ci (1+ ci)
              di (1+ di)
              zfix (+ zfix zstep))))))

;;;; Triangles.

(defun nl-webgl--triangle (st ax ay az aw av bx by bz bw bv cx cy cz cw cv bounds cull ccw offset)
  "Rasterize one window space triangle with the state ST.
A, B and C have window coordinates X Y, depth Z in depth buffer units, W = 1/w
and the varyings in the vertex output vector V (from index 5).  BOUNDS is
\(X0 Y0 X1 Y1).  CULL is nil or the facing to drop, CCW non-nil when counter
clockwise is the front, OFFSET nil or (FACTOR . UNITS)."
  (let* ((bits (max 0 (min 8 nl-webgl-subpixel-bits)))
         (step (ash 1 (- 8 bits)))
         (grid (float (ash 1 bits)))
         (fx0 (* step (round (* grid ax)))) (fy0 (* step (round (* grid ay))))
         (fx1 (* step (round (* grid bx)))) (fy1 (* step (round (* grid by))))
         (fx2 (* step (round (* grid cx)))) (fy2 (* step (round (* grid cy))))
         (area (- (* (- fx1 fx0) (- fy2 fy0)) (* (- fx2 fx0) (- fy1 fy0)))))
    (unless (= area 0)
      (let ((front (eq (> area 0) ccw)))
        (unless (or (eq cull 'both) (eq cull (if front 'front 'back)))
          (when (< area 0)
            (let (tmp)
              (setq tmp fx1 fx1 fx2 fx2 tmp  tmp fy1 fy1 fy2 fy2 tmp
                    tmp bz bz cz cz tmp  tmp bw bw cw cw tmp  tmp bv bv cv cv tmp
                    area (- area))))
          (nl-webgl--fill st fx0 fy0 az aw av fx1 fy1 bz bw bv fx2 fy2 cz cw cv
                          area front bounds offset))))))

(defun nl-webgl--fill (st fx0 fy0 az aw av fx1 fy1 bz bw bv fx2 fy2 cz cw cv
                          area front bounds offset)
  "Fill the counter clockwise triangle of positive AREA (1/256 pixel units)."
  (let* ((x0 (/ fx0 256.0)) (y0 (/ fy0 256.0))
         (ex1 (/ (- fx1 fx0) 256.0)) (ey1 (/ (- fy1 fy0) 256.0))
         (ex2 (/ (- fx2 fx0) 256.0)) (ey2 (/ (- fy2 fy0) 256.0))
         (inv (/ 65536.0 area))
         ;; d/dx = (d1*ey2 - d2*ey1) * inv, d/dy = (d2*ex1 - d1*ex2) * inv
         (nv (aref st 16))
         (q0 (aref st 25)) (qx (aref st 26)) (qy (aref st 27))
         (persp (not (and (= aw bw) (= aw cw))))
         (env (aref st 15))
         (k 0)
         ;; The point of each pixel that decides coverage.
         (sx (if nl-webgl--sample (aref nl-webgl--sample-x nl-webgl--sample) 0))
         (sy (if nl-webgl--sample (aref nl-webgl--sample-y nl-webgl--sample) 0))
         (at-x (+ 128 sx)) (at-y (+ 128 sy))
         (ymin (max (nth 1 bounds)
                    (- (floor (- at-y (min fy0 fy1 fy2)) 256))))
         (ymax (min (1- (nth 3 bounds))
                    (floor (- (max fy0 fy1 fy2) at-y) 256)))
         (xmin (nth 0 bounds))
         (xmax (1- (nth 2 bounds))))
    (when (and (<= ymin ymax) (<= xmin xmax))
      (aset st 20 x0)
      (aset st 21 y0)
      (aset st 28 persp)
      (if persp
          (let ((d1 (- bw aw)) (d2 (- cw aw)))
            (aset st 22 aw)
            (aset st 23 (* (- (* d1 ey2) (* d2 ey1)) inv))
            (aset st 24 (* (- (* d2 ex1) (* d1 ex2)) inv)))
        (aset st 22 aw)
        (aset st 23 0.0)
        (aset st 24 0.0))
      (while (< k nv)
        (let* ((v0 (float (aref av (+ k 5))))
               (v1 (float (aref bv (+ k 5))))
               (v2 (float (aref cv (+ k 5)))))
          (when persp
            (setq v0 (* v0 aw) v1 (* v1 bw) v2 (* v2 cw)))
          (let ((d1 (- v1 v0)) (d2 (- v2 v0)))
            (aset q0 k v0)
            (aset qx k (* (- (* d1 ey2) (* d2 ey1)) inv))
            (aset qy k (* (- (* d2 ex1) (* d1 ex2)) inv))))
        (setq k (1+ k)))
      (let* ((d1 (- bz az)) (d2 (- cz az))
             (zx (* (- (* d1 ey2) (* d2 ey1)) inv))
             (zy (* (- (* d2 ex1) (* d1 ex2)) inv))
             (z0 az))
        (when offset
          (setq z0 (+ z0 (* (car offset) (max (abs zx) (abs zy))) (cdr offset)))
          (unless (< (abs z0) 1.0e9) (setq z0 (if (> z0 0) 1.0e9 -1.0e9))))
        ;; Depth is that of the sample; the rest is shaded at the centre.
        (when nl-webgl--sample
          (setq z0 (+ z0 (/ (+ (* zx (if nl-webgl-mirror-sample-depth (- sx) sx))
                               (* zy sy))
                            256.0))))
        (aset st 29 z0)
        (aset st 30 zx)
        (aset st 31 zy)
        (aset st 33 (if (< (abs zx) 1.0e9) (round (* 1048576.0 zx)) 0)))
      (aset env 5 aw)
      (aset env 6 front)
      (aset env 10 (aref st 23))
      (aset env 11 (aref st 24))
      (aset env 15 persp)
      ;; Edge i is inside where A*px + B*py + C >= 0, with the top-left rule.
      (let* ((a0 (- fy0 fy1)) (b0 (- fx1 fx0))
             (a1 (- fy1 fy2)) (b1 (- fx2 fx1))
             (a2 (- fy2 fy0)) (b2 (- fx0 fx2))
             (py (+ (* ymin 256) at-y))
             ;; Value at the centre of pixel x = 0 of the current row.
             (c0 (+ (* a0 (- at-x fx0)) (* b0 (- py fy0))
                    (if (or (> a0 0) (and (= a0 0) (> b0 0))) 0 -1)))
             (c1 (+ (* a1 (- at-x fx1)) (* b1 (- py fy1))
                    (if (or (> a1 0) (and (= a1 0) (> b1 0))) 0 -1)))
             (c2 (+ (* a2 (- at-x fx2)) (* b2 (- py fy2))
                    (if (or (> a2 0) (and (= a2 0) (> b2 0))) 0 -1)))
             (s0 (* a0 256)) (s1 (* a1 256)) (s2 (* a2 256))
             (t0 (* b0 256)) (t1 (* b1 256)) (t2 (* b2 256))
             (y ymin))
        (while (<= y ymax)
          (let ((lo xmin)
                (hi xmax))
            (cond ((> s0 0) (setq lo (max lo (- (floor c0 s0)))))
                  ((< s0 0) (setq hi (min hi (floor c0 (- s0)))))
                  ((< c0 0) (setq hi -32768)))
            (cond ((> s1 0) (setq lo (max lo (- (floor c1 s1)))))
                  ((< s1 0) (setq hi (min hi (floor c1 (- s1)))))
                  ((< c1 0) (setq hi -32768)))
            (cond ((> s2 0) (setq lo (max lo (- (floor c2 s2)))))
                  ((< s2 0) (setq hi (min hi (floor c2 (- s2)))))
                  ((< c2 0) (setq hi -32768)))
            (when (<= lo hi)
              (funcall (aref st 35) st y lo (1+ hi))))
          (setq y (1+ y)
                c0 (+ c0 t0)
                c1 (+ c1 t1)
                c2 (+ c2 t2)))))))

;;;; Lines and points.

(defun nl-webgl--flat (st w z values)
  "Make the planes of ST constant: W = 1/w, depth Z and varyings VALUES."
  (let ((nv (aref st 16))
        (env (aref st 15))
        (k 0))
    (aset st 20 0.0) (aset st 21 0.0)
    (aset st 22 w) (aset st 23 0.0) (aset st 24 0.0)
    (aset st 28 nil)
    (aset st 29 z) (aset st 30 0.0) (aset st 31 0.0) (aset st 33 0)
    (while (< k nv)
      (aset (aref st 25) k (aref values k))
      (aset (aref st 26) k 0.0)
      (aset (aref st 27) k 0.0)
      (setq k (1+ k)))
    (aset env 5 w)
    (aset env 10 0.0) (aset env 11 0.0)
    (aset env 15 nil)))

(defun nl-webgl--line (st ax ay az aw av bx by bz bw bv bounds)
  "Rasterize the width 1 line from A to B (window coordinates) with ST.
The pixel of a column (or row) is covered when its centre lies on the half
open segment, so the last pixel of a strip segment is the first of the next."
  (when nl-webgl--sample
    ;; Cover the sample by moving the line the other way.
    (let ((sx (/ (aref nl-webgl--sample-x nl-webgl--sample) 256.0))
          (sy (/ (aref nl-webgl--sample-y nl-webgl--sample) 256.0)))
      (setq ax (- ax sx) bx (- bx sx) ay (- ay sy) by (- by sy))))
  (let* ((dx (- bx ax))
         (dy (- by ay))
         (major-x (>= (abs dx) (abs dy)))
         (u0 (if major-x ax ay))
         (u1 (if major-x bx by))
         (v0 (if major-x ay ax))
         (slope (if (= u0 u1) 0.0 (/ (if major-x dy dx) (- u1 u0))))
         (first (if (< u0 u1) (ceiling (- u0 0.5)) (1+ (floor (- u1 0.5)))))
         (last (if (< u0 u1) (1- (ceiling (- u1 0.5))) (floor (- u0 0.5))))
         (nv (aref st 16))
         (values (make-vector nv 0.0))
         (env (aref st 15))
         (u first))
    (aset env 6 t)
    (unless (= u0 u1)
      (while (<= u last)
        (let* ((c (+ u 0.5))
               (tt (/ (- c u0) (- u1 u0)))
               (v (floor (+ v0 (* slope (- c u0)))))
               (x (if major-x u v))
               (y (if major-x v u)))
          (when (and (>= x (nth 0 bounds)) (< x (nth 2 bounds))
                     (>= y (nth 1 bounds)) (< y (nth 3 bounds)))
            (let ((iw (+ aw (* tt (- bw aw))))
                  (k 0))
              (while (< k nv)
                (let ((qa (* (aref av (+ k 5)) aw))
                      (qb (* (aref bv (+ k 5)) bw)))
                  (aset values k (/ (+ qa (* tt (- qb qa))) iw)))
                (setq k (1+ k)))
              (nl-webgl--flat st iw (+ az (* tt (- bz az))) values)
              (funcall (aref st 35) st y x (1+ x)))))
        (setq u (1+ u))))))

(defun nl-webgl--point (st x y z w v size bounds)
  "Rasterize a point of SIZE pixels centred on X Y with the state ST."
  ;; The centre is on the grid of the triangle vertices.
  (let ((grid (float (ash 1 nl-webgl-subpixel-bits))))
    (setq x (/ (round (* x grid)) grid)
          y (/ (round (* y grid)) grid)))
  (let* ((half (/ size 2.0))
         (cx (if nl-webgl--sample
                 (+ 0.5 (/ (aref nl-webgl--sample-x nl-webgl--sample) 256.0))
               0.5))
         (cy (if nl-webgl--sample
                 (+ 0.5 (/ (aref nl-webgl--sample-y nl-webgl--sample) 256.0))
               0.5))
         (x0 (max (nth 0 bounds) (ceiling (- x half cx))))
         (x1 (min (nth 2 bounds) (ceiling (- (+ x half) cx))))
         (y0 (max (nth 1 bounds) (ceiling (- y half cy))))
         (y1 (min (nth 3 bounds) (ceiling (- (+ y half) cy))))
         (nv (aref st 16))
         (values (make-vector nv 0.0))
         (env (aref st 15)))
    (dotimes (k nv)
      (aset values k (float (aref v (+ k 5)))))
    (nl-webgl--flat st w z values)
    (aset env 6 t)
    (aset env 7 x)
    (aset env 8 y)
    (aset env 9 size)
    (when (< x0 x1)
      (while (< y0 y1)
        (funcall (aref st 35) st y0 x0 x1)
        (setq y0 (1+ y0))))))

(provide 'nl-webgl-raster)
;;; nl-webgl-raster.el ends here
