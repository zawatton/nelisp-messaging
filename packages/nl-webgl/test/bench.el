;;; bench.el --- time two scenes of nl-webgl -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; emacs -Q --batch -L src -l test/bench.el  (or nelisp).  A spinning textured
;; cube at 400x300 (linear filtering, depth test, back face culling) and 5,000
;; small colour triangles, each timed per frame after byte compiling.

;;; Code:

(require 'nl-webgl)

(defvar nlb-antialias nil)

(defun nlb-cube-vertex (u a o _e)
  "Multiply the position by the matrix in U and pass the texture coordinate."
  (let ((x (aref a 0)) (y (aref a 1)) (z (aref a 2)))
    (dotimes (r 4)
      (aset o r (+ (* (aref u r) x) (* (aref u (+ r 4)) y) (* (aref u (+ r 8)) z)
                   (aref u (+ r 12)))))
    (aset o 5 (aref a 4))
    (aset o 6 (aref a 5))))

(defun nlb-cube-fragment (u _v o e)
  "Sample the texture."
  (nl-webgl-texture2d-varying e (aref u 16) 0 o 0)
  t)

(defun nlb-color-vertex (_u a o _e)
  "Pass position and colour."
  (dotimes (i 4) (aset o i (aref a i)) (aset o (+ 5 i) (aref a (+ 4 i)))))

(defun nlb-color-fragment (_u v o _e)
  "Write the colour."
  (aset o 0 (aref v 0)) (aset o 1 (aref v 1)) (aset o 2 (aref v 2)) (aset o 3 1.0)
  t)

(defun nlb-buffer (gl index size data)
  "Feed attribute INDEX of GL with DATA, SIZE floats per vertex."
  (nl-webgl-bind-buffer gl nl-webgl-ARRAY_BUFFER (nl-webgl-create-buffer gl))
  (nl-webgl-buffer-data gl nl-webgl-ARRAY_BUFFER (nl-webgl-float32-array data)
                        nl-webgl-STATIC_DRAW)
  (nl-webgl-enable-vertex-attrib-array gl index)
  (nl-webgl-vertex-attrib-pointer gl index size nl-webgl-FLOAT nil 0 0))

(defun nlb-matrix (angle)
  "Return a column-major perspective matrix of the cube turned by ANGLE."
  (let* ((c (cos angle)) (s (sin angle))
         (c2 (cos (* 0.6 angle))) (s2 (sin (* 0.6 angle)))
         ;; Model: rotate about y then x; view: 4 units back; frustum f = 2.4.
         (model (vector c (* s s2) (- (* s c2))  0.0 c2 s2  s (- (* c s2)) (* c c2)))
         (fx (/ 2.4 (/ 4.0 3.0))) (fy 2.4) (out (make-vector 16 0.0)))
    (dotimes (col 3)
      (let ((x (aref model (* col 3)))
            (y (aref model (+ 1 (* col 3))))
            (z (aref model (+ 2 (* col 3)))))
        (aset out (* col 4) (* fx x))
        (aset out (+ 1 (* col 4)) (* fy y))
        (aset out (+ 2 (* col 4)) (* -1.02 z))
        (aset out (+ 3 (* col 4)) (- z))))
    (aset out 14 (+ (* -1.02 -4.0) -0.202))
    (aset out 15 4.0)
    out))

(defun nlb-cube ()
  "Return a function drawing frame N of the spinning cube."
  (let* ((gl (nl-webgl-create-context 400 300 (list :antialias nlb-antialias)))
         (p (nl-webgl-program gl :attributes (list (list "p" nl-webgl-FLOAT_VEC3)
                                                   (list "uv" nl-webgl-FLOAT_VEC2))
                              :uniforms (list (list "m" nl-webgl-FLOAT_MAT4)
                                              (list "s" nl-webgl-SAMPLER_2D))
                              :varyings 2 :vertex #'nlb-cube-vertex
                              :fragment #'nlb-cube-fragment
                              :shape '(texture "s" 0)))
         (pos nil) (uv nil) (idx nil)
         (tex (nl-webgl-create-texture gl))
         (pixels (nl-webgl-uint8-array (* 64 64 4)))
         (m nil))
    (dolist (face '((0 1 2 1) (0 1 2 -1) (1 2 0 1) (1 2 0 -1) (2 0 1 1) (2 0 1 -1)))
      (let ((base (/ (length pos) 3))
            (sign (nth 3 face)))
        (dolist (corner '((-1 -1) (1 -1) (1 1) (-1 1)))
          (let ((v (vector 0 0 0)))
            (aset v (nth 2 face) sign)
            (aset v (nth 0 face) (* sign (car corner)))
            (aset v (nth 1 face) (cadr corner))
            (setq pos (append pos (append v nil))
                  uv (append uv (list (/ (1+ (car corner)) 2) (/ (1+ (cadr corner)) 2))))))
        (setq idx (append idx (list base (1+ base) (+ base 2) base (+ base 2) (+ base 3))))))
    (dotimes (i (* 64 64))
      (let ((on (= (logand (+ (/ (% i 64) 8) (/ i 512)) 1) 0)))
        (aset (nl-webgl-array-data pixels) (* i 4) (if on 230 40))
        (aset (nl-webgl-array-data pixels) (+ 1 (* i 4)) (% i 64))
        (aset (nl-webgl-array-data pixels) (+ 2 (* i 4)) (/ i 64))
        (aset (nl-webgl-array-data pixels) (+ 3 (* i 4)) 255)))
    (nl-webgl-bind-texture gl nl-webgl-TEXTURE_2D tex)
    (nl-webgl-tex-image-2d gl nl-webgl-TEXTURE_2D 0 nl-webgl-RGBA 64 64 0 nl-webgl-RGBA
                           nl-webgl-UNSIGNED_BYTE pixels)
    (nl-webgl-tex-parameteri gl nl-webgl-TEXTURE_2D nl-webgl-TEXTURE_MIN_FILTER
                             nl-webgl-LINEAR)
    (nlb-buffer gl 0 3 pos)
    (nlb-buffer gl 1 2 uv)
    (nl-webgl-bind-buffer gl nl-webgl-ELEMENT_ARRAY_BUFFER (nl-webgl-create-buffer gl))
    (nl-webgl-buffer-data gl nl-webgl-ELEMENT_ARRAY_BUFFER (nl-webgl-uint16-array idx)
                          nl-webgl-STATIC_DRAW)
    (nl-webgl-use-program gl p)
    (setq m (nl-webgl-get-uniform-location gl p "m"))
    (nl-webgl-enable gl nl-webgl-DEPTH_TEST)
    (nl-webgl-enable gl nl-webgl-CULL_FACE)
    (lambda (n)
      (nl-webgl-clear gl (logior nl-webgl-COLOR_BUFFER_BIT nl-webgl-DEPTH_BUFFER_BIT))
      (nl-webgl-uniform-matrix4fv gl m nil (nlb-matrix (+ 0.6 (* 0.1 n))))
      (nl-webgl-draw-elements gl nl-webgl-TRIANGLES 36 nl-webgl-UNSIGNED_SHORT 0)
      (unless (= (nl-webgl-get-error gl) 0) (error "GL error"))
      gl)))

(defun nlb-triangles ()
  "Return a function drawing 5,000 triangles of about 25 pixels each."
  (let* ((gl (nl-webgl-create-context 400 300 (list :antialias nlb-antialias)))
         (p (nl-webgl-program gl :attributes (list (list "p" nl-webgl-FLOAT_VEC2)
                                                   (list "c" nl-webgl-FLOAT_VEC3))
                              :varyings 4 :vertex #'nlb-color-vertex
                              :fragment #'nlb-color-fragment
                              :shape '(varying 0 3)))
         (pos nil) (col nil))
    (dotimes (i 5000)
      (let ((x (- (/ (% i 100) 50.0) 0.99))
            (y (- (/ (/ i 100) 25.0) 0.98))
            (r (/ (% i 7) 6.0)))
        (setq pos (nconc (list x y (+ x 0.035) y x (+ y 0.047)) pos)
              col (nconc (list r 0 0 0 r 0 0 0 r) col))))
    (nlb-buffer gl 0 2 pos)
    (nlb-buffer gl 1 3 col)
    (nl-webgl-use-program gl p)
    (lambda (_n)
      (nl-webgl-clear gl nl-webgl-COLOR_BUFFER_BIT)
      (nl-webgl-draw-arrays gl nl-webgl-TRIANGLES 0 15000)
      gl)))

(defun nlb-time (name draw frames)
  "Time FRAMES calls of DRAW and print the mean under NAME."
  (let ((t0 (float-time))
        (gl nil)
        (covered 0))
    (dotimes (n frames) (setq gl (funcall draw n)))
    (let ((ms (/ (* 1000.0 (- (float-time) t0)) frames))
          (v (nl-webgl-pixels gl)))
      (dotimes (i (length v)) (when (/= (aref v i) 0) (setq covered (1+ covered))))
      (princ (format "%s: %d ms per frame, %d pixels painted\n" name (round ms) covered)))))

(nl-webgl-compile)
(when (require 'bytecomp nil t)
  (dolist (f '(nlb-cube-vertex nlb-cube-fragment nlb-color-vertex nlb-color-fragment nlb-matrix))
    (byte-compile f)))
(nlb-time "cube 400x300" (nlb-cube) 5)
(nlb-time "5000 triangles 400x300" (nlb-triangles) 3)
(setq nlb-antialias t)
(nlb-time "cube 400x300 antialiased" (nlb-cube) 3)
(nlb-time "5000 triangles 400x300 antialiased" (nlb-triangles) 2)
;;; bench.el ends here
