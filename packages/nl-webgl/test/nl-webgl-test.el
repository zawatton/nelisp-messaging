;;; nl-webgl-test.el --- tests of nl-webgl -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; The expected values are areas counted by hand, the formulas of the OpenGL
;; ES 2.0 and WebGL 1 specifications worked out in the comments, or error codes
;; that the specification names.  tools/webgl-compare.sh checks pixels against
;; a browser.

;;; Code:

(require 'ert)
(require 'nl-webgl)

;;;; Helpers.

(defun nwt-context (w h &rest attributes)
  "Return a W by H context with ATTRIBUTES."
  (nl-webgl-create-context w h attributes))

(defun nwt-flat (gl)
  "Return a program that paints uniform \"color\" at attribute \"p\"."
  (nl-webgl-program gl :attributes (list (list "p" nl-webgl-FLOAT_VEC4))
                    :uniforms (list (list "color" nl-webgl-FLOAT_VEC4))
                    :vertex (lambda (_u a o _e) (dotimes (i 4) (aset o i (aref a i))))
                    :fragment (lambda (u _v o _e) (dotimes (i 4) (aset o i (aref u i))) t)))

(defun nwt-smooth (gl)
  "Return a program with attributes position and colour, interpolating colour."
  (nl-webgl-program gl :attributes (list (list "p" nl-webgl-FLOAT_VEC4)
                                         (list "c" nl-webgl-FLOAT_VEC4))
                    :varyings 4
                    :vertex (lambda (_u a o _e)
                              (dotimes (i 4) (aset o i (aref a i)) (aset o (+ 5 i) (aref a (+ 4 i)))))
                    :fragment (lambda (_u v o _e) (dotimes (i 4) (aset o i (aref v i))) t)))

(defun nwt-attribute (gl index size data)
  "Feed attribute INDEX of GL with the floats DATA, SIZE per vertex."
  (let ((b (nl-webgl-create-buffer gl)))
    (nl-webgl-bind-buffer gl nl-webgl-ARRAY_BUFFER b)
    (nl-webgl-buffer-data gl nl-webgl-ARRAY_BUFFER (nl-webgl-float32-array data)
                          nl-webgl-STATIC_DRAW)
    (nl-webgl-enable-vertex-attrib-array gl index)
    (nl-webgl-vertex-attrib-pointer gl index size nl-webgl-FLOAT nil 0 0)
    b))

(defun nwt-use (gl program &optional color)
  "Use PROGRAM of GL and set its \"color\" uniform to COLOR."
  (nl-webgl-use-program gl program)
  (when color
    (nl-webgl-uniform4fv gl (nl-webgl-get-uniform-location gl program "color") color)))

(defun nwt-pixel (gl x y)
  "Return (R G B A) of the pixel X, Y of GL, counted from the lower left."
  (let ((out (nl-webgl-uint8-array 4)))
    (nl-webgl-read-pixels gl x y 1 1 nl-webgl-RGBA nl-webgl-UNSIGNED_BYTE out)
    (append (nl-webgl-array-data out) nil)))

(defun nwt-count (gl predicate)
  "Count the pixels of the drawing buffer of GL whose value satisfies PREDICATE."
  (let ((n 0)
        (v (nl-webgl-pixels gl)))
    (dotimes (i (length v))
      (when (funcall predicate (aref v i)) (setq n (1+ n))))
    n))

(defconst nwt-quad '(-1 -1  1 -1  -1 1  1 1) "A full triangle strip.")

;;;; Context, buffers, errors.

(ert-deftest nl-webgl-test-context ()
  (let ((gl (nwt-context 5 3)))
    (should (= (nl-webgl-drawing-buffer-width gl) 5))
    (should (= (length (nl-webgl-pixels gl)) 15))
    (should (equal (nl-webgl-get-parameter gl nl-webgl-VIEWPORT) [0 0 5 3]))
    (let ((a (nl-webgl-get-context-attributes gl)))
      (should (plist-get a :alpha))
      (should (plist-get a :depth))
      (should-not (plist-get a :stencil))
      (should (plist-get a :premultiplied-alpha))
      (should-not (plist-get a :preserve-drawing-buffer)))
    (should (= (nl-webgl-get-error gl) nl-webgl-NO_ERROR))
    (should-error (nl-webgl-create-context 0 4) :type 'nl-webgl-error)
    (should-error (nl-webgl-create-context 100000 100000) :type 'nl-webgl-error)
    (should-error (nl-webgl-clear 'nothing 0) :type 'nl-webgl-error)))

(ert-deftest nl-webgl-test-errors-are-flags ()
  (let ((gl (nwt-context 4 4)))
    (nl-webgl-enable gl 1234)
    (nl-webgl-viewport gl 0 0 -1 1)
    (nl-webgl-enable gl 4321)
    ;; Each code is recorded once and reported once.
    (should (= (nl-webgl-get-error gl) nl-webgl-INVALID_ENUM))
    (should (= (nl-webgl-get-error gl) nl-webgl-INVALID_VALUE))
    (should (= (nl-webgl-get-error gl) nl-webgl-NO_ERROR))
    (nl-webgl-draw-arrays gl nl-webgl-TRIANGLES 0 3)
    (should (= (nl-webgl-get-error gl) nl-webgl-INVALID_OPERATION))
    (nl-webgl-clear gl 1)
    (should (= (nl-webgl-get-error gl) nl-webgl-INVALID_VALUE))
    (nl-webgl-blend-func gl nl-webgl-CONSTANT_COLOR nl-webgl-CONSTANT_ALPHA)
    (should (= (nl-webgl-get-error gl) nl-webgl-INVALID_OPERATION))
    (nl-webgl-depth-range gl 1 0)
    (should (= (nl-webgl-get-error gl) nl-webgl-INVALID_OPERATION))))

(ert-deftest nl-webgl-test-buffers ()
  (let* ((gl (nwt-context 4 4))
         (b (nl-webgl-create-buffer gl)))
    (should-not (nl-webgl-is-buffer gl b))
    (nl-webgl-bind-buffer gl nl-webgl-ARRAY_BUFFER b)
    (should (nl-webgl-is-buffer gl b))
    (nl-webgl-buffer-data gl nl-webgl-ARRAY_BUFFER (nl-webgl-float32-array '(1.0 -2.0))
                          nl-webgl-DYNAMIC_DRAW)
    (should (= (nl-webgl-get-buffer-parameter gl nl-webgl-ARRAY_BUFFER nl-webgl-BUFFER_SIZE) 8))
    ;; IEEE 754: 1.0 is 3f800000, -2.0 is c0000000, little endian.
    (should (equal (nl-webgl--view b nl-webgl-UNSIGNED_BYTE) [0 0 128 63 0 0 0 192]))
    (nl-webgl-buffer-sub-data gl nl-webgl-ARRAY_BUFFER 4 (nl-webgl-float32-array '(0.5)))
    (should (equal (nl-webgl--view b nl-webgl-FLOAT) [1.0 0.5]))
    (nl-webgl-buffer-sub-data gl nl-webgl-ARRAY_BUFFER 1 (nl-webgl-uint8-array '(7)))
    (should (equal (nl-webgl--view b nl-webgl-UNSIGNED_BYTE) [0 7 128 63 0 0 0 63]))
    (nl-webgl-buffer-sub-data gl nl-webgl-ARRAY_BUFFER 6 (nl-webgl-float32-array '(1)))
    (should (= (nl-webgl-get-error gl) nl-webgl-INVALID_VALUE))
    (nl-webgl-bind-buffer gl nl-webgl-ELEMENT_ARRAY_BUFFER b)
    (should (= (nl-webgl-get-error gl) nl-webgl-INVALID_OPERATION))
    (nl-webgl-buffer-data gl nl-webgl-ARRAY_BUFFER (ash 1 40) nl-webgl-STATIC_DRAW)
    (should (= (nl-webgl-get-error gl) nl-webgl-OUT_OF_MEMORY))
    (nl-webgl-delete-buffer gl b)
    (should-not (nl-webgl-get-parameter gl nl-webgl-ARRAY_BUFFER_BINDING))))

(ert-deftest nl-webgl-test-float-bits ()
  ;; IEEE 754 single precision.
  (should (= (nl-webgl--float-bits 1.0) #x3f800000))
  (should (= (nl-webgl--float-bits -0.0) #x80000000))
  (should (= (nl-webgl--float-bits 0.1) #x3dcccccd))
  (should (= (nl-webgl--float-bits 1.0e39) #x7f800000))
  (should (= (nl-webgl--float-bits (nl-webgl--scale 1.0 -149)) 1))
  (should (= (nl-webgl--bits-float #x40490fdb) 3.1415927410125732)))

(ert-deftest nl-webgl-test-attributes-and-ranges ()
  (let* ((gl (nwt-context 4 4))
         (p (nwt-flat gl)))
    (nwt-use gl p [1 1 1 1])
    (nwt-attribute gl 0 2 nwt-quad)
    (nl-webgl-draw-arrays gl nl-webgl-TRIANGLE_STRIP 0 5)
    (should (= (nl-webgl-get-error gl) nl-webgl-INVALID_OPERATION))
    (nl-webgl-vertex-attrib-pointer gl 0 5 nl-webgl-FLOAT nil 0 0)
    (should (= (nl-webgl-get-error gl) nl-webgl-INVALID_VALUE))
    (nl-webgl-vertex-attrib-pointer gl 0 2 nl-webgl-FLOAT nil 2 0)
    (should (= (nl-webgl-get-error gl) nl-webgl-INVALID_OPERATION))
    (should (= (nl-webgl-get-vertex-attrib gl 0 nl-webgl-VERTEX_ATTRIB_ARRAY_SIZE) 2))
    (nl-webgl-draw-arrays gl nl-webgl-TRIANGLE_STRIP -1 4)
    (should (= (nl-webgl-get-error gl) nl-webgl-INVALID_VALUE))
    (nl-webgl-draw-elements gl nl-webgl-TRIANGLES 3 nl-webgl-UNSIGNED_SHORT 0)
    (should (= (nl-webgl-get-error gl) nl-webgl-INVALID_OPERATION))
    (should (= (nwt-count gl (lambda (v) (/= v 0))) 0))))

;;;; Clear, viewport, scissor, masks.

(ert-deftest nl-webgl-test-clear-scissor-mask ()
  (let ((gl (nwt-context 4 4)))
    (nl-webgl-clear-color gl 1 0.5 0 1)
    (nl-webgl-clear gl nl-webgl-COLOR_BUFFER_BIT)
    ;; 0.5 * 255 = 127.5, rounded to the even 128.
    (should (equal (nwt-pixel gl 0 0) '(255 128 0 255)))
    (nl-webgl-enable gl nl-webgl-SCISSOR_TEST)
    (nl-webgl-scissor gl 1 2 2 1)
    (nl-webgl-color-mask gl nil nil t nil)
    (nl-webgl-clear-color gl 0 0 1 0)
    (nl-webgl-clear gl nl-webgl-COLOR_BUFFER_BIT)
    (should (= (nwt-count gl (lambda (v) (= v #xff80ffff))) 2))
    (should (equal (nwt-pixel gl 1 2) '(255 128 255 255)))
    (should (equal (nwt-pixel gl 1 1) '(255 128 0 255)))
    ;; Row 2 from the bottom is row 1 of the picture.
    (should (= (aref (nl-webgl-pixels gl) 5) #xff80ffff))))

(ert-deftest nl-webgl-test-present ()
  (let ((gl (nwt-context 1 1)))
    ;; Premultiplied (64, 0, 0, 128) shows as straight 64*255/128 = 127.5 -> 128.
    (nl-webgl-clear-color gl 0.251 0 0 0.502)
    (nl-webgl-clear gl nl-webgl-COLOR_BUFFER_BIT)
    (should (= (aref (nl-webgl-present gl) 0) #x80000080))
    (should (= (aref (nl-webgl-pixels gl) 0) 0))))

;;;; Rasterization.

(ert-deftest nl-webgl-test-quad-has-no-holes-or-doubles ()
  ;; A fan around a point inside, on exact pixel boundaries and not: with
  ;; additive blending every pixel must be painted exactly once.
  (let* ((gl (nwt-context 17 13))
         (p (nwt-flat gl)))
    (nl-webgl-enable gl nl-webgl-BLEND)
    (nl-webgl-blend-func gl nl-webgl-ONE nl-webgl-ONE)
    (nwt-use gl p [0.2 0.2 0.2 0.2])
    (dolist (center '((0 0) (0.1234 -0.577) (-0.05882352941 0.0769230769)))
      (nl-webgl-clear gl nl-webgl-COLOR_BUFFER_BIT)
      (nwt-attribute gl 0 2 (append center '(-1 -1  0 -1  1 -1  1 0  1 1  -0.3 1  -1 1  -1 0.2  -1 -1)))
      (nl-webgl-draw-arrays gl nl-webgl-TRIANGLE_FAN 0 10)
      (should (= (nwt-count gl (lambda (v) (= v #x33333333))) (* 17 13))))))

(ert-deftest nl-webgl-test-tie-rule ()
  ;; Edges through pixel centres: the left and bottom edges belong to the
  ;; square, the right and top ones do not, so 2x2 pixels from (1,1).
  (let* ((gl (nwt-context 4 4))
         (p (nwt-flat gl)))
    (nwt-use gl p [1 1 1 1])
    (nwt-attribute gl 0 2 '(-0.25 -0.25  0.75 -0.25  -0.25 0.75  0.75 0.75))
    (nl-webgl-draw-arrays gl nl-webgl-TRIANGLE_STRIP 0 4)
    (should (= (nwt-count gl (lambda (v) (/= v 0))) 4))
    (should (equal (nwt-pixel gl 1 1) '(255 255 255 255)))
    (should (equal (nwt-pixel gl 2 2) '(255 255 255 255)))
    (should (equal (nwt-pixel gl 3 1) '(0 0 0 0)))))

(ert-deftest nl-webgl-test-culling ()
  (let* ((gl (nwt-context 4 4))
         (p (nwt-flat gl)))
    (nwt-use gl p [1 1 1 1])
    ;; Counter clockwise in GL coordinates, the lower right half.
    (nwt-attribute gl 0 2 '(-1 -1  1 -1  1 1))
    (nl-webgl-enable gl nl-webgl-CULL_FACE)
    (nl-webgl-cull-face gl nl-webgl-FRONT)
    (nl-webgl-draw-arrays gl nl-webgl-TRIANGLES 0 3)
    (should (= (nwt-count gl (lambda (v) (/= v 0))) 0))
    (nl-webgl-front-face gl nl-webgl-CW)
    (nl-webgl-draw-arrays gl nl-webgl-TRIANGLES 0 3)
    ;; The diagonal belongs to one side only: 6 or 10 of the 16 pixels.
    (should (memq (nwt-count gl (lambda (v) (/= v 0))) '(6 10)))))

(ert-deftest nl-webgl-test-clipping-and-huge-coordinates ()
  (let* ((gl (nwt-context 8 8))
         (p (nwt-flat gl)))
    (nwt-use gl p [1 1 1 1])
    (nwt-attribute gl 0 4 '(-1.0e7 -1.0e7 0 1  1.0e7 -1.0e7 0 1  0 1.0e7 0 1))
    (nl-webgl-draw-arrays gl nl-webgl-TRIANGLES 0 3)
    (should (= (nwt-count gl (lambda (v) (/= v 0))) 64))
    (nl-webgl-clear gl nl-webgl-COLOR_BUFFER_BIT)
    ;; z = 3w is beyond the far plane, w < 0 behind the eye.
    (nwt-attribute gl 0 4 '(-1 -1 3 1  1 -1 3 1  0 1 3 1  -1 -1 0 -1  1 -1 0 -1  0 1 0 -1))
    (nl-webgl-draw-arrays gl nl-webgl-TRIANGLES 0 6)
    (should (= (nwt-count gl (lambda (v) (/= v 0))) 0))
    (nwt-attribute gl 0 4 (list 0.0e+NaN 0 0 1  1.0e+INF 0 0 1  0 1 0 1))
    (nl-webgl-draw-arrays gl nl-webgl-TRIANGLES 0 3)
    (should (= (nl-webgl-get-error gl) nl-webgl-NO_ERROR))))

(ert-deftest nl-webgl-test-lines-and-points ()
  (let* ((gl (nwt-context 8 8))
         (p (nwt-flat gl)))
    (nwt-use gl p [1 1 1 1])
    ;; From centre of pixel 1 to centre of pixel 6: the last one is left out.
    (nwt-attribute gl 0 2 '(-0.625 0.125  0.625 0.125))
    (nl-webgl-draw-arrays gl nl-webgl-LINES 0 2)
    (should (= (nwt-count gl (lambda (v) (/= v 0))) 5))
    (nl-webgl-clear gl nl-webgl-COLOR_BUFFER_BIT)
    ;; A loop around the 4 by 4 square of centres paints each border pixel once.
    (nwt-attribute gl 0 2 '(-0.625 -0.625  0.625 -0.625  0.625 0.625  -0.625 0.625))
    (nl-webgl-draw-arrays gl nl-webgl-LINE_LOOP 0 4)
    (should (= (nwt-count gl (lambda (v) (/= v 0))) 20))
    (nl-webgl-clear gl nl-webgl-COLOR_BUFFER_BIT)
    (let ((q (nl-webgl-program gl :attributes (list (list "p" nl-webgl-FLOAT_VEC4))
                               :vertex (lambda (_u a o _e)
                                         (dotimes (i 4) (aset o i (aref a i)))
                                         (aset o 4 3.0))
                               :fragment (lambda (_u _v o env)
                                           (aset o 0 (nl-webgl-point-coord-x env))
                                           (aset o 1 (nl-webgl-point-coord-y env))
                                           (aset o 2 0.0) (aset o 3 1.0) t))))
      (nl-webgl-use-program gl q)
      (nwt-attribute gl 0 2 '(0.125 0.125))
      (nl-webgl-draw-arrays gl nl-webgl-POINTS 0 1)
      (should (= (nwt-count gl (lambda (v) (/= v 0))) 9))
      ;; Centre pixel (4,4): point coord (0.5, 0.5); upper left (3,5): (1/6, 1/6).
      (should (equal (nwt-pixel gl 4 4) '(128 128 0 255)))
      (should (<= (abs (- (car (nwt-pixel gl 3 5)) 42.5)) 0.5)))))

(ert-deftest nl-webgl-test-perspective-interpolation ()
  ;; Two vertices at x = -1 with w = 1 and two at x = 1 with w = 3, colour 0 to
  ;; 1.  At window fraction s the value is (s/3) / ((1-s) + s/3).
  (let* ((gl (nwt-context 8 2))
         (p (nwt-smooth gl)))
    (nl-webgl-use-program gl p)
    (nwt-attribute gl 0 4 '(-1 -1 0 1  3 -3 0 3  -1 1 0 1  3 3 0 3))
    (nwt-attribute gl 1 4 '(0 0 0 1  1 0 0 1  0 0 0 1  1 0 0 1))
    (nl-webgl-draw-arrays gl nl-webgl-TRIANGLE_STRIP 0 4)
    (dotimes (x 8)
      (let* ((s (/ (+ x 0.5) 8))
             (want (round (* 255 (/ (/ s 3) (+ (- 1 s) (/ s 3)))))))
        (should (<= (abs (- (car (nwt-pixel gl x 0)) want)) 1))))))

;;;; Depth, stencil, blending.

(ert-deftest nl-webgl-test-depth ()
  (let* ((gl (nwt-context 4 4))
         (p (nwt-flat gl)))
    (nl-webgl-enable gl nl-webgl-DEPTH_TEST)
    (nwt-use gl p [1 0 0 1])
    (nwt-attribute gl 0 3 '(-1 -1 0  1 -1 0  -1 1 0  1 1 0))
    (nl-webgl-draw-arrays gl nl-webgl-TRIANGLE_STRIP 0 4)
    (nwt-use gl p [0 1 0 1])
    ;; The same depth fails LESS, passes LEQUAL.
    (nl-webgl-draw-arrays gl nl-webgl-TRIANGLE_STRIP 0 4)
    (should (equal (nwt-pixel gl 2 2) '(255 0 0 255)))
    (nl-webgl-depth-func gl nl-webgl-LEQUAL)
    (nl-webgl-draw-arrays gl nl-webgl-TRIANGLE_STRIP 0 4)
    (should (equal (nwt-pixel gl 2 2) '(0 255 0 255)))
    ;; A polygon offset of one unit towards the eye passes LESS.
    (nl-webgl-depth-func gl nl-webgl-LESS)
    (nl-webgl-enable gl nl-webgl-POLYGON_OFFSET_FILL)
    (nl-webgl-polygon-offset gl 0 -1)
    (nwt-use gl p [0 0 1 1])
    (nl-webgl-draw-arrays gl nl-webgl-TRIANGLE_STRIP 0 4)
    (should (equal (nwt-pixel gl 2 2) '(0 0 255 255)))))

(ert-deftest nl-webgl-test-stencil-ops ()
  (let* ((gl (nwt-context 2 2 :stencil t))
         (p (nwt-flat gl)))
    (nwt-use gl p [1 1 1 1])
    (nwt-attribute gl 0 2 nwt-quad)
    (nl-webgl-enable gl nl-webgl-STENCIL_TEST)
    (cl-flet ((value () (aref (nl-webgl--context-stencil gl) 0))
              (draw (op)
                (nl-webgl-stencil-op gl nl-webgl-KEEP nl-webgl-KEEP op)
                (nl-webgl-draw-arrays gl nl-webgl-TRIANGLE_STRIP 0 4)))
      (nl-webgl-stencil-func gl nl-webgl-ALWAYS 200 255)
      (draw nl-webgl-REPLACE) (should (= (value) 200))
      (draw nl-webgl-INCR) (should (= (value) 201))
      (draw nl-webgl-INVERT) (should (= (value) 54))
      (draw nl-webgl-DECR) (should (= (value) 53))
      (draw nl-webgl-ZERO) (should (= (value) 0))
      (draw nl-webgl-DECR) (should (= (value) 0))
      (draw nl-webgl-DECR_WRAP) (should (= (value) 255))
      (draw nl-webgl-INCR) (should (= (value) 255))
      (draw nl-webgl-INCR_WRAP) (should (= (value) 0))
      (nl-webgl-stencil-mask gl #x0f)
      (draw nl-webgl-INVERT) (should (= (value) #x0f)))))

(ert-deftest nl-webgl-test-discard ()
  (let* ((gl (nwt-context 4 1 :stencil t))
         (p (nl-webgl-program gl :attributes (list (list "p" nl-webgl-FLOAT_VEC4))
                              :vertex (lambda (_u a o _e) (dotimes (i 4) (aset o i (aref a i))))
                              :fragment (lambda (_u _v o env)
                                          (dotimes (i 4) (aset o i 1.0))
                                          (< (nl-webgl-frag-coord-x env) 2.0)))))
    (nl-webgl-use-program gl p)
    (nwt-attribute gl 0 2 nwt-quad)
    (nl-webgl-enable gl nl-webgl-STENCIL_TEST)
    (nl-webgl-enable gl nl-webgl-DEPTH_TEST)
    (nl-webgl-stencil-op gl nl-webgl-KEEP nl-webgl-KEEP nl-webgl-INCR)
    (nl-webgl-draw-arrays gl nl-webgl-TRIANGLE_STRIP 0 4)
    (should (equal (append (nl-webgl--context-stencil gl) nil) '(1 1 0 0)))
    (should (< (aref (nl-webgl--context-depth gl) 0) #xffffff))
    (should (= (aref (nl-webgl--context-depth gl) 3) #xffffff))))

(ert-deftest nl-webgl-test-blend-equations ()
  ;; Destination (51,102,153,204), source (255,128,0,102), factors
  ;; SRC_ALPHA, ONE_MINUS_SRC_ALPHA = 102, 153.  FUNC_ADD:
  ;; r = (255*102 + 51*153)/255 = 132.6 -> 133, g = (128*102+102*153)/255 =
  ;; 112.4 -> 112, b = 153*153/255 = 91.8 -> 92, a = (102*102+204*153)/255 = 163.2 -> 163.
  (let* ((gl (nwt-context 1 1))
         (p (nwt-flat gl)))
    (nwt-use gl p (vector 1.0 (/ 128 255.0) 0.0 0.4))
    (nwt-attribute gl 0 2 nwt-quad)
    (nl-webgl-enable gl nl-webgl-BLEND)
    (nl-webgl-blend-func gl nl-webgl-SRC_ALPHA nl-webgl-ONE_MINUS_SRC_ALPHA)
    (cl-flet ((blend (equation)
                (nl-webgl-clear-color gl 0.2 0.4 0.6 0.8)
                (nl-webgl-clear gl nl-webgl-COLOR_BUFFER_BIT)
                (nl-webgl-blend-equation gl equation)
                (nl-webgl-draw-arrays gl nl-webgl-TRIANGLE_STRIP 0 4)
                (nwt-pixel gl 0 0)))
      (should (equal (blend nl-webgl-FUNC_ADD) '(133 112 92 163)))
      ;; SUBTRACT: (255*102 - 51*153)/255 = 71.4; (128*102-102*153)<0; 0; (102*102-204*153)<0.
      (should (equal (blend nl-webgl-FUNC_SUBTRACT) '(71 0 0 0)))
      ;; REVERSE: <0; (102*153-128*102)/255 = 10; 91.8; (204*153-102*102)/255 = 81.6.
      (should (equal (blend nl-webgl-FUNC_REVERSE_SUBTRACT) '(0 10 92 82))))))

(ert-deftest nl-webgl-test-no-alpha-channel ()
  (let ((gl (nwt-context 2 2 :alpha nil)))
    (nl-webgl-clear gl nl-webgl-COLOR_BUFFER_BIT)
    (should (equal (nwt-pixel gl 0 0) '(0 0 0 255)))
    (should (= (nl-webgl-get-parameter gl nl-webgl-ALPHA_BITS) 0))))

;;;; Textures.

(defun nwt-texture (gl w h pixels &rest params)
  "Return a bound RGBA texture of GL from PIXELS, with PARAMS (NAME VALUE ...)."
  (let ((tex (nl-webgl-create-texture gl)))
    (nl-webgl-bind-texture gl nl-webgl-TEXTURE_2D tex)
    (nl-webgl-tex-image-2d gl nl-webgl-TEXTURE_2D 0 nl-webgl-RGBA w h 0 nl-webgl-RGBA
                           nl-webgl-UNSIGNED_BYTE (and pixels (nl-webgl-uint8-array pixels)))
    (while params
      (nl-webgl-tex-parameteri gl nl-webgl-TEXTURE_2D (car params) (cadr params))
      (setq params (cddr params)))
    tex))

(defun nwt-sample (gl s tt &optional lod)
  "Return the bytes sampled from unit 0 of GL at S, TT."
  (let ((out (make-vector 4 0.0))
        (env (vector gl)))
    (nl-webgl-texture2d env 0 s tt out 0 lod)
    (mapcar (lambda (v) (round (* v 255))) (append out nil))))

(ert-deftest nl-webgl-test-wrap-and-filter ()
  (let* ((gl (nwt-context 1 1))
         (n nl-webgl-NEAREST))
    (nwt-texture gl 2 1 '(0 0 0 255  200 100 50 255)
                 nl-webgl-TEXTURE_MIN_FILTER n nl-webgl-TEXTURE_MAG_FILTER n)
    (should (equal (nwt-sample gl 1.25 0.5) '(0 0 0 255)))
    (nl-webgl-tex-parameteri gl nl-webgl-TEXTURE_2D nl-webgl-TEXTURE_WRAP_S
                             nl-webgl-MIRRORED_REPEAT)
    (should (equal (nwt-sample gl 1.25 0.5) '(200 100 50 255)))
    (nl-webgl-tex-parameteri gl nl-webgl-TEXTURE_2D nl-webgl-TEXTURE_WRAP_S
                             nl-webgl-CLAMP_TO_EDGE)
    (should (equal (nwt-sample gl -3.0 0.5) '(0 0 0 255)))
    (nl-webgl-tex-parameteri gl nl-webgl-TEXTURE_2D nl-webgl-TEXTURE_MAG_FILTER
                             nl-webgl-LINEAR)
    ;; Half way between the two texel centres.
    (should (equal (nwt-sample gl 0.5 0.5) '(100 50 25 255)))
    (should (equal (nwt-sample gl 0.0e+NaN 0.5) '(0 0 0 255)))))

(ert-deftest nl-webgl-test-completeness-and-npot ()
  (let* ((gl (nwt-context 1 1))
         (white (make-list (* 3 3 4) 255)))
    (nwt-texture gl 3 3 white)
    ;; NPOT with the default mipmap filter and REPEAT reads black.
    (should (equal (nwt-sample gl 0.5 0.5) '(0 0 0 255)))
    (nl-webgl-tex-parameteri gl nl-webgl-TEXTURE_2D nl-webgl-TEXTURE_MIN_FILTER
                             nl-webgl-LINEAR)
    (should (equal (nwt-sample gl 0.5 0.5) '(0 0 0 255)))
    (nl-webgl-tex-parameteri gl nl-webgl-TEXTURE_2D nl-webgl-TEXTURE_WRAP_S
                             nl-webgl-CLAMP_TO_EDGE)
    (nl-webgl-tex-parameteri gl nl-webgl-TEXTURE_2D nl-webgl-TEXTURE_WRAP_T
                             nl-webgl-CLAMP_TO_EDGE)
    (should (equal (nwt-sample gl 0.5 0.5) '(255 255 255 255)))
    (nl-webgl-generate-mipmap gl nl-webgl-TEXTURE_2D)
    (should (= (nl-webgl-get-error gl) nl-webgl-INVALID_OPERATION))
    (nl-webgl-tex-image-2d gl nl-webgl-TEXTURE_2D 1 nl-webgl-RGBA 3 3 0 nl-webgl-RGBA
                           nl-webgl-UNSIGNED_BYTE nil)
    (should (= (nl-webgl-get-error gl) nl-webgl-INVALID_VALUE))
    (nl-webgl-tex-image-2d gl nl-webgl-TEXTURE_2D 0 nl-webgl-RGBA 2 2 0 nl-webgl-RGB
                           nl-webgl-UNSIGNED_BYTE nil)
    (should (= (nl-webgl-get-error gl) nl-webgl-INVALID_OPERATION))
    (nl-webgl-tex-image-2d gl nl-webgl-TEXTURE_2D 0 nl-webgl-RGBA 100000 100000 0
                           nl-webgl-RGBA nl-webgl-UNSIGNED_BYTE nil)
    (should (= (nl-webgl-get-error gl) nl-webgl-INVALID_VALUE))
    (nl-webgl-tex-image-2d gl nl-webgl-TEXTURE_2D 0 nl-webgl-RGBA 8 8 0 nl-webgl-RGBA
                           nl-webgl-UNSIGNED_BYTE (nl-webgl-uint8-array 16))
    (should (= (nl-webgl-get-error gl) nl-webgl-INVALID_OPERATION))))

(ert-deftest nl-webgl-test-mipmap ()
  ;; Four texels 0, 100, 200, 255 average to (555+2)/4 = 139.
  (let ((gl (nwt-context 1 1)))
    (nwt-texture gl 2 2 '(0 0 0 0  100 100 100 100  200 200 200 200  255 255 255 255)
                 nl-webgl-TEXTURE_MIN_FILTER nl-webgl-NEAREST_MIPMAP_NEAREST
                 nl-webgl-TEXTURE_MAG_FILTER nl-webgl-NEAREST)
    (nl-webgl-generate-mipmap gl nl-webgl-TEXTURE_2D)
    (should (equal (nwt-sample gl 0.25 0.25 1.0) '(139 139 139 139)))
    (should (equal (nwt-sample gl 0.25 0.25 -1.0) '(0 0 0 0)))
    (nl-webgl-tex-parameteri gl nl-webgl-TEXTURE_2D nl-webgl-TEXTURE_MIN_FILTER
                             nl-webgl-NEAREST_MIPMAP_LINEAR)
    ;; Half way between level 0 (0) and level 1 (139).
    (should (equal (nwt-sample gl 0.25 0.25 0.5) '(70 70 70 70)))))

(ert-deftest nl-webgl-test-formats-and-pixel-store ()
  (let ((gl (nwt-context 1 1))
        (tex nil))
    (setq tex (nl-webgl-create-texture gl))
    (nl-webgl-bind-texture gl nl-webgl-TEXTURE_2D tex)
    (cl-flet ((texels (format type data &optional (w 1) (h 1))
                (nl-webgl-tex-image-2d gl nl-webgl-TEXTURE_2D 0 format w h 0 format type data)
                (append (aref (aref (aref (nl-webgl--texture-faces tex) 0) 0) 4) nil)))
      (should (equal (texels nl-webgl-LUMINANCE nl-webgl-UNSIGNED_BYTE (nl-webgl-uint8-array '(16)))
                     (list #x101010ff)))
      (should (equal (texels nl-webgl-ALPHA nl-webgl-UNSIGNED_BYTE (nl-webgl-uint8-array '(16)))
                     (list #x10)))
      ;; 5:6:5 full scale is white; red 16 of 31 expands to 132.
      (should (equal (texels nl-webgl-RGB nl-webgl-UNSIGNED_SHORT_5_6_5
                             (nl-webgl-uint16-array '(#x8000)))
                     (list #x840000ff)))
      (should (equal (texels nl-webgl-RGBA nl-webgl-UNSIGNED_SHORT_5_5_5_1
                             (nl-webgl-uint16-array '(#xffff)))
                     (list #xffffffff)))
      (nl-webgl-pixel-storei gl nl-webgl-UNPACK_PREMULTIPLY_ALPHA_WEBGL t)
      (nl-webgl-pixel-storei gl nl-webgl-UNPACK_FLIP_Y_WEBGL t)
      ;; Rows of 1 RGB texel padded to 4 bytes, flipped.
      (should (equal (texels nl-webgl-RGB nl-webgl-UNSIGNED_BYTE
                             (nl-webgl-uint8-array '(1 2 3 0 4 5 6)) 1 2)
                     (list #x040506ff #x010203ff)))
      (should (equal (texels nl-webgl-RGBA nl-webgl-UNSIGNED_BYTE
                             (nl-webgl-uint8-array '(255 100 0 128)))
                     ;; 255*128/255 = 128, 100*128/255 = 50.2.
                     (list #x80320080)))
      (nl-webgl-tex-image-2d gl nl-webgl-TEXTURE_2D 0 nl-webgl-RGBA nl-webgl-RGBA
                             nl-webgl-UNSIGNED_BYTE (nl-webgl-image 1 2 [#x11223344 #x55667788]))
      (should (= (length (aref (aref (aref (nl-webgl--texture-faces tex) 0) 0) 4)) 2)))))

;;;; Framebuffers.

(ert-deftest nl-webgl-test-framebuffer-completeness ()
  (let* ((gl (nwt-context 4 4))
         (fb (nl-webgl-create-framebuffer gl))
         (rb (nl-webgl-create-renderbuffer gl))
         (db (nl-webgl-create-renderbuffer gl))
         (status (lambda () (nl-webgl-check-framebuffer-status gl nl-webgl-FRAMEBUFFER))))
    (nl-webgl-bind-framebuffer gl nl-webgl-FRAMEBUFFER fb)
    (should (= (funcall status) nl-webgl-FRAMEBUFFER_INCOMPLETE_MISSING_ATTACHMENT))
    (nl-webgl-clear gl nl-webgl-COLOR_BUFFER_BIT)
    (should (= (nl-webgl-get-error gl) nl-webgl-INVALID_FRAMEBUFFER_OPERATION))
    (nl-webgl-bind-renderbuffer gl nl-webgl-RENDERBUFFER rb)
    (nl-webgl-framebuffer-renderbuffer gl nl-webgl-FRAMEBUFFER nl-webgl-COLOR_ATTACHMENT0
                                       nl-webgl-RENDERBUFFER rb)
    (should (= (funcall status) nl-webgl-FRAMEBUFFER_INCOMPLETE_ATTACHMENT))
    (nl-webgl-renderbuffer-storage gl nl-webgl-RENDERBUFFER nl-webgl-RGB5_A1 2 2)
    (should (= (funcall status) nl-webgl-FRAMEBUFFER_COMPLETE))
    (should (= (nl-webgl-get-parameter gl nl-webgl-GREEN_BITS) 5))
    (nl-webgl-bind-renderbuffer gl nl-webgl-RENDERBUFFER db)
    (nl-webgl-renderbuffer-storage gl nl-webgl-RENDERBUFFER nl-webgl-DEPTH_COMPONENT16 3 3)
    (nl-webgl-framebuffer-renderbuffer gl nl-webgl-FRAMEBUFFER nl-webgl-DEPTH_ATTACHMENT
                                       nl-webgl-RENDERBUFFER db)
    (should (= (funcall status) nl-webgl-FRAMEBUFFER_INCOMPLETE_DIMENSIONS))
    (nl-webgl-renderbuffer-storage gl nl-webgl-RENDERBUFFER nl-webgl-DEPTH_STENCIL 2 2)
    (should (= (funcall status) nl-webgl-FRAMEBUFFER_INCOMPLETE_ATTACHMENT))
    (nl-webgl-framebuffer-renderbuffer gl nl-webgl-FRAMEBUFFER nl-webgl-DEPTH_ATTACHMENT
                                       nl-webgl-RENDERBUFFER nil)
    (nl-webgl-framebuffer-renderbuffer gl nl-webgl-FRAMEBUFFER
                                       nl-webgl-DEPTH_STENCIL_ATTACHMENT
                                       nl-webgl-RENDERBUFFER db)
    (should (= (funcall status) nl-webgl-FRAMEBUFFER_COMPLETE))
    (nl-webgl-clear-color gl 1 1 1 1)
    (nl-webgl-clear gl nl-webgl-COLOR_BUFFER_BIT)
    (should (equal (nwt-pixel gl 1 1) '(255 255 255 255)))
    (nl-webgl-bind-framebuffer gl nl-webgl-FRAMEBUFFER nil)
    (should (equal (nwt-pixel gl 1 1) '(0 0 0 0)))
    (should (= (nl-webgl-get-error gl) nl-webgl-NO_ERROR))))

(ert-deftest nl-webgl-test-feedback-loop ()
  (let* ((gl (nwt-context 2 2))
         (p (nl-webgl-program gl :attributes (list (list "p" nl-webgl-FLOAT_VEC4))
                              :uniforms (list (list "s" nl-webgl-SAMPLER_2D))
                              :vertex (lambda (_u a o _e) (aset o 0 (aref a 0)))
                              :fragment (lambda (_u _v _o _e) t)))
         (fb (nl-webgl-create-framebuffer gl))
         (tex (nwt-texture gl 2 2 nil)))
    (nl-webgl-use-program gl p)
    (nl-webgl-bind-framebuffer gl nl-webgl-FRAMEBUFFER fb)
    (nl-webgl-framebuffer-texture-2d gl nl-webgl-FRAMEBUFFER nl-webgl-COLOR_ATTACHMENT0
                                     nl-webgl-TEXTURE_2D tex 0)
    (nwt-attribute gl 0 2 nwt-quad)
    (nl-webgl-draw-arrays gl nl-webgl-TRIANGLE_STRIP 0 4)
    (should (= (nl-webgl-get-error gl) nl-webgl-INVALID_OPERATION))))

(ert-deftest nl-webgl-test-read-pixels-bounds ()
  (let ((gl (nwt-context 2 2))
        (out (nl-webgl-uint8-array 16)))
    (nl-webgl-clear-color gl 1 1 1 1)
    (nl-webgl-clear gl nl-webgl-COLOR_BUFFER_BIT)
    (fillarray (nl-webgl-array-data out) 9)
    (nl-webgl-read-pixels gl -1 -1 2 2 nl-webgl-RGBA nl-webgl-UNSIGNED_BYTE out)
    (should (equal (append (nl-webgl-array-data out) nil)
                   '(9 9 9 9 9 9 9 9 9 9 9 9 255 255 255 255)))
    (nl-webgl-read-pixels gl 0 0 2 3 nl-webgl-RGBA nl-webgl-UNSIGNED_BYTE out)
    (should (= (nl-webgl-get-error gl) nl-webgl-INVALID_OPERATION))
    (nl-webgl-read-pixels gl 0 0 1 1 nl-webgl-RGB nl-webgl-UNSIGNED_BYTE out)
    (should (= (nl-webgl-get-error gl) nl-webgl-INVALID_OPERATION))))

;;;; Programs and uniforms.

(ert-deftest nl-webgl-test-program-and-uniforms ()
  (let* ((gl (nwt-context 1 1))
         (p (nl-webgl-program
             gl :attributes (list (list "a" nl-webgl-FLOAT_VEC2) (list "m" nl-webgl-FLOAT_MAT2)
                                  (list "b" nl-webgl-FLOAT))
             :uniforms (list (list "x" nl-webgl-FLOAT) (list "v" nl-webgl-FLOAT_VEC2 3)
                             (list "s" nl-webgl-SAMPLER_2D) (list "m" nl-webgl-FLOAT_MAT2))
             :vertex #'ignore :fragment #'ignore)))
    (should (= (nl-webgl-get-attrib-location gl p "m") 1))
    (should (= (nl-webgl-get-attrib-location gl p "b") 3))
    (should (= (nl-webgl-get-attrib-location gl p "zz") -1))
    (nl-webgl-bind-attrib-location gl p 0 "b")
    (nl-webgl-link-program gl p)
    (should (= (nl-webgl-get-attrib-location gl p "b") 0))
    (should (= (nl-webgl-get-attrib-location gl p "a") 1))
    (should (= (nl-webgl-get-program-parameter gl p nl-webgl-ACTIVE_UNIFORMS) 4))
    (should (= (nl-webgl-uniform-offset p "v[1]") 3))
    (should (= (nl-webgl-uniform-offset p "m") 8))
    (let ((x (nl-webgl-get-uniform-location gl p "x"))
          (v (nl-webgl-get-uniform-location gl p "v[1]"))
          (s (nl-webgl-get-uniform-location gl p "s"))
          (m (nl-webgl-get-uniform-location gl p "m")))
      (should-not (nl-webgl-get-uniform-location gl p "nothing"))
      (nl-webgl-uniform1f gl x 1.0)
      (should (= (nl-webgl-get-error gl) nl-webgl-INVALID_OPERATION))
      (nl-webgl-use-program gl p)
      (nl-webgl-uniform1f gl x 2)
      (should (= (nl-webgl-get-uniform gl p x) 2.0))
      (nl-webgl-uniform1i gl x 2)
      (should (= (nl-webgl-get-error gl) nl-webgl-INVALID_OPERATION))
      (nl-webgl-uniform2fv gl v [1 2 3 4 5 6])
      (should (equal (append (nl-webgl--program-values p) nil)
                     '(2.0 0.0 0.0 1.0 2.0 3.0 4.0 0 0.0 0.0 0.0 0.0)))
      (nl-webgl-uniform1i gl s 99)
      (should (= (nl-webgl-get-error gl) nl-webgl-INVALID_VALUE))
      (nl-webgl-uniform-matrix2fv gl m t [1 2 3 4])
      (should (= (nl-webgl-get-error gl) nl-webgl-INVALID_VALUE))
      (nl-webgl-uniform1f gl nil 3)
      (should (= (nl-webgl-get-error gl) nl-webgl-NO_ERROR)))
    (should-error (nl-webgl-program gl :vertex #'ignore :fragment #'ignore
                                    :uniforms (list (list "u" nl-webgl-FLOAT 100000)))
                  :type 'nl-webgl-error)))

(ert-deftest nl-webgl-test-hostile-input ()
  (let* ((gl (nwt-context 64 64))
         (p (nwt-flat gl)))
    (should-error (nl-webgl-float32-array (ash 1 40)) :type 'nl-webgl-error)
    (should-error (nl-webgl-float32-array '("a")) :type 'nl-webgl-error)
    (should-error (nl-webgl-bind-buffer gl nl-webgl-ARRAY_BUFFER "buffer")
                  :type 'nl-webgl-error)
    (should-error (nl-webgl-viewport gl 'a 0 1 1) :type 'nl-webgl-error)
    (nwt-use gl p [1 1 1 1])
    (nwt-attribute gl 0 2 nwt-quad)
    (should-error (nl-webgl-draw-arrays gl nl-webgl-TRIANGLES 0 (ash 1 30))
                  :type 'nl-webgl-error)
    (let ((nl-webgl-max-draw-fragments 100))
      (should-error (nl-webgl-draw-arrays gl nl-webgl-TRIANGLE_STRIP 0 4)
                    :type 'nl-webgl-error))))

(ert-deftest nl-webgl-test-extreme-numbers ()
  (let* ((gl (nwt-context 4 4))
         (p (nwt-flat gl)))
    (nwt-use gl p (list 2.0 -1.0 0.0e+NaN 1.0))
    (nwt-attribute gl 0 3 '(-1 -1 0  1 -1 0.5  -1 1 -0.5  1 1 0))
    (nl-webgl-enable gl nl-webgl-DEPTH_TEST)
    (nl-webgl-enable gl nl-webgl-POLYGON_OFFSET_FILL)
    (nl-webgl-polygon-offset gl 1.0e+INF -1.0e+INF)
    (nl-webgl-draw-arrays gl nl-webgl-TRIANGLE_STRIP 0 4)
    (should (= (nl-webgl-get-error gl) nl-webgl-NO_ERROR))
    ;; Colour components are clamped; not-a-number counts as 0.
    (nl-webgl-clear gl (logior nl-webgl-COLOR_BUFFER_BIT nl-webgl-DEPTH_BUFFER_BIT))
    (nl-webgl-disable gl nl-webgl-POLYGON_OFFSET_FILL)
    (nl-webgl-draw-arrays gl nl-webgl-TRIANGLE_STRIP 0 4)
    (should (equal (nwt-pixel gl 1 1) '(255 0 0 255)))
    (nwt-texture gl 1 1 '(1 2 3 4) nl-webgl-TEXTURE_MIN_FILTER nl-webgl-LINEAR)
    (should (equal (nwt-sample gl 1.0e+INF 0.5 0.0e+NaN) '(1 2 3 4)))))

(ert-deftest nl-webgl-test-compile-keeps-results ()

  (nl-webgl-compile)
  (let* ((gl (nwt-context 8 8))
         (p (nwt-flat gl)))
    (nwt-use gl p [1 1 1 1])
    (nwt-attribute gl 0 2 '(-1 -1  1 -1  -1 1))
    (nl-webgl-draw-arrays gl nl-webgl-TRIANGLES 0 3)
    ;; Below the diagonal of 8 by 8 pixels: 28, or 36 with the diagonal.
    (should (memq (nwt-count gl (lambda (v) (/= v 0))) '(28 36)))))

;;; Specialized span loops

(defun nwt-shaped (shape specialize state)
  "Draw two perspective triangles by a program of SHAPE and return the pixels.
SPECIALIZE is bound to `nl-webgl-specialize'; STATE is (WRAP FILTER ALPHA
DEPTH-FUNC OPAQUE)."
  (pcase-let* ((`(,wrap ,filter ,alpha ,dfunc ,opaque) state)
               (nl-webgl-specialize specialize)
               (gl (nl-webgl-create-context 24 16 (list :alpha alpha)))
               (program
                (nl-webgl-program
                 gl :attributes (list (list "p" nl-webgl-FLOAT_VEC4)
                                      (list "c" nl-webgl-FLOAT_VEC4))
                 :uniforms (list (list "s" nl-webgl-SAMPLER_2D)
                                 (list "k" nl-webgl-FLOAT_VEC4))
                 :varyings 4 :shape shape
                 :vertex (lambda (_u a out _env)
                           (dotimes (i 4)
                             (aset out i (aref a i))
                             (aset out (+ i 4) (aref a (+ i 4))))
                           t)
                 :fragment (lambda (u v out env)
                             (pcase (car shape)
                               ('texture (nl-webgl-texture2d-varying env (aref u 0) 0 out 0))
                               ('uniform (dotimes (i 4) (aset out i (aref u (+ 1 i)))))
                               (_ (pcase-let ((`(,_ ,at ,n) shape))
                                    (dotimes (i 4) (aset out i (if (< i n) (aref v (+ at i)) 1.0))))))
                             t)))
               (texels (nl-webgl-uint8-array (* 4 4 4))))
    (dotimes (i 64)
      (aset (nl-webgl-array-data texels) i
            (if (and opaque (= (% i 4) 3)) 255 (% (+ (* i 37) 11) 256))))
    (nl-webgl-bind-texture gl nl-webgl-TEXTURE_2D (nl-webgl-create-texture gl))
    (nl-webgl-tex-image-2d gl nl-webgl-TEXTURE_2D 0 nl-webgl-RGBA 4 4 0 nl-webgl-RGBA
                           nl-webgl-UNSIGNED_BYTE texels)
    (dolist (p (list (list nl-webgl-TEXTURE_MIN_FILTER filter)
                     (list nl-webgl-TEXTURE_MAG_FILTER filter)
                     (list nl-webgl-TEXTURE_WRAP_S wrap)
                     (list nl-webgl-TEXTURE_WRAP_T wrap)))
      (nl-webgl-tex-parameteri gl nl-webgl-TEXTURE_2D (car p) (cadr p)))
    (nl-webgl-use-program gl program)
    (nl-webgl-uniform4f gl (nl-webgl-get-uniform-location gl program "k") 0.2 1.5 -1 0.7)
    (dolist (a (list (list 0 4 '(-1 -1 0 1  2 -2 -1 1  2 -1 0 2  -1 -1 -1 2  0 3 2 3  -1 -1 1 2
                                 -1 -1 -0.5 1  1 -1 0 1  0 1 0.5 1))
                     (list 1 4 '(-0.7 -0.2 0 1  1.8 0.1 0.4 0.5  0.3 2.2 1 0.8
                                 0 0 1 1  1 0 0 1  0 1 0 1
                                 0.5 0.5 0.5 1  1.5 0.2 0.9 1  -0.5 1.4 0.1 0.2))))
      (nl-webgl-bind-buffer gl nl-webgl-ARRAY_BUFFER (nl-webgl-create-buffer gl))
      (nl-webgl-buffer-data gl nl-webgl-ARRAY_BUFFER (nl-webgl-float32-array (nth 2 a))
                            nl-webgl-STATIC_DRAW)
      (nl-webgl-enable-vertex-attrib-array gl (nth 0 a))
      (nl-webgl-vertex-attrib-pointer gl (nth 0 a) (nth 1 a) nl-webgl-FLOAT nil 0 0))
    (when dfunc
      (nl-webgl-enable gl nl-webgl-DEPTH_TEST)
      (nl-webgl-depth-func gl dfunc))
    (nl-webgl-clear gl (logior nl-webgl-COLOR_BUFFER_BIT nl-webgl-DEPTH_BUFFER_BIT))
    (nl-webgl-draw-arrays gl nl-webgl-TRIANGLES 0 9)
    (should (= (nl-webgl-get-error gl) 0))
    (append (nl-webgl-pixels gl) nil)))

(ert-deftest nl-webgl-test-specialized-spans ()
  (dolist (shape '((texture "s" 0) (varying 0 4) (varying 1 3) (uniform "k")))
    (dolist (state (list (list nl-webgl-REPEAT nl-webgl-LINEAR t nil nil)
                         (list nl-webgl-REPEAT nl-webgl-LINEAR t nl-webgl-LESS t)
                         (list nl-webgl-CLAMP_TO_EDGE nl-webgl-LINEAR nil nl-webgl-LEQUAL nil)
                         (list nl-webgl-MIRRORED_REPEAT nl-webgl-NEAREST t nl-webgl-ALWAYS t)
                         (list nl-webgl-CLAMP_TO_EDGE nl-webgl-NEAREST nil nl-webgl-NEVER t)))
      (should (equal (nwt-shaped shape t state) (nwt-shaped shape nil state))))))

(ert-deftest nl-webgl-test-shape-errors ()
  (dolist (shape '((varying 2 3) (texture "k" 0) (uniform "none") (other)))
    (should-error (nwt-shaped shape t (list nl-webgl-REPEAT nl-webgl-NEAREST t nil t))
                  :type 'nl-webgl-error)))

;; tools/test.sh runs one file of a package: the others are loaded from it.
(load (concat (file-name-directory load-file-name) "nl-webgl-glsl-test.el") nil t)
(load (concat (file-name-directory load-file-name) "nl-webgl-js-test.el") nil t)

(provide 'nl-webgl-test)
;;; nl-webgl-test.el ends here
