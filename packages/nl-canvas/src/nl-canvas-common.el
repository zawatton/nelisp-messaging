;;; nl-canvas-common.el --- Shared definitions for nl-canvas  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The error type, the limits and the canvas record used by the other files.

;;; Code:

(require 'cl-lib)

(define-error 'nl-canvas-error "nl-canvas error")

(defconst nl-canvas-max-pixels (* 16 1024 1024)
  "Largest number of pixels a canvas or a decoded image may have.")

(defconst nl-canvas-max-dimension 32768
  "Largest width or height of a canvas or a decoded image.")

(defun nl-canvas--error (code format &rest args)
  "Signal `nl-canvas-error' with CODE and a message made of FORMAT and ARGS."
  (signal 'nl-canvas-error (list code (apply #'format format args))))

(defun nl-canvas--check-size (width height)
  "Signal an error unless WIDTH and HEIGHT are an acceptable picture size."
  (unless (and (integerp width) (integerp height) (> width 0) (> height 0))
    (nl-canvas--error 'bad-argument "size must be positive integers"))
  (unless (and (<= width nl-canvas-max-dimension)
               (<= height nl-canvas-max-dimension)
               (<= (* width height) nl-canvas-max-pixels))
    (nl-canvas--error 'limit "picture of %dx%d is too large" width height)))

;; A canvas, and also a decoded picture: PIXELS is a vector of WIDTH*HEIGHT
;; integers #xRRGGBBAA (not premultiplied), STATE and STACK are the drawing
;; state, PATH the current path.
(cl-defstruct (nl-canvas--canvas (:constructor nl-canvas--make-canvas)
                                 (:copier nil))
  width height pixels state stack path
  ;; Nil, or a `nl-canvas--backend' which draws somewhere else.
  backend)

;; The lowest level of drawing, replaceable per canvas.  PIXELS in the canvas
;; is only current after SYNC.  The drawing functions return non-nil when they
;; have done the work; otherwise the caller draws into PIXELS as usual.
(cl-defstruct (nl-canvas--backend (:constructor nl-canvas--backend-make)
                                  (:copier nil))
  sync          ; (canvas write): bring PIXELS up to date
  discard       ; (canvas): PIXELS is about to be replaced completely
  fill          ; (canvas rect color): replace a pixel rectangle
  paint         ; (canvas polygons evenodd style)
  picture       ; (canvas image sx sy sw sh dx dy dw dh)
  composite     ; (canvas layer lx ly mode)
  blur          ; (layer sigma)
  layer         ; (canvas width height): a layer drawn the same way
  release       ; (canvas): a layer is no longer used
  image-data    ; (canvas sx sy width height)
  data)

(defsubst nl-canvas--pixels (canvas)
  "Return the pixel vector of CANVAS, current and about to be changed."
  (let ((b (nl-canvas--canvas-backend canvas)))
    (when b (funcall (nl-canvas--backend-sync b) canvas t))
    (nl-canvas--canvas-pixels canvas)))

(defsubst nl-canvas--peek (canvas)
  "Return the pixel vector of CANVAS, current, only to be read."
  (let ((b (nl-canvas--canvas-backend canvas)))
    (when b (funcall (nl-canvas--backend-sync b) canvas nil))
    (nl-canvas--canvas-pixels canvas)))

(cl-defstruct (nl-canvas--state (:constructor nl-canvas--state-make)
                                (:copier nl-canvas--state-copy))
  (matrix (vector 1.0 0.0 0.0 1.0 0.0 0.0))
  (fill-style #x000000ff)
  (stroke-style #x000000ff)
  (line-width 1.0)
  (line-cap 'butt)
  (line-join 'miter)
  (miter-limit 10.0)
  (dash nil)
  (dash-offset 0.0)
  (alpha 255)
  (font-size 10.0)
  (fonts nil)
  (text-align 'start)
  (text-baseline 'alphabetic)
  (smoothing t)
  (smoothing-quality 'low)
  (composite 'source-over)
  (shadow-color 0)
  (shadow-blur 0.0)
  (shadow-x 0.0)
  (shadow-y 0.0)
  ;; The filter as (STRING . OPERATIONS), or nil.
  (filter nil)
  ;; Non-nil when composite, shadow or filter needs a layer to draw.
  (effects nil)
  (letter-spacing 0.0)
  (word-spacing 0.0)
  (kerning nil)
  ;; The clip mask (a vector of 0..255 per pixel) or nil, and its bounds.
  (mask nil)
  (bounds nil))

;; A subpath: points newest first, in device coordinates, as (X . Y).
(cl-defstruct (nl-canvas--sub (:constructor nl-canvas--sub-make) (:copier nil))
  points (closed nil))

(cl-defstruct (nl-canvas--gradient (:constructor nl-canvas--gradient-make) (:copier nil))
  kind coords stops lut)

;; PIXELS is a private copy of the picture; MATRIX is the pattern's transform.
(cl-defstruct (nl-canvas--pattern (:constructor nl-canvas--pattern-make) (:copier nil))
  pixels width height repeat-x repeat-y matrix)

(defsubst nl-canvas--st (canvas) (nl-canvas--canvas-state canvas))

(defun nl-canvas--read-file (file &optional beg end)
  "Return the bytes of FILE from BEG to END as a unibyte string."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file nil beg end)
    (buffer-string)))

;; NeLisp on Windows has no `atan'.
(defun nl-canvas--atan2-series (y x)
  "The angle of the point (X, Y) without `atan'."
  (let ((ax (abs (float x))) (ay (abs (float y))))
    (if (and (= ax 0.0) (= ay 0.0))
        0.0
      (let* ((steep (> ay ax))
             (z (if steep (/ ax ay) (/ ay ax)))
             (angle 0.0) (n 27))
        ;; Halve the angle twice, then a short series is exact enough.
        (dotimes (_ 2)
          (setq z (/ z (+ 1.0 (sqrt (+ 1.0 (* z z)))))))
        (while (> n 0)
          (setq angle (- (/ 1.0 n) (* z z angle))
                n (- n 2)))
        (setq angle (* 4.0 z angle))
        (when steep (setq angle (- (/ 3.141592653589793 2) angle)))
        (when (< x 0) (setq angle (- 3.141592653589793 angle)))
        (if (< y 0) (- angle) angle)))))

(defun nl-canvas--atan2 (y x)
  (if (fboundp 'atan) (atan y x) (nl-canvas--atan2-series y x)))

(provide 'nl-canvas-common)
;;; nl-canvas-common.el ends here
