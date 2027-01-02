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
  width height
  ;; The pixel vector; read it through `nl-canvas--canvas-pixels' only,
  ;; because it is stale while FRAME is set.
  store
  ;; Nil, or a picture which STORE does not hold yet: a list
  ;; (BYTES PREMULTIPLIED OPAQUE).  BYTES is unibyte ARGB32 (B G R A per
  ;; pixel, top row first), PREMULTIPLIED says that the colours have to be
  ;; divided by alpha for STORE.  OPAQUE is t when every alpha byte is 255,
  ;; the symbol `no' when not, and nil when nobody has looked.
  frame
  state stack path
  ;; Cached device-space text polygons, scoped to the current fonts.
  text-cache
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
  bytes         ; (canvas): (BYTES . OPAQUE), straight ARGB32 it has ready, or nil
  over          ; (canvas background): opaque bytes over #xRRGGBB, or nil
  data
  shadow        ; (layer color dx dy sigma): (SHADOW X Y), or nil
  stroke        ; (canvas subpaths style): non-nil when drawn
  filter        ; (layer name v): non-nil when a colour or shadow filter ran
  read-data     ; (canvas sx sy width height): image data, or nil
  write-data    ; (canvas data width left top right bottom dx dy): non-nil
  clip          ; (canvas state old-mask polygons evenodd bounds rect)
  text)         ; (canvas run matrix style): non-nil when drawn

;;;; Frames

(defvar nl-canvas-frame-unpacks 0
  "How many frames of bytes were turned into pixel vectors.")

(defun nl-canvas--unframe (canvas)
  "Turn the frame of CANVAS into its pixel vector."
  (let* ((frame (nl-canvas--canvas-frame canvas))
         (bytes (car frame))
         (straighten (nth 1 frame))
         (out (nl-canvas--canvas-store canvas))
         (n (length out))
         (i 0)
         (j 0))
    (while (< i n)
      (let ((a (aref bytes (+ j 3))))
        (aset out i
              (cond
               ((or (= a 255) (not straighten))
                (logior (ash (aref bytes (+ j 2)) 24) (ash (aref bytes (+ j 1)) 16)
                        (ash (aref bytes j) 8) a))
               ((= a 0) 0)
               (t (let ((half (ash a -1)))
                    (logior
                     (ash (min 255 (/ (+ (* (aref bytes (+ j 2)) 255) half) a)) 24)
                     (ash (min 255 (/ (+ (* (aref bytes (+ j 1)) 255) half) a)) 16)
                     (ash (min 255 (/ (+ (* (aref bytes j) 255) half) a)) 8)
                     a))))))
      (setq i (1+ i) j (+ j 4)))
    (setf (nl-canvas--canvas-frame canvas) nil)
    (setq nl-canvas-frame-unpacks (1+ nl-canvas-frame-unpacks))))

(defsubst nl-canvas--canvas-pixels (canvas)
  "Return the pixel vector of CANVAS, without asking its back end.
A frame held as bytes is turned into the vector first."
  (when (nl-canvas--canvas-frame canvas) (nl-canvas--unframe canvas))
  (nl-canvas--canvas-store canvas))

(defun nl-canvas--set-frame (canvas bytes premultiplied opaque)
  "Make BYTES the picture of CANVAS, see the `frame' slot.
CANVAS must have no back end and BYTES must not be changed afterwards."
  (unless (= (length bytes) (* 4 (length (nl-canvas--canvas-store canvas))))
    (error "nl-canvas: a frame of the wrong size"))
  (setf (nl-canvas--canvas-frame canvas) (list bytes premultiplied opaque)))

(defun nl-canvas--drop-frame (canvas)
  "Forget the frame of CANVAS, whose pixels are about to be replaced."
  (setf (nl-canvas--canvas-frame canvas) nil))

(defun nl-canvas--ready-p (canvas)
  "Non-nil when `nl-canvas--ready-bytes' of CANVAS is likely to give bytes."
  (or (nl-canvas--canvas-frame canvas)
      (let ((b (nl-canvas--canvas-backend canvas)))
        (and b (nl-canvas--backend-bytes b) t))))

(defun nl-canvas--ready-bytes (canvas)
  "The frame of CANVAS, or bytes its back end has ready, or nil.
The result is (BYTES PREMULTIPLIED OPAQUE), as in the `frame' slot."
  (or (nl-canvas--canvas-frame canvas)
      (let* ((b (nl-canvas--canvas-backend canvas))
             (get (and b (nl-canvas--backend-bytes b)))
             (ready (and get (funcall get canvas))))
        (and ready (list (car ready) nil (if (cdr ready) t 'no))))))

(defun nl-canvas--over-p (canvas)
  "Non-nil when the back end of CANVAS puts it over a background itself."
  (let ((b (nl-canvas--canvas-backend canvas)))
    (and b (not (nl-canvas--canvas-frame canvas))
         (nl-canvas--backend-over b) t)))

(defun nl-canvas--over-bytes (canvas background)
  "CANVAS over BACKGROUND, #xRRGGBB, as bytes from its back end, or nil."
  (and (nl-canvas--over-p canvas)
       (funcall (nl-canvas--backend-over (nl-canvas--canvas-backend canvas))
                canvas background)))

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
                                (:copier nil))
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

(defmacro nl-canvas--state-copy-1 (state)
  "Code which makes a record with the slots of STATE, a variable."
  `(record ,@(cl-loop for i to (length (cdr (cl-struct-slot-info 'nl-canvas--state)))
                      collect `(aref ,state ,i))))

(defun nl-canvas--state-copy (state)
  "Return a copy of STATE.
On NeLisp this is much faster than `copy-sequence' of a record."
  (nl-canvas--state-copy-1 state))

;; A subpath: points newest first, in device coordinates, as (X . Y).
;; `data' may hold curves too when `curved'; see `nl-canvas--sub-points'.
(cl-defstruct (nl-canvas--sub (:constructor nl-canvas--sub-make) (:copier nil))
  data (closed nil)
  (count nil)                           ; number of points, or nil
  (curved nil))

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
