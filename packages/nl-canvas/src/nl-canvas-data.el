;;; nl-canvas-data.el --- Image data and data URLs  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `createImageData', `getImageData', `putImageData' and `toDataURL'.

;;; Code:

(require 'nl-canvas-common)
(require 'nl-canvas-png)

(declare-function nl-canvas--finite-p "nl-canvas" (&rest numbers))

;; DATA is a vector of 4*WIDTH*HEIGHT integers 0..255: R G B A of each pixel,
;; not premultiplied.
(cl-defstruct (nl-canvas-image-data (:constructor nl-canvas--image-data-make)
                                    (:copier nil))
  width height data)

(defun nl-canvas-create-image-data (width &optional height)
  "Return transparent image data of WIDTH by HEIGHT pixels.
WIDTH may instead be image data whose size is taken."
  (when (nl-canvas-image-data-p width)
    (setq height (nl-canvas-image-data-height width)
          width (nl-canvas-image-data-width width)))
  (unless (and (integerp width) (integerp height))
    (nl-canvas--error 'bad-argument "size must be integers"))
  (setq width (abs width) height (abs height))
  (nl-canvas--check-size width height)
  (nl-canvas--image-data-make :width width :height height
                              :data (make-vector (* 4 width height) 0)))

(defun nl-canvas-get-image-data (canvas sx sy width height)
  "Return the pixels of the rectangle SX SY WIDTH HEIGHT of CANVAS.
Outside the canvas they are transparent."
  (unless (and (integerp sx) (integerp sy) (integerp width) (integerp height))
    (nl-canvas--error 'bad-argument "the rectangle must be whole pixels"))
  (when (< width 0) (setq sx (+ sx width) width (- width)))
  (when (< height 0) (setq sy (+ sy height) height (- height)))
  (let ((b (nl-canvas--canvas-backend canvas)))
    (or (and b (nl-canvas--backend-read-data b)
             (funcall (nl-canvas--backend-read-data b) canvas sx sy width height))
        (and b (funcall (nl-canvas--backend-image-data b) canvas sx sy width height))
        (nl-canvas--get-image-data canvas sx sy width height))))

(defun nl-canvas--get-image-data (canvas sx sy width height)
  (let* ((image (nl-canvas-create-image-data width height))
         (data (nl-canvas-image-data-data image))
         (pixels (nl-canvas--peek canvas))
         (w (nl-canvas--canvas-width canvas))
         (y (max 0 (- sy)))
         (bottom (min height (- (nl-canvas--canvas-height canvas) sy)))
         (left (max 0 (- sx)))
         (right (min width (- w sx))))
    (while (< y bottom)
      (let ((i (+ (* (+ y sy) w) left sx))
            (o (* 4 (+ (* y width) left)))
            (end (* 4 (+ (* y width) right))))
        (while (< o end)
          (let ((p (aref pixels i)))
            (unless (= (logand p 255) 0)
              (aset data o (ash p -24))
              (aset data (+ o 1) (logand (ash p -16) 255))
              (aset data (+ o 2) (logand (ash p -8) 255))
              (aset data (+ o 3) (logand p 255))))
          (setq i (1+ i) o (+ o 4))))
      (setq y (1+ y)))
    image))

(defun nl-canvas-put-image-data (canvas image dx dy &optional dirty-x dirty-y
                                        dirty-width dirty-height)
  "Copy IMAGE to CANVAS at DX, DY, without blending, clip or transform.
With the four DIRTY arguments only that rectangle of IMAGE is copied."
  (unless (nl-canvas-image-data-p image)
    (nl-canvas--error 'bad-argument "not image data"))
  (let* ((width (nl-canvas-image-data-width image))
         (height (nl-canvas-image-data-height image))
         (data (nl-canvas-image-data-data image))
         (w (nl-canvas--canvas-width canvas))
         (h (nl-canvas--canvas-height canvas))
         (x0 (or dirty-x 0)) (y0 (or dirty-y 0))
         (rw (or dirty-width width)) (rh (or dirty-height height)))
    (unless (= (length data) (* 4 width height))
      (nl-canvas--error 'bad-argument "data has the wrong length"))
    (when (nl-canvas--finite-p dx dy x0 y0 rw rh)
      (setq dx (truncate dx) dy (truncate dy)
            x0 (truncate x0) y0 (truncate y0) rw (truncate rw) rh (truncate rh))
      (when (< rw 0) (setq x0 (+ x0 rw) rw (- rw)))
      (when (< rh 0) (setq y0 (+ y0 rh) rh (- rh)))
      (let* ((left (max 0 x0 (- dx)))
             (right (min width (+ x0 rw) (- w dx)))
             (y (max 0 y0 (- dy)))
             (bottom (min height (+ y0 rh) (- h dy)))
             (pixels (if (let* ((b (nl-canvas--canvas-backend canvas))
                                (write (and b (nl-canvas--backend-write-data b))))
                           (and write (funcall write canvas data width
                                               left y right bottom dx dy)))
                         (setq bottom y) ; done: no rows are left
                       ;; Replacing everything needs no reading back.
                       (when (and (nl-canvas--canvas-backend canvas)
                                  (= (- right left) w) (= (- bottom y) h))
                         (funcall (nl-canvas--backend-discard
                                   (nl-canvas--canvas-backend canvas))
                                  canvas))
                       (nl-canvas--pixels canvas))))
        (while (< y bottom)
          (let ((i (+ (* (+ y dy) w) left dx))
                (o (* 4 (+ (* y width) left)))
                (end (* 4 (+ (* y width) right))))
            (while (< o end)
              (let ((r (aref data o))
                    (g (aref data (+ o 1)))
                    (b (aref data (+ o 2)))
                    (a (aref data (+ o 3))))
                (unless (<= 0 (logior r g b a) 255)
                  (setq r (max 0 (min 255 r)) g (max 0 (min 255 g))
                        b (max 0 (min 255 b)) a (max 0 (min 255 a))))
                (aset pixels i (if (= a 0)
                                   0
                                 (logior (ash r 24) (ash g 16) (ash b 8) a))))
              (setq i (1+ i) o (+ o 4))))
          (setq y (1+ y)))))))

(defun nl-canvas-to-data-url (canvas)
  "Return CANVAS as a data: URL holding a PNG, the only type written."
  (concat "data:image/png;base64,"
          (base64-encode-string (nl-canvas--encode-png canvas) t)))

(provide 'nl-canvas-data)
;;; nl-canvas-data.el ends here
