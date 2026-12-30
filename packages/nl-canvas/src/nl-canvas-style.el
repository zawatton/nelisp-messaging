;;; nl-canvas-style.el --- Patterns, conic gradients and cubic scaling  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `createPattern', `createConicGradient' and `imageSmoothingQuality'.

;;; Code:

(require 'nl-canvas-common)

(declare-function nl-canvas-p "nl-canvas" (object))
(declare-function nl-canvas-read-png "nl-canvas" (source))
(declare-function nl-canvas--finite-p "nl-canvas" (&rest numbers))
(declare-function nl-canvas--keyword "nl-canvas" (value choices))
(declare-function nl-canvas--multiply "nl-canvas" (m a b c d e f))
(declare-function nl-canvas--invert "nl-canvas" (m))
(declare-function nl-canvas--over "nl-canvas" (pixels i color a))

(defun nl-canvas-create-conic-gradient (start-angle x y)
  "Return a gradient turning around X, Y, starting at START-ANGLE radians."
  (unless (nl-canvas--finite-p start-angle x y)
    (nl-canvas--error 'bad-argument "gradient coordinates must be finite"))
  (nl-canvas--gradient-make :kind 'conic :coords (mapcar #'float (list start-angle x y))))

(defun nl-canvas-create-pattern (image &optional repetition)
  "Return a pattern of IMAGE, a canvas, a PNG file name or PNG bytes.
REPETITION is \"repeat\" (also nil or \"\"), \"repeat-x\", \"repeat-y\" or
\"no-repeat\".  The picture is copied."
  (let ((picture (if (stringp image) (nl-canvas-read-png image) image))
        (kind (nl-canvas--keyword (if (member repetition '(nil "")) 'repeat repetition)
                                  '(repeat repeat-x repeat-y no-repeat))))
    (unless (nl-canvas-p picture)
      (nl-canvas--error 'bad-argument "not a picture"))
    (nl-canvas--pattern-make
     :pixels (copy-sequence (nl-canvas--canvas-pixels picture))
     :width (nl-canvas--canvas-width picture)
     :height (nl-canvas--canvas-height picture)
     :repeat-x (and (memq kind '(repeat repeat-x)) t)
     :repeat-y (and (memq kind '(repeat repeat-y)) t)
     :matrix (vector 1.0 0.0 0.0 1.0 0.0 0.0))))

(defun nl-canvas-pattern-set-transform (pattern a b c d e f)
  "Set the transform of PATTERN to the matrix A B C D E F."
  (when (nl-canvas--finite-p a b c d e f)
    (setf (nl-canvas--pattern-matrix pattern) (vector (float a) (float b) (float c)
                                                     (float d) (float e) (float f)))))

(defsubst nl-canvas--texel (source sw sh x y rx ry)
  "Return the pixel X, Y of a pattern, wrapping or transparent outside."
  (cond ((and (not rx) (or (< x 0) (>= x sw))) 0)
        ((and (not ry) (or (< y 0) (>= y sh))) 0)
        (t (aref source (+ (* (mod y sh) sw) (mod x sw))))))

(defun nl-canvas--pattern-row (pixels base from to cov mask alpha inv row pattern smooth)
  (let ((source (nl-canvas--pattern-pixels pattern))
        (sw (nl-canvas--pattern-width pattern))
        (sh (nl-canvas--pattern-height pattern))
        (rx (nl-canvas--pattern-repeat-x pattern))
        (ry (nl-canvas--pattern-repeat-y pattern))
        (py (+ row 0.5))
        (x from))
    (while (< x to)
      (let ((c (aref cov x))
            (i (+ base x)))
        (when mask
          (setq c (/ (+ (* c (aref mask i)) 127) 255)))
        (when (> c 0)
          (let* ((px (+ x 0.5))
                 (u (+ (* (aref inv 0) px) (* (aref inv 2) py) (aref inv 4)))
                 (v (+ (* (aref inv 1) px) (* (aref inv 3) py) (aref inv 5)))
                 (color 0))
            (if (not smooth)
                (setq color (nl-canvas--texel source sw sh (floor u) (floor v) rx ry))
              (let* ((fu (floor (* (- u 0.5) 256)))
                     (fv (floor (* (- v 0.5) 256)))
                     (u0 (ash fu -8)) (v0 (ash fv -8))
                     (tx (logand fu 255)) (ty (logand fv 255))
                     (r 0) (g 0) (b 0) (a 0))
                (dotimes (k 4)
                  (let* ((p (nl-canvas--texel source sw sh (+ u0 (% k 2)) (+ v0 (/ k 2)) rx ry))
                         (w (* (logand p 255) (if (= (% k 2) 0) (- 256 tx) tx)
                               (if (< k 2) (- 256 ty) ty))))
                    (setq r (+ r (* w (ash p -24)))
                          g (+ g (* w (logand (ash p -16) 255)))
                          b (+ b (* w (logand (ash p -8) 255)))
                          a (+ a w))))
                (when (> a 0)
                  (setq color (logior (ash (/ r a) 24) (ash (/ g a) 16) (ash (/ b a) 8)
                                      (/ (+ a 32768) 65536))))))
            (let ((sa (/ (+ (* (/ (+ (* (logand color 255) alpha) 127) 255) c) 127) 255)))
              (when (> sa 0)
                (nl-canvas--over pixels i color sa))))))
      (setq x (1+ x)))))

(defun nl-canvas--pattern-painter (canvas pattern)
  "Return the row painter of PATTERN on CANVAS, or nil."
  (let* ((st (nl-canvas--st canvas))
         (pm (nl-canvas--pattern-matrix pattern))
         (inv (nl-canvas--invert
               (nl-canvas--multiply (nl-canvas--state-matrix st)
                                    (aref pm 0) (aref pm 1) (aref pm 2)
                                    (aref pm 3) (aref pm 4) (aref pm 5))))
         (pixels (nl-canvas--canvas-pixels canvas))
         (width (nl-canvas--canvas-width canvas))
         (mask (nl-canvas--state-mask st))
         (alpha (nl-canvas--state-alpha st))
         (smooth (nl-canvas--state-smoothing st)))
    (when inv
      (lambda (row from to cov)
        (nl-canvas--pattern-row pixels (* row width) from to cov mask alpha inv row
                                pattern smooth)))))

(defun nl-canvas--conic-row (pixels base from to cov mask lut alpha inv row coords)
  (let ((start (nth 0 coords))
        (x0 (nth 1 coords))
        (y0 (nth 2 coords))
        (py (+ row 0.5))
        (x from))
    (while (< x to)
      (let ((c (aref cov x))
            (i (+ base x)))
        (when mask
          (setq c (/ (+ (* c (aref mask i)) 127) 255)))
        (when (> c 0)
          (let* ((px (+ x 0.5))
                 (ux (- (+ (* (aref inv 0) px) (* (aref inv 2) py) (aref inv 4)) x0))
                 (uy (- (+ (* (aref inv 1) px) (* (aref inv 3) py) (aref inv 5)) y0))
                 (turn (/ (- (nl-canvas--atan2 uy ux) start) 6.283185307179586))
                 (q (- turn (floor turn)))
                 (color (aref lut (min 1023 (truncate (+ (* q 1023.0) 0.5)))))
                 (a (/ (+ (* (/ (+ (* (logand color 255) alpha) 127) 255) c) 127) 255)))
            (when (> a 0)
              (nl-canvas--over pixels i color a)))))
      (setq x (1+ x)))))

(defun nl-canvas--conic-painter (pixels width mask alpha inv lut coords)
  (lambda (row from to cov)
    (nl-canvas--conic-row pixels (* row width) from to cov mask lut alpha inv row coords)))

;;; Scaling

(defun nl-canvas-set-image-smoothing-quality (canvas quality)
  "Set the QUALITY, \"low\", \"medium\" or \"high\".
`high' enlarges with a cubic filter; the others are bilinear."
  (setf (nl-canvas--state-smoothing-quality (nl-canvas--st canvas))
        (nl-canvas--keyword quality '(low medium high))))

(defvar nl-canvas--cubic-weights nil
  "For each of 256 positions the four Mitchell weights in 1/1024.")

(defun nl-canvas--cubic-table ()
  (or nl-canvas--cubic-weights
      (let ((table (make-vector 1024 0)))
        (dotimes (i 256)
          (let ((tt (/ i 256.0)))
            (dotimes (k 4)
              (let* ((d (abs (- (- k 1) tt)))
                     (w (cond ((< d 1.0)
                               (/ (+ (* 7.0 d d d) (* -12.0 d d) (/ 16.0 3)) 6.0))
                              ((< d 2.0)
                               (/ (+ (* (/ -7.0 3) d d d) (* 12.0 d d) (* -20.0 d)
                                     (/ 32.0 3))
                                  6.0))
                              (t 0.0))))
                (aset table (+ (* i 4) k) (round (* 1024 w)))))))
        (setq nl-canvas--cubic-weights table))))

(defun nl-canvas--cubic-row (pixels base from to cov mask alpha inv row source stride
                                    left top right bottom)
  "Like `nl-canvas--image-row' with a cubic filter over 4 by 4 pixels."
  (let ((table (nl-canvas--cubic-table))
        (py (+ row 0.5))
        (x from))
    (while (< x to)
      (let ((c (aref cov x))
            (i (+ base x)))
        (when mask
          (setq c (/ (+ (* c (aref mask i)) 127) 255)))
        (when (> c 0)
          (let* ((px (+ x 0.5))
                 (fu (floor (* (- (+ (* (aref inv 0) px) (* (aref inv 2) py) (aref inv 4))
                                  0.5)
                               256)))
                 (fv (floor (* (- (+ (* (aref inv 1) px) (* (aref inv 3) py) (aref inv 5))
                                  0.5)
                               256)))
                 (tx (* 4 (logand fu 255)))
                 (ty (* 4 (logand fv 255)))
                 (u0 (1- (ash fu -8)))
                 (v0 (1- (ash fv -8)))
                 (r 0) (g 0) (b 0) (a 0))
            (dotimes (j 4)
              (let ((line (* stride (max top (min bottom (+ v0 j)))))
                    (wy (aref table (+ ty j))))
                (dotimes (k 4)
                  (let* ((p (aref source (+ line (max left (min right (+ u0 k))))))
                         (w (* (aref table (+ tx k)) wy (logand p 255))))
                    (setq r (+ r (* w (ash p -24)))
                          g (+ g (* w (logand (ash p -16) 255)))
                          b (+ b (* w (logand (ash p -8) 255)))
                          a (+ a w))))))
            (when (> a 0)
              (let* ((pa (min 255 (/ (+ a 524288) 1048576)))
                     (color (logior (ash (max 0 (min 255 (/ r a))) 24)
                                    (ash (max 0 (min 255 (/ g a))) 16)
                                    (ash (max 0 (min 255 (/ b a))) 8)
                                    pa))
                     (sa (/ (+ (* (/ (+ (* pa alpha) 127) 255) c) 127) 255)))
                (when (> sa 0)
                  (nl-canvas--over pixels i color sa)))))))
      (setq x (1+ x)))))

(provide 'nl-canvas-style)
;;; nl-canvas-style.el ends here
