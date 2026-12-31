;;; nl-canvas-composite.el --- The compositing modes of Canvas 2D  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `globalCompositeOperation': the Porter-Duff operators and the blend modes
;; of "Compositing and Blending Level 1".  A source layer, a canvas holding
;; what one operation draws, is combined with the target.  Pixels are not
;; premultiplied, so the operators work on the premultiplied products.

;;; Code:

(require 'nl-canvas-common)

(defconst nl-canvas--porter-duff
  ;; MODE FA FB, each factor one of: 1, 0, the other alpha or its complement.
  '((source-over one inv) (destination-over inv one) (source-in other zero)
    (destination-in zero other) (source-out inv zero) (destination-out zero inv)
    (source-atop other inv) (destination-atop inv other) (xor inv inv)
    (copy one zero) (lighter one one)))

(defconst nl-canvas--separable-modes
  '(multiply screen overlay darken lighten color-dodge color-burn hard-light
             soft-light difference exclusion))

(defconst nl-canvas--composite-modes
  (append (mapcar #'car nl-canvas--porter-duff) nl-canvas--separable-modes
          '(hue saturation color luminosity)))

;; These change the target also where the source is transparent.
(defconst nl-canvas--clearing-modes
  '(source-in destination-in source-out destination-atop copy))

(defsubst nl-canvas--factor (kind other)
  (cond ((eq kind 'one) 255)
        ((eq kind 'zero) 0)
        ((eq kind 'other) other)
        (t (- 255 other))))

(defun nl-canvas--porter (s d fa fb)
  "Combine the pixels S and D with the factors FA and FB."
  (let* ((sa (logand s 255))
         (da (logand d 255))
         (ws (* sa (nl-canvas--factor fa da)))
         (wd (* da (nl-canvas--factor fb sa)))
         (w (+ ws wd)))
    (if (< w 128)
        0
      (let* ((a (min 255 (/ (+ w 127) 255)))
             ;; Divide by the sum of the weights, or for `lighter' by the
             ;; full weight when the sum saturates.
             (div (min w 65025))
             (half (ash div -1)))
        (logior
         (ash (min 255 (/ (+ (* (ash s -24) ws) (* (ash d -24) wd) half) div)) 24)
         (ash (min 255 (/ (+ (* (logand (ash s -16) 255) ws)
                             (* (logand (ash d -16) 255) wd) half)
                          div))
              16)
         (ash (min 255 (/ (+ (* (logand (ash s -8) 255) ws)
                             (* (logand (ash d -8) 255) wd) half)
                          div))
              8)
         a)))))

(defun nl-canvas--blend-channel (mode cb cs)
  "Apply the separable blend MODE to the backdrop CB and source CS, 0.0 to 1.0."
  (cond
   ((eq mode 'multiply) (* cb cs))
   ((eq mode 'screen) (- (+ cb cs) (* cb cs)))
   ((eq mode 'darken) (min cb cs))
   ((eq mode 'lighten) (max cb cs))
   ((eq mode 'difference) (abs (- cb cs)))
   ((eq mode 'exclusion) (- (+ cb cs) (* 2.0 cb cs)))
   ((eq mode 'overlay) (nl-canvas--blend-channel 'hard-light cs cb))
   ((eq mode 'hard-light)
    (if (<= cs 0.5)
        (* cb 2.0 cs)
      (let ((s (- (* 2.0 cs) 1.0)))
        (- (+ cb s) (* cb s)))))
   ((eq mode 'color-dodge)
    (cond ((= cb 0.0) 0.0) ((>= cs 1.0) 1.0) (t (min 1.0 (/ cb (- 1.0 cs))))))
   ((eq mode 'color-burn)
    (cond ((>= cb 1.0) 1.0) ((= cs 0.0) 0.0)
          (t (- 1.0 (min 1.0 (/ (- 1.0 cb) cs))))))
   (t                                   ; soft-light
    (if (<= cs 0.5)
        (- cb (* (- 1.0 (* 2.0 cs)) cb (- 1.0 cb)))
      (+ cb (* (- (* 2.0 cs) 1.0)
               (- (if (<= cb 0.25)
                      (* (+ (* (- (* 16.0 cb) 12.0) cb) 4.0) cb)
                    (sqrt cb))
                  cb)))))))

(defun nl-canvas--lum (c)
  (+ (* 0.3 (aref c 0)) (* 0.59 (aref c 1)) (* 0.11 (aref c 2))))

(defun nl-canvas--set-lum (c l)
  "Return the colour C with luminosity L."
  (let* ((d (- l (nl-canvas--lum c)))
         (r (+ (aref c 0) d)) (g (+ (aref c 1) d)) (b (+ (aref c 2) d))
         (low (min r g b))
         (high (max r g b)))
    (when (< low 0.0)
      (let ((k (/ l (- l low))))
        (setq r (+ l (* (- r l) k)) g (+ l (* (- g l) k)) b (+ l (* (- b l) k)))))
    (when (> high 1.0)
      (let ((k (/ (- 1.0 l) (- high l))))
        (setq r (+ l (* (- r l) k)) g (+ l (* (- g l) k)) b (+ l (* (- b l) k)))))
    (vector r g b)))

(defun nl-canvas--sat (c)
  (- (max (aref c 0) (aref c 1) (aref c 2)) (min (aref c 0) (aref c 1) (aref c 2))))

(defun nl-canvas--set-sat (c s)
  "Return the colour C with saturation S."
  (let ((low (min (aref c 0) (aref c 1) (aref c 2)))
        (range (nl-canvas--sat c)))
    (if (<= range 0.0)
        (vector 0.0 0.0 0.0)
      (let ((k (/ s range)))
        (vector (* (- (aref c 0) low) k) (* (- (aref c 1) low) k)
                (* (- (aref c 2) low) k))))))

(defun nl-canvas--blend (mode s d)
  "Blend the source pixel S over the pixel D with MODE."
  (let* ((sa (/ (logand s 255) 255.0))
         (da (/ (logand d 255) 255.0))
         (oa (+ sa (* da (- 1.0 sa)))))
    (if (<= oa 0.0)
        0
      (let* ((cs (vector (/ (ash s -24) 255.0) (/ (logand (ash s -16) 255) 255.0)
                         (/ (logand (ash s -8) 255) 255.0)))
             (cb (vector (/ (ash d -24) 255.0) (/ (logand (ash d -16) 255) 255.0)
                         (/ (logand (ash d -8) 255) 255.0)))
             (mixed (cond
                     ((eq mode 'hue)
                      (nl-canvas--set-lum (nl-canvas--set-sat cs (nl-canvas--sat cb))
                                          (nl-canvas--lum cb)))
                     ((eq mode 'saturation)
                      (nl-canvas--set-lum (nl-canvas--set-sat cb (nl-canvas--sat cs))
                                          (nl-canvas--lum cb)))
                     ((eq mode 'color) (nl-canvas--set-lum cs (nl-canvas--lum cb)))
                     ((eq mode 'luminosity)
                      (nl-canvas--set-lum cb (nl-canvas--lum cs)))
                     (t (vector
                         (nl-canvas--blend-channel mode (aref cb 0) (aref cs 0))
                         (nl-canvas--blend-channel mode (aref cb 1) (aref cs 1))
                         (nl-canvas--blend-channel mode (aref cb 2) (aref cs 2))))))
             (out (round (* 255.0 oa))))
        (dotimes (k 3)
          (let ((v (/ (+ (* (- 1.0 da) sa (aref cs k))
                         (* (- 1.0 sa) da (aref cb k))
                         (* sa da (aref mixed k)))
                      oa)))
            (setq out (logior out (ash (max 0 (min 255 (round (* 255.0 v))))
                                       (- 24 (* 8 k)))))))
        out))))

(defun nl-canvas--lerp-pixel (d r m)
  "Return the pixel M/255 of the way from D to R, mixing premultiplied values."
  (let* ((n (- 255 m))
         (wd (* (logand d 255) n))
         (wr (* (logand r 255) m))
         (w (+ wd wr))
         (half (ash w -1)))
    (if (< w 128)
        0
      (logior
       (ash (/ (+ (* (ash d -24) wd) (* (ash r -24) wr) half) w) 24)
       (ash (/ (+ (* (logand (ash d -16) 255) wd) (* (logand (ash r -16) 255) wr) half) w)
            16)
       (ash (/ (+ (* (logand (ash d -8) 255) wd) (* (logand (ash r -8) 255) wr) half) w)
            8)
       (/ (+ w 127) 255)))))

(defun nl-canvas--composite (canvas layer lx ly mode)
  "Combine LAYER, whose corner is at LX, LY of CANVAS, with CANVAS by MODE."
  (let ((b (nl-canvas--canvas-backend canvas)))
    (unless (and b (funcall (nl-canvas--backend-composite b) canvas layer lx ly mode))
      (nl-canvas--composite-cpu canvas layer lx ly mode))))

(defun nl-canvas--composite-cpu (canvas layer lx ly mode)
  "Combine LAYER, whose corner is at LX, LY of CANVAS, with CANVAS by MODE."
  (let* ((st (nl-canvas--st canvas))
         (width (nl-canvas--canvas-width canvas))
         (pixels (nl-canvas--pixels canvas))
         (mask (nl-canvas--state-mask st))
         (bounds (or (nl-canvas--state-bounds st)
                     (vector 0 0 width (nl-canvas--canvas-height canvas))))
         (lw (nl-canvas--canvas-width layer))
         (lh (nl-canvas--canvas-height layer))
         (source (nl-canvas--peek layer))
         (clearing (memq mode nl-canvas--clearing-modes))
         (factors (cdr (assq mode nl-canvas--porter-duff)))
         (fa (car factors))
         (fb (cadr factors))
         (left (aref bounds 0))
         (right (aref bounds 2))
         (y (aref bounds 1))
         (bottom (aref bounds 3))
         ;; The last pair of pixels and the result, flat areas repeat them.
         (last-s -1) (last-d -1) (last-r 0))
    (unless clearing
      (setq left (max left lx) right (min right (+ lx lw))
            y (max y ly) bottom (min bottom (+ ly lh))))
    (while (< y bottom)
      (let ((x left)
            (row (and (>= y ly) (< y (+ ly lh)) (- (* (- y ly) lw) lx))))
        (while (< x right)
          (let* ((i (+ (* y width) x))
                 (s (if (and row (>= x lx) (< x (+ lx lw))) (aref source (+ row x)) 0))
                 (m (if mask (aref mask i) 255)))
            (when (and (> m 0) (or clearing (> (logand s 255) 0)))
              (let ((d (aref pixels i)))
                (unless (and (= s last-s) (= d last-d))
                  (setq last-s s
                        last-d d
                        last-r (if factors
                                   (nl-canvas--porter s d fa fb)
                                 (nl-canvas--blend mode s d))))
                (aset pixels i (if (= m 255) last-r (nl-canvas--lerp-pixel d last-r m))))))
          (setq x (1+ x))))
      (setq y (1+ y)))))

(provide 'nl-canvas-composite)
;;; nl-canvas-composite.el ends here
