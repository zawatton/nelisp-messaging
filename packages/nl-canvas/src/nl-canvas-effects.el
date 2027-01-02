;;; nl-canvas-effects.el --- Composite modes, shadows and filters  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; When a composite mode other than `source-over', a shadow or a filter is
;; set, each drawing operation first draws into a transparent layer of its own
;; size; the filter changes that layer, the shadow is made from it, and both
;; are combined with the canvas.  Blur sizes follow Chrome: the shadow's
;; standard deviation is half of `shadowBlur', that of `blur()' and
;; `drop-shadow()' is the given length.

;;; Code:

(require 'nl-canvas-common)
(require 'nl-canvas-composite)

(declare-function nl-canvas-parse-color "nl-canvas" (color))
(declare-function nl-canvas--finite-p "nl-canvas" (&rest numbers))
(declare-function nl-canvas--keyword "nl-canvas" (value choices))
(declare-function nl-canvas--painter "nl-canvas" (canvas style))
(declare-function nl-canvas--raster "nl-canvas" (polygons evenodd bounds width emit))
(declare-function nl-canvas--draw-picture-1 "nl-canvas"
                  (canvas image sx sy sw sh dx dy dw dh))

;;; State

(defun nl-canvas--update-effects (st)
  (setf (nl-canvas--state-effects st)
        (or (not (eq (nl-canvas--state-composite st) 'source-over))
            (cdr (nl-canvas--state-filter st))
            (and (> (logand (nl-canvas--state-shadow-color st) 255) 0)
                 (or (> (nl-canvas--state-shadow-blur st) 0)
                     (/= (nl-canvas--state-shadow-x st) 0)
                     (/= (nl-canvas--state-shadow-y st) 0))))))

(defun nl-canvas-set-global-composite-operation (canvas mode)
  "Set how drawing combines with the canvas, a Canvas 2D mode name.
An unknown name is an error."
  (let ((st (nl-canvas--st canvas)))
    (setf (nl-canvas--state-composite st)
          (nl-canvas--keyword mode nl-canvas--composite-modes))
    (nl-canvas--update-effects st)))

(defun nl-canvas-set-shadow-color (canvas color)
  (let ((st (nl-canvas--st canvas)))
    (setf (nl-canvas--state-shadow-color st) (nl-canvas-parse-color color))
    (nl-canvas--update-effects st)))

(defun nl-canvas-set-shadow-blur (canvas blur)
  (when (and (nl-canvas--finite-p blur) (>= blur 0))
    (let ((st (nl-canvas--st canvas)))
      (setf (nl-canvas--state-shadow-blur st) (float (min blur 1000)))
      (nl-canvas--update-effects st))))

(defun nl-canvas-set-shadow-offset-x (canvas offset)
  (when (nl-canvas--finite-p offset)
    (let ((st (nl-canvas--st canvas)))
      (setf (nl-canvas--state-shadow-x st) (float offset))
      (nl-canvas--update-effects st))))

(defun nl-canvas-set-shadow-offset-y (canvas offset)
  (when (nl-canvas--finite-p offset)
    (let ((st (nl-canvas--st canvas)))
      (setf (nl-canvas--state-shadow-y st) (float offset))
      (nl-canvas--update-effects st))))

;;; Filter strings

(defun nl-canvas--filter-number (text default)
  "Read a number or a percentage, DEFAULT when TEXT is empty."
  (cond ((equal text "") default)
        ((string-match "\\`\\([0-9]*\\.?[0-9]+\\)\\(%\\)?\\'" text)
         (let ((v (float (string-to-number (match-string 1 text)))))
           (if (match-string 2 text) (/ v 100.0) v)))
        (t nil)))

(defun nl-canvas--filter-length (text)
  (cond ((string-match "\\`\\(-?[0-9]*\\.?[0-9]+\\)px\\'" text)
         (float (string-to-number (match-string 1 text))))
        ((equal text "0") 0.0)))

(defun nl-canvas--filter-angle (text)
  "Return the angle TEXT in radians."
  (cond ((member text '("" "0")) 0.0)
        ((string-match "\\`\\(-?[0-9]*\\.?[0-9]+\\)\\(deg\\|grad\\|rad\\|turn\\)\\'" text)
         (let ((v (float (string-to-number (match-string 1 text))))
               (unit (match-string 2 text)))
           (* v (cond ((equal unit "deg") 0.017453292519943295)
                      ((equal unit "grad") 0.015707963267948967)
                      ((equal unit "turn") 6.283185307179586)
                      (t 1.0)))))))

(defun nl-canvas--drop-shadow (text)
  "Parse the arguments of drop-shadow(): two or three lengths and a colour."
  (let ((color #x000000ff) (rest nil) (lengths nil))
    (if (string-match "\\(rgba?([^)]*)\\|#[0-9a-f]+\\)" text)
        (setq color (nl-canvas-parse-color (match-string 1 text))
              rest (split-string (concat (substring text 0 (match-beginning 1))
                                         (substring text (match-end 1)))
                                 "[ \t]+" t))
      (dolist (word (split-string text "[ \t]+" t))
        (if (nl-canvas--filter-length word)
            (push word rest)
          (setq color (nl-canvas-parse-color word))))
      (setq rest (nreverse rest)))
    (setq lengths (mapcar #'nl-canvas--filter-length rest))
    (when (and (memq (length lengths) '(2 3)) (not (memq nil lengths))
               (>= (or (nth 2 lengths) 0) 0))
      (list 'drop-shadow (nth 0 lengths) (nth 1 lengths) (or (nth 2 lengths) 0.0) color))))

(defun nl-canvas--parse-filter (text)
  "Return the operations of the CSS filter TEXT, or `bad'."
  (let ((pos 0)
        (n (length text))
        (ops nil)
        (bad nil))
    (while (and (not bad) (< pos n))
      (cond
       ((eq (string-match "[ \t\n]+" text pos) pos) (setq pos (match-end 0)))
       ((eq (string-match "\\([a-z-]+\\)(\\(\\(?:[^()]\\|([^()]*)\\)*\\))" text pos) pos)
        (setq pos (match-end 0))
        (let* ((name (intern (match-string 1 text)))
               (arg (string-trim (match-string 2 text)))
               (op (cond
                    ((eq name 'blur)
                     (let ((v (if (equal arg "") 0.0 (nl-canvas--filter-length arg))))
                       (and v (>= v 0) (list name (min v 1000.0)))))
                    ((eq name 'drop-shadow) (nl-canvas--drop-shadow arg))
                    ((eq name 'hue-rotate)
                     (let ((v (nl-canvas--filter-angle arg)))
                       (and v (list name v))))
                    ((memq name '(brightness contrast saturate grayscale invert
                                             opacity sepia))
                     (let ((v (nl-canvas--filter-number arg 1.0)))
                       (and v (list name (if (memq name '(brightness contrast saturate))
                                             v
                                           (min 1.0 v))))))
                    (t nil))))
          (if op (push op ops) (setq bad t))))
       (t (setq bad t))))
    (if bad 'bad (nreverse ops))))

(defun nl-canvas-set-filter (canvas filter)
  "Set the CSS FILTER string; \"none\" removes it, a bad value is ignored."
  (when (stringp filter)
    (let* ((st (nl-canvas--st canvas))
           (text (downcase (string-trim filter)))
           (ops (if (equal text "none")
                    nil
                  (condition-case nil
                      (nl-canvas--parse-filter text)
                    (nl-canvas-error 'bad)))))
      (unless (or (eq ops 'bad) (equal text ""))
        (setf (nl-canvas--state-filter st) (and ops (cons filter ops)))
        (nl-canvas--update-effects st)))))

;;; Blur

(defun nl-canvas--convolve (plane out w h kernel step along across)
  "Convolve PLANE with KERNEL into OUT: ACROSS lines of ALONG values STEP apart."
  (let* ((n (length kernel))
         (r (/ n 2))
         (line 0))
    (ignore w h)
    (while (< line across)
      (let ((base (if (= step 1) (* line along) line))
            (i 0))
        (while (< i along)
          (let ((sum 0)
                (k (max 0 (- r i)))
                (end (min n (- (+ along r) i))))
            (while (< k end)
              (setq sum (+ sum (* (aref kernel k) (aref plane (+ base (* (+ i k (- r)) step))))))
              (setq k (1+ k)))
            (aset out (+ base (* i step)) (ash (+ sum 32768) -16)))
          (setq i (1+ i))))
      (setq line (1+ line)))))

(defun nl-canvas--box-rows (in out w h left right)
  "Average each value of IN with LEFT and RIGHT neighbours of its row into OUT."
  (let* ((n (+ left right 1))
         (half (ash n -1))
         (y 0))
    (while (< y h)
      (let ((base (* y w))
            (sum 0)
            (x 0))
        (while (< x (min w right))
          (setq sum (+ sum (aref in (+ base x))))
          (setq x (1+ x)))
        (setq x 0)
        (while (< x w)
          (when (< (+ x right) w)
            (setq sum (+ sum (aref in (+ base x right)))))
          (when (> x left)
            (setq sum (- sum (aref in (+ base (- x left 1))))))
          (aset out (+ base x) (/ (+ sum half) n))
          (setq x (1+ x))))
      (setq y (1+ y)))))

(defun nl-canvas--box-columns (in out w h left right)
  "Like `nl-canvas--box-rows' along the columns."
  (let* ((n (+ left right 1))
         (half (ash n -1))
         (x 0))
    (while (< x w)
      (let ((sum 0)
            (y 0))
        (while (< y (min h right))
          (setq sum (+ sum (aref in (+ (* y w) x))))
          (setq y (1+ y)))
        (setq y 0)
        (while (< y h)
          (when (< (+ y right) h)
            (setq sum (+ sum (aref in (+ (* (+ y right) w) x)))))
          (when (> y left)
            (setq sum (- sum (aref in (+ (* (- y left 1) w) x)))))
          (aset out (+ (* y w) x) (/ (+ sum half) n))
          (setq y (1+ y))))
      (setq x (1+ x)))))

(defun nl-canvas--blur-margin (sigma)
  (if (> sigma 0) (+ 1 (ceiling (* 3.0 sigma))) 0))

(defun nl-canvas--blur-plane (plane w h sigma)
  "Blur the W by H vector of integers PLANE in place with deviation SIGMA.
Small deviations use a Gaussian kernel, larger ones three box filters, as the
SVG and Skia blurs do."
  (when (> sigma 0.03)
    (let ((other (make-vector (* w h) 0)))
      (if (< sigma 2.0)
          (let* ((r (ceiling (* 3.0 sigma)))
                 (weights nil)
                 (total 0.0))
            (dotimes (i (1+ (* 2 r)))
              (let ((v (exp (/ (- (expt (- i r) 2)) (* 2.0 sigma sigma)))))
                (push v weights)
                (setq total (+ total v))))
            (let ((kernel (vconcat (mapcar (lambda (v) (round (* 65536 (/ v total))))
                                           weights))))
              (nl-canvas--convolve plane other w h kernel 1 w h)
              (nl-canvas--convolve other plane w h kernel w h w)))
        (let* ((d (floor (+ (* sigma 1.8799712059732503) 0.5)))
               (r (/ d 2))
               (sizes (if (= (% d 2) 1)
                          (list (cons r r) (cons r r) (cons r r))
                        (list (cons r (1- r)) (cons (1- r) r) (cons r r))))
               (a (nth 0 sizes)) (b (nth 1 sizes)) (c (nth 2 sizes)))
          (nl-canvas--box-rows plane other w h (car a) (cdr a))
          (nl-canvas--box-rows other plane w h (car b) (cdr b))
          (nl-canvas--box-rows plane other w h (car c) (cdr c))
          (nl-canvas--box-columns other plane w h (car a) (cdr a))
          (nl-canvas--box-columns plane other w h (car b) (cdr b))
          (nl-canvas--box-columns other plane w h (car c) (cdr c)))))))

;;; Layers

(defun nl-canvas--layer (width height)
  "Return a transparent canvas without a state."
  (nl-canvas--check-size width height)
  (nl-canvas--make-canvas :width width :height height
                          :store (make-vector (* width height) 0)))

(defun nl-canvas--blur-layer (layer sigma)
  "Blur the pixels of LAYER in place."
  (let ((b (nl-canvas--canvas-backend layer)))
    (unless (and b (funcall (nl-canvas--backend-blur b) layer sigma))
      (nl-canvas--blur-layer-cpu layer sigma))))

(defun nl-canvas--blur-layer-cpu (layer sigma)
  (let* ((w (nl-canvas--canvas-width layer))
         (h (nl-canvas--canvas-height layer))
         (pixels (nl-canvas--pixels layer))
         (n (* w h))
         (red (make-vector n 0)) (green (make-vector n 0))
         (blue (make-vector n 0)) (alpha (make-vector n 0))
         (i 0))
    ;; Premultiplied, scaled by 255.
    (while (< i n)
      (let* ((p (aref pixels i))
             (a (logand p 255)))
        (when (> a 0)
          (aset red i (* (ash p -24) a))
          (aset green i (* (logand (ash p -16) 255) a))
          (aset blue i (* (logand (ash p -8) 255) a))
          (aset alpha i (* 255 a))))
      (setq i (1+ i)))
    (nl-canvas--blur-plane red w h sigma)
    (nl-canvas--blur-plane green w h sigma)
    (nl-canvas--blur-plane blue w h sigma)
    (nl-canvas--blur-plane alpha w h sigma)
    (setq i 0)
    (while (< i n)
      (let* ((wa (aref alpha i))
             (a (/ (+ wa 127) 255)))
        (aset pixels i
              (if (= a 0)
                  0
                (logior (ash (min 255 (/ (+ (* (aref red i) 255) (/ wa 2)) wa)) 24)
                        (ash (min 255 (/ (+ (* (aref green i) 255) (/ wa 2)) wa)) 16)
                        (ash (min 255 (/ (+ (* (aref blue i) 255) (/ wa 2)) wa)) 8)
                        (min 255 a)))))
      (setq i (1+ i)))))

(defun nl-canvas--shadow-layer (layer color dx dy sigma)
  "Return (SHADOW X Y): the shadow of LAYER in COLOR, moved by DX, DY and blurred.
X and Y are the corner of SHADOW relative to that of LAYER."
  (let* ((b (nl-canvas--canvas-backend layer))
         (shadow (and b (nl-canvas--backend-shadow b))))
    (or (and shadow (funcall shadow layer color dx dy sigma))
        (nl-canvas--shadow-layer-cpu layer color dx dy sigma))))

(defun nl-canvas--shadow-layer-cpu (layer color dx dy sigma)
  (let* ((w (nl-canvas--canvas-width layer))
         (h (nl-canvas--canvas-height layer))
         (source (nl-canvas--peek layer))
         (margin (nl-canvas--blur-margin sigma))
         (ix (floor dx))
         (iy (floor dy))
         ;; The fraction of the offset, in 256ths.
         (tx (round (* 256 (- dx ix))))
         (ty (round (* 256 (- dy iy))))
         (sw (+ w (* 2 margin) 1))
         (sh (+ h (* 2 margin) 1))
         (plane (make-vector (* sw sh) 0))
         (out (nl-canvas--layer sw sh))
         (pixels (nl-canvas--canvas-pixels out))
         (rgb (logand color #xffffff00))
         (ca (logand color 255)))
    (dotimes (y h)
      (dotimes (x w)
        (let ((a (logand (aref source (+ (* y w) x)) 255)))
          (when (> a 0)
            (let ((i (+ (* (+ y margin) sw) x margin))
                  (v (* a ca)))
              (aset plane i (+ (aref plane i) (/ (* v (- 256 tx) (- 256 ty)) 65536)))
              (when (> tx 0)
                (aset plane (+ i 1) (+ (aref plane (+ i 1)) (/ (* v tx (- 256 ty)) 65536))))
              (when (> ty 0)
                (aset plane (+ i sw) (+ (aref plane (+ i sw)) (/ (* v (- 256 tx) ty) 65536)))
                (when (> tx 0)
                  (aset plane (+ i sw 1)
                        (+ (aref plane (+ i sw 1)) (/ (* v tx ty) 65536))))))))))
    (nl-canvas--blur-plane plane sw sh sigma)
    (dotimes (i (* sw sh))
      (let ((a (min 255 (/ (+ (aref plane i) 127) 255))))
        (when (> a 0)
          (aset pixels i (logior rgb a)))))
    (list out (- ix margin) (- iy margin))))

(defun nl-canvas--color-matrix (name v)
  "Return the 3 by 3 matrix of the colour filter NAME with the amount V."
  (cond
   ((eq name 'saturate)
    (vector (+ 0.213 (* 0.787 v)) (- 0.715 (* 0.715 v)) (- 0.072 (* 0.072 v))
            (- 0.213 (* 0.213 v)) (+ 0.715 (* 0.285 v)) (- 0.072 (* 0.072 v))
            (- 0.213 (* 0.213 v)) (- 0.715 (* 0.715 v)) (+ 0.072 (* 0.928 v))))
   ((eq name 'grayscale)
    (let ((k (- 1.0 v)))
      (vector (+ 0.2126 (* 0.7874 k)) (- 0.7152 (* 0.7152 k)) (- 0.0722 (* 0.0722 k))
              (- 0.2126 (* 0.2126 k)) (+ 0.7152 (* 0.2848 k)) (- 0.0722 (* 0.0722 k))
              (- 0.2126 (* 0.2126 k)) (- 0.7152 (* 0.7152 k)) (+ 0.0722 (* 0.9278 k)))))
   ((eq name 'sepia)
    (let ((k (- 1.0 v)))
      (vector (+ 0.393 (* 0.607 k)) (- 0.769 (* 0.769 k)) (- 0.189 (* 0.189 k))
              (- 0.349 (* 0.349 k)) (+ 0.686 (* 0.314 k)) (- 0.168 (* 0.168 k))
              (- 0.272 (* 0.272 k)) (- 0.534 (* 0.534 k)) (+ 0.131 (* 0.869 k)))))
   (t                                   ; hue-rotate
    (let ((c (cos v)) (s (sin v)))
      (vector (+ 0.213 (* c 0.787) (* s -0.213)) (+ 0.715 (* c -0.715) (* s -0.715))
              (+ 0.072 (* c -0.072) (* s 0.928))
              (+ 0.213 (* c -0.213) (* s 0.143)) (+ 0.715 (* c 0.285) (* s 0.140))
              (+ 0.072 (* c -0.072) (* s -0.283))
              (+ 0.213 (* c -0.213) (* s -0.787)) (+ 0.715 (* c -0.715) (* s 0.715))
              (+ 0.072 (* c 0.928) (* s 0.072)))))))

(defun nl-canvas--color-filter (layer name v)
  "Apply the colour filter NAME with the amount V to LAYER."
  (let* ((b (nl-canvas--canvas-backend layer))
         (filter (and b (nl-canvas--backend-filter b))))
    (unless (and filter (funcall filter layer name v))
      (nl-canvas--color-filter-cpu layer name v))))

(defun nl-canvas--color-filter-cpu (layer name v)
  "Apply the colour filter NAME with the amount V to LAYER in Lisp."
  (let ((pixels (nl-canvas--pixels layer))
        (matrix (and (memq name '(saturate grayscale sepia hue-rotate))
                     (nl-canvas--color-matrix name v)))
        (table nil)
        (last-in -1)
        (last-out 0))
    (unless (or matrix (eq name 'opacity))
      (setq table (make-vector 256 0))
      (dotimes (c 256)
        (aset table c (max 0 (min 255 (round (cond ((eq name 'brightness) (* c v))
                                                   ((eq name 'contrast)
                                                    (+ (* (- c 127.5) v) 127.5))
                                                   (t (+ (* 255 v) (* c (- 1.0 (* 2 v))))))))))))
    (dotimes (i (length pixels))
      (let ((p (aref pixels i)))
        (when (> (logand p 255) 0)
          (unless (= p last-in)
            (let ((r (ash p -24))
                  (g (logand (ash p -16) 255))
                  (b (logand (ash p -8) 255))
                  (a (logand p 255)))
              (cond
               (matrix
                (let ((mix (lambda (k)
                             (max 0 (min 255 (round (+ (* (aref matrix k) r)
                                                       (* (aref matrix (+ k 1)) g)
                                                       (* (aref matrix (+ k 2)) b))))))))
                  (setq last-out (logior (ash (funcall mix 0) 24) (ash (funcall mix 3) 16)
                                         (ash (funcall mix 6) 8) a))))
               (table
                (setq last-out (logior (ash (aref table r) 24) (ash (aref table g) 16)
                                       (ash (aref table b) 8) a)))
               (t (setq last-out (logior (logand p #xffffff00) (round (* a v))))))
              (setq last-in p)))
          (aset pixels i last-out))))))

(defun nl-canvas--apply-filters (layer ops)
  "Apply the filter operations OPS to LAYER, which already has the margins."
  (dolist (op ops)
    (cond
     ((eq (car op) 'blur) (nl-canvas--blur-layer layer (nth 1 op)))
     ((and (eq (car op) 'drop-shadow)
           (let* ((b (nl-canvas--canvas-backend layer))
                  (filter (and b (nl-canvas--backend-filter b))))
             (and filter (funcall filter layer (car op) (cdr op))))))
     ((eq (car op) 'drop-shadow)
      (cl-destructuring-bind (shadow x y)
          (nl-canvas--shadow-layer layer (nth 4 op) (nth 1 op) (nth 2 op) (nth 3 op))
        (let* ((w (nl-canvas--canvas-width layer))
               (h (nl-canvas--canvas-height layer))
               (pixels (nl-canvas--pixels layer))
               (under (nl-canvas--layer w h))
               (target (nl-canvas--canvas-pixels under)))
          (setf (nl-canvas--canvas-state under) (nl-canvas--state-make))
          (nl-canvas--composite under shadow x y 'source-over)
          (dotimes (i (* w h))
            (let ((s (aref pixels i)))
              (when (> (logand s 255) 0)
                (aset target i (nl-canvas--porter s (aref target i) 'one 'inv)))))
          (dotimes (i (* w h))
            (aset pixels i (aref target i))))))
     (t (nl-canvas--color-filter layer (car op) (nth 1 op))))))

(defun nl-canvas--filter-margin (ops)
  "Return how far the operations OPS spread a picture."
  (let ((margin 0))
    (dolist (op ops)
      (cond ((eq (car op) 'blur)
             (setq margin (+ margin (nl-canvas--blur-margin (nth 1 op)))))
            ((eq (car op) 'drop-shadow)
             (setq margin (+ margin (nl-canvas--blur-margin (nth 3 op))
                             (ceiling (max (abs (nth 1 op)) (abs (nth 2 op))))
                             1)))))
    margin))

(defun nl-canvas--layer-state (canvas x y)
  "Return the drawing state of a layer whose corner is at X, Y of CANVAS."
  (let ((st (nl-canvas--state-copy (nl-canvas--st canvas))))
    (let ((m (copy-sequence (nl-canvas--state-matrix st))))
      (aset m 4 (- (aref m 4) x))
      (aset m 5 (- (aref m 5) y))
      (setf (nl-canvas--state-matrix st) m))
    (setf (nl-canvas--state-mask st) nil
          (nl-canvas--state-bounds st) nil
          (nl-canvas--state-effects st) nil)
    st))

(defun nl-canvas--draw-layered (canvas box draw)
  "Draw through a layer on CANVAS.
BOX is [LEFT TOP RIGHT BOTTOM] of what DRAW paints, or nil.  DRAW is called
with a layer and the position of its corner."
  (let* ((st (nl-canvas--st canvas))
         (ops (cdr (nl-canvas--state-filter st)))
         (margin (nl-canvas--filter-margin ops))
         (sigma (/ (nl-canvas--state-shadow-blur st) 2.0))
         (color (nl-canvas--state-shadow-color st))
         (dx (nl-canvas--state-shadow-x st))
         (dy (nl-canvas--state-shadow-y st))
         (shadow (and (> (logand color 255) 0)
                      (or (> sigma 0) (/= dx 0) (/= dy 0))))
         (mode (nl-canvas--state-composite st))
         ;; Beyond this distance outside the canvas nothing can show.
         (reach (+ margin (if shadow
                              (+ (nl-canvas--blur-margin sigma)
                                 (ceiling (max (abs dx) (abs dy))))
                            0)))
         (x0 0) (y0 0) (x1 0) (y1 0))
    (when box
      (setq x0 (floor (max (- (aref box 0) margin) (- reach)))
            y0 (floor (max (- (aref box 1) margin) (- reach)))
            x1 (ceiling (min (+ (aref box 2) margin)
                             (+ (nl-canvas--canvas-width canvas) reach)))
            y1 (ceiling (min (+ (aref box 3) margin)
                             (+ (nl-canvas--canvas-height canvas) reach)))))
    (if (and (< x0 x1) (< y0 y1))
        (let* ((b (nl-canvas--canvas-backend canvas))
               ;; Colour filters are computed from the pixels, and shadows
               ;; too unless the back end has its own.
               (remote (and b (or (not shadow) (nl-canvas--backend-shadow b))
                            (or (nl-canvas--backend-filter b)
                                (cl-every (lambda (op) (eq (car op) 'blur)) ops))))
               (layer (if remote
                          (funcall (nl-canvas--backend-layer b)
                                   canvas (- x1 x0) (- y1 y0))
                        (nl-canvas--layer (- x1 x0) (- y1 y0)))))
          (setf (nl-canvas--canvas-state layer) (nl-canvas--layer-state canvas x0 y0))
          (funcall draw layer x0 y0)
          (nl-canvas--apply-filters layer ops)
          (when shadow
            (cl-destructuring-bind (under x y)
                (nl-canvas--shadow-layer layer color dx dy sigma)
              (nl-canvas--composite canvas under (+ x0 x) (+ y0 y) mode)
              (when remote
                (let ((ub (nl-canvas--canvas-backend under)))
                  (when ub (funcall (nl-canvas--backend-release ub) under))))))
          (nl-canvas--composite canvas layer x0 y0 mode)
          (when remote (funcall (nl-canvas--backend-release b) layer)))
      ;; A shape wholly outside still clears in some modes; an empty path,
      ;; as in Chrome, does nothing.
      (when (and box (memq mode nl-canvas--clearing-modes))
        (nl-canvas--composite canvas (nl-canvas--layer 1 1) 0 0 mode)))))

(defun nl-canvas--bounds-of (polygons)
  "Return [LEFT TOP RIGHT BOTTOM] of the vectors [X0 Y0 X1 Y1 ...], or nil."
  (let ((left 1e30) (top 1e30) (right -1e30) (bottom -1e30))
    (dolist (p polygons)
      (let ((i 0) (n (length p)))
        (while (< i n)
          (let ((x (aref p i))
                (y (aref p (1+ i))))
            (when (< x left) (setq left x))
            (when (> x right) (setq right x))
            (when (< y top) (setq top y))
            (when (> y bottom) (setq bottom y)))
          (setq i (+ i 2)))))
    (and (< left right) (< top bottom) (vector left top right bottom))))

(defun nl-canvas--paint-effects (canvas polygons evenodd style)
  (nl-canvas--draw-layered
   canvas (nl-canvas--bounds-of polygons)
   (lambda (layer x y)
     ;; A layer has no clip or effects of its own, and may have a back end.
     (nl-canvas--paint layer
                       (mapcar (lambda (p)
                                 (let ((v (copy-sequence p))
                                       (i 0))
                                   (while (< i (length v))
                                     (aset v i (- (aref v i) x))
                                     (aset v (1+ i) (- (aref v (1+ i)) y))
                                     (setq i (+ i 2)))
                                   v))
                               polygons)
                       evenodd style))))

(defun nl-canvas--picture-effects (canvas image sx sy sw sh dx dy dw dh)
  (let* ((m (nl-canvas--state-matrix (nl-canvas--st canvas)))
         (corners (make-vector 8 0.0))
         (i 0))
    (dolist (p (list (cons dx dy) (cons (+ dx dw) dy) (cons (+ dx dw) (+ dy dh))
                     (cons dx (+ dy dh))))
      (aset corners i (+ (* (aref m 0) (car p)) (* (aref m 2) (cdr p)) (aref m 4)))
      (aset corners (1+ i) (+ (* (aref m 1) (car p)) (* (aref m 3) (cdr p)) (aref m 5)))
      (setq i (+ i 2)))
    ;; The picture may be the canvas itself; the layer is drawn before it changes.
    (nl-canvas--draw-layered
     canvas (nl-canvas--bounds-of (list corners))
     (lambda (layer _x _y)
       (nl-canvas--draw-picture-1 layer image sx sy sw sh dx dy dw dh)))))

(provide 'nl-canvas-effects)
;;; nl-canvas-effects.el ends here
