;;; nl-canvas.el --- 2D drawing like the HTML Canvas API  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; A software canvas for NeLisp and GNU Emacs: paths, fill, stroke, clip,
;; transforms, gradients, text from font files, pictures, PNG output.
;; Lisp only, no FFI and no external program.  See README.org.

;;; Code:

(require 'nl-canvas-common)
(require 'nl-canvas-png)
(require 'nl-canvas-font)
(require 'nl-canvas-composite)
(require 'nl-canvas-effects)
(require 'nl-canvas-style)
(require 'nl-canvas-path)
(require 'nl-canvas-data)
(require 'nl-canvas-text)

(defconst nl-canvas--samples 6
  "Sample rows per pixel row used for anti-aliasing.")
(defconst nl-canvas--pi 3.141592653589793)

;;; Colours

(defconst nl-canvas--color-names
  '(("black" . #x000000ff) ("silver" . #xc0c0c0ff) ("gray" . #x808080ff)
    ("grey" . #x808080ff) ("white" . #xffffffff) ("maroon" . #x800000ff)
    ("red" . #xff0000ff) ("purple" . #x800080ff) ("fuchsia" . #xff00ffff)
    ("magenta" . #xff00ffff) ("green" . #x008000ff) ("lime" . #x00ff00ff)
    ("olive" . #x808000ff) ("yellow" . #xffff00ff) ("navy" . #x000080ff)
    ("blue" . #x0000ffff) ("teal" . #x008080ff) ("aqua" . #x00ffffff)
    ("cyan" . #x00ffffff) ("orange" . #xffa500ff) ("pink" . #xffc0cbff)
    ("brown" . #xa52a2aff) ("transparent" . #x00000000)))

(defun nl-canvas--clamp255 (v)
  (max 0 (min 255 (round v))))

(defun nl-canvas--hex (s from len)
  (string-to-number (substring s from (+ from len)) 16))

(defun nl-canvas-parse-color (color)
  "Return COLOR, a CSS colour string, as the integer #xRRGGBBAA."
  (unless (stringp color)
    (nl-canvas--error 'bad-argument "colour must be a string: %S" color))
  (let* ((s (downcase (string-trim color)))
         (n (length s)))
    (cond
     ((cdr (assoc s nl-canvas--color-names)))
     ((string-match-p "\\`#[0-9a-f]+\\'" s)
      (cond ((or (= n 4) (= n 5))
             (+ (* 17 (nl-canvas--hex s 1 1) 16777216)
                (* 17 (nl-canvas--hex s 2 1) 65536)
                (* 17 (nl-canvas--hex s 3 1) 256)
                (if (= n 5) (* 17 (nl-canvas--hex s 4 1)) 255)))
            ((= n 7) (+ (* (nl-canvas--hex s 1 6) 256) 255))
            ((= n 9) (+ (* (nl-canvas--hex s 1 6) 256) (nl-canvas--hex s 7 2)))
            (t (nl-canvas--error 'bad-argument "bad colour %s" color))))
     ((string-match "\\`rgba?(\\([0-9., %]+\\))\\'" s)
      (let ((parts (split-string (match-string 1 s) "[ ,]+" t)))
        (unless (memq (length parts) '(3 4))
          (nl-canvas--error 'bad-argument "bad colour %s" color))
        (let ((channel (lambda (p)
                         (nl-canvas--clamp255
                          (if (string-suffix-p "%" p)
                              (* 2.55 (string-to-number p))
                            (string-to-number p))))))
          (+ (* (funcall channel (nth 0 parts)) 16777216)
             (* (funcall channel (nth 1 parts)) 65536)
             (* (funcall channel (nth 2 parts)) 256)
             (if (nth 3 parts)
                 (nl-canvas--clamp255
                  (* 255 (string-to-number (nth 3 parts))
                     (if (string-suffix-p "%" (nth 3 parts)) 0.01 1)))
               255)))))
     (t (nl-canvas--error 'bad-argument "bad colour %s" color)))))

;;; Creating

(defun nl-canvas-create (width height &optional background)
  "Return a WIDTH by HEIGHT canvas, transparent or filled with BACKGROUND."
  (nl-canvas--check-size width height)
  (nl-canvas--make-canvas
   :width width :height height
   :store (make-vector (* width height)
                        (if background (nl-canvas-parse-color background) 0))
   :state (nl-canvas--state-make)))

(defun nl-canvas-create-like (canvas width height)
  "Return a transparent WIDTH by HEIGHT canvas drawn the same way as CANVAS.
When CANVAS has a drawing back end, such as the GPU, the new one uses it too,
so that `nl-canvas-draw-image' between the two stays there."
  (nl-canvas--check-size width height)
  (let* ((b (nl-canvas--canvas-backend canvas))
         (new (if b
                  (funcall (nl-canvas--backend-layer b) canvas width height)
                (nl-canvas-create width height))))
    (setf (nl-canvas--canvas-state new) (nl-canvas--state-make))
    new))

(defun nl-canvas--copy-from (canvas source)
  "Make all pixels of CANVAS those of SOURCE and return t, when that is cheap.
It is for two canvases of one size without a back end; else return nil."
  (when (and (null (nl-canvas--canvas-backend canvas))
             (null (nl-canvas--canvas-backend source))
             (= (nl-canvas--canvas-width canvas) (nl-canvas--canvas-width source))
             (= (nl-canvas--canvas-height canvas) (nl-canvas--canvas-height source)))
    (let ((pixels (copy-sequence (nl-canvas--peek source))))
      (setf (nl-canvas--canvas-frame canvas) nil
            (nl-canvas--canvas-store canvas) pixels))
    t))

(defun nl-canvas--release-like (canvas)
  "Free what the back end holds for CANVAS, made by `nl-canvas-create-like'.
CANVAS must not be used afterwards."
  (let ((b (nl-canvas--canvas-backend canvas)))
    (when b (funcall (nl-canvas--backend-release b) canvas))))

(defun nl-canvas-p (object)
  "Return non-nil when OBJECT is a canvas."
  (nl-canvas--canvas-p object))

(defun nl-canvas-width (canvas) (nl-canvas--canvas-width canvas))
(defun nl-canvas-height (canvas) (nl-canvas--canvas-height canvas))

(defun nl-canvas-get-pixel (canvas x y)
  "Return the pixel of CANVAS at X, Y as the list (R G B A).
A point outside the canvas is (0 0 0 0)."
  (let ((w (nl-canvas--canvas-width canvas)))
    (if (and (>= x 0) (>= y 0) (< x w) (< y (nl-canvas--canvas-height canvas)))
        (let ((p (aref (nl-canvas--peek canvas) (+ (* y w) x))))
          (list (ash p -24) (logand (ash p -16) 255) (logand (ash p -8) 255)
                (logand p 255)))
      (list 0 0 0 0))))

;;; State

(defun nl-canvas-save (canvas)
  "Push the drawing state of CANVAS."
  (when (>= (length (nl-canvas--canvas-stack canvas)) 1000)
    (nl-canvas--error 'limit "too many saved states"))
  (let ((copy (nl-canvas--state-copy (nl-canvas--st canvas))))
    (push copy (nl-canvas--canvas-stack canvas))))

(defun nl-canvas-restore (canvas)
  "Pop the drawing state of CANVAS; do nothing when none was saved."
  (when (nl-canvas--canvas-stack canvas)
    (setf (nl-canvas--canvas-state canvas) (pop (nl-canvas--canvas-stack canvas)))))

(defun nl-canvas--finite-p (&rest numbers)
  "Return non-nil when all NUMBERS are finite; signal if one is not a number."
  (let ((ok t))
    (dolist (v numbers)
      (unless (numberp v)
        (nl-canvas--error 'bad-argument "not a number: %S" v))
      (unless (and (< v 1e12) (> v -1e12))
        (setq ok nil)))
    ok))

(defun nl-canvas--multiply (m a b c d e f)
  "Return the matrix M times (A B C D E F)."
  (let ((ma (aref m 0)) (mb (aref m 1)) (mc (aref m 2))
        (md (aref m 3)) (me (aref m 4)) (mf (aref m 5)))
    (vector (+ (* ma a) (* mc b)) (+ (* mb a) (* md b))
            (+ (* ma c) (* mc d)) (+ (* mb c) (* md d))
            (+ (* ma e) (* mc f) me) (+ (* mb e) (* md f) mf))))

(defun nl-canvas--invert (m)
  "Return the inverse of the matrix M, or nil when it has none."
  (let* ((a (aref m 0)) (b (aref m 1)) (c (aref m 2))
         (d (aref m 3)) (e (aref m 4)) (f (aref m 5))
         (det (- (* a d) (* b c))))
    (unless (< (abs det) 1e-12)
      (vector (/ d det) (/ (- b) det) (/ (- c) det) (/ a det)
              (/ (- (* c f) (* d e)) det) (/ (- (* b e) (* a f)) det)))))

(defun nl-canvas-transform (canvas a b c d e f)
  "Multiply the transform of CANVAS by the matrix A B C D E F."
  (when (nl-canvas--finite-p a b c d e f)
    (let ((st (nl-canvas--st canvas)))
      (setf (nl-canvas--state-matrix st)
            (nl-canvas--multiply (nl-canvas--state-matrix st)
                                 (float a) (float b) (float c)
                                 (float d) (float e) (float f))))))

(defun nl-canvas-set-transform (canvas a b c d e f)
  "Set the transform of CANVAS to the matrix A B C D E F."
  (when (nl-canvas--finite-p a b c d e f)
    (setf (nl-canvas--state-matrix (nl-canvas--st canvas))
          (vector (float a) (float b) (float c) (float d) (float e) (float f)))))

(defun nl-canvas-reset-transform (canvas)
  (nl-canvas-set-transform canvas 1 0 0 1 0 0))

(defun nl-canvas-translate (canvas x y)
  (nl-canvas-transform canvas 1 0 0 1 x y))

(defun nl-canvas-scale (canvas x y)
  (nl-canvas-transform canvas x 0 0 y 0 0))

(defun nl-canvas-rotate (canvas angle)
  "Rotate by ANGLE radians, clockwise on the screen."
  (when (nl-canvas--finite-p angle)
    (let ((c (cos angle)) (s (sin angle)))
      (nl-canvas-transform canvas c s (- s) c 0 0))))

(defun nl-canvas--style (value)
  (cond ((nl-canvas--gradient-p value) value)
        ((nl-canvas--pattern-p value) value)
        (t (nl-canvas-parse-color value))))

(defun nl-canvas-set-fill-style (canvas style)
  "Set the fill STYLE: a colour string, a gradient or a pattern."
  (setf (nl-canvas--state-fill-style (nl-canvas--st canvas)) (nl-canvas--style style)))

(defun nl-canvas-set-stroke-style (canvas style)
  (setf (nl-canvas--state-stroke-style (nl-canvas--st canvas)) (nl-canvas--style style)))

(defun nl-canvas-set-line-width (canvas width)
  (when (and (nl-canvas--finite-p width) (> width 0))
    (setf (nl-canvas--state-line-width (nl-canvas--st canvas)) (float width))))

(defun nl-canvas--keyword (value choices)
  "Return VALUE, a symbol or string, as one of the symbols CHOICES."
  (let ((s (if (stringp value) (intern value) value)))
    (unless (memq s choices)
      (nl-canvas--error 'bad-argument "%S is not one of %S" value choices))
    s))

(defun nl-canvas-set-line-cap (canvas cap)
  (setf (nl-canvas--state-line-cap (nl-canvas--st canvas))
        (nl-canvas--keyword cap '(butt round square))))

(defun nl-canvas-set-line-join (canvas join)
  (setf (nl-canvas--state-line-join (nl-canvas--st canvas))
        (nl-canvas--keyword join '(miter round bevel))))

(defun nl-canvas-set-miter-limit (canvas limit)
  (when (and (nl-canvas--finite-p limit) (> limit 0))
    (setf (nl-canvas--state-miter-limit (nl-canvas--st canvas)) (float limit))))

(defun nl-canvas-set-line-dash (canvas segments)
  "Set the dash lengths SEGMENTS (a list or vector); nil is a solid line."
  (let ((list (append segments nil)))
    (when (> (length list) 64)
      (nl-canvas--error 'limit "dash pattern too long"))
    (when (cl-every (lambda (v) (and (nl-canvas--finite-p v) (>= v 0))) list)
      (when (= (% (length list) 2) 1)
        (setq list (append list list)))
      (setf (nl-canvas--state-dash (nl-canvas--st canvas))
            (and (> (apply #'+ 0.0 list) 0) (mapcar #'float list))))))

(defun nl-canvas-set-line-dash-offset (canvas offset)
  (when (nl-canvas--finite-p offset)
    (setf (nl-canvas--state-dash-offset (nl-canvas--st canvas)) (float offset))))

(defun nl-canvas-set-global-alpha (canvas alpha)
  (when (and (nl-canvas--finite-p alpha) (<= 0 alpha 1))
    (setf (nl-canvas--state-alpha (nl-canvas--st canvas)) (round (* 255 alpha)))))

(defun nl-canvas-set-image-smoothing (canvas flag)
  (setf (nl-canvas--state-smoothing (nl-canvas--st canvas)) (and flag (not (eq flag :false)))))

;;; Gradients

(defun nl-canvas-create-linear-gradient (x0 y0 x1 y1)
  "Return a gradient along the line from X0 Y0 to X1 Y1."
  (unless (nl-canvas--finite-p x0 y0 x1 y1)
    (nl-canvas--error 'bad-argument "gradient coordinates must be finite"))
  (nl-canvas--gradient-make :kind 'linear :coords (mapcar #'float (list x0 y0 x1 y1))))

(defun nl-canvas-create-radial-gradient (x0 y0 r0 x1 y1 r1)
  "Return a gradient between the circles X0 Y0 R0 and X1 Y1 R1."
  (unless (and (nl-canvas--finite-p x0 y0 r0 x1 y1 r1) (>= r0 0) (>= r1 0))
    (nl-canvas--error 'bad-argument "bad radial gradient"))
  (nl-canvas--gradient-make :kind 'radial
                            :coords (mapcar #'float (list x0 y0 r0 x1 y1 r1))))

(defun nl-canvas-add-color-stop (gradient offset color)
  "Add COLOR to GRADIENT at OFFSET, a number from 0 to 1."
  (unless (and (nl-canvas--finite-p offset) (<= 0 offset 1))
    (nl-canvas--error 'bad-argument "stop offset must be from 0 to 1"))
  (when (>= (length (nl-canvas--gradient-stops gradient)) 1000)
    (nl-canvas--error 'limit "too many colour stops"))
  ;; `sort' on a copy is stable: equal offsets keep the order of the calls.
  (setf (nl-canvas--gradient-stops gradient)
        (sort (append (nl-canvas--gradient-stops gradient)
                      (list (cons (float offset) (nl-canvas-parse-color color))))
              (lambda (a b) (< (car a) (car b)))))
  (setf (nl-canvas--gradient-lut gradient) nil))

(defun nl-canvas--mix (a b f)
  "Return the colour F of the way from A to B."
  (let ((mix (lambda (shift)
               (let ((ca (logand (ash a (- shift)) 255))
                     (cb (logand (ash b (- shift)) 255)))
                 (round (+ ca (* f (- cb ca))))))))
    (+ (* (funcall mix 24) 16777216) (* (funcall mix 16) 65536)
       (* (funcall mix 8) 256) (funcall mix 0))))

(defun nl-canvas--lut (gradient)
  (or (nl-canvas--gradient-lut gradient)
      (let ((lut (make-vector 1024 0))
            (stops (nl-canvas--gradient-stops gradient)))
        (when stops
          (dotimes (i 1024)
            (let ((q (/ i 1023.0)))
              (while (and (cdr stops) (>= q (car (cadr stops))))
                (setq stops (cdr stops)))
              (aset lut i
                    (cond ((or (null (cdr stops)) (<= q (car (car stops))))
                           (cdr (car stops)))
                          (t (let ((a (car stops)) (b (cadr stops)))
                               (nl-canvas--mix (cdr a) (cdr b)
                                               (/ (- q (car a)) (- (car b) (car a)))))))))))
        (setf (nl-canvas--gradient-lut gradient) lut))))

;;; Paths

;; A subpath keeps its cubic curves unevaluated: an element of its data, newest
;; first, is a point (X . Y) or a curve [X1 Y1 X2 Y2 X3 Y3 X0 Y0 N] which stands
;; for N points.  `nl-canvas--sub-points' evaluates them.

(defmacro nl-canvas--small-p (v)
  "Non-nil when V, a variable, is a number `nl-canvas--finite-p' accepts."
  `(and (numberp ,v) (< ,v 1e12) (> ,v -1e12)))

(defmacro nl-canvas--device-of (m x y)
  "The device point of the user point X, Y, both variables, by the matrix M."
  `(cons (+ (* (aref ,m 0) ,x) (* (aref ,m 2) ,y) (aref ,m 4))
         (+ (* (aref ,m 1) ,x) (* (aref ,m 3) ,y) (aref ,m 5))))

(defun nl-canvas--flatten (data)
  "Return DATA with its curves replaced by their points; newest first."
  (let ((result nil))
    (dolist (e data)
      (if (consp e)
          (push e result)
        (let ((x1 (aref e 0)) (y1 (aref e 1)) (x2 (aref e 2)) (y2 (aref e 3))
              (x3 (aref e 4)) (y3 (aref e 5)) (x0 (aref e 6)) (y0 (aref e 7))
              (n (aref e 8))
              (i 0))
          ;; RESULT is oldest first here, from the newest element on.
          (setq i n)
          (while (> i 0)
            (let* ((s (/ (float i) n))
                   (r (- 1.0 s))
                   (a (* r r r))
                   (b (* 3 r r s))
                   (c (* 3 r s s))
                   (d (* s s s)))
              (push (cons (+ (* a x0) (* b x1) (* c x2) (* d x3))
                          (+ (* a y0) (* b y1) (* c y2) (* d y3)))
                    result))
            (setq i (1- i))))))
    (nreverse result)))

(defun nl-canvas--sub-points (sub)
  "Return the points of SUB, newest first, as (X . Y); evaluate its curves."
  (let ((data (nl-canvas--sub-data sub)))
    (when (nl-canvas--sub-curved sub)
      (setq data (nl-canvas--flatten data))
      (setf (nl-canvas--sub-data sub) data
            (nl-canvas--sub-curved sub) nil))
    data))

(defun nl-canvas--curve-end (e)
  "The last point of the curve E, with the arithmetic of the others."
  (let ((x1 (aref e 0)) (y1 (aref e 1)) (x2 (aref e 2)) (y2 (aref e 3))
        (x3 (aref e 4)) (y3 (aref e 5)) (x0 (aref e 6)) (y0 (aref e 7)))
    (cons (+ (* 0.0 x0) (* 0.0 x1) (* 0.0 x2) (* 1.0 x3))
          (+ (* 0.0 y0) (* 0.0 y1) (* 0.0 y2) (* 1.0 y3)))))

(defun nl-canvas-begin-path (canvas)
  (setf (nl-canvas--canvas-path canvas) nil))

(defun nl-canvas--device (canvas x y)
  "Return the user point X, Y of CANVAS in device coordinates."
  (let ((m (nl-canvas--state-matrix (nl-canvas--st canvas))))
    (cons (+ (* (aref m 0) x) (* (aref m 2) y) (aref m 4))
          (+ (* (aref m 1) x) (* (aref m 3) y) (aref m 5)))))

(defun nl-canvas--start (canvas point)
  (push (nl-canvas--sub-make :data (list point) :count 1)
        (nl-canvas--canvas-path canvas)))

(defun nl-canvas--point (canvas point)
  "Append the device POINT to the current subpath, starting one if needed."
  (let ((sub (car (nl-canvas--canvas-path canvas))))
    (cond ((null sub) (nl-canvas--start canvas point))
          (t (let* ((data (nl-canvas--sub-data sub))
                    (n (or (nl-canvas--sub-count sub) (length data))))
               (when (> n 200000)
                 (nl-canvas--error 'limit "path too long"))
               (setf (nl-canvas--sub-count sub) (1+ n)
                     (nl-canvas--sub-data sub) (cons point data)))))))

(defun nl-canvas-move-to (canvas x y)
  (when (if (and (nl-canvas--small-p x) (nl-canvas--small-p y)) t
          (nl-canvas--finite-p x y))
    (let* ((m (nl-canvas--state-matrix (nl-canvas--canvas-state canvas)))
           (point (nl-canvas--device-of m x y)))
      (nl-canvas--start canvas point))))

(defun nl-canvas-line-to (canvas x y)
  (when (if (and (nl-canvas--small-p x) (nl-canvas--small-p y)) t
          (nl-canvas--finite-p x y))
    (let* ((m (nl-canvas--state-matrix (nl-canvas--canvas-state canvas)))
           (point (nl-canvas--device-of m x y))
           (sub (car (nl-canvas--canvas-path canvas))))
      (if (null sub)
          (nl-canvas--start canvas point)
        (let* ((data (nl-canvas--sub-data sub))
               (n (or (nl-canvas--sub-count sub) (length data))))
          (when (> n 200000)
            (nl-canvas--error 'limit "path too long"))
          (setf (nl-canvas--sub-count sub) (1+ n)
                (nl-canvas--sub-data sub) (cons point data)))))))

(defun nl-canvas-close-path (canvas)
  (let* ((sub (car (nl-canvas--canvas-path canvas)))
         (data (and sub (nl-canvas--sub-data sub))))
    ;; The oldest element is always a point, and a curve stands for one at least.
    (when (cdr data)
      (setf (nl-canvas--sub-closed sub) t)
      (nl-canvas--start canvas (car (last data))))))

(defun nl-canvas--cubic (canvas c1 c2 end)
  "Append a cubic curve with the device points C1, C2 and END."
  (unless (nl-canvas--canvas-path canvas)
    (nl-canvas--start canvas c1))
  (let* ((sub (car (nl-canvas--canvas-path canvas)))
         (data (nl-canvas--sub-data sub))
         (count (or (nl-canvas--sub-count sub) (length data)))
         (start (car data)))
    (unless (consp start)
      (setq start (nl-canvas--curve-end start)))
    (let* ((x0 (car start)) (y0 (cdr start))
           (x1 (car c1)) (y1 (cdr c1))
           (x2 (car c2)) (y2 (cdr c2))
           (x3 (car end)) (y3 (cdr end))
           (bend (max (abs (+ x0 (* -2 x1) x2)) (abs (+ y0 (* -2 y1) y2))
                      (abs (+ x1 (* -2 x2) x3)) (abs (+ y1 (* -2 y2) y3))))
           (n (max 1 (min 500 (ceiling (sqrt (* 5.0 bend)))))))
      (when (> (+ count n) 200001)
        (nl-canvas--error 'limit "path too long"))
      (setf (nl-canvas--sub-data sub)
            (cons (vector x1 y1 x2 y2 x3 y3 x0 y0 n) data)
            (nl-canvas--sub-count sub) (+ count n)
            (nl-canvas--sub-curved sub) t))))

(defun nl-canvas-bezier-curve-to (canvas c1x c1y c2x c2y x y)
  (when (nl-canvas--finite-p c1x c1y c2x c2y x y)
    (nl-canvas--cubic canvas (nl-canvas--device canvas c1x c1y)
                      (nl-canvas--device canvas c2x c2y)
                      (nl-canvas--device canvas x y))))

(defun nl-canvas-quadratic-curve-to (canvas cx cy x y)
  (when (if (and (nl-canvas--small-p cx) (nl-canvas--small-p cy)
                 (nl-canvas--small-p x) (nl-canvas--small-p y))
            t
          (nl-canvas--finite-p cx cy x y))
    (let* ((m (nl-canvas--state-matrix (nl-canvas--canvas-state canvas)))
           (q (nl-canvas--device-of m cx cy))
           (end (nl-canvas--device-of m x y)))
      (unless (nl-canvas--canvas-path canvas)
        (nl-canvas--start canvas q))
      (let ((start (car (nl-canvas--sub-data (car (nl-canvas--canvas-path canvas))))))
        (unless (consp start)
          (setq start (nl-canvas--curve-end start)))
        (nl-canvas--cubic
         canvas
         (cons (+ (car start) (* (/ 2.0 3) (- (car q) (car start))))
               (+ (cdr start) (* (/ 2.0 3) (- (cdr q) (cdr start)))))
         (cons (+ (car end) (* (/ 2.0 3) (- (car q) (car end))))
               (+ (cdr end) (* (/ 2.0 3) (- (cdr q) (cdr end)))))
         end)))))

(defun nl-canvas--sweep (start end ccw)
  "Return the signed angle swept by an arc from START to END."
  (let ((tau (* 2 nl-canvas--pi)))
    (if ccw
        (if (>= (- start end) tau)
            (- tau)
          (- (mod (- start end) tau)))
      (if (>= (- end start) tau)
          tau
        (mod (- end start) tau)))))

(defun nl-canvas--elliptic-point (m x y rx ry cr sr u v)
  "The device point by M of U, V on the unit circle of an ellipse.
CR and SR are the cosine and sine of its rotation."
  (let ((px (+ x (- (* cr rx u) (* sr ry v))))
        (py (+ y (* sr rx u) (* cr ry v))))
    (nl-canvas--device-of m px py)))

(defun nl-canvas--elliptic (canvas x y rx ry rotation start sweep)
  "Append an elliptic arc as cubic curves, starting with a line to its start."
  (let* ((m (nl-canvas--state-matrix (nl-canvas--canvas-state canvas)))
         (cr (cos rotation))
         (sr (sin rotation))
         (n (max 1 (ceiling (/ (abs sweep) (/ nl-canvas--pi 2) 1.0001))))
         (step (/ sweep (float n)))
         (k (/ (* 4 (/ (sin (/ step 4.0)) (cos (/ step 4.0)))) 3))
         (a start) (ca (cos a)) (sa (sin a)))
    (nl-canvas--point canvas (nl-canvas--elliptic-point
                              m x y rx ry cr sr ca sa))
    (unless (= sweep 0)
      (dotimes (_ n)
        (let* ((b (+ a step))
               (cb (cos b)) (sb (sin b)))
          (nl-canvas--cubic canvas
                            (nl-canvas--elliptic-point
                             m x y rx ry cr sr (- ca (* k sa)) (+ sa (* k ca)))
                            (nl-canvas--elliptic-point
                             m x y rx ry cr sr (+ cb (* k sb)) (- sb (* k cb)))
                            (nl-canvas--elliptic-point
                             m x y rx ry cr sr cb sb))
          (setq a b ca cb sa sb))))))

(defun nl-canvas-ellipse (canvas x y rx ry rotation start end &optional ccw)
  (when (if (and (nl-canvas--small-p x) (nl-canvas--small-p y)
                 (nl-canvas--small-p rx) (nl-canvas--small-p ry)
                 (nl-canvas--small-p rotation)
                 (nl-canvas--small-p start) (nl-canvas--small-p end))
            t
          (nl-canvas--finite-p x y rx ry rotation start end))
    (when (or (< rx 0) (< ry 0))
      (nl-canvas--error 'bad-argument "negative radius"))
    (nl-canvas--elliptic canvas x y rx ry rotation start
                         (nl-canvas--sweep start end (and ccw (not (eq ccw :false)))))))

(defun nl-canvas-arc (canvas x y radius start end &optional ccw)
  (nl-canvas-ellipse canvas x y radius radius 0 start end ccw))

(defun nl-canvas-rect (canvas x y width height)
  (when (if (and (nl-canvas--small-p x) (nl-canvas--small-p y)
                 (nl-canvas--small-p width) (nl-canvas--small-p height))
            t
          (nl-canvas--finite-p x y width height))
    (let* ((m (nl-canvas--state-matrix (nl-canvas--canvas-state canvas)))
           (right (+ x width))
           (bottom (+ y height))
           (p0 (nl-canvas--device-of m x y))
           (p1 (nl-canvas--device-of m right y))
           (p2 (nl-canvas--device-of m right bottom))
           (p3 (nl-canvas--device-of m x bottom)))
      (push (nl-canvas--sub-make :data (list p3 p2 p1 p0) :count 4 :closed t)
            (nl-canvas--canvas-path canvas))
      (nl-canvas--start canvas p0))))

(defun nl-canvas-round-rect (canvas x y width height &optional radii)
  "Append a rectangle with rounded corners.
RADII is a number or a list or vector of one to four radii, as in CSS:
top left, top right, bottom right, bottom left."
  (let* ((r (cond ((null radii) '(0))
                  ((numberp radii) (list radii))
                  (t (append radii nil))))
         (r (pcase (length r)
              (1 (list (nth 0 r) (nth 0 r) (nth 0 r) (nth 0 r)))
              (2 (list (nth 0 r) (nth 1 r) (nth 0 r) (nth 1 r)))
              (3 (list (nth 0 r) (nth 1 r) (nth 2 r) (nth 1 r)))
              (4 r)
              (_ (nl-canvas--error 'bad-argument "one to four radii are needed")))))
    (when (apply #'nl-canvas--finite-p x y width height r)
      (when (cl-some (lambda (v) (< v 0)) r)
        (nl-canvas--error 'bad-argument "negative radius"))
      (when (< width 0) (setq x (+ x width) width (- width)))
      (when (< height 0) (setq y (+ y height) height (- height)))
      (cl-destructuring-bind (tl tr br bl) r
        (let ((scale 1.0))
          (dolist (side (list (cons (+ tl tr) width) (cons (+ bl br) width)
                              (cons (+ tl bl) height) (cons (+ tr br) height)))
            (when (> (car side) (cdr side))
              (setq scale (min scale (/ (cdr side) (float (car side)))))))
          (setq tl (* tl scale) tr (* tr scale) br (* br scale) bl (* bl scale)))
        (let ((quarter (/ nl-canvas--pi 2)))
          (nl-canvas--start canvas (nl-canvas--device canvas (+ x tl) y))
          (nl-canvas--elliptic canvas (- (+ x width) tr) (+ y tr) tr tr 0 (- quarter) quarter)
          (nl-canvas--elliptic canvas (- (+ x width) br) (- (+ y height) br) br br 0 0 quarter)
          (nl-canvas--elliptic canvas (+ x bl) (- (+ y height) bl) bl bl 0 quarter quarter)
          (nl-canvas--elliptic canvas (+ x tl) (+ y tl) tl tl 0 nl-canvas--pi quarter)
          (nl-canvas-close-path canvas))))))

;;; Rasterizer

;; An edge is [FIRST END X DX DIRECTION]: it covers the sample rows FIRST
;; (inclusive) to END (exclusive); X is the crossing of the next of these rows
;; and DX its step, both in 1/65536 pixel.

(defun nl-canvas--add-edges (buckets poly top bottom)
  "Put the edges of the polygon POLY into BUCKETS, one list per pixel row.
POLY is a vector [X0 Y0 X1 Y1 ...]; rows TOP to BOTTOM are kept."
  (let* ((n (length poly))
         (samples nl-canvas--samples)
         (first (* top samples))
         (end (* bottom samples))
         (i 0))
    (while (< i n)
      (let* ((x0 (aref poly i))
             (y0 (aref poly (1+ i)))
             (j (if (< (+ i 2) n) (+ i 2) 0))
             (x1 (aref poly j))
             (y1 (aref poly (1+ j)))
             (dir 1))
        (unless (= y0 y1)
          (when (> y0 y1)
            (let ((tx x0) (ty y0))
              (setq x0 x1 y0 y1 x1 tx y1 ty dir -1)))
          (let ((s0 (max first (ceiling (- (* y0 samples) 0.5))))
                (s1 (min end (ceiling (- (* y1 samples) 0.5)))))
            (when (< s0 s1)
              (let* ((slope (/ (- x1 x0) (- y1 y0)))
                     (x (+ x0 (* (- (/ (+ s0 0.5) samples) y0) slope)))
                     (r (- (/ s0 samples) top)))
                (aset buckets r
                      (cons (vector s0 s1 (round (* x 65536))
                                    (round (* (/ slope samples) 65536)) dir)
                            (aref buckets r)))))))
      (setq i (+ i 2))))))

(defun nl-canvas--sweep-row (active row left right evenodd delta area &optional cells)
  "Accumulate the coverage of pixel ROW into DELTA and AREA.
Return (FIRST . LAST) of the columns touched, or nil.
CELLS, a cons, collects in its car the columns where the coverage may change."
  (let ((samples nl-canvas--samples)
        (low (* left 256))
        (high (* right 256))
        (first right)
        (last left)
        (weight 1)
        (k 0))
    ;; Edges that are upright all through the row: every sample is the same.
    (let ((list active)
          (s0 (* row samples))
          (s1 (* (1+ row) samples)))
      (while (and list
                  (let ((e (car list)))
                    (and (= (aref e 3) 0) (<= (aref e 0) s0) (>= (aref e 1) s1))))
        (setq list (cdr list)))
      (unless list (setq weight samples)))
    (while (< k samples)
      (let ((s (+ (* row samples) k))
            (list active)
            (crossings nil))
        (while list
          (let ((e (car list)))
            (when (and (>= s (aref e 0)) (< s (aref e 1)))
              (let ((x (ash (aref e 2) -8)))
                (when (< x low) (setq x low))
                (when (> x high) (setq x high))
                (push (+ (* x 4) (if (> (aref e 4) 0) 1 0)) crossings)
                (aset e 2 (+ (aref e 2) (aref e 3))))))
          (setq list (cdr list)))
        (when crossings
          (if (and (cdr crossings) (null (cddr crossings)))
              (when (< (cadr crossings) (car crossings))
                (setq crossings (list (cadr crossings) (car crossings))))
            (setq crossings (sort crossings #'<)))
          (let ((wind 0) (from nil))
            (while crossings
              (let* ((c (car crossings))
                     (x (ash c -2))
                     (inside nil))
                (setq wind (+ wind (if (= (logand c 1) 1) 1 -1)))
                (setq inside (if evenodd (= (logand wind 1) 1) (/= wind 0)))
                (cond ((and inside (not from)) (setq from x))
                      ((and from (not inside))
                       (when (> x from)
                         (let ((ia (ash from -8))
                               (ib (ash x -8)))
                           (if (= ia ib)
                               (aset area ia (+ (aref area ia) (* weight (- x from))))
                             (aset area ia (+ (aref area ia) (* weight (- 256 (logand from 255)))))
                             (aset delta (1+ ia) (+ (aref delta (1+ ia)) (* weight 256)))
                             (aset delta ib (- (aref delta ib) (* weight 256)))
                             (aset area ib (+ (aref area ib) (* weight (logand x 255)))))
                           (when cells
                             ;; The samples of a row mostly touch the same columns.
                             (let ((seen (car cells)) (next (1+ ia)))
                               (unless (memq ia seen) (setq seen (cons ia seen)))
                               (unless (memq next seen) (setq seen (cons next seen)))
                               (unless (memq ib seen) (setq seen (cons ib seen)))
                               (setcar cells seen)))
                           (when (< ia first) (setq first ia))
                           (when (> ib last) (setq last ib))))
                       (setq from nil))))
              (setq crossings (cdr crossings))))))
      (setq k (+ k weight)))
    (and (< first right) (cons first last))))

(defun nl-canvas--emit-spans (row span cells right delta area cov full emit run)
  "Give the pixel ROW to EMIT and RUN, see `nl-canvas--raster'.
CELLS are the columns where DELTA or AREA may not be 0; SPAN is what
`nl-canvas--sweep-row' returned."
  (let* ((x (car span))
         (last (cdr span))
         (to (min right (1+ last)))
         (running 0)
         (from x))
    (setq cells (sort cells #'<))
    (while (<= x last)
      (while (and cells (< (car cells) x)) (setq cells (cdr cells)))
      (let ((next (if cells (min (car cells) (1+ last)) (1+ last))))
        (if (> (- next x) 8)
            ;; Nothing changes before NEXT.
            (let ((value (/ (* running 255) full))
                  (end (min next to)))
              (when (< from (min x to)) (funcall emit row from (min x to) cov))
              (when (and (> value 0) (< x end)) (funcall run row x end value))
              (setq x next from next))
          (setq running (+ running (aref delta x)))
          (aset cov x (/ (* (+ running (aref area x)) 255) full))
          (aset delta x 0)
          (aset area x 0)
          (setq x (1+ x)))))
    (aset delta (1+ last) 0)
    (when (< from (min x to)) (funcall emit row from (min x to) cov))))

(defun nl-canvas--raster (polygons evenodd bounds width emit &optional run)
  "Call EMIT (ROW FROM TO COVERAGE) for each row covered by POLYGONS.
EVENODD selects the winding rule, BOUNDS is [LEFT TOP RIGHT BOTTOM] and
COVERAGE a vector indexed by column, holding 0..255 from FROM below TO.
With RUN, long stretches of one coverage above 0 are not put in COVERAGE:
(RUN ROW FROM TO VALUE) is called for them and EMIT only for the rest."
  (let ((top (aref bounds 1))
        (bottom (aref bounds 3))
        (ylo 1e30) (yhi -1e30))
    (dolist (p polygons)
      (let ((i 1) (n (length p)))
        (while (< i n)
          (let ((y (aref p i)))
            (when (< y ylo) (setq ylo y))
            (when (> y yhi) (setq yhi y)))
          (setq i (+ i 2)))))
    (when (< ylo yhi)
      (setq top (max top (floor (max ylo -1e9)))
            bottom (min bottom (ceiling (min yhi 1e9)))))
    (when (and (< ylo yhi) (< top bottom) (< (aref bounds 0) (aref bounds 2)))
      (let ((left (aref bounds 0))
            (right (aref bounds 2))
            (buckets (make-vector (- bottom top) nil))
            (delta (make-vector (+ width 2) 0))
            (area (make-vector (+ width 2) 0))
            (cov (make-vector (+ width 2) 0))
            (full (* 256 nl-canvas--samples))
            (active nil)
            (row top))
        (dolist (p polygons)
          (nl-canvas--add-edges buckets p top bottom))
        (while (< row bottom)
          (let ((new (aref buckets (- row top))))
            (when new (setq active (nconc new active))))
          (when active
            (let* ((cells (and run (list nil)))
                   (span (nl-canvas--sweep-row active row left right evenodd
                                               delta area cells)))
              (when span
                (if run
                    (nl-canvas--emit-spans row span (car cells) right delta area
                                           cov full emit run)
                  (let ((x (car span))
                        (to (min right (1+ (cdr span))))
                        (running 0))
                    (while (<= x (cdr span))
                      (setq running (+ running (aref delta x)))
                      (aset cov x (/ (* (+ running (aref area x)) 255) full))
                      (aset delta x 0)
                      (aset area x 0)
                      (setq x (1+ x)))
                    (aset delta x 0)
                    (when (< (car span) to)
                      (funcall emit row (car span) to cov))))))
            ;; Drop the edges that end in this row.
            (let ((limit (* (1+ row) nl-canvas--samples))
                  (rest active))
              (while (and rest (> (aref (car rest) 1) limit))
                (setq rest (cdr rest)))
              (when rest
                (let ((keep nil))
                  (dolist (e active)
                    (when (> (aref e 1) limit)
                      (push e keep)))
                  (setq active keep)))))
          (setq row (1+ row)))))))

;;; Painting

(defsubst nl-canvas--over (pixels i color a)
  "Blend #xRRGGBB00-ignoring-alpha COLOR with alpha A (1..255) onto pixel I."
  (if (>= a 255)
      (aset pixels i (logior color 255))
    (let* ((d (aref pixels i))
           (da (logand d 255))
           (na (- 255 a)))
      (if (= da 255)
          (aset pixels i
                (logior
                 (ash (/ (+ (* (ash color -24) a) (* (ash d -24) na) 127) 255) 24)
                 (ash (/ (+ (* (logand (ash color -16) 255) a)
                            (* (logand (ash d -16) 255) na) 127)
                         255)
                      16)
                 (ash (/ (+ (* (logand (ash color -8) 255) a)
                            (* (logand (ash d -8) 255) na) 127)
                         255)
                      8)
                 255))
        (let* ((w (/ (+ (* da na) 127) 255))
               (oa (+ a w))
               (half (ash oa -1)))
          (aset pixels i
                (logior
                 (ash (/ (+ (* (ash color -24) a) (* (ash d -24) w) half) oa) 24)
                 (ash (/ (+ (* (logand (ash color -16) 255) a)
                            (* (logand (ash d -16) 255) w) half)
                         oa)
                      16)
                 (ash (/ (+ (* (logand (ash color -8) 255) a)
                            (* (logand (ash d -8) 255) w) half)
                         oa)
                      8)
                 oa)))))))

(defun nl-canvas--solid-row (pixels base from to cov mask color alpha)
  "Paint COLOR on the row of PIXELS starting at BASE.
ALPHA is the global alpha, MASK the clip mask or nil."
  (let ((sa (/ (+ (* (logand color 255) alpha) 127) 255))
        (opaque (logior color 255))
        (x from))
    (while (< x to)
      (let ((c (aref cov x))
            (i (+ base x)))
        (when mask
          (setq c (/ (+ (* c (aref mask i)) 127) 255)))
        (when (> c 0)
          (if (and (= c 255) (= sa 255))
              (aset pixels i opaque)
            (let ((a (/ (+ (* sa c) 127) 255)))
              (when (> a 0)
                (nl-canvas--over pixels i color a))))))
      (setq x (1+ x)))))

(defun nl-canvas--solid-run (pixels from to value color alpha)
  "Paint COLOR with the coverage VALUE on PIXELS from index FROM below TO.
It is `nl-canvas--solid-row' for one coverage and no clip mask."
  (let* ((sa (/ (+ (* (logand color 255) alpha) 127) 255))
         (a (/ (+ (* sa value) 127) 255)))
    (cond
     ((and (= value 255) (= sa 255))
      (let ((opaque (logior color 255)))
        (while (< from to)
          (aset pixels from opaque)
          (setq from (1+ from)))))
     ((> a 0)
      (while (< from to)
        (nl-canvas--over pixels from color a)
        (setq from (1+ from)))))))

(defun nl-canvas--linear-row (pixels base from to cov mask lut alpha q step)
  "Paint a linear gradient; Q is its position at FROM and STEP per column."
  (let ((x from))
    (while (< x to)
      (let ((c (aref cov x))
            (i (+ base x)))
        (when mask
          (setq c (/ (+ (* c (aref mask i)) 127) 255)))
        (when (> c 0)
          (let* ((color (aref lut (cond ((<= q 0.0) 0)
                                        ((>= q 1.0) 1023)
                                        (t (truncate (+ (* q 1023.0) 0.5))))))
                 (a (/ (+ (* (/ (+ (* (logand color 255) alpha) 127) 255) c) 127) 255)))
            (when (> a 0)
              (nl-canvas--over pixels i color a)))))
      (setq q (+ q step))
      (setq x (1+ x)))))

(defun nl-canvas--radial-row (pixels base from to cov mask lut alpha inv row coords)
  "Paint a radial gradient; INV maps device to gradient coordinates."
  (let* ((x0 (nth 0 coords)) (y0 (nth 1 coords)) (r0 (nth 2 coords))
         (dx (- (nth 3 coords) x0))
         (dy (- (nth 4 coords) y0))
         (dr (- (nth 5 coords) r0))
         (qa (- (+ (* dx dx) (* dy dy)) (* dr dr)))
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
                 (qb (+ (* ux dx) (* uy dy) (* r0 dr)))
                 (qc (- (+ (* ux ux) (* uy uy)) (* r0 r0)))
                 (q (if (< (abs qa) 1e-9)
                        (and (/= qb 0)
                             (let ((v (/ qc (* 2.0 qb))))
                               (and (>= (+ r0 (* v dr)) 0) v)))
                      (let ((disc (- (* qb qb) (* qa qc))))
                        (when (>= disc 0)
                          (let* ((root (sqrt disc))
                                 (v1 (/ (+ qb root) qa))
                                 (v2 (/ (- qb root) qa))
                                 (hi (max v1 v2))
                                 (lo (min v1 v2)))
                            (cond ((>= (+ r0 (* hi dr)) 0) hi)
                                  ((>= (+ r0 (* lo dr)) 0) lo))))))))
            (when q
              (let* ((color (aref lut (cond ((<= q 0.0) 0)
                                            ((>= q 1.0) 1023)
                                            (t (truncate (+ (* q 1023.0) 0.5))))))
                     (a (/ (+ (* (/ (+ (* (logand color 255) alpha) 127) 255) c) 127) 255)))
                (when (> a 0)
                  (nl-canvas--over pixels i color a)))))))
      (setq x (1+ x)))))

(defun nl-canvas--clip-bounds (canvas)
  (or (nl-canvas--state-bounds (nl-canvas--st canvas))
      (vector 0 0 (nl-canvas--canvas-width canvas) (nl-canvas--canvas-height canvas))))

(defun nl-canvas--linear-painter (pixels width mask alpha inv lut coords)
  "Return the row painter of a linear gradient, or nil when it is degenerate."
  (let* ((x0 (nth 0 coords))
         (y0 (nth 1 coords))
         (dx (- (nth 2 coords) x0))
         (dy (- (nth 3 coords) y0))
         (d2 (+ (* dx dx) (* dy dy))))
    (when (> d2 0)
      (let ((step (/ (+ (* (aref inv 0) dx) (* (aref inv 1) dy)) d2)))
        (lambda (row from to cov)
          (let* ((px (+ from 0.5))
                 (py (+ row 0.5))
                 (ux (+ (* (aref inv 0) px) (* (aref inv 2) py) (aref inv 4)))
                 (uy (+ (* (aref inv 1) px) (* (aref inv 3) py) (aref inv 5))))
            (nl-canvas--linear-row
             pixels (* row width) from to cov mask lut alpha
             (/ (+ (* (- ux x0) dx) (* (- uy y0) dy)) d2)
             step)))))))

(defun nl-canvas--painter (canvas style)
  "Return a function painting a row of coverage with STYLE, or nil."
  (let* ((st (nl-canvas--st canvas))
         (pixels (nl-canvas--pixels canvas))
         (width (nl-canvas--canvas-width canvas))
         (mask (nl-canvas--state-mask st))
         (alpha (nl-canvas--state-alpha st)))
    (cond
     ((integerp style)
      (lambda (row from to cov)
        (nl-canvas--solid-row pixels (* row width) from to cov mask style alpha)))
     ((nl-canvas--pattern-p style) (nl-canvas--pattern-painter canvas style))
     (t
      (let ((inv (nl-canvas--invert (nl-canvas--state-matrix st)))
            (lut (nl-canvas--lut style))
            (coords (nl-canvas--gradient-coords style)))
        (cond
         ((not (and inv (nl-canvas--gradient-stops style))) nil)
         ((eq (nl-canvas--gradient-kind style) 'radial)
          (lambda (row from to cov)
            (nl-canvas--radial-row pixels (* row width) from to cov mask
                                   lut alpha inv row coords)))
         ((eq (nl-canvas--gradient-kind style) 'conic)
          (nl-canvas--conic-painter pixels width mask alpha inv lut coords))
         (t (nl-canvas--linear-painter pixels width mask alpha inv lut coords))))))))

(defun nl-canvas--run-painter (canvas style)
  "Return a function painting a stretch of one coverage with STYLE, or nil."
  (let ((st (nl-canvas--st canvas)))
    (when (and (integerp style) (not (nl-canvas--state-mask st)))
      (let ((pixels (nl-canvas--pixels canvas))
            (width (nl-canvas--canvas-width canvas))
            (alpha (nl-canvas--state-alpha st)))
        (lambda (row from to value)
          (let ((base (* row width)))
            (nl-canvas--solid-run pixels (+ base from) (+ base to) value style alpha)))))))

(defun nl-canvas--paint (canvas polygons evenodd style)
  "Fill the device POLYGONS of CANVAS with STYLE, a colour or a gradient."
  (if (nl-canvas--state-effects (nl-canvas--st canvas))
      (nl-canvas--paint-effects canvas polygons evenodd style)
    (let ((b (nl-canvas--canvas-backend canvas)))
      (unless (and b (funcall (nl-canvas--backend-paint b)
                              canvas polygons evenodd style))
        (let ((emit (nl-canvas--painter canvas style)))
          (when emit
            (nl-canvas--raster polygons evenodd (nl-canvas--clip-bounds canvas)
                               (nl-canvas--canvas-width canvas) emit
                               (nl-canvas--run-painter canvas style))))))))

(defun nl-canvas--fill-area (canvas rect color)
  "Replace the pixel rectangle RECT of CANVAS with COLOR."
  (let ((b (nl-canvas--canvas-backend canvas)))
    (unless (and b (funcall (nl-canvas--backend-fill b) canvas rect color))
      (nl-canvas--fill-pixels (nl-canvas--pixels canvas)
                              (nl-canvas--canvas-width canvas) rect color))))

;;; Filling and clipping

(defun nl-canvas--polygon (points)
  "Return the list of (X . Y) POINTS as a vector [X0 Y0 X1 Y1 ...]."
  (let ((v (make-vector (* 2 (length points)) 0.0))
        (i 0))
    (dolist (p points)
      (aset v i (car p))
      (aset v (1+ i) (cdr p))
      (setq i (+ i 2)))
    v))

(defun nl-canvas--path-polygons (canvas)
  (let ((result nil))
    (dolist (sub (nl-canvas--canvas-path canvas))
      (when (cddr (nl-canvas--sub-points sub))
        (push (nl-canvas--polygon (nl-canvas--sub-points sub)) result)))
    result))

(defun nl-canvas--rule (rule)
  (eq (nl-canvas--keyword (or rule 'nonzero) '(nonzero evenodd)) 'evenodd))

(defvar nl-canvas--path-fill-function nil
  "Nil, or a function (CANVAS SUBPATHS EVENODD STYLE) for back ends which fill
subpaths with their curves; non-nil when it has done it.")

(defun nl-canvas-fill (canvas &optional path rule)
  "Fill PATH, else the current path, with the fill style.
RULE is `nonzero' or `evenodd'; it may be given in place of PATH."
  (if (nl-canvas-path2d-p path)
      (nl-canvas--with-path canvas path (lambda () (nl-canvas-fill canvas rule)))
    (let* ((st (nl-canvas--st canvas))
           (evenodd (nl-canvas--rule (or path rule))))
      (unless (and nl-canvas--path-fill-function
                   (nl-canvas--canvas-backend canvas)
                   (not (nl-canvas--state-effects st))
                   (funcall nl-canvas--path-fill-function canvas
                            (nl-canvas--canvas-path canvas) evenodd
                            (nl-canvas--state-fill-style st)))
        (nl-canvas--paint canvas (nl-canvas--path-polygons canvas) evenodd
                          (nl-canvas--state-fill-style st))))))

(defun nl-canvas-clip (canvas &optional path rule)
  "Restrict later drawing to the inside of PATH, else the current path.
RULE may be given in place of PATH."
  (if (nl-canvas-path2d-p path)
      (nl-canvas--with-path canvas path (lambda () (nl-canvas-clip canvas rule)))
    (nl-canvas--clip canvas (nl-canvas--rule (or path rule)))))

(defun nl-canvas--clip (canvas evenodd)
  (let* ((width (nl-canvas--canvas-width canvas))
         (height (nl-canvas--canvas-height canvas))
         (st (nl-canvas--st canvas))
         (old (nl-canvas--state-mask st))
         (polygons (nl-canvas--path-polygons canvas))
         (bounds (nl-canvas--clip-bounds canvas))
         ;; A mask is never changed once made, so equal clips may share it.
         (key (list polygons evenodd width height bounds))
         (found (cl-find-if (lambda (e) (and (eq (car e) old) (equal (nth 1 e) key)))
                            nl-canvas--clips)))
    (if found
        (setf (nl-canvas--state-mask st) (nth 2 found)
              (nl-canvas--state-bounds st) (nth 3 found))
      (let* ((rect (nl-canvas--upright-rect polygons))
             (b (nl-canvas--canvas-backend canvas))
             (clip (and b (nl-canvas--backend-clip b))))
        (unless (and clip (funcall clip canvas st old polygons evenodd bounds rect))
          (if rect
              (nl-canvas--clip-rect st old rect bounds width height)
            (nl-canvas--clip-raster st old polygons evenodd bounds width height))))
      (push (list old key (nl-canvas--state-mask st) (nl-canvas--state-bounds st))
            nl-canvas--clips)
      (when (nthcdr nl-canvas--clips-kept nl-canvas--clips)
        (setcdr (nthcdr (1- nl-canvas--clips-kept) nl-canvas--clips) nil)))))

(defconst nl-canvas--clips-kept 8
  "How many clip masks are remembered.")

(defvar nl-canvas--clips nil
  "The last clips, newest first: (OLD-MASK KEY MASK BOUNDS).")

(defun nl-canvas--upright-rect (polygons)
  "Return [X0 Y0 X1 Y1] when POLYGONS are one upright rectangle, else nil."
  (when (and polygons (null (cdr polygons)) (= (length (car polygons)) 8))
    (let ((v (car polygons)))
      (when (or (and (= (aref v 0) (aref v 2)) (= (aref v 4) (aref v 6))
                     (= (aref v 1) (aref v 7)) (= (aref v 3) (aref v 5)))
                (and (= (aref v 1) (aref v 3)) (= (aref v 5) (aref v 7))
                     (= (aref v 0) (aref v 6)) (= (aref v 2) (aref v 4))))
        (vector (min (aref v 0) (aref v 4)) (min (aref v 1) (aref v 5))
                (max (aref v 0) (aref v 4)) (max (aref v 1) (aref v 5)))))))

(defvar nl-canvas--mask-shapes (make-hash-table :test 'eq :weakness 'key)
  "For masks made by rectangles: (ROWS . SOLID).
ROWS is a vector of the rows of the mask, equal rows shared; the mask is 255
everywhere inside the rectangle SOLID.")

(defun nl-canvas--clip-rect (st old rect bounds width height)
  "Set the clip of the state ST to the rectangle RECT within the mask OLD.
The pixels are those of `nl-canvas--clip-raster': a mask only when an edge of
RECT is inside a pixel."
  (let* ((n nl-canvas--samples)
         (fixed (lambda (x)
                  (min (* 256 (aref bounds 2))
                       (max (* 256 (aref bounds 0))
                            (ash (round (* (min 1e9 (max -1e9 x)) 65536)) -8)))))
         (sample (lambda (y) (ceiling (- (* (min 1e9 (max -1e9 y)) n) 0.5))))
         (a (funcall fixed (aref rect 0)))
         (b (funcall fixed (aref rect 2)))
         (s0 (max (* n (aref bounds 1)) (funcall sample (aref rect 1))))
         (s1 (min (* n (aref bounds 3)) (funcall sample (aref rect 3)))))
    (if (not (and (< a b) (< s0 s1)))
        (setf (nl-canvas--state-bounds st) (vector 0 0 0 0))
      (let ((l (/ a 256)) (r (/ (+ b 255) 256))
            (top (/ s0 n)) (bottom (/ (+ s1 n -1) n)))
        (setf (nl-canvas--state-bounds st) (vector l top r bottom))
        (unless (and (= 0 (% a 256)) (= 0 (% b 256)) (= 0 (% s0 n)) (= 0 (% s1 n)))
          (let* ((shape (and old (gethash old nl-canvas--mask-shapes)))
                 (solid (cond ((not old) (vector 0 0 width height))
                              (shape (cdr shape))
                              (t (vector 0 0 0 0))))
                 (zero (make-vector width 0))
                 (rows (make-vector height zero))
                 (made nil)
                 (row top))
            (while (< row bottom)
              (let* ((k (- (min s1 (* n (1+ row))) (max s0 (* n row))))
                     (under (cond (shape (aref (car shape) row))
                                  (old row)))
                     (found (cl-find-if (lambda (m) (and (= (car m) k) (eq (cadr m) under)))
                                        made)))
                (unless found
                  (let ((line (make-vector width 0))
                        (x l)
                        (at (if (integerp under) (* under width) 0))
                        (from (cond (shape under) (old old))))
                    (while (< x r)
                      (let ((c (/ (* k (- (min b (* 256 (1+ x))) (max a (* 256 x))) 255)
                                  (* 256 n))))
                        (when from
                          (setq c (/ (+ (* c (aref from (+ at x))) 127) 255)))
                        (aset line x c))
                      (setq x (1+ x)))
                    (setq found (list k under line))
                    (push found made)))
                (aset rows row (nth 2 found)))
              (setq row (1+ row)))
            (let ((mask (apply #'vconcat (append rows nil))))
              (puthash mask
                       (cons rows
                             (vector (max (aref solid 0) (/ (+ a 255) 256))
                                     (max (aref solid 1) (/ (+ s0 n -1) n))
                                     (min (aref solid 2) (/ b 256))
                                     (min (aref solid 3) (/ s1 n))))
                       nl-canvas--mask-shapes)
              (setf (nl-canvas--state-mask st) mask))))))))

(defun nl-canvas--clip-raster (st old polygons evenodd bounds width height)
  "Set the mask of the state ST to POLYGONS within the mask OLD."
  (let ((mask (make-vector (* width height) 0))
        (left width) (top height) (right 0) (bottom 0))
    (nl-canvas--raster
     polygons evenodd bounds width
     (lambda (row from to cov)
       (let ((x from) (base (* row width)))
         (while (< x to)
           (let ((c (aref cov x)))
             (when old
               (setq c (/ (+ (* c (aref old (+ base x))) 127) 255)))
             (aset mask (+ base x) c))
           (setq x (1+ x))))
       (when (< from left) (setq left from))
       (when (> to right) (setq right to))
       (when (< row top) (setq top row))
       (when (>= row bottom) (setq bottom (1+ row)))))
    (setf (nl-canvas--state-mask st) mask)
    (setf (nl-canvas--state-bounds st)
          (if (< left right) (vector left top right bottom) (vector 0 0 0 0)))))

;;; Rectangles

(defun nl-canvas--device-rect (canvas x y width height)
  "Return the polygon of a user rectangle in device coordinates."
  (nl-canvas--polygon
   (list (nl-canvas--device canvas x y)
         (nl-canvas--device canvas (+ x width) y)
         (nl-canvas--device canvas (+ x width) (+ y height))
         (nl-canvas--device canvas x (+ y height)))))

(defun nl-canvas--pixel-rect (canvas x y width height)
  "Return [LEFT TOP RIGHT BOTTOM] when the rectangle lies on whole pixels."
  (let ((m (nl-canvas--state-matrix (nl-canvas--st canvas))))
    (when (and (= (aref m 1) 0) (= (aref m 2) 0))
      (let* ((x0 (+ (* (aref m 0) x) (aref m 4)))
             (y0 (+ (* (aref m 3) y) (aref m 5)))
             (x1 (+ x0 (* (aref m 0) width)))
             (y1 (+ y0 (* (aref m 3) height)))
             (whole (lambda (v) (< (abs (- v (round v))) 1e-6))))
        (when (and (funcall whole x0) (funcall whole y0)
                   (funcall whole x1) (funcall whole y1))
          (let ((w (nl-canvas--canvas-width canvas))
                (h (nl-canvas--canvas-height canvas)))
            (vector (max 0 (min w (round (min x0 x1))))
                    (max 0 (min h (round (min y0 y1))))
                    (max 0 (min w (round (max x0 x1))))
                    (max 0 (min h (round (max y0 y1)))))))))))

(defun nl-canvas--fill-pixels (pixels width rect color)
  "Set every pixel of RECT to COLOR."
  (let ((left (aref rect 0))
        (right (aref rect 2))
        (y (aref rect 1))
        (bottom (aref rect 3)))
    (if (and (= left 0) (= right width) (= y 0)
             (= (* width bottom) (length pixels)))
        (fillarray pixels color)
      (while (< y bottom)
        (let ((i (+ (* y width) left))
              (end (+ (* y width) right)))
          (while (< i end)
            (aset pixels i color)
            (setq i (1+ i))))
        (setq y (1+ y))))))

(defun nl-canvas--within (canvas rect)
  "The part of the pixel rectangle RECT inside the clip rectangle of CANVAS."
  (let ((bounds (nl-canvas--state-bounds (nl-canvas--st canvas))))
    (if (not bounds)
        rect
      (let ((left (max (aref rect 0) (aref bounds 0)))
            (top (max (aref rect 1) (aref bounds 1))))
        (vector left top (max left (min (aref rect 2) (aref bounds 2)))
                (max top (min (aref rect 3) (aref bounds 3))))))))

(defun nl-canvas-fill-rect (canvas x y width height)
  "Fill a rectangle with the fill style; the path is not changed."
  (when (nl-canvas--finite-p x y width height)
    (let* ((st (nl-canvas--st canvas))
           (style (nl-canvas--state-fill-style st))
           (rect (and (integerp style)
                      (= (logand style 255) 255)
                      (= (nl-canvas--state-alpha st) 255)
                      (null (nl-canvas--state-mask st))
                      (null (nl-canvas--state-effects st))
                      (nl-canvas--pixel-rect canvas x y width height))))
      (cond (rect (nl-canvas--fill-area canvas (nl-canvas--within canvas rect) style))
            ((and (/= width 0) (/= height 0))
             (nl-canvas--paint canvas (list (nl-canvas--device-rect canvas x y width height))
                               nil style))))))

(defun nl-canvas-clear-rect (canvas x y width height)
  "Make a rectangle transparent."
  (when (and (nl-canvas--finite-p x y width height) (/= width 0) (/= height 0))
    (let* ((st (nl-canvas--st canvas))
           (mask (nl-canvas--state-mask st))
           (w (nl-canvas--canvas-width canvas))
           (rect (and (null mask) (nl-canvas--pixel-rect canvas x y width height))))
      (if rect
          (nl-canvas--fill-area canvas (nl-canvas--within canvas rect) 0)
        (let ((pixels (nl-canvas--pixels canvas)))
         (nl-canvas--raster
         (list (nl-canvas--device-rect canvas x y width height)) nil
         (nl-canvas--clip-bounds canvas) w
         (lambda (row from to cov)
           (let ((x from) (base (* row w)))
             (while (< x to)
               (let ((c (aref cov x))
                     (i (+ base x)))
                 (when mask
                   (setq c (/ (+ (* c (aref mask i)) 127) 255)))
                 (when (> c 0)
                   (let* ((p (aref pixels i))
                          (a (/ (+ (* (logand p 255) (- 255 c)) 127) 255)))
                     (aset pixels i (if (= a 0) 0 (logior (logand p #xffffff00) a))))))
               (setq x (1+ x)))))))))))

;;; Stroking

;; Stroke geometry is built in user space, then transformed, so that the pen
;; follows the transform.  Every piece is a polygon of the same orientation;
;; the nonzero rule gives their union.

(defun nl-canvas--piece (matrix points out)
  "Transform the user space (X . Y) POINTS by MATRIX and push them on OUT."
  (let* ((a (aref matrix 0)) (b (aref matrix 1)) (c (aref matrix 2))
         (d (aref matrix 3)) (e (aref matrix 4)) (f (aref matrix 5))
         (v (make-vector (* 2 (length points)) 0.0))
         (n (length v))
         (i 0)
         (area 0.0))
    (dolist (p points)
      (let ((x (car p)) (y (cdr p)))
        (aset v i (+ (* a x) (* c y) e))
        (aset v (1+ i) (+ (* b x) (* d y) f))
        (setq i (+ i 2))))
    (setq i 0)
    (while (< i n)
      (let ((j (% (+ i 2) n)))
        (setq area (+ area (- (* (aref v i) (aref v (1+ j)))
                              (* (aref v j) (aref v (1+ i)))))))
      (setq i (+ i 2)))
    (when (< area 0)
      (let ((i 0) (j (- n 2)))
        (while (< i j)
          (let ((x (aref v i)) (y (aref v (1+ i))))
            (aset v i (aref v j))
            (aset v (1+ i) (aref v (1+ j)))
            (aset v j x)
            (aset v (1+ j) y))
          (setq i (+ i 2) j (- j 2)))))
    (cons v out)))

(defun nl-canvas--arc-points (cx cy radius from sweep scale)
  "Return points of an arc; SCALE is the largest device magnification."
  (let* ((n (max 2 (min 200 (ceiling (* (abs sweep) (sqrt (* radius scale)) 0.9)))))
         (points nil))
    (dotimes (i (1+ n))
      (let ((a (+ from (* sweep (/ (float i) n)))))
        (push (cons (+ cx (* radius (cos a))) (+ cy (* radius (sin a)))) points)))
    points))

(defun nl-canvas--dot (p hw cap matrix scale out)
  "Draw a zero length line at P."
  (cond ((eq cap 'round)
         (nl-canvas--piece matrix (nl-canvas--arc-points (car p) (cdr p) hw 0.0
                                                         (* 2 nl-canvas--pi) scale)
                           out))
        (t out)))

(defun nl-canvas--join (p0 p p1 st hw matrix scale out)
  "Add the join at P between the segments P0-P and P-P1."
  (let* ((ax (- (car p) (car p0))) (ay (- (cdr p) (cdr p0)))
         (bx (- (car p1) (car p))) (by (- (cdr p1) (cdr p)))
         (al (sqrt (+ (* ax ax) (* ay ay))))
         (bl (sqrt (+ (* bx bx) (* by by)))))
    (setq ax (/ ax al) ay (/ ay al) bx (/ bx bl) by (/ by bl))
    (let* ((cross (- (* ax by) (* ay bx)))
           (dot (+ (* ax bx) (* ay by)))
           (join (nl-canvas--state-line-join st)))
      (if (and (> dot 0) (< (* (abs cross) hw scale) 0.2))
          out
        (let* ((side (if (> cross 0) -1.0 1.0))
               (o1 (cons (+ (car p) (* side hw (- ay))) (+ (cdr p) (* side hw ax))))
               (o2 (cons (+ (car p) (* side hw (- by))) (+ (cdr p) (* side hw bx)))))
          (cond
           ((eq join 'round)
            (let* ((from (nl-canvas--atan2 (- (cdr o1) (cdr p)) (- (car o1) (car p))))
                   (sweep (nl-canvas--atan2 cross dot)))
              (when (< (abs cross) 1e-9)
                ;; A reversal: turn round the far side.
                (setq sweep (* side -1 nl-canvas--pi)))
              (nl-canvas--piece matrix
                                (cons p (nl-canvas--arc-points (car p) (cdr p) hw from
                                                               sweep scale))
                                out)))
           ((< (abs cross) 1e-9) out)
           ((and (eq join 'miter)
                 (> (+ 1 dot) 1e-9)
                 (<= (sqrt (/ 2.0 (+ 1 dot))) (nl-canvas--state-miter-limit st)))
            (nl-canvas--piece
             matrix
             (list p o1
                   (cons (+ (car p) (/ (+ (- (car o1) (car p)) (- (car o2) (car p))) (+ 1 dot)))
                         (+ (cdr p) (/ (+ (- (cdr o1) (cdr p)) (- (cdr o2) (cdr p))) (+ 1 dot))))
                   o2)
             out))
           (t (nl-canvas--piece matrix (list p o1 o2) out))))))))

(defun nl-canvas--stroke-line (points closed st matrix scale out)
  "Add the pieces of the polyline POINTS (a vector of user points) to OUT."
  (let* ((n (length points))
         (hw (/ (nl-canvas--state-line-width st) 2.0))
         (cap (nl-canvas--state-line-cap st))
         (segments (if closed n (1- n)))
         (i 0))
    (if (< n 2)
        (setq out (nl-canvas--dot (aref points 0) hw cap matrix scale out))
      (while (< i segments)
        (let* ((p (aref points i))
               (q (aref points (% (1+ i) n)))
               (dx (- (car q) (car p)))
               (dy (- (cdr q) (cdr p)))
               (len (sqrt (+ (* dx dx) (* dy dy))))
               (ux (/ dx len))
               (uy (/ dy len))
               (x0 (car p)) (y0 (cdr p))
               (x1 (car q)) (y1 (cdr q))
               (nx (* (- uy) hw))
               (ny (* ux hw)))
          (when (and (eq cap 'square) (not closed))
            (when (= i 0)
              (setq x0 (- x0 (* ux hw)) y0 (- y0 (* uy hw))))
            (when (= i (1- segments))
              (setq x1 (+ x1 (* ux hw)) y1 (+ y1 (* uy hw)))))
          (setq out (nl-canvas--piece matrix
                                      (list (cons (+ x0 nx) (+ y0 ny))
                                            (cons (+ x1 nx) (+ y1 ny))
                                            (cons (- x1 nx) (- y1 ny))
                                            (cons (- x0 nx) (- y0 ny)))
                                      out)))
        (setq i (1+ i)))
      (setq i (if closed 0 1))
      (while (< i (if closed n (1- n)))
        (setq out (nl-canvas--join (aref points (% (+ i n -1) n)) (aref points i)
                                   (aref points (% (1+ i) n)) st hw matrix scale out))
        (setq i (1+ i)))
      (when (and (eq cap 'round) (not closed))
        (setq out (nl-canvas--dot (aref points 0) hw cap matrix scale out))
        (setq out (nl-canvas--dot (aref points (1- n)) hw cap matrix scale out))))
    out))

(defun nl-canvas--dedupe (points closed)
  "Drop repeated points of the list POINTS; return a vector."
  (let ((result nil))
    (dolist (p points)
      (unless (and result
                   (< (abs (- (car p) (car (car result)))) 1e-7)
                   (< (abs (- (cdr p) (cdr (car result)))) 1e-7))
        (push p result)))
    (when (and closed (cdr result)
               (let ((a (car result)) (b (car (last result))))
                 (and (< (abs (- (car a) (car b))) 1e-7)
                      (< (abs (- (cdr a) (cdr b))) 1e-7))))
      (setq result (cdr result)))
    (vconcat (nreverse result))))

(defun nl-canvas--dashes (points closed dash offset)
  "Cut the polyline POINTS into the visible dashes; return a list of vectors."
  (let* ((n (length points))
         (pattern (vconcat dash))
         (count (length pattern))
         (total (apply #'+ 0.0 dash))
         (position (mod offset total))
         (index 0)
         (left 0.0)
         (length 0.0)
         (pieces 0)
         (current nil)
         (result nil)
         (starts-on nil)
         (i 0))
    (while (>= position (aref pattern index))
      (setq position (- position (aref pattern index))
            index (% (1+ index) count)))
    (setq left (- (aref pattern index) position))
    (dotimes (k (if closed n (1- n)))
      (let ((p (aref points k))
            (q (aref points (% (1+ k) n))))
        (setq length (+ length (sqrt (+ (expt (- (car q) (car p)) 2)
                                        (expt (- (cdr q) (cdr p)) 2)))))))
    (when (> (* (/ length total) count) 100000)
      (nl-canvas--error 'limit "too many dashes"))
    (when (= (% index 2) 0)
      (setq current (list (aref points 0)) starts-on t))
    (while (< i (if closed n (1- n)))
      (let* ((p (aref points i))
             (q (aref points (% (1+ i) n)))
             (dx (- (car q) (car p)))
             (dy (- (cdr q) (cdr p)))
             (len (sqrt (+ (* dx dx) (* dy dy))))
             (done 0.0))
        (while (< (+ done left) len)
          (setq done (+ done left))
          (let ((at (cons (+ (car p) (* dx (/ done len)))
                          (+ (cdr p) (* dy (/ done len))))))
            (if (= (% index 2) 0)
                (progn
                  (push at current)
                  (push (nreverse current) result)
                  (setq current nil pieces (1+ pieces)))
              (setq current (list at))))
          (setq index (% (1+ index) count)
                left (aref pattern index)))
        (setq left (- left (- len done)))
        (when current (push q current)))
      (setq i (1+ i)))
    (when current
      (setq current (nreverse current))
      (if (and closed starts-on result)
          ;; The last dash runs into the first one.
          (let ((head (car (last result))))
            (setq result (nconc (butlast result) (list (append current (cdr head))))))
        (push current result)))
    (mapcar (lambda (piece)
              (let ((v (nl-canvas--dedupe piece nil)))
                v))
            result)))

(defun nl-canvas--stroke-polygons (canvas subpaths)
  "Return the device polygons of the stroke of SUBPATHS."
  (let* ((st (nl-canvas--st canvas))
         (m (nl-canvas--state-matrix st))
         (inv (nl-canvas--invert m))
         (out nil))
    (when inv
      (let ((scale (sqrt (max (+ (expt (aref m 0) 2) (expt (aref m 1) 2))
                              (+ (expt (aref m 2) 2) (expt (aref m 3) 2))))))
        (dolist (sub subpaths)
          (let ((raw (nl-canvas--sub-points sub))
                (closed (nl-canvas--sub-closed sub)))
            (when (cdr raw)
              (let ((points
                     (nl-canvas--dedupe
                      (mapcar (lambda (p)
                                (cons (+ (* (aref inv 0) (car p)) (* (aref inv 2) (cdr p))
                                         (aref inv 4))
                                      (+ (* (aref inv 1) (car p)) (* (aref inv 3) (cdr p))
                                         (aref inv 5))))
                              (reverse raw))
                      closed))
                    (dash (nl-canvas--state-dash st)))
                (when (< (length points) 2) (setq closed nil))
                (if (and dash (> (length points) 1))
                    (dolist (piece (nl-canvas--dashes points closed dash
                                                      (nl-canvas--state-dash-offset st)))
                      (setq out (nl-canvas--stroke-line piece nil st m scale out)))
                  (setq out (nl-canvas--stroke-line points closed st m scale out)))))))))
    out))

(defun nl-canvas-stroke (canvas &optional path)
  "Draw the outline of PATH, else the current path, with the stroke style."
  (if path
      (nl-canvas--with-path canvas path (lambda () (nl-canvas-stroke canvas)))
    (let* ((st (nl-canvas--st canvas))
           (b (and (not (nl-canvas--state-effects st))
                   (nl-canvas--canvas-backend canvas)))
           (stroke (and b (nl-canvas--backend-stroke b))))
      (unless (and stroke
                   (funcall stroke canvas (nl-canvas--canvas-path canvas)
                            (nl-canvas--state-stroke-style st)))
        (nl-canvas--paint
         canvas
         (nl-canvas--stroke-polygons canvas (nl-canvas--canvas-path canvas))
         nil (nl-canvas--state-stroke-style st))))))

(defun nl-canvas-stroke-rect (canvas x y width height)
  "Draw the outline of a rectangle; the path is not changed."
  (when (nl-canvas--finite-p x y width height)
    (let ((saved (nl-canvas--canvas-path canvas)))
      (nl-canvas-begin-path canvas)
      (unwind-protect
          (progn (nl-canvas-rect canvas x y width height)
                 (nl-canvas-stroke canvas))
        (setf (nl-canvas--canvas-path canvas) saved)))))

;;; Text

(defun nl-canvas--font-entry (entry)
  "Return ENTRY (a font, a file name or (FILE . INDEX)) as a font."
  (cond ((nl-canvas--font-p entry) entry)
        ((stringp entry) (nl-canvas-font-open entry))
        ((consp entry) (nl-canvas-font-open (car entry) (cdr entry)))
        (t (nl-canvas--error 'bad-argument "bad font %S" entry))))

(defun nl-canvas-set-font (canvas size &optional fonts)
  "Set the text SIZE and the list FONTS tried in turn for each character.
SIZE is in pixels, a number or a string such as \"16px\".  Each font is a
file name, (FILE . INDEX) or the result of `nl-canvas-font-open'.  Without
FONTS the fonts stay as they were."
  (let ((st (nl-canvas--st canvas)))
    (when (stringp size)
      (unless (string-match "\\([0-9]+\\(\\.[0-9]+\\)?\\)px" size)
        (nl-canvas--error 'bad-argument "font size must be in px: %s" size))
      (setq size (string-to-number (match-string 1 size))))
    (unless (and (nl-canvas--finite-p size) (> size 0) (<= size 4096))
      (nl-canvas--error 'bad-argument "bad font size"))
    (setf (nl-canvas--state-font-size st) (float size))
    (when fonts
      (setf (nl-canvas--state-fonts st) (mapcar #'nl-canvas--font-entry fonts)))))

(defun nl-canvas-set-text-align (canvas align)
  (setf (nl-canvas--state-text-align (nl-canvas--st canvas))
        (nl-canvas--keyword align '(start end left right center))))

(defun nl-canvas-set-text-baseline (canvas baseline)
  (setf (nl-canvas--state-text-baseline (nl-canvas--st canvas))
        (nl-canvas--keyword baseline
                            '(alphabetic top hanging middle ideographic bottom))))

(defvar nl-canvas--default-fonts nil
  "Fonts used when a canvas names none, found once.")

(defun nl-canvas--fonts-of (canvas)
  (or (nl-canvas--state-fonts (nl-canvas--st canvas))
      nl-canvas--default-fonts
      (let ((files (delq nil (list (nl-canvas-find-font 'latin)
                                   (nl-canvas-find-font 'japanese)))))
        (unless files
          (nl-canvas--error 'font "no font given and none found"))
        (setq nl-canvas--default-fonts (mapcar #'nl-canvas-font-open files)))))

(defun nl-canvas--layout (canvas text)
  "Return (WIDTH . GLYPHS) of TEXT; each glyph is (FONT GID X) with X in pixels."
  (unless (stringp text)
    (nl-canvas--error 'bad-argument "text must be a string"))
  (when (> (length text) 100000)
    (nl-canvas--error 'limit "text too long"))
  (let ((fonts (nl-canvas--fonts-of canvas))
        (size (nl-canvas--state-font-size (nl-canvas--st canvas)))
        (x 0.0)
        (glyphs nil))
    (dolist (char (append text nil))
      (let ((char (if (memq char '(?\t ?\n ?\r)) ?\s char))
            (font nil)
            (gid 0)
            (list fonts))
        (while (and list (= gid 0))
          (setq gid (nl-canvas-font-glyph (car list) char))
          (when (> gid 0)
            (setq font (car list)))
          (setq list (cdr list)))
        (unless font (setq font (car fonts)))
        (push (list font gid x) glyphs)
        (setq x (+ x (/ (* size (nl-canvas-font-advance font gid))
                        (nl-canvas--font-units font))))))
    (nl-canvas--space-text (nl-canvas--st canvas) text (cons x (nreverse glyphs)))))

(defun nl-canvas--glyph-subpaths (m outline scale ox oy)
  "Return subpaths for OUTLINE at OX, OY (user space) under the matrix M."
  (let* ((a (* (aref m 0) scale)) (b (* (aref m 1) scale))
         (c (* (aref m 2) (- scale))) (d (* (aref m 3) (- scale)))
         (e (+ (* (aref m 0) ox) (* (aref m 2) oy) (aref m 4)))
         (f (+ (* (aref m 1) ox) (* (aref m 3) oy) (aref m 5)))
         (result nil))
    (dolist (contour outline)
      (let* ((start (car contour))
             (px (+ (* a (aref start 0)) (* c (aref start 1)) e))
             (py (+ (* b (aref start 0)) (* d (aref start 1)) f))
             (points (list (cons px py))))
        (dolist (seg (cdr contour))
          (let ((len (length seg)))
            (if (= len 2)
                (progn
                  (setq px (+ (* a (aref seg 0)) (* c (aref seg 1)) e)
                        py (+ (* b (aref seg 0)) (* d (aref seg 1)) f))
                  (push (cons px py) points))
              (let* ((x3 (+ (* a (aref seg (- len 2))) (* c (aref seg (1- len))) e))
                     (y3 (+ (* b (aref seg (- len 2))) (* d (aref seg (1- len))) f))
                     (qx (+ (* a (aref seg 0)) (* c (aref seg 1)) e))
                     (qy (+ (* b (aref seg 0)) (* d (aref seg 1)) f))
                     (x1 qx) (y1 qy) (x2 qx) (y2 qy))
                (if (= len 4)
                    (setq x1 (+ px (* 0.6666667 (- qx px))) y1 (+ py (* 0.6666667 (- qy py)))
                          x2 (+ x3 (* 0.6666667 (- qx x3))) y2 (+ y3 (* 0.6666667 (- qy y3))))
                  (setq x2 (+ (* a (aref seg 2)) (* c (aref seg 3)) e)
                        y2 (+ (* b (aref seg 2)) (* d (aref seg 3)) f)))
                (let ((n (max 1 (min 40 (ceiling
                                         (sqrt (* 3.0 (max (abs (+ px (* -2 x1) x2))
                                                           (abs (+ py (* -2 y1) y2))
                                                           (abs (+ x1 (* -2 x2) x3))
                                                           (abs (+ y1 (* -2 y2) y3))))))))))
                  (dotimes (i (1- n))
                    (let* ((s (/ (float (1+ i)) n))
                           (r (- 1.0 s))
                           (wa (* r r r)) (wb (* 3 r r s))
                           (wc (* 3 r s s)) (wd (* s s s)))
                      (push (cons (+ (* wa px) (* wb x1) (* wc x2) (* wd x3))
                                  (+ (* wa py) (* wb y1) (* wc y2) (* wd y3)))
                            points))))
                (setq px x3 py y3)
                (push (cons px py) points)))))
        (push (nl-canvas--sub-make :data points :closed t) result)))
    result))

(defun nl-canvas--text-subpaths (canvas text x y max-width)
  "Return the outlines of TEXT anchored at X, Y as closed device subpaths."
  (when (nl-canvas--finite-p x y)
    (let* ((st (nl-canvas--st canvas))
           (layout (nl-canvas--layout canvas text))
           (width (car layout))
           (squeeze (if (and max-width (< max-width width) (> width 0))
                        (/ (max 0 max-width) width)
                      1.0))
           (dy (nl-canvas--baseline-shift canvas))
           (dx (* squeeze (pcase (nl-canvas--state-text-align st)
                            ('center (- (/ width 2.0)))
                            ((or 'right 'end) (- width))
                            (_ 0.0))))
           (m (nl-canvas--multiply (nl-canvas--state-matrix st)
                                   squeeze 0.0 0.0 1.0 (+ x dx) (+ y dy)))
           (size (nl-canvas--state-font-size st))
           (result nil))
      (when (> squeeze 0)
        (dolist (g (cdr layout))
          (let ((font (nth 0 g)))
            (setq result (nconc (nl-canvas--glyph-subpaths
                                 m (nl-canvas-font-outline font (nth 1 g))
                                 (/ size (nl-canvas--font-units font)) (nth 2 g) 0.0)
                                result)))))
      result)))

(defun nl-canvas--text-polygons (canvas text x y max-width)
  "Return the device polygons of a filled text run."
  (mapcar (lambda (s) (nl-canvas--polygon (nl-canvas--sub-points s)))
          (nl-canvas--text-subpaths canvas text x y max-width)))

(defun nl-canvas--cached-text-polygons (canvas text x y max-width)
  "Reuse small text runs at their exact device position."
  (if (not (and (stringp text) (<= (length text) 128)
                (nl-canvas--finite-p x y)))
      (nl-canvas--text-polygons canvas text x y max-width)
    (let* ((st (nl-canvas--st canvas))
           (fonts (nl-canvas--fonts-of canvas))
           (cache (nl-canvas--canvas-text-cache canvas))
           (key (list text x y max-width (nl-canvas--state-font-size st)
                      (copy-sequence (nl-canvas--state-matrix st))
                      (nl-canvas--state-letter-spacing st)
                      (nl-canvas--state-word-spacing st)
                      (nl-canvas--state-kerning st)
                      (nl-canvas--state-text-align st)
                      (nl-canvas--state-text-baseline st))))
      (unless (and cache (= (length fonts) (length (car cache)))
                   (cl-every #'eq fonts (car cache)))
        (setq cache (cons fonts (make-hash-table :test 'equal)))
        (setf (nl-canvas--canvas-text-cache canvas) cache))
      (let ((hit (gethash key (cdr cache))))
        (if hit
            (cdr hit)
          (let ((polygons (nl-canvas--text-polygons canvas text x y max-width)))
            (when (<= (cl-loop for poly in polygons sum (length poly)) 8192)
              (when (>= (hash-table-count (cdr cache)) 128)
                (clrhash (cdr cache)))
              ;; The caller may reuse and mutate its string.
              (setcar key (copy-sequence text))
              (puthash key (cons t polygons) (cdr cache)))
            polygons))))))

(defun nl-canvas-fill-text (canvas text x y &optional max-width)
  "Draw TEXT at X, Y with the fill style."
  (unless (nl-canvas--text-by-backend canvas text x y max-width
                                      (nl-canvas--state-fill-style (nl-canvas--st canvas)))
    (nl-canvas--paint canvas
                      (nl-canvas--cached-text-polygons canvas text x y max-width)
                      nil (nl-canvas--state-fill-style (nl-canvas--st canvas)))))

(defun nl-canvas-stroke-text (canvas text x y &optional max-width)
  "Draw the outline of TEXT at X, Y with the stroke style."
  (nl-canvas--paint canvas
                    (nl-canvas--stroke-polygons
                     canvas (nl-canvas--text-subpaths canvas text x y max-width))
                    nil (nl-canvas--state-stroke-style (nl-canvas--st canvas))))

;;; Pictures

(defun nl-canvas-read-png (source)
  "Return the picture in SOURCE, a file name or the bytes of a PNG, as a canvas."
  (let* ((data (if (and (not (multibyte-string-p source))
                        (>= (length source) 8)
                        (equal (substring source 0 8) nl-canvas--png-magic))
                   source
                 (unless (file-readable-p source)
                   (nl-canvas--error 'png "cannot read %s" source))
                 (let ((size (nth 7 (file-attributes source))))
                   (when (> size (* 80 1024 1024))
                     (nl-canvas--error 'limit "PNG file too large"))
                   (nl-canvas--read-file source))))
         (canvas (condition-case err
                     (nl-canvas--decode-png data)
                   (nl-canvas-error (signal (car err) (cdr err)))
                   (error (nl-canvas--error 'png "malformed PNG: %S" err)))))
    (setf (nl-canvas--canvas-state canvas) (nl-canvas--state-make))
    canvas))

(defun nl-canvas--halve (pixels w h)
  "Return (PIXELS W H) of a picture half the size, averaging 2 by 2 pixels."
  (let* ((nw (max 1 (/ w 2)))
         (nh (max 1 (/ h 2)))
         (out (make-vector (* nw nh) 0)))
    (dotimes (y nh)
      (dotimes (x nw)
        (let ((r 0) (g 0) (b 0) (a 0))
          (dotimes (k 4)
            (let* ((p (aref pixels (+ (* (min (1- h) (+ (* 2 y) (/ k 2))) w)
                                      (min (1- w) (+ (* 2 x) (% k 2))))))
                   (pa (logand p 255)))
              (setq r (+ r (* pa (ash p -24)))
                    g (+ g (* pa (logand (ash p -16) 255)))
                    b (+ b (* pa (logand (ash p -8) 255)))
                    a (+ a pa))))
          (when (> a 0)
            (aset out (+ (* y nw) x)
                  (logior (ash (/ r a) 24) (ash (/ g a) 16) (ash (/ b a) 8)
                          (/ (+ a 2) 4)))))))
    (list out nw nh)))

(defun nl-canvas--image-row (pixels base from to cov mask alpha inv row source sw sh
                                    left top right bottom smooth)
  "Paint one row of a picture.
INV maps device to source coordinates; LEFT..BOTTOM is the source rectangle."
  (let ((x from)
        (py (+ row 0.5)))
    (ignore sh)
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
                (setq color (aref source (+ (* (max top (min bottom (floor v))) sw)
                                            (max left (min right (floor u))))))
              (let* ((fu (floor (* (- u 0.5) 256)))
                     (fv (floor (* (- v 0.5) 256)))
                     (u0 (ash fu -8)) (v0 (ash fv -8))
                     (tx (logand fu 255)) (ty (logand fv 255))
                     (ua (max left (min right u0))) (ub (max left (min right (1+ u0))))
                     (va (* sw (max top (min bottom v0))))
                     (vb (* sw (max top (min bottom (1+ v0)))))
                     (r 0) (g 0) (b 0) (a 0))
                (dotimes (k 4)
                  (let* ((p (aref source (+ (if (< k 2) va vb) (if (= (% k 2) 0) ua ub))))
                         (w (* (* (logand p 255) (if (= (% k 2) 0) (- 256 tx) tx))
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

(defun nl-canvas-draw-image (canvas image &rest args)
  "Draw IMAGE, a canvas, a PNG file name or PNG bytes, on CANVAS.
ARGS are (DX DY), (DX DY DW DH) or (SX SY SW SH DX DY DW DH), as in
CanvasRenderingContext2D."
  (let ((image (if (stringp image) (nl-canvas-read-png image) image)))
    (unless (nl-canvas-p image)
      (nl-canvas--error 'bad-argument "not a picture"))
    (unless (memq (length args) '(2 4 8))
      (nl-canvas--error 'bad-argument "draw-image takes 2, 4 or 8 numbers"))
    (when (apply #'nl-canvas--finite-p args)
      (let ((w (nl-canvas--canvas-width image))
            (h (nl-canvas--canvas-height image)))
        (cl-destructuring-bind (sx sy sw sh dx dy dw dh)
            (pcase (length args)
              (2 (list 0 0 w h (nth 0 args) (nth 1 args) w h))
              (4 (append (list 0 0 w h) args))
              (_ args))
          (when (< sw 0) (setq sx (+ sx sw) sw (- sw)))
          (when (< sh 0) (setq sy (+ sy sh) sh (- sh)))
          (when (< dw 0) (setq dx (+ dx dw) dw (- dw)))
          (when (< dh 0) (setq dy (+ dy dh) dh (- dh)))
          ;; Clip the source rectangle to the picture.
          (let ((kx (if (> sw 0) (/ dw (float sw)) 0))
                (ky (if (> sh 0) (/ dh (float sh)) 0)))
            (when (< sx 0) (setq dx (- dx (* sx kx)) dw (+ dw (* sx kx)) sw (+ sw sx) sx 0))
            (when (< sy 0) (setq dy (- dy (* sy ky)) dh (+ dh (* sy ky)) sh (+ sh sy) sy 0))
            (when (> (+ sx sw) w) (setq dw (- dw (* (- (+ sx sw) w) kx)) sw (- w sx)))
            (when (> (+ sy sh) h) (setq dh (- dh (* (- (+ sy sh) h) ky)) sh (- h sy))))
          (when (and (> sw 0) (> sh 0) (> dw 0) (> dh 0))
            (nl-canvas--draw-picture canvas image sx sy sw sh dx dy dw dh)))))))

(defun nl-canvas--draw-picture (canvas image sx sy sw sh dx dy dw dh)
  (if (nl-canvas--state-effects (nl-canvas--st canvas))
      (nl-canvas--picture-effects canvas image sx sy sw sh dx dy dw dh)
    (nl-canvas--draw-picture-1 canvas image sx sy sw sh dx dy dw dh)))

(defun nl-canvas--draw-picture-1 (canvas image sx sy sw sh dx dy dw dh)
  (let ((b (nl-canvas--canvas-backend canvas)))
    (unless (and b (funcall (nl-canvas--backend-picture b)
                            canvas image sx sy sw sh dx dy dw dh))
      (nl-canvas--draw-picture-cpu canvas image sx sy sw sh dx dy dw dh))))

(defun nl-canvas--draw-picture-cpu (canvas image sx sy sw sh dx dy dw dh)
  (let* ((st (nl-canvas--st canvas))
         (m (nl-canvas--state-matrix st))
         (full (nl-canvas--multiply
                (nl-canvas--multiply m (/ dw (float sw)) 0.0 0.0 (/ dh (float sh))
                                     (float dx) (float dy))
                1.0 0.0 0.0 1.0 (- (float sx)) (- (float sy))))
         (inv (nl-canvas--invert full)))
    (when inv
      (let ((source (nl-canvas--peek image))
            (stride (nl-canvas--canvas-width image))
            (rows (nl-canvas--canvas-height image))
            (left (floor sx))
            (top (floor sy))
            (right (1- (ceiling (+ sx sw))))
            (bottom (1- (ceiling (+ sy sh))))
            (smooth (nl-canvas--state-smoothing st))
            (quality (nl-canvas--state-smoothing-quality st)))
        ;; Drawing a picture onto itself must read the old pixels.
        (when (eq image canvas)
          (setq source (copy-sequence source)))
        ;; Below half size, average first so that detail does not vanish.
        (while (and smooth
                    (< (sqrt (+ (expt (aref full 0) 2) (expt (aref full 1) 2))) 0.5)
                    (< (sqrt (+ (expt (aref full 2) 2) (expt (aref full 3) 2))) 0.5)
                    (> stride 1) (> rows 1))
          (cl-destructuring-bind (p nw nh) (nl-canvas--halve source stride rows)
            (let ((kx (/ stride (float nw))) (ky (/ rows (float nh))))
              (setq full (nl-canvas--multiply full kx 0.0 0.0 ky 0.0 0.0)
                    inv (nl-canvas--invert full)
                    left (floor (/ left kx)) top (floor (/ top ky))
                    right (min (1- nw) (floor (/ right kx)))
                    bottom (min (1- nh) (floor (/ bottom ky)))
                    source p stride nw rows nh))))
        (let* ((pixels (nl-canvas--pixels canvas))
               (width (nl-canvas--canvas-width canvas))
               (mask (nl-canvas--state-mask st))
               (alpha (nl-canvas--state-alpha st))
               (p (lambda (x y)
                    (let ((q (nl-canvas--device canvas x y)))
                      (list (car q) (cdr q))))))
          (when (and smooth (eq quality 'high)
                     (>= (+ (expt (aref full 0) 2) (expt (aref full 1) 2)) 1.0001)
                     (>= (+ (expt (aref full 2) 2) (expt (aref full 3) 2)) 1.0001))
            (setq smooth 'cubic))
          (nl-canvas--raster
           (list (vconcat (funcall p dx dy) (funcall p (+ dx dw) dy)
                          (funcall p (+ dx dw) (+ dy dh)) (funcall p dx (+ dy dh))))
           nil (nl-canvas--clip-bounds canvas) width
           (lambda (row from to cov)
             (if (eq smooth 'cubic)
                 (nl-canvas--cubic-row pixels (* row width) from to cov mask alpha inv row
                                       source stride left top right bottom)
               (nl-canvas--image-row pixels (* row width) from to cov mask alpha inv row
                                     source stride rows left top right bottom smooth)))))))))

;;; PNG output

(defun nl-canvas-to-png (canvas)
  "Return CANVAS as a PNG file in a unibyte string."
  (nl-canvas--encode-png canvas))

(defun nl-canvas-write-png (canvas file)
  "Write CANVAS to FILE as a PNG."
  (let ((coding-system-for-write 'binary))
    (write-region (nl-canvas-to-png canvas) nil file nil 'silent))
  file)

;;; Speed

(defconst nl-canvas--hot-functions
  '(nl-canvas--add-edges nl-canvas--sweep-row nl-canvas--raster nl-canvas--solid-row
    nl-canvas--solid-run nl-canvas--emit-spans
    nl-canvas--linear-row nl-canvas--radial-row nl-canvas--image-row nl-canvas--halve nl-canvas--draw-picture-cpu
    nl-canvas--paint nl-canvas--painter nl-canvas--clip nl-canvas--clip-raster nl-canvas--clip-rect nl-canvas--emit-spans nl-canvas--upright-rect nl-canvas--within nl-canvas--clip-bounds nl-canvas--polygon nl-canvas--path-polygons
    nl-canvas--piece nl-canvas--arc-points nl-canvas--join nl-canvas--stroke-line
    nl-canvas--dedupe nl-canvas--dashes nl-canvas--stroke-polygons nl-canvas--point
    nl-canvas--start nl-canvas--flatten nl-canvas--sub-points nl-canvas--curve-end
    nl-canvas--elliptic nl-canvas--elliptic-point nl-canvas--sweep
    nl-canvas-move-to nl-canvas-line-to nl-canvas-close-path nl-canvas-rect
    nl-canvas-quadratic-curve-to nl-canvas-bezier-curve-to nl-canvas-ellipse
    nl-canvas-arc nl-canvas--finite-p
    nl-canvas--device nl-canvas--cubic nl-canvas--fill-pixels nl-canvas--glyph-subpaths
    nl-canvas--layout nl-canvas--text-polygons nl-canvas--cached-text-polygons
    nl-canvas-font-glyph nl-canvas-font-advance nl-canvas--cmap4
    nl-canvas--cmap12 nl-canvas--t2-run nl-canvas--t2-path nl-canvas--t2-curve
    nl-canvas--t2-line nl-canvas--t2-move nl-canvas--t2-close nl-canvas--glyf-simple
    nl-canvas--quad-contour nl-canvas--crc32 nl-canvas--adler32 nl-canvas--row-same-p
    nl-canvas--row-sums nl-canvas--emit-row nl-canvas--common nl-canvas--zlib-pixels nl-canvas--opaque-p
    nl-canvas--bits-put nl-canvas--bits-byte nl-canvas--bits-literal
    nl-canvas--bits-match nl-canvas--code-index nl-canvas--reverse-bits
    nl-canvas--take nl-canvas--decode nl-canvas--inflate nl-canvas--unfilter
    nl-canvas--decode-png nl-canvas--huffman
    ;; Layers, styles and image data.
    nl-canvas--composite-cpu nl-canvas--porter nl-canvas--blend nl-canvas--blend-channel
    nl-canvas--blur-plane nl-canvas--box-rows nl-canvas--box-columns nl-canvas--convolve
    nl-canvas--shadow-layer nl-canvas--blur-layer nl-canvas--color-filter
    nl-canvas--pattern-row nl-canvas--conic-row nl-canvas--cubic-row
    nl-canvas-get-image-data nl-canvas-put-image-data
    ;; In nl-canvas-image.el, when that is loaded.
    nl-canvas-image--convert nl-canvas-image--convert-string nl-canvas-image--over
    nl-canvas-image--compose-chunk nl-canvas-image--compose nl-canvas-image--opaque-p
    nl-canvas-image--ready-vector)
  "Functions whose speed decides the speed of drawing.")

(defun nl-canvas-compile ()
  "Byte compile the inner loops when they were loaded as source.
Worth calling in a long running process: NeLisp runs compiled code about five
times faster, after a few seconds spent loading its compiler."
  ;; Some builds lack `byte-compile', or have it without the compiler library.
  (when (and (fboundp 'byte-compile) (require 'bytecomp nil t))
    (dolist (f nl-canvas--hot-functions)
      (unless (or (not (fboundp f)) (compiled-function-p (symbol-function f)))
        (byte-compile f)))))

(provide 'nl-canvas)
;;; nl-canvas.el ends here
