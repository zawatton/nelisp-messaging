;;; nl-canvas-host-2d.el --- CanvasRenderingContext2D  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The 2d context as a host object over nl-canvas, with the argument rules of
;; the HTML standard.  Each method is a Lisp function of fixed arity reached
;; through the prototype, so a call makes no argument list and compares no
;; method name.  The rectangle that each drawing call may change is recorded
;; on the canvas node.

;;; Code:

(require 'cl-lib)
(require 'nl-canvas)
(require 'nl-canvas-path)
(require 'nl-canvas-style)
(require 'nl-canvas-data)
(require 'nl-canvas-text)
(require 'nl-canvas-effects)
(require 'nl-canvas-composite)
(require 'nl-canvas-host-js)
(require 'nl-canvas-host-css)
(require 'nl-canvas-host-objects)
(require 'nl-canvas-host-webgl)

(defvar nl-canvas-host-webgl-function #'nl-canvas-host-webgl-context
  "Function (HOST NODE ATTRIBUTES) returning a WebGL context object, or nil.
The default one uses nl-webgl-js when it can be loaded.  While it is nil,
`getContext' of WebGL returns null.")

;;;; The record of a context

(cl-defstruct (nl-canvas-host-ctx (:constructor nl-canvas-host-ctx--make)
                                  (:copier nil))
  node                           ; the canvas node
  state                          ; vector of the values scripts read back
  stack                          ; saved state vectors
  (depth 0))

(defconst nl-canvas-host-2d--defaults
  ["#000000" "#000000" 1.0 "source-over" "none" t "low" 1.0 "butt" "miter" 10.0 0.0
   0.0 "rgba(0, 0, 0, 0)" 0.0 0.0 "10px sans-serif" "start" "alphabetic" "ltr"
   "0px" "0px" "auto" "normal" "normal" "auto" "inherit"]
  "Values of the properties of a new context, in the order of
`nl-canvas-host-2d--names'.")

(defconst nl-canvas-host-2d--names
  '(fillStyle strokeStyle globalAlpha globalCompositeOperation filter
              imageSmoothingEnabled imageSmoothingQuality lineWidth lineCap lineJoin
              miterLimit lineDashOffset shadowBlur shadowColor shadowOffsetX
              shadowOffsetY font textAlign textBaseline direction letterSpacing
              wordSpacing fontKerning fontStretch fontVariantCaps textRendering lang)
  "Properties of the context, by index in the state vector.")

(defsubst nl-canvas-host-2d--ctx (this)
  "The record of the context THIS, else throw."
  (let ((d (nl-canvas-host--data this)))
    (if (nl-canvas-host-ctx-p d) d
      (nl-canvas-host--type-error "Illegal invocation"))))

(defsubst nl-canvas-host-2d--canvas (d)
  "The nl-canvas picture of the context record D."
  (nl-canvas-host-node-pic (nl-canvas-host-ctx-node d)))

;;;; What changed

(defun nl-canvas-host-2d--all (d)
  "Record that all of the picture of D may have changed."
  (setf (nl-canvas-host-node-dirty (nl-canvas-host-ctx-node d)) t))

(defun nl-canvas-host-2d--damage-rect (d c x y w h grow)
  "Record the user rectangle X Y W H grown by GROW device pixels."
  (let ((st (nl-canvas--st c)))
    (if (nl-canvas--state-effects st)
        (nl-canvas-host-2d--all d)
      (let* ((m (nl-canvas--state-matrix st))
             (a (aref m 0)) (b (aref m 1)) (cc (aref m 2)) (dd (aref m 3))
             (e (aref m 4)) (f (aref m 5))
             (x1 (+ x w)) (y1 (+ y h)))
        (if (and (= b 0) (= cc 0))
            (let ((p (+ (* a x) e)) (q (+ (* a x1) e))
                  (r (+ (* dd y) f)) (s (+ (* dd y1) f)))
              (nl-canvas-host--damage (nl-canvas-host-ctx-node d)
                                      (- (min p q) grow) (- (min r s) grow)
                                      (+ (max p q) grow) (+ (max r s) grow)))
          (let ((xa (+ (* a x) (* cc y) e)) (ya (+ (* b x) (* dd y) f))
                (xb (+ (* a x1) (* cc y) e)) (yb (+ (* b x1) (* dd y) f))
                (xc (+ (* a x) (* cc y1) e)) (yc (+ (* b x) (* dd y1) f))
                (xd (+ (* a x1) (* cc y1) e)) (yd (+ (* b x1) (* dd y1) f)))
            (nl-canvas-host--damage (nl-canvas-host-ctx-node d)
                                    (- (min xa xb xc xd) grow) (- (min ya yb yc yd) grow)
                                    (+ (max xa xb xc xd) grow) (+ (max ya yb yc yd) grow))))))))

(defun nl-canvas-host-2d--stroke-reach (c)
  "How far in device pixels a stroke of C reaches beyond its path."
  (let* ((st (nl-canvas--st c))
         (m (nl-canvas--state-matrix st)))
    (+ 2 (* (nl-canvas--state-line-width st)
            (max 1.0 (nl-canvas--state-miter-limit st))
            (+ (abs (aref m 0)) (abs (aref m 1)) (abs (aref m 2)) (abs (aref m 3)))))))

(defmacro nl-canvas-host-2d--reach (x y)
  "Widen X0 Y0 X1 Y1 by the point X, Y."
  `(let ((x ,x) (y ,y))
     (when (< x x0) (setq x0 x))
     (when (> x x1) (setq x1 x))
     (when (< y y0) (setq y0 y))
     (when (> y y1) (setq y1 y))))

(defun nl-canvas-host-2d--damage-path (d c grow)
  "Record the bounds of the current path of C grown by GROW.
A curve lies within its control points, so it is not evaluated for this."
  (if (nl-canvas--state-effects (nl-canvas--st c))
      (nl-canvas-host-2d--all d)
    (let ((x0 1e30) (y0 1e30) (x1 -1e30) (y1 -1e30))
      (dolist (sub (nl-canvas--canvas-path c))
        (dolist (e (nl-canvas--sub-data sub))
          (if (consp e)
              (nl-canvas-host-2d--reach (car e) (cdr e))
            (nl-canvas-host-2d--reach (aref e 0) (aref e 1))
            (nl-canvas-host-2d--reach (aref e 2) (aref e 3))
            (nl-canvas-host-2d--reach (aref e 4) (aref e 5)))))
      (when (<= x0 x1)
        (nl-canvas-host--damage (nl-canvas-host-ctx-node d)
                                (- x0 grow 1) (- y0 grow 1) (+ x1 grow 1) (+ y1 grow 1))))))

;;;; Fonts and text

(defvar nl-canvas-host-2d--fonts (make-hash-table :test 'equal)
  "Fonts opened before, by file name.")

(defun nl-canvas-host-2d--open (file)
  "The font of FILE, opened once."
  (or (gethash file nl-canvas-host-2d--fonts)
      (puthash file (nl-canvas-font-open file) nl-canvas-host-2d--fonts)))

(defun nl-canvas-host-2d--use-font (c parsed)
  "Give the canvas C the font PARSED from the CSS shorthand."
  (pcase-let ((`(,size ,bold ,italic ,families ,_) parsed))
    (let ((files (nl-canvas-host-css-font-files
                  (nl-canvas-host-fonts nl-canvas-host--current) families bold italic)))
      (condition-case nil
          (nl-canvas-set-font c (max 0.001 (min 4096 size))
                              (mapcar #'nl-canvas-host-2d--open files))
        (nl-canvas-error
         (nl-canvas-host--warn-once nl-canvas-host--current "a font"))))))

(defun nl-canvas-host-2d--ready-font (d c)
  "Make sure that the canvas C has fonts; non-nil when it has."
  (unless (nl-canvas--state-fonts (nl-canvas--st c))
    (nl-canvas-host-2d--use-font
     c (nl-canvas-host-css-font (aref (nl-canvas-host-ctx-state d) 16))))
  (nl-canvas--state-fonts (nl-canvas--st c)))

(defun nl-canvas-host-2d--text (value)
  "VALUE as the string that is drawn: white space becomes spaces."
  (let ((s (if (stringp value) value (nl-js--to-string value))))
    (when (> (length s) 10000) (nl-canvas-host--range-error "Text too long"))
    (nl-js--from-utf16 s)))

(defun nl-canvas-host-2d--draw-text (d text x y max stroke)
  "Draw TEXT at X Y, at most MAX wide, stroked when STROKE."
  (let ((c (nl-canvas-host-2d--canvas d)))
    (setq x (nl-canvas-host--num x) y (nl-canvas-host--num y))
    (when (nl-canvas-host--given max)
      (setq max (nl-canvas-host--num max))
      (unless (and (nl-canvas-host--finite max) (> max 0)) (setq x 0.0e+NaN)))
    (when (and (nl-canvas-host--fin x) (nl-canvas-host--fin y))
      (let ((string (nl-canvas-host-2d--text text)))
        (nl-canvas-host--guard
          (when (and (> (length string) 0) (nl-canvas-host-2d--ready-font d c)
                     (> (nl-canvas--state-font-size (nl-canvas--st c)) 0.01))
            (let* ((size (nl-canvas--state-font-size (nl-canvas--st c)))
                   (reach (* (+ (length string) 2)
                             (+ size (abs (nl-canvas--state-letter-spacing (nl-canvas--st c)))
                                (abs (nl-canvas--state-word-spacing (nl-canvas--st c)))))))
              (nl-canvas-host-2d--damage-rect d c (- x reach) (- y (* 2 size)) (* 2 reach) (* 4 size)
                                              (if stroke (nl-canvas-host-2d--stroke-reach c) 1)))
            (funcall (if stroke #'nl-canvas-stroke-text #'nl-canvas-fill-text)
                     c string x y (and (nl-canvas-host--given max) max))))))))

(defconst nl-canvas-host-2d--metrics
  '((:width . "width")
    (:actual-bounding-box-left . "actualBoundingBoxLeft")
    (:actual-bounding-box-right . "actualBoundingBoxRight")
    (:actual-bounding-box-ascent . "actualBoundingBoxAscent")
    (:actual-bounding-box-descent . "actualBoundingBoxDescent")
    (:font-bounding-box-ascent . "fontBoundingBoxAscent")
    (:font-bounding-box-descent . "fontBoundingBoxDescent")
    (:em-height-ascent . "emHeightAscent")
    (:em-height-descent . "emHeightDescent")
    (:hanging-baseline . "hangingBaseline")
    (:alphabetic-baseline . "alphabeticBaseline")
    (:ideographic-baseline . "ideographicBaseline"))
  "The keys of `nl-canvas-measure-text' and the names of TextMetrics.")

(defun nl-canvas-host-2d--measure (d text)
  "A TextMetrics object for TEXT."
  (let* ((c (nl-canvas-host-2d--canvas d))
         (string (nl-canvas-host-2d--text text))
         (plist (nl-canvas-host--guard
                  (and (nl-canvas-host-2d--ready-font d c)
                       (nl-canvas-measure-text c string))))
         (o (nl-canvas-host--wrap (nl-canvas-host--proto 'TextMetrics) 'metrics)))
    (dolist (m nl-canvas-host-2d--metrics)
      (nl-canvas-host--set o (cdr m) (or (plist-get plist (car m)) 0)))
    o))

;;;; Styles and properties

(defun nl-canvas-host-2d--paint-value (value)
  "For a style VALUE, (PAINT . SHADOW), or nil when it is not one.
PAINT goes to nl-canvas, SHADOW is what the property reads."
  (cond
   ((stringp value)
    (let ((c (nl-canvas-host-css-color (nl-js--from-utf16 value))))
      (and c (cons c (nl-canvas-host-css-serialize c)))))
   (t (let ((d (nl-canvas-host--data value)))
        (when (memq (car-safe d) '(gradient pattern))
          (cons (cdr d) value))))))

(defun nl-canvas-host-2d--word (value choices)
  "VALUE as a string when it is one of CHOICES, else nil."
  (let ((s (nl-canvas-host--str value)))
    (and (member s choices) s)))

(defun nl-canvas-host-2d--finite-num (value)
  "VALUE as a float when it is finite, else nil."
  (let ((n (nl-canvas-host--num value)))
    (and (nl-canvas-host--fin n) n)))

(defconst nl-canvas-host-2d--composites
  '("source-over" "source-in" "source-out" "source-atop" "destination-over" "destination-in"
    "destination-out" "destination-atop" "lighter" "copy" "xor" "multiply" "screen" "overlay"
    "darken" "lighten" "color-dodge" "color-burn" "hard-light" "soft-light" "difference"
    "exclusion" "hue" "saturation" "color" "luminosity"))

(defun nl-canvas-host-2d--setter (name)
  "The function (D C VALUE) that applies the property NAME.
It returns the value to read back, or nil when VALUE is ignored."
  (pcase name
    ('fillStyle
     (lambda (_d c v)
       (let ((p (nl-canvas-host-2d--paint-value v)))
         (when p (setf (nl-canvas--state-fill-style (nl-canvas--st c)) (car p)) (cdr p)))))
    ('strokeStyle
     (lambda (_d c v)
       (let ((p (nl-canvas-host-2d--paint-value v)))
         (when p (setf (nl-canvas--state-stroke-style (nl-canvas--st c)) (car p)) (cdr p)))))
    ('globalAlpha
     (lambda (_d c v)
       (let ((n (nl-canvas-host-2d--finite-num v)))
         (when (and n (>= n 0) (<= n 1)) (nl-canvas-set-global-alpha c n) (float n)))))
    ('globalCompositeOperation
     (lambda (_d c v)
       (let ((s (nl-canvas-host-2d--word v nl-canvas-host-2d--composites)))
         (when s (nl-canvas-set-global-composite-operation c s) s))))
    ('filter
     (lambda (_d c v)
       (let ((s (nl-canvas-host--str v)))
         (and (< (length s) 2000)
              (condition-case nil (progn (nl-canvas-set-filter c s) s)
                (nl-canvas-error nil))))))
    ('imageSmoothingEnabled
     (lambda (_d c v)
       (let ((b (and (nl-js--truthy v) t)))
         (nl-canvas-set-image-smoothing c b)
         (if b t :false))))  ; a sentinel: nil means ignored
    ('imageSmoothingQuality
     (lambda (_d c v)
       (let ((s (nl-canvas-host-2d--word v '("low" "medium" "high"))))
         (when s (nl-canvas-set-image-smoothing-quality c s) s))))
    ('lineWidth
     (lambda (_d c v)
       (let ((n (nl-canvas-host-2d--finite-num v)))
         (when (and n (> n 0)) (nl-canvas-set-line-width c n) (float n)))))
    ('lineCap
     (lambda (_d c v)
       (let ((s (nl-canvas-host-2d--word v '("butt" "round" "square"))))
         (when s (nl-canvas-set-line-cap c s) s))))
    ('lineJoin
     (lambda (_d c v)
       (let ((s (nl-canvas-host-2d--word v '("miter" "round" "bevel"))))
         (when s (nl-canvas-set-line-join c s) s))))
    ('miterLimit
     (lambda (_d c v)
       (let ((n (nl-canvas-host-2d--finite-num v)))
         (when (and n (> n 0)) (nl-canvas-set-miter-limit c n) (float n)))))
    ('lineDashOffset
     (lambda (_d c v)
       (let ((n (nl-canvas-host-2d--finite-num v)))
         (when n (nl-canvas-set-line-dash-offset c n) (float n)))))
    ('shadowBlur
     (lambda (_d c v)
       (let ((n (nl-canvas-host-2d--finite-num v)))
         (when (and n (>= n 0)) (nl-canvas-set-shadow-blur c (min n 500)) (float n)))))
    ('shadowColor
     (lambda (_d c v)
       (let ((color (nl-canvas-host-css-color (nl-canvas-host--str v))))
         (when color
           (nl-canvas-set-shadow-color c (format "#%08x" color))
           (nl-canvas-host-css-serialize color)))))
    ('shadowOffsetX
     (lambda (_d c v)
       (let ((n (nl-canvas-host-2d--finite-num v)))
         (when n (nl-canvas-set-shadow-offset-x c n) (float n)))))
    ('shadowOffsetY
     (lambda (_d c v)
       (let ((n (nl-canvas-host-2d--finite-num v)))
         (when n (nl-canvas-set-shadow-offset-y c n) (float n)))))
    ('font
     (lambda (_d c v)
       (let ((p (nl-canvas-host-css-font (nl-canvas-host--str v))))
         (when p (nl-canvas-host-2d--use-font c p) (nl-canvas-host--js-string (nth 4 p))))))
    ('textAlign
     (lambda (_d c v)
       (let ((s (nl-canvas-host-2d--word v '("start" "end" "left" "right" "center"))))
         (when s (nl-canvas-set-text-align c s) s))))
    ('textBaseline
     (lambda (_d c v)
       (let ((s (nl-canvas-host-2d--word v '("alphabetic" "top" "hanging" "middle" "ideographic" "bottom"))))
         (when s (nl-canvas-set-text-baseline c s) s))))
    ('letterSpacing
     (lambda (_d c v)
       (let ((s (nl-canvas-host--str v)))
         (when (string-match-p "\\`-?[0-9]*\\.?[0-9]+px\\'" s)
           (nl-canvas-set-letter-spacing c s) s))))
    ('wordSpacing
     (lambda (_d c v)
       (let ((s (nl-canvas-host--str v)))
         (when (string-match-p "\\`-?[0-9]*\\.?[0-9]+px\\'" s)
           (nl-canvas-set-word-spacing c s) s))))
    ('fontKerning
     (lambda (_d c v)
       (let ((s (nl-canvas-host-2d--word v '("auto" "normal" "none"))))
         (when s (nl-canvas-set-font-kerning c s) s))))
    ('direction
     (lambda (_d _c v) (nl-canvas-host-2d--word v '("ltr" "rtl" "inherit"))))
    ('fontStretch
     (lambda (_d _c v)
       (nl-canvas-host-2d--word v '("ultra-condensed" "extra-condensed" "condensed" "semi-condensed"
                                    "normal" "semi-expanded" "expanded" "extra-expanded" "ultra-expanded"))))
    ('fontVariantCaps
     (lambda (_d _c v)
       (nl-canvas-host-2d--word v '("normal" "small-caps" "all-small-caps" "petite-caps"
                                    "all-petite-caps" "unicase" "titling-caps"))))
    ('textRendering
     (lambda (_d _c v)
       (nl-canvas-host-2d--word v '("auto" "optimizeSpeed" "optimizeLegibility" "geometricPrecision"))))
    ('lang (lambda (_d _c v) (nl-canvas-host--js-string (nl-canvas-host--str v))))))

(defun nl-canvas-host-2d--reset-state (d)
  "Give the context record D the values of a new context."
  (setf (nl-canvas-host-ctx-state d) (copy-sequence nl-canvas-host-2d--defaults)
        (nl-canvas-host-ctx-stack d) nil
        (nl-canvas-host-ctx-depth d) 0)
  (nl-canvas-set-font-kerning (nl-canvas-host-2d--canvas d) 'auto))

;;;; Pictures

(defun nl-canvas-host-2d-source (value)
  "The node of the image source VALUE, or nil while it has not loaded.
Throw when VALUE is not an image source or is broken."
  (let ((node (nl-canvas-host--data value)))
    (unless (and (nl-canvas-host-node-p node)
                 (member (nl-canvas-host-node-tag node) '("canvas" "offscreen" "bitmap" "img")))
      (nl-canvas-host--type-error "The provided value is not an image source"))
    (when (nl-canvas-host-node-broken node)
      (nl-canvas-host--state-error "The image source is in the 'broken' state"))
    (if (equal (nl-canvas-host-node-tag node) "img")
        (and (nl-canvas-host-node-pic node) node)
      (when (or (= (nl-canvas-host-node-width node) 0) (= (nl-canvas-host-node-height node) 0))
        (nl-canvas-host--state-error "The image source has a width or height of 0"))
      node)))

(defun nl-canvas-host-2d--draw-image (d image a b c2 d2 e f g h)
  "The drawImage method: D the context, then the JavaScript arguments."
  (unless b (nl-canvas-host--type-error "drawImage: 3 arguments required"))
  (let ((n (cond (h 8) ((or e f g) 0) (d2 4) (c2 0) (t 2))))
    (when (= n 0) (nl-canvas-host--type-error "drawImage: valid arities are 3, 5 or 9"))
    (let ((source (nl-canvas-host-2d-source image))
          (c (nl-canvas-host-2d--canvas d))
          (args (pcase n
                  (2 (list a b))
                  (4 (list a b c2 d2))
                  (_ (list a b c2 d2 e f g h))))
          (ok t))
      (setq args (mapcar (lambda (v)
                           (let ((x (nl-canvas-host--num v)))
                             (unless (nl-canvas-host--fin x) (setq ok nil))
                             x))
                         args))
      (when (and source ok)
        (let* ((pic (nl-canvas-host-webgl-source source))
               (dx (nth (if (= n 8) 4 0) args))
               (dy (nth (if (= n 8) 5 1) args))
               (dw (if (= n 2) (nl-canvas-width pic) (nth (if (= n 8) 6 2) args)))
               (dh (if (= n 2) (nl-canvas-height pic) (nth (if (= n 8) 7 3) args))))
          (nl-canvas-host--guard
            (nl-canvas-host-2d--damage-rect d c dx dy dw dh 2)
            (apply #'nl-canvas-draw-image c pic args)
            (nl-canvas-host-2d--read d pic)
            (nl-canvas-host-2d--read d c)))))))

(defun nl-canvas-host-2d--read (d picture &optional explicit)
  "Note a read of PICTURE for the context D, see nl-canvas-host-gpu2d."
  (when (and (nl-canvas-host-gpu2d-read picture explicit)
             (eq picture (nl-canvas-host-2d--canvas d)))
    (setf (nl-canvas-host-node-gpu (nl-canvas-host-ctx-node d)) 'reads-often)))

(defun nl-canvas-host-2d--put-image-data (d image x y dx dy dw dh)
  "The putImageData method."
  (unless y (nl-canvas-host--type-error "putImageData: 3 arguments required"))
  (when (and dx (not dh)) (nl-canvas-host--type-error "putImageData: valid arities are 3 or 7"))
  (let* ((data (nl-canvas-host-objects-image-data-of image))
         (c (nl-canvas-host-2d--canvas d))
         (w (nl-canvas-host-image-data-width data))
         (h (nl-canvas-host-image-data-height data))
         (bytes (nl-canvas-host-objects--bytes (nl-canvas-host-image-data-array data)))
         (px (nl-canvas-host-objects--long x))
         (py (nl-canvas-host-objects--long y))
         (dirty (and dh (mapcar #'nl-canvas-host-objects--long (list dx dy dw dh)))))
    (nl-canvas-host--damage (nl-canvas-host-ctx-node d) px py (+ px w) (+ py h))
    (nl-canvas-host-2d--read d c t)
    (nl-canvas-host--guard
      (apply #'nl-canvas-put-image-data c
             (nl-canvas--image-data-make :width w :height h :data bytes)
             px py dirty))))

(defun nl-canvas-host-2d--get-image-data (d x y w h)
  "The getImageData method."
  (unless h (nl-canvas-host--type-error "getImageData: 4 arguments required"))
  (setq x (nl-canvas-host-objects--long x) y (nl-canvas-host-objects--long y)
        w (nl-canvas-host-objects--long w) h (nl-canvas-host-objects--long h))
  (nl-canvas-host-objects--check-size (abs w) (abs h))
  (nl-canvas-host-2d--read d (nl-canvas-host-2d--canvas d) t)
  (let ((image (nl-canvas-host--guard
                 (nl-canvas-get-image-data (nl-canvas-host-2d--canvas d) x y w h))))
    (nl-canvas-host-objects-image-data
     (nl-canvas-image-data-width image) (nl-canvas-image-data-height image)
     (nl-canvas-host-objects--clamped
      (let ((data (nl-canvas-image-data-data image)))
        (if (stringp data) (vconcat data) data)))))) ; JavaScript writes into it

(defun nl-canvas-host-2d--create-pattern (image repetition)
  "The createPattern method."
  (unless repetition (setq repetition :null))
  (let ((source (nl-canvas-host-2d-source image))
        (r (if (eq repetition :null) "repeat" (nl-canvas-host--str repetition))))
    (when (equal r "") (setq r "repeat"))
    (unless (member r '("repeat" "repeat-x" "repeat-y" "no-repeat"))
      (nl-canvas-host--dom-error "SyntaxError" "The repetition '%s' is not valid" r))
    (if source
        (nl-canvas-host-objects-pattern
         (nl-canvas-host--guard (nl-canvas-create-pattern (nl-canvas-host-webgl-source source) r)))
      :null)))

(defun nl-canvas-host-2d--gradient-numbers (name values)
  "VALUES as finite numbers for the gradient NAME."
  (mapcar (lambda (v)
            (unless v (nl-canvas-host--type-error "%s: not enough arguments" name))
            (let ((n (nl-canvas-host--num v)))
              (unless (nl-canvas-host--finite n)
                (nl-canvas-host--type-error "%s: the provided value is non-finite" name))
              (max -1e11 (min 1e11 n))))
          values))

;;;; Methods

(defmacro nl-canvas-host-2d--rect-method (name &rest body)
  "Define NAME on `proto', a method of X Y W H; BODY sees D, C and the numbers."
  (declare (indent 1))
  `(nl-canvas-host--method
    proto ,name
    (lambda (this &optional x y w h &rest _)
      (let* ((d (nl-canvas-host-2d--ctx this))
             (c (nl-canvas-host-2d--canvas d)))
        (unless h (nl-canvas-host--type-error "%s: 4 arguments required" ,name))
        (setq x (nl-canvas-host--num x) y (nl-canvas-host--num y)
              w (nl-canvas-host--num w) h (nl-canvas-host--num h))
        (when (and (nl-canvas-host--fin x) (nl-canvas-host--fin y)
                   (nl-canvas-host--fin w) (nl-canvas-host--fin h))
          (nl-canvas-host--guard ,@body)))
      :undefined)))

(defun nl-canvas-host-2d--rule (value)
  "The fill rule in VALUE."
  (if (nl-canvas-host--given value)
      (let ((s (nl-canvas-host--str value)))
        (cond ((equal s "nonzero") 'nonzero)
              ((equal s "evenodd") 'evenodd)
              (t (nl-canvas-host--type-error "'%s' is not a valid CanvasFillRule" s))))
    'nonzero))

(defun nl-canvas-host-2d--fill-or-clip (this a b clip)
  "The fill or, when CLIP, the clip method on THIS with the arguments A and B."
  (let* ((d (nl-canvas-host-2d--ctx this))
         (c (nl-canvas-host-2d--canvas d))
         (path (nl-canvas-host-objects-path a))
         (rule (nl-canvas-host-2d--rule (if path b a))))
    (nl-canvas-host--guard
      (if clip (nl-canvas-clip c path rule)
        (if path (nl-canvas-host-2d--all d)
          (nl-canvas-host-2d--damage-path d c 1))
        (nl-canvas-fill c path rule)))
    :undefined))

(defun nl-canvas-host-2d--matrix-arguments (a b c d e f)
  "The six numbers of the arguments of transform, or nil when not finite."
  (unless f (nl-canvas-host--type-error "6 arguments required"))
  (let ((l (list (nl-canvas-host--num a) (nl-canvas-host--num b) (nl-canvas-host--num c)
                 (nl-canvas-host--num d) (nl-canvas-host--num e) (nl-canvas-host--num f))))
    (and (cl-every #'nl-canvas-host--fin l) l)))

(defmacro nl-canvas-host-2d--method (name args &rest body)
  "Define NAME on `proto' with the arguments ARGS; BODY sees D and C."
  (declare (indent 2))
  `(nl-canvas-host--method
    proto ,name
    (lambda (this ,@args &rest _)
      (let* ((d (nl-canvas-host-2d--ctx this))
             (c (nl-canvas-host-2d--canvas d)))
        (ignore c)
        ,@body))))

(defun nl-canvas-host-2d--methods-state (proto)
  "Define the state and transform methods on PROTO."
  (nl-canvas-host-2d--method "save" ()
    (when (< (nl-canvas-host-ctx-depth d) 999)
      (nl-canvas-save c)
      (push (copy-sequence (nl-canvas-host-ctx-state d)) (nl-canvas-host-ctx-stack d))
      (setf (nl-canvas-host-ctx-depth d) (1+ (nl-canvas-host-ctx-depth d))))
    :undefined)
  (nl-canvas-host-2d--method "restore" ()
    (when (nl-canvas-host-ctx-stack d)
      (nl-canvas-restore c)
      (setf (nl-canvas-host-ctx-state d) (pop (nl-canvas-host-ctx-stack d))
            (nl-canvas-host-ctx-depth d) (1- (nl-canvas-host-ctx-depth d))))
    :undefined)
  (nl-canvas-host-2d--method "reset" ()
    (nl-canvas-reset c)
    (nl-canvas-host-2d--reset-state d)
    (nl-canvas-host-2d--all d)
    :undefined)
  (nl-canvas-host-2d--method "isContextLost" () nil)
  (nl-canvas-host-2d--method "getContextAttributes" ()
    (nl-canvas-host--plain "alpha" t "colorSpace" "srgb" "desynchronized" nil
                           "willReadFrequently" nil))
  (nl-canvas-host-2d--method "translate" (&optional x y)
    (unless y (nl-canvas-host--type-error "translate: 2 arguments required"))
    (setq x (nl-canvas-host--num x) y (nl-canvas-host--num y))
    (when (and (nl-canvas-host--fin x) (nl-canvas-host--fin y)) (nl-canvas-translate c x y))
    :undefined)
  (nl-canvas-host-2d--method "scale" (&optional x y)
    (unless y (nl-canvas-host--type-error "scale: 2 arguments required"))
    (setq x (nl-canvas-host--num x) y (nl-canvas-host--num y))
    (when (and (nl-canvas-host--fin x) (nl-canvas-host--fin y)) (nl-canvas-scale c x y))
    :undefined)
  (nl-canvas-host-2d--method "rotate" (&optional a)
    (unless a (nl-canvas-host--type-error "rotate: 1 argument required"))
    (setq a (nl-canvas-host--num a))
    (when (nl-canvas-host--fin a) (nl-canvas-rotate c a))
    :undefined)
  (nl-canvas-host-2d--method "transform" (&optional a b cc dd e f)
    (let ((l (nl-canvas-host-2d--matrix-arguments a b cc dd e f)))
      (when l (apply #'nl-canvas-transform c l)))
    :undefined)
  (nl-canvas-host-2d--method "setTransform" (&optional a b cc dd e f)
    (cond ((not a) (nl-canvas-reset-transform c))
          ((and (not b) (nl-js--objectp a))
           (let ((m (nl-canvas-host-objects-matrix-values a)))
             (when (cl-every #'nl-canvas-host--fin m)
               (apply #'nl-canvas-set-transform c (append m nil)))))
          (t (let ((l (nl-canvas-host-2d--matrix-arguments a b cc dd e f)))
               (when l (apply #'nl-canvas-set-transform c l)))))
    :undefined)
  (nl-canvas-host-2d--method "resetTransform" () (nl-canvas-reset-transform c) :undefined)
  (nl-canvas-host-2d--method "getTransform" ()
    (nl-canvas-host-objects--matrix (vconcat (nl-canvas-get-transform c))))
  (nl-canvas-host-2d--method "setLineDash" (&optional segments)
    (unless (nl-js--objectp segments)
      (nl-canvas-host--type-error "setLineDash: the value cannot be converted to a sequence"))
    (let ((l (mapcar (lambda (v) (nl-canvas-host--num v)) (nl-canvas-host--elements segments))))
      (when (cl-every (lambda (v) (and (nl-canvas-host--fin v) (>= v 0))) l)
        (nl-canvas-host--guard (nl-canvas-set-line-dash c l))))
    :undefined)
  (nl-canvas-host-2d--method "getLineDash" ()
    (nl-canvas-host--array (nl-canvas-get-line-dash c))))

(defun nl-canvas-host-2d--methods-draw (proto)
  "Define the drawing methods on PROTO."
  (nl-canvas-host-2d--rect-method "fillRect"
    (when (and (/= w 0) (/= h 0))
      (nl-canvas-host-2d--damage-rect d c x y w h 1)
      (nl-canvas-fill-rect c x y w h)))
  (nl-canvas-host-2d--rect-method "clearRect"
    (when (and (/= w 0) (/= h 0))
      (nl-canvas-host-2d--damage-rect d c x y w h 1)
      (nl-canvas-clear-rect c x y w h)))
  (nl-canvas-host-2d--rect-method "strokeRect"
    (nl-canvas-host-2d--damage-rect d c x y w h (nl-canvas-host-2d--stroke-reach c))
    (nl-canvas-stroke-rect c x y w h))
  (nl-canvas-host-2d--method "beginPath" () (nl-canvas-begin-path c) :undefined)
  (nl-canvas-host-2d--method "fill" (&optional a b) (nl-canvas-host-2d--fill-or-clip this a b nil))
  (nl-canvas-host-2d--method "clip" (&optional a b) (nl-canvas-host-2d--fill-or-clip this a b t))
  (nl-canvas-host-2d--method "stroke" (&optional a)
    (let ((path (nl-canvas-host-objects-path a)))
      (when (and (nl-canvas-host--given a) (not path))
        (nl-canvas-host--type-error "stroke: parameter 1 is not of type 'Path2D'"))
      (nl-canvas-host--guard
        (if path (nl-canvas-host-2d--all d)
          (nl-canvas-host-2d--damage-path d c (nl-canvas-host-2d--stroke-reach c)))
        (nl-canvas-stroke c path)))
    :undefined)
  (nl-canvas-host-2d--method "isPointInPath" (&optional a b cc dd)
    (let ((path (nl-canvas-host-objects-path a)))
      (when path (setq a b b cc cc dd))
      (unless b (nl-canvas-host--type-error "isPointInPath: not enough arguments"))
      (let ((x (nl-canvas-host--num a)) (y (nl-canvas-host--num b))
            (rule (nl-canvas-host-2d--rule cc)))
        (if (and (nl-canvas-host--fin x) (nl-canvas-host--fin y)
                 (nl-canvas-host--guard
                   (if path (nl-canvas-is-point-in-path c path x y rule)
                     (nl-canvas-is-point-in-path c x y rule))))
            t nil))))
  (nl-canvas-host-2d--method "isPointInStroke" (&optional a b cc)
    (let ((path (nl-canvas-host-objects-path a)))
      (when path (setq a b b cc))
      (unless b (nl-canvas-host--type-error "isPointInStroke: not enough arguments"))
      (let ((x (nl-canvas-host--num a)) (y (nl-canvas-host--num b)))
        (if (and (nl-canvas-host--fin x) (nl-canvas-host--fin y)
                 (nl-canvas-host--guard
                   (if path (nl-canvas-is-point-in-stroke c path x y)
                     (nl-canvas-is-point-in-stroke c x y))))
            t nil))))
  (nl-canvas-host-2d--method "drawFocusIfNeeded" () :undefined)
  (nl-canvas-host-2d--method "fillText" (&optional text x y max)
    (unless y (nl-canvas-host--type-error "fillText: 3 arguments required"))
    (nl-canvas-host-2d--draw-text d text x y max nil)
    :undefined)
  (nl-canvas-host-2d--method "strokeText" (&optional text x y max)
    (unless y (nl-canvas-host--type-error "strokeText: 3 arguments required"))
    (nl-canvas-host-2d--draw-text d text x y max t)
    :undefined)
  (nl-canvas-host-2d--method "measureText" (&optional text)
    (unless text (nl-canvas-host--type-error "measureText: 1 argument required"))
    (nl-canvas-host-2d--measure d text))
  (nl-canvas-host-2d--method "drawImage" (&optional image a b cc dd e f g h)
    (nl-canvas-host-2d--draw-image d image a b cc dd e f g h)
    :undefined)
  (nl-canvas-host-2d--method "createPattern" (&optional image repetition)
    (unless image (nl-canvas-host--type-error "createPattern: 2 arguments required"))
    (nl-canvas-host-2d--create-pattern image repetition))
  (nl-canvas-host-2d--method "createLinearGradient" (&optional x0 y0 x1 y1)
    (let ((l (nl-canvas-host-2d--gradient-numbers "createLinearGradient" (list x0 y0 x1 y1))))
      (nl-canvas-host-objects-gradient
       (nl-canvas-host--guard (apply #'nl-canvas-create-linear-gradient l)))))
  (nl-canvas-host-2d--method "createRadialGradient" (&optional x0 y0 r0 x1 y1 r1)
    (let ((l (nl-canvas-host-2d--gradient-numbers "createRadialGradient" (list x0 y0 r0 x1 y1 r1))))
      (when (or (< (nth 2 l) 0) (< (nth 5 l) 0))
        (nl-canvas-host--index-error "createRadialGradient: a radius is negative"))
      (nl-canvas-host-objects-gradient
       (nl-canvas-host--guard (apply #'nl-canvas-create-radial-gradient l)))))
  (nl-canvas-host-2d--method "createConicGradient" (&optional a x y)
    (let ((l (nl-canvas-host-2d--gradient-numbers "createConicGradient" (list a x y))))
      (nl-canvas-host-objects-gradient
       (nl-canvas-host--guard (apply #'nl-canvas-create-conic-gradient l)))))
  (nl-canvas-host-2d--method "createImageData" (&optional a b)
    (unless a (nl-canvas-host--type-error "createImageData: 1 argument required"))
    (let (w h)
      (if (and (nl-js--objectp a) (not b))
          (let ((data (nl-canvas-host-objects-image-data-of a)))
            (setq w (nl-canvas-host-image-data-width data)
                  h (nl-canvas-host-image-data-height data)))
        (unless b (nl-canvas-host--type-error "createImageData: 2 arguments required"))
        (setq w (abs (nl-canvas-host-objects--long a))
              h (abs (nl-canvas-host-objects--long b))))
      (nl-canvas-host-objects--check-size w h)
      (nl-canvas-host-objects-image-data w h)))
  (nl-canvas-host-2d--method "getImageData" (&optional x y w h)
    (nl-canvas-host-2d--get-image-data d x y w h))
  (nl-canvas-host-2d--method "putImageData" (&optional image x y dx dy dw dh)
    (nl-canvas-host-2d--put-image-data d image x y dx dy dw dh)
    :undefined))

(defun nl-canvas-host-2d-init (host)
  "Define the 2d context classes in HOST."
  (nl-canvas-host--class host "TextMetrics")
  (let ((proto (nl-canvas-host--class host "CanvasRenderingContext2D")))
    (nl-canvas-host-2d--methods-state proto)
    (nl-canvas-host-2d--methods-draw proto)
    (nl-canvas-host-objects-path-methods
     proto (lambda (this) (nl-canvas-host-2d--canvas (nl-canvas-host-2d--ctx this)))
     #'nl-canvas-move-to #'nl-canvas-line-to #'nl-canvas-close-path
     #'nl-canvas-quadratic-curve-to #'nl-canvas-bezier-curve-to #'nl-canvas-arc
     #'nl-canvas-arc-to #'nl-canvas-ellipse #'nl-canvas-rect #'nl-canvas-round-rect)
    (let ((i 0))
      (dolist (name nl-canvas-host-2d--names)
        (let ((index i)
              (set (nl-canvas-host-2d--setter name)))
          (nl-canvas-host--accessor
           proto (symbol-name name)
           (lambda (this)
             (let ((v (aref (nl-canvas-host-ctx-state (nl-canvas-host-2d--ctx this)) index)))
               (and (not (eq v :false)) v)))
           (lambda (this v)
             (let* ((d (nl-canvas-host-2d--ctx this))
                    (value (nl-canvas-host--guard
                             (funcall set d (nl-canvas-host-2d--canvas d) v))))
               (when value (aset (nl-canvas-host-ctx-state d) index value))))))
        (setq i (1+ i))))
    (nl-canvas-host--accessor
     proto "canvas"
     (lambda (this)
       (nl-canvas-host-node-object (nl-canvas-host-ctx-node (nl-canvas-host-2d--ctx this)))))))

;;;; getContext

(defun nl-canvas-host-2d--context (node &optional frequent)
  "Make the 2d context of the canvas NODE.
FREQUENT is non-nil when the script will read it often."
  (let ((d (nl-canvas-host-ctx--make :node node)))
    (nl-canvas-host-2d--reset-state d)
    (setf (nl-canvas-host-node-context-data node) d
          (nl-canvas-host-node-context-type node) "2d"
          (nl-canvas-host-node-context node)
          (nl-canvas-host--wrap (nl-canvas-host--proto 'CanvasRenderingContext2D) d))
    (if frequent
        (setf (nl-canvas-host-node-gpu node) 'reads-often)
      (nl-canvas-host-gpu2d-node node))))

(defun nl-canvas-host-2d-resized (node)
  "Reset the context of NODE after its canvas was given a new size."
  (let ((d (nl-canvas-host-node-context-data node)))
    (when (nl-canvas-host-ctx-p d)
      (nl-canvas-host-2d--reset-state d))))

(defun nl-canvas-host-get-context (node type attributes)
  "The method getContext of the canvas NODE for TYPE with ATTRIBUTES."
  (let ((host nl-canvas-host--current)
        (name (nl-canvas-host--str type))
        (have (nl-canvas-host-node-context-type node)))
    (cond
     ((equal name "2d")
      (cond ((equal have "2d") (nl-canvas-host-node-context node))
            (have :null)
            (t (nl-canvas-host-2d--context
                node (and (nl-js--objectp attributes)
                          (eq (nl-js--get attributes (nl-js-to-utf16 "willReadFrequently"))
                              t)))
               (nl-canvas-host-node-context node))))
     ((or (member name '("webgl" "experimental-webgl"))
          (and (equal name "webgl2") (nl-canvas-host-webgl2-p)))
      (let ((kind (if (equal name "webgl2") "webgl2" "webgl")))
        (cond ((equal have kind) (nl-canvas-host-node-context node))
              (have :null)
              (nl-canvas-host-webgl-function
               (let ((object (let ((nl-canvas-host-webgl-kind kind))
                               (funcall nl-canvas-host-webgl-function host node
                                        (if (nl-canvas-host--given attributes) attributes
                                          :null)))))
                 (if (not object) :null
                   (setf (nl-canvas-host-node-context-type node) kind
                         (nl-canvas-host-node-context node) object))))
              (t (nl-canvas-host--warn-once host "WebGL") :null))))
     ((member name '("webgl2" "bitmaprenderer" "webgpu"))
      (nl-canvas-host--warn-once host name)
      :null)
     ;; As HTMLCanvasElement does for a type it does not know.
     (t :null))))

(provide 'nl-canvas-host-2d)
;;; nl-canvas-host-2d.el ends here
