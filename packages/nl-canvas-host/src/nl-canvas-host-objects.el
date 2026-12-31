;;; nl-canvas-host-objects.el --- DOMMatrix, ImageData, gradients, Path2D  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The value objects of Canvas 2D as JavaScript classes, and the path calls
;; that the context and Path2D share.

;;; Code:

(require 'nl-canvas-host-js)
(require 'nl-canvas-host-css)
(require 'nl-js-typed)

;;;; DOMMatrix, two dimensional

;; The data of a matrix is (matrix . [A B C D E F]).

(defun nl-canvas-host-objects--matrix (m)
  "Return a new DOMMatrix object with the vector M."
  (nl-canvas-host--wrap (nl-canvas-host--proto 'DOMMatrix) (cons 'matrix m)))

(defun nl-canvas-host-objects--matrix-data (this)
  "The vector of the DOMMatrix THIS, else throw."
  (let ((d (nl-canvas-host--data this)))
    (if (eq (car-safe d) 'matrix) (cdr d)
      (nl-canvas-host--type-error "Illegal invocation"))))

(defun nl-canvas-host-objects-matrix-values (value)
  "The vector [A B C D E F] of VALUE, a DOMMatrix, array or dictionary."
  (let ((d (nl-canvas-host--data value)))
    (cond
     ((eq (car-safe d) 'matrix) (copy-sequence (cdr d)))
     ((and (nl-js--objectp value) (eq (aref value 3) 'Array))
      (let ((l (mapcar (lambda (v) (float (nl-canvas-host--num v))) (nl-canvas-host--elements value))))
        (pcase (length l)
          (6 (vconcat l))
          (16 (vector (nth 0 l) (nth 1 l) (nth 4 l) (nth 5 l) (nth 12 l) (nth 13 l)))
          (_ (nl-canvas-host--type-error "Matrix array must have 6 or 16 elements")))))
     ((nl-js--objectp value)
      (let ((m (vector 1.0 0.0 0.0 1.0 0.0 0.0))
            (names '(("a" . "m11") ("b" . "m12") ("c" . "m21") ("d" . "m22") ("e" . "m41") ("f" . "m42")))
            (i 0))
        (dolist (n names)
          (let ((v (nl-js--get value (car n))))
            (when (eq v :undefined) (setq v (nl-js--get value (cdr n))))
            (unless (eq v :undefined) (aset m i (float (nl-canvas-host--num v)))))
          (setq i (1+ i)))
        m))
     (t (nl-canvas-host--type-error "Not a matrix")))))

(defun nl-canvas-host-objects--mul (m n)
  "The product of the matrix vectors M and N."
  (nl-canvas--multiply m (aref n 0) (aref n 1) (aref n 2) (aref n 3) (aref n 4) (aref n 5)))

(defun nl-canvas-host-objects--assign (into from)
  "Copy the matrix FROM into the matrix INTO."
  (dotimes (i 6) (aset into i (aref from i))))

(defun nl-canvas-host-objects--opt (v default)
  "V as a number, DEFAULT when not given."
  (if (nl-canvas-host--given v) (float (nl-canvas-host--num v)) default))

(defun nl-canvas-host-objects--rotation (degrees)
  "Matrix vector of a rotation by DEGREES."
  (let* ((a (/ (* degrees nl-canvas-host--pi) 180.0)) (c (cos a)) (s (sin a)))
    (vector c s (- s) c 0.0 0.0)))

(defun nl-canvas-host-objects--inverse (m)
  "Inverse of M; all NaN when it has none, as DOMMatrix does."
  (or (nl-canvas--invert m) (make-vector 6 0.0e+NaN)))

(defun nl-canvas-host-objects--operation (name)
  "The function (M A B) -> matrix of the DOMMatrix method NAME."
  (pcase name
    ("multiply" (lambda (m a &rest _)
                  (nl-canvas-host-objects--mul
                   m (if (nl-canvas-host--given a) (nl-canvas-host-objects-matrix-values a)
                       (vector 1.0 0.0 0.0 1.0 0.0 0.0)))))
    ("translate" (lambda (m a b &rest _)
                   (nl-canvas-host-objects--mul
                    m (vector 1.0 0.0 0.0 1.0 (nl-canvas-host-objects--opt a 0.0)
                              (nl-canvas-host-objects--opt b 0.0)))))
    ("scale" (lambda (m a b _c ox oy)
               (let* ((sx (nl-canvas-host-objects--opt a 1.0))
                      (sy (nl-canvas-host-objects--opt b sx))
                      (x (nl-canvas-host-objects--opt ox 0.0))
                      (y (nl-canvas-host-objects--opt oy 0.0)))
                 (nl-canvas-host-objects--mul
                  m (vector sx 0.0 0.0 sy (- x (* sx x)) (- y (* sy y)))))))
    ("rotate" (lambda (m a &rest _)
                (nl-canvas-host-objects--mul
                 m (nl-canvas-host-objects--rotation (nl-canvas-host-objects--opt a 0.0)))))
    ("skewX" (lambda (m a &rest _)
               (nl-canvas-host-objects--mul
                m (vector 1.0 0.0 (let ((r (/ (* (nl-canvas-host-objects--opt a 0.0) nl-canvas-host--pi) 180)))
                                    (/ (sin r) (cos r)))
                          1.0 0.0 0.0))))
    ("skewY" (lambda (m a &rest _)
               (nl-canvas-host-objects--mul
                m (vector 1.0 (let ((r (/ (* (nl-canvas-host-objects--opt a 0.0) nl-canvas-host--pi) 180)))
                                (/ (sin r) (cos r)))
                          0.0 1.0 0.0 0.0))))
    ("flipX" (lambda (m &rest _) (nl-canvas-host-objects--mul m (vector -1.0 0.0 0.0 1.0 0.0 0.0))))
    ("flipY" (lambda (m &rest _) (nl-canvas-host-objects--mul m (vector 1.0 0.0 0.0 -1.0 0.0 0.0))))
    (_ (lambda (m &rest _) (nl-canvas-host-objects--inverse m)))))

(defun nl-canvas-host-objects--init-matrix (host)
  "Define DOMMatrix and DOMPoint in HOST."
  (let ((proto (nl-canvas-host--class
                host "DOMMatrix"
                (lambda (&optional v &rest _)
                  (nl-canvas-host-objects--matrix
                   (if (nl-canvas-host--given v) (nl-canvas-host-objects-matrix-values v)
                     (vector 1.0 0.0 0.0 1.0 0.0 0.0)))))))
    (let ((i 0))
      (dolist (names '(("a" "m11") ("b" "m12") ("c" "m21") ("d" "m22") ("e" "m41") ("f" "m42")))
        (let ((index i))
          (dolist (name names)
            (nl-canvas-host--accessor
             proto name
             (lambda (this) (aref (nl-canvas-host-objects--matrix-data this) index))
             (lambda (this v)
               (aset (nl-canvas-host-objects--matrix-data this) index
                     (float (nl-canvas-host--num v)))))))
        (setq i (1+ i))))
    (nl-canvas-host--accessor proto "is2D" (lambda (_) t))
    (nl-canvas-host--accessor
     proto "isIdentity"
     (lambda (this)
       (equal (nl-canvas-host-objects--matrix-data this) [1.0 0.0 0.0 1.0 0.0 0.0])))
    (dolist (name '("multiply" "translate" "scale" "rotate" "skewX" "skewY" "flipX" "flipY" "inverse"))
      (let ((op (nl-canvas-host-objects--operation name)))
        (nl-canvas-host--method
         proto name
         (lambda (this &optional a b c d e &rest _)
           (nl-canvas-host-objects--matrix
            (funcall op (nl-canvas-host-objects--matrix-data this) a b c d e))))
        (unless (member name '("flipX" "flipY"))
          (nl-canvas-host--method
           proto (if (equal name "inverse") "invertSelf" (concat name "Self"))
           (lambda (this &optional a b c d e &rest _)
             (let ((m (nl-canvas-host-objects--matrix-data this)))
               (nl-canvas-host-objects--assign m (funcall op m a b c d e))
               this))))))
    (nl-canvas-host--method
     proto "preMultiplySelf"
     (lambda (this &optional a &rest _)
       (let ((m (nl-canvas-host-objects--matrix-data this)))
         (nl-canvas-host-objects--assign
          m (nl-canvas-host-objects--mul (nl-canvas-host-objects-matrix-values a) m))
         this)))
    (nl-canvas-host--method
     proto "transformPoint"
     (lambda (this &optional p &rest _)
       (let* ((m (nl-canvas-host-objects--matrix-data this))
              (x (if (nl-js--objectp p) (let ((v (nl-js--get p "x"))) (nl-canvas-host-objects--opt v 0.0)) 0.0))
              (y (if (nl-js--objectp p) (let ((v (nl-js--get p "y"))) (nl-canvas-host-objects--opt v 0.0)) 0.0)))
         (nl-canvas-host--plain "x" (+ (* (aref m 0) x) (* (aref m 2) y) (aref m 4))
                                "y" (+ (* (aref m 1) x) (* (aref m 3) y) (aref m 5))
                                "z" 0 "w" 1))))
    (nl-canvas-host--method
     proto "toString"
     (lambda (this &rest _)
       (nl-canvas-host--js-string
        (concat "matrix("
                (mapconcat (lambda (v) (nl-js--number-to-string v))
                           (nl-canvas-host-objects--matrix-data this) ", ")
                ")"))))))

;;;; ImageData

(cl-defstruct (nl-canvas-host-image-data (:constructor nl-canvas-host-image-data--make)
                                         (:copier nil))
  width height array)

(defun nl-canvas-host-objects--clamped (vector)
  "A Uint8ClampedArray whose storage is the Lisp VECTOR itself."
  (let ((buffer (nl-js--make nl-js--buffer-proto 'ArrayBuffer))
        (n (length vector)))
    (aset buffer 6 (vector 'Uint8ClampedArray vector n))
    (nl-js--view 'Uint8ClampedArray buffer 0 n)))

(defun nl-canvas-host-objects--clamped-p (value)
  "Non-nil when VALUE is a Uint8ClampedArray."
  (and (nl-js--objectp value) (eq (aref value 3) 'TypedArray)
       (eq (aref (aref value 6) 0) 'Uint8ClampedArray)))

(defun nl-canvas-host-objects--bytes (array)
  "The bytes of the Uint8ClampedArray ARRAY as a vector; shared when possible."
  (let* ((d (aref array 6))
         (buf (aref (aref d 1) 6))
         (kind (aref buf 0))
         (offset (aref d 2))
         (n (aref d 3)))
    (cond
     ((and (eq kind 'Uint8ClampedArray) (= offset 0) (= n (length (aref buf 1))))
      (aref buf 1))
     ((memq kind '(Uint8ClampedArray bytes))
      (let ((src (aref buf 1)) (v (make-vector n 0)) (i 0))
        (while (< i n)
          (aset v i (aref src (+ offset i)))
          (setq i (1+ i)))
        v))
     (t (let ((v (make-vector n 0)) (i 0))
          (while (< i n)
            (aset v i (nl-js--typed-get-impl array i))
            (setq i (1+ i)))
          v)))))

(defun nl-canvas-host-objects-image-data (width height &optional array)
  "A new ImageData object of WIDTH by HEIGHT around ARRAY, or transparent."
  (nl-canvas-host--wrap
   (nl-canvas-host--proto 'ImageData)
   (nl-canvas-host-image-data--make
    :width width :height height
    :array (or array (nl-canvas-host-objects--clamped (make-vector (* 4 width height) 0))))))

(defun nl-canvas-host-objects--check-size (width height)
  "Throw when an image of WIDTH by HEIGHT cannot be made."
  (when (or (= width 0) (= height 0))
    (nl-canvas-host--index-error "The source width or height is 0"))
  (when (or (> width 16384) (> height 16384) (> (* width height) nl-canvas-host--max-canvas-pixels))
    (nl-canvas-host--range-error "Out of memory at ImageData creation")))

(defun nl-canvas-host-objects--long (v)
  "V converted as a WebIDL long with [EnforceRange]."
  (let ((n (nl-canvas-host--num v)))
    (unless (and (< n 2147483648.0) (> n -2147483649.0))
      (nl-canvas-host--type-error "Value is not a finite number in range"))
    (truncate n)))

(defun nl-canvas-host-objects--new-image-data (&optional a b c &rest _)
  "The constructor ImageData(A, B, C)."
  (unless b (nl-canvas-host--type-error "Failed to construct 'ImageData': 2 arguments required"))
  (if (and (nl-js--objectp a) (eq (aref a 3) 'TypedArray))
      (progn
        (unless (nl-canvas-host-objects--clamped-p a)
          (nl-canvas-host--type-error "Failed to construct 'ImageData': not a Uint8ClampedArray"))
        (let ((n (aref (aref a 6) 3))
              (w (nl-canvas-host-objects--long b)))
          (when (or (= n 0) (/= (% n 4) 0))
            (nl-canvas-host--state-error "The input data length is not a multiple of 4"))
          (when (or (<= w 0) (/= (% (/ n 4) w) 0))
            (nl-canvas-host--index-error "The input data length is not a multiple of (4 * width)"))
          (let ((h (/ n 4 w)))
            (when (and (nl-canvas-host--given c) (/= h (nl-canvas-host-objects--long c)))
              (nl-canvas-host--index-error "The input data length is not (4 * width * height)"))
            (nl-canvas-host-objects-image-data w h a))))
    (let ((w (abs (nl-canvas-host-objects--long a)))
          (h (abs (nl-canvas-host-objects--long b))))
      (nl-canvas-host-objects--check-size w h)
      (nl-canvas-host-objects-image-data w h))))

(defun nl-canvas-host-objects-image-data-of (value)
  "The record of the ImageData VALUE, else throw TypeError."
  (let ((d (nl-canvas-host--data value)))
    (if (nl-canvas-host-image-data-p d) d
      (nl-canvas-host--type-error "Parameter is not of type 'ImageData'"))))

(defun nl-canvas-host-objects--init-image-data (host)
  "Define ImageData in HOST."
  (let ((proto (nl-canvas-host--class host "ImageData" #'nl-canvas-host-objects--new-image-data)))
    (nl-canvas-host--accessor
     proto "width" (lambda (this) (nl-canvas-host-image-data-width (nl-canvas-host-objects-image-data-of this))))
    (nl-canvas-host--accessor
     proto "height" (lambda (this) (nl-canvas-host-image-data-height (nl-canvas-host-objects-image-data-of this))))
    (nl-canvas-host--accessor
     proto "data" (lambda (this) (nl-canvas-host-image-data-array (nl-canvas-host-objects-image-data-of this))))
    (nl-canvas-host--accessor proto "colorSpace" (lambda (_) "srgb"))))

;;;; Gradients and patterns

(defun nl-canvas-host-objects-gradient (gradient)
  "A CanvasGradient object around the nl-canvas GRADIENT."
  (nl-canvas-host--wrap (nl-canvas-host--proto 'CanvasGradient) (cons 'gradient gradient)))

(defun nl-canvas-host-objects-pattern (pattern)
  "A CanvasPattern object around the nl-canvas PATTERN."
  (nl-canvas-host--wrap (nl-canvas-host--proto 'CanvasPattern) (cons 'pattern pattern)))

(defun nl-canvas-host-objects--init-styles (host)
  "Define CanvasGradient and CanvasPattern in HOST."
  (let ((g (nl-canvas-host--class host "CanvasGradient"))
        (p (nl-canvas-host--class host "CanvasPattern")))
    (nl-canvas-host--method
     g "addColorStop"
     (lambda (this &optional offset color &rest _)
       (let ((d (nl-canvas-host--data this)))
         (unless (eq (car-safe d) 'gradient) (nl-canvas-host--type-error "Illegal invocation"))
         (unless color (nl-canvas-host--type-error "addColorStop: 2 arguments required"))
         (let ((o (nl-canvas-host--num offset)))
           (unless (nl-canvas-host--finite o)
             (nl-canvas-host--type-error "addColorStop: the offset is non-finite"))
           (unless (and (>= o 0) (<= o 1))
             (nl-canvas-host--index-error "The provided value is outside the range (0.0, 1.0)"))
           (let ((c (nl-canvas-host-css-color (nl-canvas-host--str color))))
             (unless c
               (nl-canvas-host--dom-error "SyntaxError" "The value could not be parsed as a color"))
             (nl-canvas-host--guard
               (nl-canvas-add-color-stop (cdr d) o (format "#%08x" c))))))
       :undefined))
    (nl-canvas-host--method
     p "setTransform"
     (lambda (this &optional matrix &rest _)
       (let ((d (nl-canvas-host--data this)))
         (unless (eq (car-safe d) 'pattern) (nl-canvas-host--type-error "Illegal invocation"))
         (let ((m (if (nl-canvas-host--given matrix) (nl-canvas-host-objects-matrix-values matrix)
                    (vector 1.0 0.0 0.0 1.0 0.0 0.0))))
           (when (cl-every #'nl-canvas-host--finite m)
             (nl-canvas-host--guard
               (apply #'nl-canvas-pattern-set-transform (cdr d) (append m nil))))))
       :undefined))))

;;;; Path calls, shared by the context and Path2D

(defmacro nl-canvas-host-objects--numeric (name args &rest body)
  "Define method NAME of `proto' taking the numbers ARGS; BODY runs if all finite.
`target' is bound to what `get' gives for `this'."
  (declare (indent 2))
  `(nl-canvas-host--method
    proto ,name
    (lambda (this &optional ,@args &rest _)
      (let ((target (funcall get this)))
        (unless ,(car (last args))
          (nl-canvas-host--type-error "%s: %d arguments required" ,name ,(length args)))
        (setq ,@(apply #'append (mapcar (lambda (a) `(,a (nl-canvas-host--num ,a))) args)))
        (when (and ,@(mapcar (lambda (a) `(nl-canvas-host--fin ,a)) args))
          (nl-canvas-host--guard ,@body)))
      :undefined)))

(defun nl-canvas-host-objects--radii (value)
  "The list of one to four corner radii in VALUE, or nil when not finite."
  (let* ((list (cond ((not (nl-canvas-host--given value)) (list 0))
                     ((and (nl-js--objectp value) (eq (aref value 3) 'Array))
                      (nl-canvas-host--elements value))
                     (t (list value))))
         (ok t)
         (radii (mapcar (lambda (v)
                          (let ((n (if (nl-js--objectp v)
                                       (nl-canvas-host--num (nl-js--get v "x"))
                                     (nl-canvas-host--num v))))
                            (cond ((not (nl-canvas-host--finite n)) (setq ok nil))
                                  ((< n 0) (nl-canvas-host--range-error "Radius value %s is negative." n)))
                            n))
                        list)))
    (unless (memq (length radii) '(1 2 3 4))
      (nl-canvas-host--range-error "%d radii provided. Between one and four radii are necessary."
                                   (length radii)))
    (and ok radii)))

(defun nl-canvas-host-objects--end-angle (a0 a1 ccw)
  "End angle for an arc from A0 to A1, counterclockwise when CCW.
The HTML standard draws the whole circle when the two angles differ by a
multiple of a full turn against the direction of drawing; nl-canvas draws
nothing then, so give it one full turn in the right direction."
  (let* ((turn (* 2 nl-canvas-host--pi))
         (d (if ccw (- a1 a0) (- a0 a1))))
    (if (and (> d 1e-9)
             (let ((m (mod d turn))) (or (< m 1e-9) (> m (- turn 1e-9)))))
        (if ccw (- a0 turn) (+ a0 turn))
      a1)))

(defun nl-canvas-host-objects-path-methods (proto get move line close quad bezier arc arc-to
                                                  ellipse rect round-rect)
  "Define the path methods on PROTO.
GET maps `this' to the target of the drawing functions MOVE ... ROUND-RECT."
  (nl-canvas-host-objects--numeric "moveTo" (x y) (funcall move target x y))
  (nl-canvas-host-objects--numeric "lineTo" (x y) (funcall line target x y))
  (nl-canvas-host-objects--numeric "rect" (x y w h) (funcall rect target x y w h))
  (nl-canvas-host-objects--numeric "quadraticCurveTo" (a b c d) (funcall quad target a b c d))
  (nl-canvas-host-objects--numeric "bezierCurveTo" (a b c d e f) (funcall bezier target a b c d e f))
  (nl-canvas-host--method
   proto "closePath" (lambda (this &rest _) (funcall close (funcall get this)) :undefined))
  (nl-canvas-host--method
   proto "arc"
   (lambda (this &optional x y r a0 a1 ccw &rest _)
     (let ((target (funcall get this)))
       (unless a1 (nl-canvas-host--type-error "arc: 5 arguments required"))
       (setq x (nl-canvas-host--num x) y (nl-canvas-host--num y) r (nl-canvas-host--num r)
             a0 (nl-canvas-host--num a0) a1 (nl-canvas-host--num a1))
       (when (and (nl-canvas-host--fin x) (nl-canvas-host--fin y) (nl-canvas-host--fin r)
                  (nl-canvas-host--fin a0) (nl-canvas-host--fin a1))
         (when (< r 0) (nl-canvas-host--index-error "The radius provided (%s) is negative." r))
         (setq ccw (nl-js--truthy ccw))
         (nl-canvas-host--guard
           (funcall arc target x y r a0 (nl-canvas-host-objects--end-angle a0 a1 ccw) ccw))))
     :undefined))
  (nl-canvas-host--method
   proto "arcTo"
   (lambda (this &optional x1 y1 x2 y2 r &rest _)
     (let ((target (funcall get this)))
       (unless r (nl-canvas-host--type-error "arcTo: 5 arguments required"))
       (setq x1 (nl-canvas-host--num x1) y1 (nl-canvas-host--num y1)
             x2 (nl-canvas-host--num x2) y2 (nl-canvas-host--num y2) r (nl-canvas-host--num r))
       (when (and (nl-canvas-host--fin x1) (nl-canvas-host--fin y1) (nl-canvas-host--fin x2)
                  (nl-canvas-host--fin y2) (nl-canvas-host--fin r))
         (when (< r 0) (nl-canvas-host--index-error "The radius provided (%s) is negative." r))
         (nl-canvas-host--guard (funcall arc-to target x1 y1 x2 y2 r))))
     :undefined))
  (nl-canvas-host--method
   proto "ellipse"
   (lambda (this &optional x y rx ry rotation a0 a1 ccw &rest _)
     (let ((target (funcall get this)))
       (unless a1 (nl-canvas-host--type-error "ellipse: 7 arguments required"))
       (setq x (nl-canvas-host--num x) y (nl-canvas-host--num y)
             rx (nl-canvas-host--num rx) ry (nl-canvas-host--num ry)
             rotation (nl-canvas-host--num rotation)
             a0 (nl-canvas-host--num a0) a1 (nl-canvas-host--num a1))
       (when (and (nl-canvas-host--fin x) (nl-canvas-host--fin y) (nl-canvas-host--fin rx)
                  (nl-canvas-host--fin ry) (nl-canvas-host--fin rotation)
                  (nl-canvas-host--fin a0) (nl-canvas-host--fin a1))
         (when (or (< rx 0) (< ry 0)) (nl-canvas-host--index-error "A radius provided is negative."))
         (nl-canvas-host--guard
           (progn
             (setq ccw (nl-js--truthy ccw))
             (funcall ellipse target x y rx ry rotation a0
                      (nl-canvas-host-objects--end-angle a0 a1 ccw) ccw)))))
     :undefined))
  (nl-canvas-host--method
   proto "roundRect"
   (lambda (this &optional x y w h radii &rest _)
     (let ((target (funcall get this)))
       (unless h (nl-canvas-host--type-error "roundRect: 4 arguments required"))
       (setq x (nl-canvas-host--num x) y (nl-canvas-host--num y)
             w (nl-canvas-host--num w) h (nl-canvas-host--num h))
       (when (and (nl-canvas-host--fin x) (nl-canvas-host--fin y)
                  (nl-canvas-host--fin w) (nl-canvas-host--fin h))
         (let ((r (nl-canvas-host-objects--radii radii)))
           (when r (nl-canvas-host--guard (funcall round-rect target x y w h r))))))
     :undefined)))

;;;; Path2D

(defun nl-canvas-host-objects-path (value)
  "The nl-canvas Path2D of VALUE, or nil."
  (let ((d (nl-canvas-host--data value)))
    (and (nl-canvas-path2d-p d) d)))

(defun nl-canvas-host-objects--new-path (&optional source &rest _)
  "The constructor Path2D(SOURCE)."
  (nl-canvas-host--wrap
   (nl-canvas-host--proto 'Path2D)
   (nl-canvas-host--guard
     (cond ((not (nl-canvas-host--given source)) (nl-canvas-create-path2d))
           ((nl-canvas-host-objects-path source)
            (nl-canvas-create-path2d (nl-canvas-host-objects-path source)))
           (t (let ((s (nl-canvas-host--str source)))
                (when (> (length s) 100000) (nl-canvas-host--range-error "Path data too long"))
                (nl-canvas-create-path2d s)))))))

(defun nl-canvas-host-objects--init-path (host)
  "Define Path2D in HOST."
  (let ((proto (nl-canvas-host--class host "Path2D" #'nl-canvas-host-objects--new-path)))
    (nl-canvas-host-objects-path-methods
     proto
     (lambda (this)
       (let ((p (or (nl-canvas-host-objects-path this)
                    (nl-canvas-host--type-error "Illegal invocation"))))
         (when (> (length (nl-canvas-path2d-ops p)) 100000)
           (nl-canvas-host--range-error "Path too long"))
         p))
     #'nl-canvas-path2d-move-to #'nl-canvas-path2d-line-to #'nl-canvas-path2d-close-path
     #'nl-canvas-path2d-quadratic-curve-to #'nl-canvas-path2d-bezier-curve-to
     #'nl-canvas-path2d-arc #'nl-canvas-path2d-arc-to #'nl-canvas-path2d-ellipse
     #'nl-canvas-path2d-rect #'nl-canvas-path2d-round-rect)
    (nl-canvas-host--method
     proto "addPath"
     (lambda (this &optional other matrix &rest _)
       (let ((p (nl-canvas-host-objects-path this))
             (q (nl-canvas-host-objects-path other)))
         (unless (and p q) (nl-canvas-host--type-error "addPath: parameter is not of type 'Path2D'"))
         (let ((m (and (nl-canvas-host--given matrix)
                       (append (nl-canvas-host-objects-matrix-values matrix) nil))))
           (when (cl-every #'nl-canvas-host--finite m)
             (nl-canvas-path2d-add-path p q m))))
       :undefined))))

(defun nl-canvas-host-objects-init (host)
  "Define the value classes of Canvas 2D in HOST."
  (nl-canvas-host-objects--init-matrix host)
  (nl-canvas-host-objects--init-image-data host)
  (nl-canvas-host-objects--init-styles host)
  (nl-canvas-host-objects--init-path host))

(provide 'nl-canvas-host-objects)
;;; nl-canvas-host-objects.el ends here
