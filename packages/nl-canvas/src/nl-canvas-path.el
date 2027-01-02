;;; nl-canvas-path.el --- Path2D, arcTo and hit tests  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; A Path2D keeps the calls that build it, in user coordinates, and replays
;; them under the transform in force when it is used, so curves are flattened
;; for that scale.  Also `arcTo', `isPointInPath', `isPointInStroke',
;; `getLineDash', `getTransform' and `reset'.

;;; Code:

(require 'nl-canvas-common)

(declare-function nl-canvas--finite-p "nl-canvas" (&rest numbers))
(declare-function nl-canvas--device "nl-canvas" (canvas x y))
(declare-function nl-canvas--invert "nl-canvas" (m))
(declare-function nl-canvas--multiply "nl-canvas" (m a b c d e f))
(declare-function nl-canvas--path-polygons "nl-canvas" (canvas))
(declare-function nl-canvas--stroke-polygons "nl-canvas" (canvas subpaths))
(declare-function nl-canvas--rule "nl-canvas" (rule))
(declare-function nl-canvas-move-to "nl-canvas" (canvas x y))
(declare-function nl-canvas-line-to "nl-canvas" (canvas x y))
(declare-function nl-canvas-close-path "nl-canvas" (canvas))
(declare-function nl-canvas-quadratic-curve-to "nl-canvas" (canvas cx cy x y))
(declare-function nl-canvas-bezier-curve-to "nl-canvas" (canvas a b c d x y))
(declare-function nl-canvas-arc "nl-canvas" (canvas x y r start end &optional ccw))
(declare-function nl-canvas-ellipse "nl-canvas"
                  (canvas x y rx ry rotation start end &optional ccw))

;;; arcTo

(defun nl-canvas-arc-to (canvas x1 y1 x2 y2 radius)
  "Add an arc of RADIUS touching the lines to X1 Y1 and from there to X2 Y2."
  (when (nl-canvas--finite-p x1 y1 x2 y2 radius)
    (when (< radius 0)
      (nl-canvas--error 'bad-argument "negative radius"))
    (unless (nl-canvas--canvas-path canvas)
      (nl-canvas-move-to canvas x1 y1))
    (let ((inv (nl-canvas--invert (nl-canvas--state-matrix (nl-canvas--st canvas))))
          (last (car (nl-canvas--sub-points (car (nl-canvas--canvas-path canvas))))))
      (when inv
        (let* ((x0 (+ (* (aref inv 0) (car last)) (* (aref inv 2) (cdr last)) (aref inv 4)))
               (y0 (+ (* (aref inv 1) (car last)) (* (aref inv 3) (cdr last)) (aref inv 5)))
               (ux (- x0 x1)) (uy (- y0 y1))
               (vx (float (- x2 x1))) (vy (float (- y2 y1)))
               (lu (sqrt (+ (* ux ux) (* uy uy))))
               (lv (sqrt (+ (* vx vx) (* vy vy)))))
          (if (or (< lu 1e-6) (< lv 1e-6) (= radius 0))
              (nl-canvas-line-to canvas x1 y1)
            (setq ux (/ ux lu) uy (/ uy lu) vx (/ vx lv) vy (/ vy lv))
            (let ((cross (- (* ux vy) (* uy vx))))
              (if (< (abs cross) 1e-6)
                  (nl-canvas-line-to canvas x1 y1)
                (let* (;; The tangent of half the angle between the lines.
                       (half (/ (abs cross) (+ 1.0 (* ux vx) (* uy vy))))
                       (d (/ radius half))
                       (ax (+ x1 (* ux d))) (ay (+ y1 (* uy d)))
                       (bx (+ x1 (* vx d))) (by (+ y1 (* vy d)))
                       ;; The centre is one radius from the first line.
                       (side (if (< cross 0) 1.0 -1.0))
                       (cx (+ ax (* side radius uy)))
                       (cy (- ay (* side radius ux))))
                  (nl-canvas-line-to canvas ax ay)
                  (nl-canvas-arc canvas cx cy radius
                                 (nl-canvas--atan2 (- ay cy) (- ax cx))
                                 (nl-canvas--atan2 (- by cy) (- bx cx))
                                 (> cross 0)))))))))))

;;; Path2D

(cl-defstruct (nl-canvas-path2d (:constructor nl-canvas--path2d-make) (:copier nil))
  ;; Calls as (FUNCTION ARGUMENT...), newest first.
  ops)

(defmacro nl-canvas--define-path2d (name function)
  "Define NAME, which records a call of FUNCTION in a Path2D."
  `(defun ,name (path &rest args)
     ,(format "Add to the Path2D PATH what `%s' adds to a canvas." function)
     (push (cons ',function args) (nl-canvas-path2d-ops path))
     nil))

(nl-canvas--define-path2d nl-canvas-path2d-move-to nl-canvas-move-to)
(nl-canvas--define-path2d nl-canvas-path2d-line-to nl-canvas-line-to)
(nl-canvas--define-path2d nl-canvas-path2d-close-path nl-canvas-close-path)
(nl-canvas--define-path2d nl-canvas-path2d-quadratic-curve-to nl-canvas-quadratic-curve-to)
(nl-canvas--define-path2d nl-canvas-path2d-bezier-curve-to nl-canvas-bezier-curve-to)
(nl-canvas--define-path2d nl-canvas-path2d-arc nl-canvas-arc)
(nl-canvas--define-path2d nl-canvas-path2d-arc-to nl-canvas-arc-to)
(nl-canvas--define-path2d nl-canvas-path2d-ellipse nl-canvas-ellipse)
(nl-canvas--define-path2d nl-canvas-path2d-rect nl-canvas-rect)
(nl-canvas--define-path2d nl-canvas-path2d-round-rect nl-canvas-round-rect)

(defun nl-canvas-create-path2d (&optional source)
  "Return a Path2D: empty, a copy of the Path2D SOURCE, or of SVG path data."
  (cond ((null source) (nl-canvas--path2d-make))
        ((nl-canvas-path2d-p source)
         (nl-canvas--path2d-make :ops (copy-sequence (nl-canvas-path2d-ops source))))
        ((stringp source)
         (let ((path (nl-canvas--path2d-make)))
           (nl-canvas--parse-svg path source)
           path))
        (t (nl-canvas--error 'bad-argument "not a path: %S" source))))

(defun nl-canvas-path2d-add-path (path other &optional matrix)
  "Add the Path2D OTHER to PATH, transformed by MATRIX, a list (A B C D E F)."
  (push (list #'nl-canvas--replay-added (copy-sequence (nl-canvas-path2d-ops other))
              (and matrix (append matrix nil)))
        (nl-canvas-path2d-ops path))
  nil)

(defun nl-canvas--replay (canvas ops)
  (dolist (op (reverse ops))
    (apply (car op) canvas (cdr op))))

(defun nl-canvas--replay-added (canvas ops matrix)
  "Replay OPS under MATRIX as subpaths of their own."
  (let* ((st (nl-canvas--st canvas))
         (saved (nl-canvas--state-matrix st))
         (before (nl-canvas--canvas-path canvas)))
    (setf (nl-canvas--canvas-path canvas) nil)
    (when matrix
      (setf (nl-canvas--state-matrix st) (apply #'nl-canvas--multiply saved matrix)))
    (unwind-protect
        (nl-canvas--replay canvas ops)
      (setf (nl-canvas--state-matrix st) saved)
      (setf (nl-canvas--canvas-path canvas)
            (append (nl-canvas--canvas-path canvas) before)))))

(defun nl-canvas--with-path (canvas path function)
  "Call FUNCTION with the Path2D PATH as the current path of CANVAS."
  (unless (nl-canvas-path2d-p path)
    (nl-canvas--error 'bad-argument "not a Path2D: %S" path))
  (let ((saved (nl-canvas--canvas-path canvas)))
    (setf (nl-canvas--canvas-path canvas) nil)
    (unwind-protect
        (progn (nl-canvas--replay canvas (nl-canvas-path2d-ops path))
               (funcall function))
      (setf (nl-canvas--canvas-path canvas) saved))))

;;; SVG path data

(defconst nl-canvas--svg-number
  "[ \t\r\n,]*\\([-+]?\\(?:[0-9]*\\.[0-9]+\\|[0-9]+\\.?\\)\\(?:[eE][-+]?[0-9]+\\)?\\)")

(defun nl-canvas--svg-arc (path x0 y0 rx ry degrees large sweep x y)
  "Add to PATH the SVG arc from X0 Y0 to X Y."
  (setq rx (abs rx) ry (abs ry))
  (if (or (= rx 0) (= ry 0) (and (= x0 x) (= y0 y)))
      (nl-canvas-path2d-line-to path x y)
    (let* ((phi (* degrees 0.017453292519943295))
           (c (cos phi)) (s (sin phi))
           (hx (/ (- x0 x) 2.0)) (hy (/ (- y0 y) 2.0))
           (px (+ (* c hx) (* s hy)))
           (py (- (* c hy) (* s hx)))
           (lambda- (+ (/ (* px px) (* rx rx)) (/ (* py py) (* ry ry)))))
      (when (> lambda- 1)
        (setq rx (* rx (sqrt lambda-)) ry (* ry (sqrt lambda-))))
      (let* ((den (+ (* rx rx py py) (* ry ry px px)))
             (k (* (if (eq large sweep) -1 1)
                   (sqrt (max 0.0 (/ (- (* rx rx ry ry) den) den)))))
             (qx (* k (/ (* rx py) ry)))
             (qy (* k (- (/ (* ry px) rx))))
             (cx (+ (- (* c qx) (* s qy)) (/ (+ x0 x) 2.0)))
             (cy (+ (* s qx) (* c qy) (/ (+ y0 y) 2.0)))
             (a0 (nl-canvas--atan2 (/ (- py qy) ry) (/ (- px qx) rx)))
             (a1 (nl-canvas--atan2 (/ (- (- py) qy) ry) (/ (- (- px) qx) rx)))
             (delta (- a1 a0)))
        (cond ((and sweep (< delta 0)) (setq delta (+ delta 6.283185307179586)))
              ((and (not sweep) (> delta 0)) (setq delta (- delta 6.283185307179586))))
        (nl-canvas-path2d-ellipse path cx cy rx ry phi a0 (+ a0 delta) (not sweep))))))

(defun nl-canvas--parse-svg (path data)
  "Add the SVG path DATA to PATH, stopping at the first error."
  (let ((pos 0) (command nil) (stop nil)
        (x 0.0) (y 0.0) (sx 0.0) (sy 0.0)
        ;; The last control point of a cubic and of a quadratic curve.
        (cubic nil) (quadratic nil))
    (while (not stop)
      (if (eq (string-match "[ \t\r\n,]*\\([MmLlHhVvCcSsQqTtAaZz]\\)" data pos) pos)
          (setq command (aref (match-string 1 data) 0)
                pos (match-end 0))
        ;; Numbers repeat the command; after a move they are lines.
        (cond ((eq command ?M) (setq command ?L))
              ((eq command ?m) (setq command ?l))))
      (if (or (null command) (and (null (nl-canvas-path2d-ops path))
                                  (not (memq command '(?M ?m)))))
          (setq stop t)
        (let* ((up (upcase command))
               (ox (if (= command up) 0.0 x))
               (oy (if (= command up) 0.0 y))
               (count (cdr (assq up '((?M . 2) (?L . 2) (?H . 1) (?V . 1) (?C . 6)
                                      (?S . 4) (?Q . 4) (?T . 2) (?A . 7) (?Z . 0)))))
               (args nil)
               (new-cubic nil)
               (new-quadratic nil))
          (dotimes (k count)
            (unless stop
              (if (eq (string-match (if (and (= up ?A) (memq k '(3 4)))
                                        "[ \t\r\n,]*\\([01]\\)"
                                      nl-canvas--svg-number)
                                    data pos)
                      pos)
                  (progn (push (float (string-to-number (match-string 1 data))) args)
                         (setq pos (match-end 0)))
                (setq stop t))))
          (unless stop
            (setq args (nreverse args))
            (let ((point (lambda (k) (cons (+ ox (nth k args)) (+ oy (nth (1+ k) args))))))
              (cond
               ((= up ?Z)
                (nl-canvas-path2d-close-path path)
                (setq x sx y sy command nil))
               ((= up ?H)
                (setq x (+ ox (nth 0 args)))
                (nl-canvas-path2d-line-to path x y))
               ((= up ?V)
                (setq y (+ oy (nth 0 args)))
                (nl-canvas-path2d-line-to path x y))
               ((memq up '(?M ?L))
                (let ((p (funcall point 0)))
                  (setq x (car p) y (cdr p))
                  (if (= up ?M)
                      (progn (setq sx x sy y)
                             (nl-canvas-path2d-move-to path x y))
                    (nl-canvas-path2d-line-to path x y))))
               ((memq up '(?C ?S))
                (let* ((c1 (if (= up ?C)
                               (funcall point 0)
                             (if cubic (cons (- (* 2 x) (car cubic)) (- (* 2 y) (cdr cubic)))
                               (cons x y))))
                       (c2 (funcall point (if (= up ?C) 2 0)))
                       (end (funcall point (if (= up ?C) 4 2))))
                  (nl-canvas-path2d-bezier-curve-to path (car c1) (cdr c1) (car c2) (cdr c2)
                                                    (car end) (cdr end))
                  (setq new-cubic c2 x (car end) y (cdr end))))
               ((memq up '(?Q ?T))
                (let* ((c (if (= up ?Q)
                              (funcall point 0)
                            (if quadratic
                                (cons (- (* 2 x) (car quadratic)) (- (* 2 y) (cdr quadratic)))
                              (cons x y))))
                       (end (funcall point (if (= up ?Q) 2 0))))
                  (nl-canvas-path2d-quadratic-curve-to path (car c) (cdr c) (car end) (cdr end))
                  (setq new-quadratic c x (car end) y (cdr end))))
               (t
                (let ((end (funcall point 5)))
                  (nl-canvas--svg-arc path x y (nth 0 args) (nth 1 args) (nth 2 args)
                                      (= (nth 3 args) 1) (= (nth 4 args) 1)
                                      (car end) (cdr end))
                  (setq x (car end) y (cdr end))))))
            (setq cubic new-cubic quadratic new-quadratic)))))))

;;; Hit tests

(defun nl-canvas--hit (polygons x y evenodd)
  "Return non-nil when X, Y lies in or on the device POLYGONS."
  (let ((wind 0) (on nil))
    (dolist (p polygons)
      (let ((i 0) (n (length p)))
        (while (< i n)
          (let* ((x0 (aref p i))
                 (y0 (aref p (1+ i)))
                 (j (if (< (+ i 2) n) (+ i 2) 0))
                 (x1 (aref p j))
                 (y1 (aref p (1+ j)))
                 (cross (- (* (- x1 x0) (- y y0)) (* (- y1 y0) (- x x0)))))
            (when (and (< (abs cross) 1e-7)
                       (<= (- (min x0 x1) 1e-7) x (+ (max x0 x1) 1e-7))
                       (<= (- (min y0 y1) 1e-7) y (+ (max y0 y1) 1e-7)))
              (setq on t))
            (cond ((and (<= y0 y) (> y1 y) (> cross 0)) (setq wind (1+ wind)))
                  ((and (> y0 y) (<= y1 y) (< cross 0)) (setq wind (1- wind)))))
          (setq i (+ i 2)))))
    (or on (if evenodd (= (logand wind 1) 1) (/= wind 0)))))

(defun nl-canvas-is-point-in-path (canvas &rest args)
  "Return non-nil when a point is inside the path.
ARGS are [PATH] X Y [RULE].  X and Y are canvas coordinates, not moved by the
transform."
  (if (nl-canvas-path2d-p (car args))
      (nl-canvas--with-path canvas (car args)
                            (lambda ()
                              (apply #'nl-canvas-is-point-in-path canvas (cdr args))))
    (cl-destructuring-bind (x y &optional rule) args
      (and (nl-canvas--finite-p x y)
           (nl-canvas--hit (nl-canvas--path-polygons canvas) x y (nl-canvas--rule rule))))))

(defun nl-canvas-is-point-in-stroke (canvas &rest args)
  "Return non-nil when the stroke of the path covers a point.
ARGS are [PATH] X Y."
  (if (nl-canvas-path2d-p (car args))
      (nl-canvas--with-path canvas (car args)
                            (lambda ()
                              (apply #'nl-canvas-is-point-in-stroke canvas (cdr args))))
    (cl-destructuring-bind (x y) args
      (and (nl-canvas--finite-p x y)
           (nl-canvas--hit (nl-canvas--stroke-polygons canvas (nl-canvas--canvas-path canvas))
                           x y nil)))))

;;; State queries

(defun nl-canvas-get-line-dash (canvas)
  "Return the dash lengths as a list."
  (copy-sequence (nl-canvas--state-dash (nl-canvas--st canvas))))

(defun nl-canvas-get-transform (canvas)
  "Return the transform as the list (A B C D E F)."
  (append (nl-canvas--state-matrix (nl-canvas--st canvas)) nil))

(defun nl-canvas-reset (canvas)
  "Make CANVAS transparent and forget its state, saved states and path."
  (let ((b (nl-canvas--canvas-backend canvas)))
    (unless (and b (funcall (nl-canvas--backend-fill b) canvas
                            (vector 0 0 (nl-canvas--canvas-width canvas)
                                    (nl-canvas--canvas-height canvas))
                            0))
      (when b (funcall (nl-canvas--backend-discard b) canvas))
      (fillarray (nl-canvas--pixels canvas) 0)))
  (setf (nl-canvas--canvas-state canvas) (nl-canvas--state-make)
        (nl-canvas--canvas-stack canvas) nil
        (nl-canvas--canvas-path canvas) nil))

(provide 'nl-canvas-path)
;;; nl-canvas-path.el ends here
