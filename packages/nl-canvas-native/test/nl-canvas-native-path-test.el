;;; nl-canvas-native-path-test.el --- Tests -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Random paths are drawn on a native canvas and on an ordinary one and the
;; pixels, hit tests and errors must be the same.  NL_CANVAS_PATH_SEEDS sets
;; the number of random scenes.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'nl-canvas)
(require 'nl-canvas-path)
(require 'nl-canvas-image)
(require 'nl-canvas-native)

(defconst nl-canvas-native-path-test--seeds
  (string-to-number (or (getenv "NL_CANVAS_PATH_SEEDS") "30")))

(defconst nl-canvas-native-path-test--first
  (string-to-number (or (getenv "NL_CANVAS_PATH_FIRST") "0")))

(defun nl-canvas-native-path-test--random (seed)
  (let ((state (+ 4321 (* seed 7919))))
    (lambda (n)
      (setq state (logand (+ (* state 1103515245) 12345) #x7fffffff))
      (% (ash state -8) n))))

(defun nl-canvas-native-path-test--pixels (canvas)
  (nl-canvas-image-data-data
   (nl-canvas-get-image-data canvas 0 0 (nl-canvas-width canvas)
                             (nl-canvas-height canvas))))

(defun nl-canvas-native-path-test--segments (c next)
  "Add random segments to the path of C."
  (let ((v (lambda ()
             (+ (- (funcall next 110) 10) (/ (funcall next 64) 64.0)))))
    (dotimes (_ (1+ (funcall next 7)))
      (pcase (funcall next 12)
        (0 (nl-canvas-move-to c (funcall v) (funcall v)))
        (1 (nl-canvas-line-to c (funcall v) (funcall v)))
        (2 (nl-canvas-bezier-curve-to c (funcall v) (funcall v) (funcall v)
                                      (funcall v) (funcall v) (funcall v)))
        (3 (nl-canvas-quadratic-curve-to c (funcall v) (funcall v)
                                         (funcall v) (funcall v)))
        (4 (nl-canvas-arc c (funcall v) (funcall v) (funcall next 30)
                          (/ (funcall next 70) 10.0) (/ (funcall next 70) 10.0)
                          (= (funcall next 2) 0)))
        (5 (nl-canvas-ellipse c (funcall v) (funcall v) (1+ (funcall next 30))
                              (1+ (funcall next 15)) (/ (funcall next 30) 10.0)
                              0 (/ (funcall next 70) 10.0)))
        (6 (nl-canvas-arc-to c (funcall v) (funcall v) (funcall v) (funcall v)
                             (funcall next 12)))
        (7 (nl-canvas-round-rect c (funcall v) (funcall v) (funcall next 50)
                                 (funcall next 40) (funcall next 12)))
        (8 (nl-canvas-close-path c))
        (9 (pcase (funcall next 4)
             (0 (nl-canvas-rotate c 0.2))
             (1 (nl-canvas-scale c 1.25 0.75))
             (2 (nl-canvas-translate c 3.5 -2))
             (_ (nl-canvas-reset-transform c))))
        (10 (nl-canvas-rect c (funcall v) (funcall v) (funcall v) (funcall v)))
        ;; Text outlines: subpaths whose points are not counted.
        (_ (setf (nl-canvas--canvas-path c)
                 (append (nl-canvas--glyph-subpaths
                          (nl-canvas--state-matrix (nl-canvas--st c))
                          '(([2 2] [20 3] [30 10 22 25] [15 35 8 30 2 2])
                            ([8 8] [8 14] [14 14] [14 8]))
                          1.0 (funcall v) (funcall v))
                         (nl-canvas--canvas-path c))))))))

(defun nl-canvas-native-path-test--style (c next)
  (let ((style (pcase (funcall next 6)
                 (0 (let ((g (nl-canvas-create-linear-gradient 0 0 90 40)))
                      (nl-canvas-add-color-stop g 0 "#f00")
                      (nl-canvas-add-color-stop g 1 "rgba(0,0,255,0.4)")
                      g))
                 (1 "rgba(200,30,40,0.5)")
                 (2 "rgba(9,9,9,0.01)")
                 (_ "#3060c0"))))
    (nl-canvas-set-fill-style c style)
    (nl-canvas-set-stroke-style c style))
  (nl-canvas-set-global-alpha c (nth (funcall next 3) '(1.0 0.5 0.9)))
  (nl-canvas-set-line-width c (nth (funcall next 6) '(0.5 1 2.5 6 13 31)))
  (nl-canvas-set-line-join c (nth (funcall next 3) '(round round miter)))
  (nl-canvas-set-line-cap c (nth (funcall next 3) '(round butt square)))
  (nl-canvas-set-line-dash c (nth (funcall next 6)
                                  '(nil nil (6 3) (1.5) (9 2.25 1) (0 5 4 0))))
  (nl-canvas-set-line-dash-offset c (- (funcall next 40) 20)))

(defun nl-canvas-native-path-test--scene (c next)
  "Draw on C; return the answers of the hit tests."
  (let ((answers nil))
    (dotimes (_ 3)
      (nl-canvas-save c)
      (nl-canvas-native-path-test--style c next)
      (when (= (funcall next 6) 0)
        (nl-canvas-begin-path c)
        (nl-canvas-arc c 45 30 (+ 10 (funcall next 30)) 0 7)
        (nl-canvas-clip c))
      (nl-canvas-begin-path c)
      (nl-canvas-native-path-test--segments c next)
      (pcase (funcall next 3)
        (0 (nl-canvas-fill c nil (if (= (funcall next 2) 0) 'evenodd 'nonzero)))
        (1 (nl-canvas-stroke c))
        (_ (nl-canvas-fill c)
           (nl-canvas-set-stroke-style c "#123")
           (nl-canvas-stroke c)))
      (when (= (funcall next 3) 0)
        (dotimes (_ 3)
          (let ((x (funcall next 90)) (y (funcall next 60)))
            (push (cons (nl-canvas-is-point-in-path c x y)
                        (nl-canvas-is-point-in-stroke c x y))
                  answers)))
        ;; Drawing again after the curves were evaluated.
        (nl-canvas-stroke c))
      (when (= (funcall next 5) 0)
        (let ((path (nl-canvas-create-path2d)))
          (nl-canvas-path2d-bezier-curve-to path 5 5 40 70 80 10)
          (nl-canvas-path2d-arc path 40 30 12 0 5)
          (nl-canvas-stroke c path)
          (nl-canvas-fill c path)))
      (nl-canvas-restore c))
    answers))

(defun nl-canvas-native-path-test--differing (first count)
  (cl-loop for seed from first below (+ first count)
           unless (let ((a (nl-canvas-create 90 60 (and (> (% seed 3) 0) "#fff")))
                        (b (nl-canvas-native-create
                            90 60 (and (> (% seed 3) 0) "#fff"))))
                    (unwind-protect
                        (let ((ra (nl-canvas-native-path-test--scene
                                   a (nl-canvas-native-path-test--random seed)))
                              (rb (nl-canvas-native-path-test--scene
                                   b (nl-canvas-native-path-test--random seed))))
                          (and (equal ra rb)
                               (equal (nl-canvas-native-path-test--pixels a)
                                      (nl-canvas-native-path-test--pixels b))))
                      (nl-canvas-native-release b)))
           collect seed))

(ert-deftest nl-canvas-native-path-random-scenes ()
  (skip-unless (nl-canvas-native-available-p))
  (should (nl-canvas-native-path--ready-p))
  (should-not (nl-canvas-native-path-test--differing
               nl-canvas-native-path-test--first
               nl-canvas-native-path-test--seeds)))

(ert-deftest nl-canvas-native-path-broken-constant-is-seen ()
  (skip-unless (nl-canvas-native-available-p))
  (let ((nl-canvas-native-path--three 3.05))
    (should (nl-canvas-native-path-test--differing 0 12))))

;;;; Points

(defun nl-canvas-native-path-test--reference (x0 y0 c)
  "The points of the curve C from X0, Y0, newest first, as it always was."
  (let ((n (max 1 (min 500 (ceiling
                            (sqrt (* 5.0 (max (abs (+ x0 (* -2 (nth 0 c)) (nth 2 c)))
                                              (abs (+ y0 (* -2 (nth 1 c)) (nth 3 c)))
                                              (abs (+ (nth 0 c) (* -2 (nth 2 c)) (nth 4 c)))
                                              (abs (+ (nth 1 c) (* -2 (nth 3 c))
                                                      (nth 5 c))))))))))
        (points nil))
    (dotimes (i n)
      (let* ((s (/ (float (1+ i)) n))
             (r (- 1.0 s))
             (a (* r r r)) (b (* 3 r r s)) (cc (* 3 r s s)) (d (* s s s)))
        (push (cons (+ (* a x0) (* b (nth 0 c)) (* cc (nth 2 c)) (* d (nth 4 c)))
                    (+ (* a y0) (* b (nth 1 c)) (* cc (nth 3 c)) (* d (nth 5 c))))
              points)))
    points))

(ert-deftest nl-canvas-native-path-curve-points ()
  (let ((next (nl-canvas-native-path-test--random 99)))
    (dotimes (_ 60)
      (let* ((c (nl-canvas-create 4 4))
             (v (lambda () (+ (- (funcall next 4000) 2000)
                              (/ (funcall next 1000) 7.0))))
             (x0 (funcall v)) (y0 (funcall v))
             (k (list (funcall v) (funcall v) (funcall v) (funcall v)
                      (funcall v) (funcall v))))
        (nl-canvas-move-to c x0 y0)
        (apply #'nl-canvas-bezier-curve-to c k)
        (let* ((sub (car (nl-canvas--canvas-path c)))
               (data (copy-sequence (nl-canvas--sub-data sub)))
               (count (nl-canvas--sub-count sub))
               (want (append (nl-canvas-native-path-test--reference
                              (float x0) (float y0) k)
                             (list (cons (float x0) (float y0))))))
          (should (= count (length want)))
          (should (equal want (nl-canvas--sub-points sub)))
          (when (nl-canvas-native-available-p)
            (dolist (newest '(t nil))
              (let ((addr (nl-canvas-native-path--buffer 0 (* 16 count))))
                (should (nl-canvas-native-path--write data count addr newest))
                (should
                 (equal (if newest want (reverse want))
                        (cl-loop for i below count
                                 collect (cons (nl-ndarray-packed--peek addr (* 2 i))
                                               (nl-ndarray-packed--peek
                                                addr (1+ (* 2 i))))))))))
          ;; The end of a curve is where the next one starts.
          (nl-canvas-begin-path c)
          (nl-canvas-move-to c x0 y0)
          (apply #'nl-canvas-bezier-curve-to c k)
          (should (equal (car want)
                         (nl-canvas--curve-end
                          (car (nl-canvas--sub-data
                                (car (nl-canvas--canvas-path c))))))))))))

(ert-deftest nl-canvas-native-path-limit-and-errors ()
  (dolist (c (list (nl-canvas-create 20 20) (nl-canvas-native-create 20 20)))
    (nl-canvas-move-to c 0 0)
    (should-error (dotimes (_ 500)
                    (nl-canvas-bezier-curve-to c 1e5 0 0 1e5 0 0))
                  :type 'nl-canvas-error)
    (should (<= (nl-canvas--sub-count (car (nl-canvas--canvas-path c))) 200001))
    (should-error (nl-canvas-line-to c "1" 2) :type 'nl-canvas-error)
    (should-error (nl-canvas-move-to c 1 nil) :type 'nl-canvas-error)
    (should-error (nl-canvas-rect c 1 2 3 'x) :type 'nl-canvas-error)
    (should-error (nl-canvas-arc c 1 2 -3 0 1) :type 'nl-canvas-error)
    (nl-canvas-begin-path c)
    (nl-canvas-line-to c 1e13 2)
    (nl-canvas-rect c 1 2 1e13 3)
    (nl-canvas-arc c 1e13 2 3 0 1)
    (should-not (nl-canvas--canvas-path c))
    (nl-canvas-move-to c 0 0)
    (nl-canvas-line-to c 15 15)
    (nl-canvas-set-line-dash c '(0.001 0.001))
    (nl-canvas-line-to c 1500 15)
    (should-error (nl-canvas-stroke c) :type 'nl-canvas-error)))

;;;; Damaged input

(defun nl-canvas-native-path-test--damage (c next)
  "Change something in the subpaths of the canvas C."
  (dolist (sub (nl-canvas--canvas-path c))
    (let ((data (nl-canvas--sub-data sub)))
      (pcase (funcall next 8)
        (0 (setf (nl-canvas--sub-count sub)
                 (nth (funcall next 5)
                      (list 0 1 3 (1+ (length data))
                            (* 3 (or (nl-canvas--sub-count sub) 4))))))
        (1 (dolist (e data)
             (when (vectorp e)
               (aset e 8 (nth (funcall next 6) '(0 -1 501 100000000 2.5 nil))))))
        (2 (let ((e (nth (funcall next (length data)) data)))
             (if (consp e)
                 (setcar e (nth (funcall next 5) (list (/ 1.0 0.0) (/ 0.0 0.0) 1e300 "x" -1e300)))
               (aset e (funcall next 8)
                     (nth (funcall next 5)
                          (list (/ 1.0 0.0) (/ 0.0 0.0) 1e300 'x -1e300))))))
        (3 (setcdr (last data) (list (cons 0.5 0.25))))))))

(ert-deftest nl-canvas-native-path-damaged-input ()
  ;; The machine code is called directly: Lisp takes for ever to draw some of
  ;; what it hands back.
  (skip-unless (nl-canvas-native-available-p))
  (dotimes (seed (* 5 nl-canvas-native-path-test--seeds))
    (let ((c (nl-canvas-native-create 90 60))
          (next (nl-canvas-native-path-test--random (+ seed 1000))))
      (unwind-protect
          (dotimes (_ 2)
            (nl-canvas-begin-path c)
            (nl-canvas-native-path-test--style c next)
            (ignore-errors (nl-canvas-native-path-test--segments c next))
            (nl-canvas-native-path-test--damage c next)
            (let* ((st (nl-canvas--st c))
                   (m (nl-canvas--state-matrix st))
                   (inv (nl-canvas--invert m))
                   (path (nl-canvas--canvas-path c)))
              (ignore-errors
                (nl-canvas-native-path--fill c path nil #x3060c0ff))
              (ignore-errors
                (when (and inv (nl-canvas-native-path--strokes path st m inv))
                  (nl-canvas-native--paint c 'outlines nil #x3060c0ff)))))
        (nl-canvas-native-release c))))
  ;; Nothing was broken: a picture is still drawn as it should be.
  (should-not (nl-canvas-native-path-test--differing 0 4)))

(ert-deftest nl-canvas-native-path-many-crossings ()
  "Hundreds of edges which cross, start and end within a row: as in Lisp."
  (skip-unless (nl-canvas-native-available-p))
  (let (pictures)
    (dolist (c (list (nl-canvas-create 90 70 "#fff")
                     (nl-canvas-native-create 90 70 "#fff")))
      (dolist (rule '("nonzero" "evenodd"))
        (nl-canvas-begin-path c)
        (dotimes (i 300)
          (nl-canvas-line-to c (- (mod (* i 37.3) 110) 10) (- (mod (* i 53.7) 90) 10)))
        (dotimes (i 60)
          (nl-canvas-rect c (mod (* i 31.4) 90) (mod (* i 17.3) 70) 1.3 0.7))
        (nl-canvas-set-fill-style c "rgba(200,30,90,0.4)")
        (nl-canvas-fill c rule))
      (nl-canvas-set-line-join c "round")
      (nl-canvas-set-line-width c 3)
      (nl-canvas-stroke c)
      (push (nl-canvas-image-data-data (nl-canvas-get-image-data c 0 0 90 70))
            pictures)
      (when (nl-canvas-native-p c) (nl-canvas-native-release c)))
    (should (equal (car pictures) (cadr pictures)))))

;;; nl-canvas-native-path-test.el ends here
