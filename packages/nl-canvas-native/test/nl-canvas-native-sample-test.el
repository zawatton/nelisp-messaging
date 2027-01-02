;;; nl-canvas-native-sample-test.el --- Tests of the sampling kernels  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Random scenes with patterns, cubic pictures, canvases drawn onto
;; themselves and conic gradients must give the same pixels on a native and on
;; an ordinary canvas.  NL_CANVAS_SAMPLE_SEEDS sets the number of scenes of each.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'nl-canvas)
(require 'nl-canvas-image)
(require 'nl-canvas-native)

(defconst nl-canvas-sample-test--seeds
  (string-to-number (or (getenv "NL_CANVAS_SAMPLE_SEEDS") "5")))

(defconst nl-canvas-sample-test--first
  (string-to-number (or (getenv "NL_CANVAS_SAMPLE_FIRST") "0")))

(defun nl-canvas-sample-test--random (seed)
  (let ((state (+ 12345 (* seed 7919))))
    (lambda (n)
      (setq state (logand (+ (* state 1103515245) 12345) #x7fffffff))
      (% (ash state -8) n))))

(defun nl-canvas-sample-test--pick (next list)
  (nth (funcall next (length list)) list))

(defun nl-canvas-sample-test--noise (canvas next)
  (let ((pixels (nl-canvas--pixels canvas)))
    (dotimes (i (length pixels))
      (aset pixels i
            (logior (ash (funcall next 256) 24) (ash (funcall next 256) 16)
                    (ash (funcall next 256) 8)
                    (pcase (funcall next 5)
                      (0 0) (1 255) (2 1) (_ (funcall next 256))))))))

(defun nl-canvas-sample-test--picture (next &optional native)
  (let* ((w (nl-canvas-sample-test--pick next '(1 2 3 7 16 33)))
         (h (nl-canvas-sample-test--pick next '(1 2 5 8 15 29)))
         (p (if native (nl-canvas-native-create w h) (nl-canvas-create w h))))
    (nl-canvas-sample-test--noise p next)
    p))

(defun nl-canvas-sample-test--number (next low high)
  "A number from LOW below HIGH, often not a whole one."
  (let ((v (+ low (funcall next (- high low)))))
    (if (= (funcall next 2) 0) v (+ v (/ (funcall next 64) 64.0)))))

(defun nl-canvas-sample-test--state (c next)
  "Set alpha, clip, transform and smoothing of C."
  (nl-canvas-set-global-alpha
   c (nl-canvas-sample-test--pick next '(1.0 1.0 0.5 0.03 0.0)))
  (when (= (funcall next 4) 0)
    (nl-canvas-begin-path c)
    (nl-canvas-arc c 45 30 (+ 5 (funcall next 40)) 0 7)
    (nl-canvas-clip c))
  (when (= (funcall next 6) 0)
    (nl-canvas-begin-path c)
    (nl-canvas-rect c 5 7 (+ 5 (funcall next 60)) (+ 5 (funcall next 40)))
    (nl-canvas-clip c))
  (pcase (funcall next 8)
    (0 (nl-canvas-rotate c (/ (funcall next 63) 10.0)))
    (1 (nl-canvas-translate c 90 5) (nl-canvas-scale c -1 1))
    (2 (nl-canvas-transform c 1.2 0.3 -0.4 0.9 5 -3))
    (3 (nl-canvas-translate c (/ (funcall next 40) 7.0) (funcall next 9))
       (nl-canvas-scale c (nl-canvas-sample-test--pick next '(0.3 1.7 -2 3))
                        (nl-canvas-sample-test--pick next '(1 0.4 5 -1))))
    (_ nil))
  (when (= (funcall next 3) 0) (nl-canvas-set-image-smoothing c nil)))

(defun nl-canvas-sample-test--shape (c next)
  (let ((n (lambda (low high) (nl-canvas-sample-test--number next low high))))
    (pcase (funcall next 5)
      (0 (nl-canvas-fill-rect c -20 -10 (funcall n 1 150) (funcall n 1 100)))
      (1 (nl-canvas-begin-path c)
         (nl-canvas-arc c (funcall n 0 97) (funcall n 0 61) (funcall n 1 60) 0 7)
         (nl-canvas-fill c))
      (2 (nl-canvas-set-line-width c (1+ (funcall next 20)))
         (nl-canvas-begin-path c)
         (nl-canvas-move-to c (funcall n -20 100) (funcall n 0 60))
         (nl-canvas-line-to c (funcall n 0 120) (funcall n -15 75))
         (nl-canvas-line-to c (funcall n 0 120) (funcall n -15 75))
         (nl-canvas-stroke c))
      (3 (nl-canvas-begin-path c)
         (nl-canvas-move-to c (funcall n -100 100) -5)
         (dotimes (_ 4)
           (nl-canvas-line-to c (funcall n -50 150) (funcall n -30 90)))
         (nl-canvas-fill c nil 'evenodd))
      (_ (nl-canvas-fill-rect c 0 0 97 61)))))

(defun nl-canvas-sample-test--patterns (c next)
  (let ((picture (nl-canvas-sample-test--picture next)))
    (dotimes (_ 4)
      (nl-canvas-save c)
      (nl-canvas-sample-test--state c next)
      (let ((p (nl-canvas-create-pattern
                picture (nl-canvas-sample-test--pick
                         next '("repeat" "repeat-x" "repeat-y" "no-repeat")))))
        (pcase (funcall next 4)
          (0 (nl-canvas-pattern-set-transform
              p 1 0 0 1 (nl-canvas-sample-test--number next -40 60)
              (nl-canvas-sample-test--number next -30 40)))
          (1 (nl-canvas-pattern-set-transform
              p (nl-canvas-sample-test--pick next '(-2 -0.5 0.01 1.3 7)) 0.25
              -0.5 (nl-canvas-sample-test--pick next '(-1.5 0.4 1 4))
              (funcall next 50) (funcall next 40)))
          (_ nil))
        (nl-canvas-set-fill-style c p)
        (nl-canvas-set-stroke-style c p))
      (nl-canvas-sample-test--shape c next)
      (nl-canvas-restore c))))

(defun nl-canvas-sample-test--draw (c next s)
  "Draw S, which may be C, on C."
  (let ((w (nl-canvas-width s))
        (h (nl-canvas-height s))
        (n (lambda (low high) (nl-canvas-sample-test--number next low high))))
    (pcase (funcall next 5)
      (0 (nl-canvas-draw-image c s (funcall n -20 60) (funcall n -15 40)))
      (1 (nl-canvas-draw-image c s (funcall next 40) (funcall next 30)))
      (2 (nl-canvas-draw-image c s (funcall n -10 60) (funcall n -10 40)
                               (/ (1+ (funcall next 60)) 5.0)
                               (/ (1+ (funcall next 60)) 5.0)))
      (3 (nl-canvas-draw-image c s (funcall n -10 40) (funcall n -10 30)
                               (funcall n 1 250) (funcall n 1 150)))
      (_ (nl-canvas-draw-image
          c s (/ (funcall next (* 4 w)) 4.0) (/ (funcall next (* 4 h)) 4.0)
          (/ (1+ (funcall next (* 4 w))) 4.0) (/ (1+ (funcall next (* 4 h))) 4.0)
          (funcall n -20 60) (funcall n -15 40)
          (funcall n -20 150) (funcall n 1 90))))))

(defun nl-canvas-sample-test--cubic (c next)
  (let ((sources (list (nl-canvas-sample-test--picture next t)
                       (nl-canvas-sample-test--picture next))))
    (dotimes (_ 5)
      (nl-canvas-save c)
      (nl-canvas-sample-test--state c next)
      (nl-canvas-set-image-smoothing c t)
      (nl-canvas-set-image-smoothing-quality c 'high)
      (nl-canvas-sample-test--draw c next (nl-canvas-sample-test--pick next sources))
      (nl-canvas-restore c))
    (nl-canvas-native-release (car sources))))

(defun nl-canvas-sample-test--self (c next)
  (nl-canvas-sample-test--noise c next)
  (dotimes (_ 4)
    (nl-canvas-save c)
    (nl-canvas-sample-test--state c next)
    (when (= (funcall next 2) 0) (nl-canvas-set-image-smoothing-quality c 'high))
    (nl-canvas-sample-test--draw c next c)
    (nl-canvas-restore c)))

(defun nl-canvas-sample-test--conic (c next)
  (dotimes (_ 4)
    (nl-canvas-save c)
    (nl-canvas-sample-test--state c next)
    (let ((g (nl-canvas-create-conic-gradient
              (nl-canvas-sample-test--pick
               next (list 0 1.5707963267948966 -3.141592653589793
                          (/ (- (funcall next 200) 100) 13.0)))
              ;; Half integers put many pixels on the axes of the gradient.
              (+ (funcall next 97) (nl-canvas-sample-test--pick next '(0 0.5 0.25)))
              (+ (funcall next 61) (nl-canvas-sample-test--pick next '(0 0.5 0.25))))))
      (unless (= (funcall next 12) 0)
        (nl-canvas-add-color-stop g 0 "#f00")
        (nl-canvas-add-color-stop g (/ (funcall next 100) 100.0) "rgba(0,200,30,0.4)")
        (nl-canvas-add-color-stop g 1 "#00f"))
      (nl-canvas-set-fill-style c g)
      (nl-canvas-set-stroke-style c g))
    (nl-canvas-sample-test--shape c next)
    (nl-canvas-restore c)))

(defun nl-canvas-sample-test--result (canvas draw seed)
  "The pixels after DRAW on CANVAS, or the kind of error."
  (condition-case err
      (progn
        (funcall draw canvas (nl-canvas-sample-test--random seed))
        (nl-canvas-image-data-data
         (nl-canvas-get-image-data canvas 0 0 97 61)))
    (error (car err))))

(defun nl-canvas-sample-test--differing (first count draw)
  "The seeds from FIRST, COUNT of them, for which DRAW differs."
  (cl-loop for seed from first below (+ first count)
           for bg = (nth (% seed 3) '(nil "#fff" "rgba(10,20,30,0.4)"))
           unless (let ((a (nl-canvas-create 97 61 bg))
                        (b (nl-canvas-native-create 97 61 bg)))
                    (prog1 (equal (nl-canvas-sample-test--result a draw seed)
                                  (nl-canvas-sample-test--result b draw seed))
                      (nl-canvas-native-release b)))
           collect seed))

(defmacro nl-canvas-sample-test--deftest (name draw)
  `(ert-deftest ,name ()
     (let ((before nl-canvas-native-calls))
       (should-not (nl-canvas-sample-test--differing
                    nl-canvas-sample-test--first nl-canvas-sample-test--seeds
                    ,draw))
       (when (nl-canvas-native-available-p)
         (should (> nl-canvas-native-calls before))))))

(nl-canvas-sample-test--deftest nl-canvas-native-sample-patterns
                                #'nl-canvas-sample-test--patterns)
(nl-canvas-sample-test--deftest nl-canvas-native-sample-cubic
                                #'nl-canvas-sample-test--cubic)
(nl-canvas-sample-test--deftest nl-canvas-native-sample-self
                                #'nl-canvas-sample-test--self)
(nl-canvas-sample-test--deftest nl-canvas-native-sample-conic
                                #'nl-canvas-sample-test--conic)

(ert-deftest nl-canvas-native-sample-stays-in-machine-code ()
  (skip-unless (nl-canvas-native-available-p))
  (let ((c (nl-canvas-native-create 97 61 "#fff"))
        (p (nl-canvas-create-pattern (nl-canvas-create 9 7 "#123456")))
        (g (nl-canvas-create-conic-gradient 1 40 30))
        (s (nl-canvas-create 9 7 "#654321"))
        (downloads nl-canvas-native-downloads)
        (calls nl-canvas-native-calls))
    (nl-canvas-add-color-stop g 0 "#000")
    (nl-canvas-add-color-stop g 1 "#fff")
    (dolist (style (list p g))
      (nl-canvas-set-fill-style c style)
      (nl-canvas-set-stroke-style c style)
      (nl-canvas-fill-rect c 3 3 80 50)
      (nl-canvas-begin-path c)
      (nl-canvas-move-to c 1 1)
      (nl-canvas-line-to c 60 40)
      (nl-canvas-stroke c))
    (nl-canvas-set-image-smoothing-quality c 'high)
    (nl-canvas-draw-image c s 3 4 50 40)
    (nl-canvas-draw-image c c 3 4 150 100)
    (nl-canvas-draw-image c c 5 5)
    (should (= downloads nl-canvas-native-downloads))
    (should (>= (- nl-canvas-native-calls calls) 10))
    (nl-canvas-native-release c)))

;; Pixels whose index is near a boundary: the start angle is chosen so that
;; one pixel falls on a boundary of the table index, or a little beside it.
(defun nl-canvas-sample-test--near (seed)
  "Nil when the plane of the case SEED is the one Lisp computes."
  (let* ((next (nl-canvas-sample-test--random seed))
         (inv (if (= (funcall next 2) 0) (vector 1.0 0.0 0.0 1.0 0.0 0.0)
                (vector (/ (- (funcall next 400) 200) 97.0)
                        (/ (- (funcall next 400) 200) 89.0)
                        (/ (- (funcall next 400) 200) 83.0)
                        (/ (- (funcall next 400) 200) 79.0)
                        (/ (funcall next 100) 7.0) (/ (funcall next 100) 9.0))))
         (x0 (+ (funcall next 20) (nl-canvas-sample-test--pick next '(0 0.5 0.37))))
         (y0 (+ (funcall next 20) (nl-canvas-sample-test--pick next '(0 0.5 0.81))))
         (px (+ (funcall next 16) 0.5))
         (py (+ (funcall next 16) 0.5))
         (angle (nl-canvas--atan2
                 (- (+ (* (aref inv 1) px) (* (aref inv 3) py) (aref inv 5)) y0)
                 (- (+ (* (aref inv 0) px) (* (aref inv 2) py) (aref inv 4)) x0)))
         (n (nl-canvas-sample-test--pick
             next (list 0 1 512 1023 (funcall next 1024))))
         (delta (nl-canvas-sample-test--pick
                 next '(0.0 1e-15 -1e-15 1e-10 -1e-10 6e-9 -6e-9 7e-9 -7e-9
                            1e-7 -1e-7)))
         (start (+ (- angle (* 6.283185307179586
                               (/ (- n (if (= (funcall next 8) 0) 0.0 0.5))
                                  1023.0)))
                   delta))
         (coords (list start x0 y0))
         (plane (nl-canvas-native--angles inv coords 16 0 0 16 16)))
    (cl-loop for i below 256
             unless (= (ptr-read-u32 plane (* 4 i))
                       (nl-canvas-native--angle-index inv coords (% i 16) (/ i 16)))
             return (list seed i))))

(ert-deftest nl-canvas-native-sample-angle-boundaries ()
  (skip-unless (and (nl-canvas-native-available-p)
                    (nl-canvas-native--ready-p 'angle)))
  (let ((before nl-canvas-native-angle-fallbacks))
    (cl-loop for seed from nl-canvas-sample-test--first
             below (+ nl-canvas-sample-test--first
                      (* 4 nl-canvas-sample-test--seeds))
             do (should-not (nl-canvas-sample-test--near seed)))
    (should (> nl-canvas-native-angle-fallbacks before))))

(ert-deftest nl-canvas-native-sample-broken-constants-are-seen ()
  (skip-unless (nl-canvas-native-available-p))
  (unwind-protect
      (progn
        (setq nl-canvas-native--code nil)
        (let ((nl-canvas-native--rounding 0))
          (dolist (draw (list #'nl-canvas-sample-test--patterns
                              #'nl-canvas-sample-test--cubic
                              #'nl-canvas-sample-test--self
                              #'nl-canvas-sample-test--conic))
            (should (nl-canvas-sample-test--differing 0 6 draw))))
        (setq nl-canvas-native--code nil)
        ;; One cubic weight and the number of table steps of a turn.
        (ptr-write-u64 (nl-canvas-native--cubic-memory) (* 8 1) 500)
        (should (nl-canvas-sample-test--differing
                 0 6 #'nl-canvas-sample-test--cubic))
        (nl-ndarray-packed--poke (nl-canvas-native--angle-memory) (+ 256 8) 1000.0)
        (should (nl-canvas-sample-test--differing
                 0 6 #'nl-canvas-sample-test--conic)))
    (setq nl-canvas-native--code nil
          nl-canvas-native--cubic-memory nil
          nl-canvas-native--angle-block nil)))

;;;; Damaged input

(defun nl-canvas-sample-test--bad (next)
  (nl-canvas-sample-test--pick
   next (list 0 -1 1 7 100000 (expt 2 40) 1e30 -1e30 1e308 1.0e+INF 0.0e+NaN
              1e-320 0.5)))

(defun nl-canvas-sample-test--damaged (c next)
  (let* ((picture (nl-canvas-sample-test--picture next))
         (p (nl-canvas-create-pattern picture))
         (g (nl-canvas-create-conic-gradient 1 40 30)))
    (nl-canvas-add-color-stop g 0 "#000")
    (nl-canvas-add-color-stop g 1 "#fff")
    (pcase (funcall next 6)
      (0 (setf (nl-canvas--pattern-width p) (nl-canvas-sample-test--bad next)))
      (1 (setf (nl-canvas--pattern-height p) (nl-canvas-sample-test--bad next)))
      (2 (setf (nl-canvas--pattern-pixels p)
               (make-vector (funcall next 3) 0)))
      (3 (aset (nl-canvas--pattern-matrix p) (funcall next 6)
               (nl-canvas-sample-test--bad next)))
      (4 (setf (nth (funcall next 3) (nl-canvas--gradient-coords g))
               (nl-canvas-sample-test--bad next)))
      (_ nil))
    (nl-canvas-set-fill-style c (if (= (funcall next 2) 0) p g))
    (when (= (funcall next 2) 0)
      (nl-canvas-translate c (nl-canvas-sample-test--pick next '(0 1e6 -3e9 1e14))
                           0))
    (nl-canvas-fill-rect c 0 0 97 61)
    (nl-canvas-set-image-smoothing-quality c 'high)
    (nl-canvas-draw-image c c (nl-canvas-sample-test--bad next) 3)
    (nl-canvas-draw-image c c (nl-canvas-sample-test--bad next) 0 20 20
                          0 0 (nl-canvas-sample-test--bad next) 40)))

(ert-deftest nl-canvas-native-sample-damaged-input ()
  ;; The same pixels or the same kind of error, and nothing crashes.
  (should-not (nl-canvas-sample-test--differing
               nl-canvas-sample-test--first nl-canvas-sample-test--seeds
               #'nl-canvas-sample-test--damaged)))

(provide 'nl-canvas-native-sample-test)
;;; nl-canvas-native-sample-test.el ends here
