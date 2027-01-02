;;; nl-canvas-native-blend-test.el --- Tests -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Random pictures are blended and filtered on native canvases and on
;; ordinary ones, and the pixels must be the same.
;; NL_CANVAS_BLEND_SEEDS sets the number of random cases of each kind.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'nl-canvas)
(require 'nl-canvas-native)

(defconst nl-canvas-native-blend-test--seeds
  (string-to-number (or (getenv "NL_CANVAS_BLEND_SEEDS") "3")))

(defconst nl-canvas-native-blend-test--modes
  (append nl-canvas--separable-modes '(hue saturation color luminosity)))

(defun nl-canvas-native-blend-test--native-p ()
  (and (nl-canvas-native-available-p)
       (nl-canvas-native--ready-p '(blend-separable multiply))))

(defun nl-canvas-native-blend-test--random (seed)
  "Return a function giving integers below its argument, chosen by SEED."
  (let ((state (+ 12345 (* seed 7919))))
    (lambda (n)
      (setq state (logand (+ (* state 1103515245) 12345) #x7fffffff))
      (% (ash state -8) n))))

(defun nl-canvas-native-blend-test--pixel (next)
  "A random pixel #xRRGGBBAA, often with the values at the ends."
  (let ((byte (lambda ()
                (if (= (funcall next 4) 0)
                    (nth (funcall next 6) '(0 1 63 128 254 255))
                  (funcall next 256)))))
    (logior (ash (funcall byte) 24) (ash (funcall byte) 16)
            (ash (funcall byte) 8) (funcall byte))))

(defun nl-canvas-native-blend-test--pair (w h next)
  "Return (NATIVE LISP), two W by H canvases with the same random pixels."
  (let* ((a (nl-canvas-native-create w h))
         (b (nl-canvas-create w h))
         (pa (nl-canvas--pixels a))
         (pb (nl-canvas--pixels b))
         (p 0))
    (dotimes (i (* w h))
      ;; Runs of one colour exercise the kept result.
      (when (or (= i 0) (> (funcall next 3) 0))
        (setq p (nl-canvas-native-blend-test--pixel next)))
      (aset pa i p)
      (aset pb i p))
    (list a b)))

(defun nl-canvas-native-blend-test--same (a b what)
  (let ((pa (nl-canvas--peek a))
        (pb (nl-canvas--peek b)))
    (should (= (length pa) (length pb)))
    (dotimes (i (length pa))
      (unless (= (aref pa i) (aref pb i))
        (ert-fail (list what 'pixel i (aref pa i) (aref pb i)))))))

(defun nl-canvas-native-blend-test--composite (mode seed)
  (let* ((next (nl-canvas-native-blend-test--random seed))
         (w (+ 1 (funcall next 23)))
         (h (+ 1 (funcall next 11)))
         (lw (+ 1 (funcall next 23)))
         (lh (+ 1 (funcall next 11)))
         (canvas (nl-canvas-native-blend-test--pair w h next))
         (layer (nl-canvas-native-blend-test--pair lw lh next))
         (lx (- (funcall next 15) 7))
         (ly (- (funcall next 9) 4)))
    (when (= (funcall next 3) 0)
      (dolist (c canvas)
        (nl-canvas-begin-path c)
        (nl-canvas-arc c (/ w 2.0) (/ h 2.0) (+ 1.3 (/ w 3.0)) 0 7)
        (nl-canvas-clip c)))
    ;; Damaged positions must not reach outside.
    (when (= (funcall next 12) 0)
      (setq lx (nth (funcall next 4) (list 1000000 -1000000 (ash 1 40) w))))
    (nl-canvas--composite (car canvas) (car layer) lx ly mode)
    (nl-canvas--composite-cpu (cadr canvas) (cadr layer) lx ly mode)
    (nl-canvas-native-blend-test--same (car canvas) (cadr canvas)
                                       (list mode seed))
    (mapc #'nl-canvas-native-release (list (car canvas) (car layer)))))

(ert-deftest nl-canvas-native-blend-test-modes ()
  (skip-unless (nl-canvas-native-blend-test--native-p))
  (dolist (mode nl-canvas-native-blend-test--modes)
    (let ((before nl-canvas-native-calls))
      (dotimes (seed nl-canvas-native-blend-test--seeds)
        (nl-canvas-native-blend-test--composite mode (1+ seed)))
      (should (> nl-canvas-native-calls before)))))

(ert-deftest nl-canvas-native-blend-test-all-values ()
  "Every source value over many backdrop values, opaque and not."
  (skip-unless (nl-canvas-native-blend-test--native-p))
  (dolist (mode nl-canvas-native-blend-test--modes)
    (let ((a (nl-canvas-native-create 32 8))
          (b (nl-canvas-create 32 8))
          (top-a (nl-canvas-native-create 32 8))
          (top-b (nl-canvas-create 32 8)))
      (dotimes (i 256)
        (let* ((v (logand (* i 37) 255))
               (d (logior (ash i 24) (ash v 16) (ash (- 255 i) 8)
                          (if (< i 128) 255 v)))
               (s (logior (ash v 24) (ash (- 255 i) 16) (ash i 8)
                          (if (< i 192) 255 (max 1 v)))))
          (dolist (c (list a b)) (aset (nl-canvas--pixels c) i d))
          (dolist (c (list top-a top-b)) (aset (nl-canvas--pixels c) i s))))
      (nl-canvas--composite a top-a 0 0 mode)
      (nl-canvas--composite-cpu b top-b 0 0 mode)
      (nl-canvas-native-blend-test--same a b mode)
      (mapc #'nl-canvas-native-release (list a top-a)))))

(defun nl-canvas-native-blend-test--amount (name next)
  (cond ((eq name 'hue-rotate) (/ (- (funcall next 2000) 1000) 97.0))
        ((eq name 'opacity) (nth (funcall next 5) '(0 1 0.5 0.3 0.999)))
        (t (nth (funcall next 10)
                (list 0 1 0.5 2 1.7 100.0 -0.5 1e9 1e300
                      (/ (funcall next 1000) 313.0))))))

(defun nl-canvas-native-blend-test--filters (next)
  "A random list of filter operations."
  (cl-loop
   repeat (1+ (funcall next 3))
   collect
   (pcase (funcall next 10)
     (8 (list 'blur (nth (funcall next 3) '(0.5 1.0 2.5))))
     (9 (list 'drop-shadow (/ (- (funcall next 40) 20) 4.0)
              (- (funcall next 9) 4) (nth (funcall next 3) '(0 0.75 2.5))
              (nl-canvas-native-blend-test--pixel next)))
     (k (let ((name (nth k '(saturate grayscale sepia hue-rotate brightness
                                      contrast invert opacity))))
          (list name (nl-canvas-native-blend-test--amount name next)))))))

(defun nl-canvas-native-blend-test--outcome (function)
  (condition-case err (progn (funcall function) 'done) (error (car err))))

(ert-deftest nl-canvas-native-blend-test-filters ()
  (skip-unless (nl-canvas-native-blend-test--native-p))
  (dotimes (seed (* 12 nl-canvas-native-blend-test--seeds))
    (let* ((next (nl-canvas-native-blend-test--random (+ 500 seed)))
           (w (+ 1 (funcall next 21)))
           (h (+ 1 (funcall next 13)))
           (pair (nl-canvas-native-blend-test--pair w h next))
           (ops (nl-canvas-native-blend-test--filters next)))
      (should (equal (nl-canvas-native-blend-test--outcome
                      (lambda () (nl-canvas--apply-filters (car pair) ops)))
                     (nl-canvas-native-blend-test--outcome
                      (lambda () (nl-canvas--apply-filters (cadr pair) ops)))))
      (nl-canvas-native-blend-test--same (car pair) (cadr pair)
                                         (list seed ops))
      (nl-canvas-native-release (car pair)))))

(ert-deftest nl-canvas-native-blend-test-damaged-amounts ()
  (skip-unless (nl-canvas-native-blend-test--native-p))
  (dolist (name '(saturate grayscale sepia hue-rotate brightness contrast
                           invert opacity))
    (dolist (v (list nil "1" 1.0e+INF -1.0e+INF 0.0e+NaN (ash 1 70) -3.5 7))
      (let ((pair (nl-canvas-native-blend-test--pair
                   5 3 (nl-canvas-native-blend-test--random 9))))
        (should (equal (nl-canvas-native-blend-test--outcome
                        (lambda ()
                          (nl-canvas--color-filter (car pair) name v)))
                       (nl-canvas-native-blend-test--outcome
                        (lambda ()
                          (nl-canvas--color-filter (cadr pair) name v)))))
        (nl-canvas-native-blend-test--same (car pair) (cadr pair)
                                           (list name v))
        (nl-canvas-native-release (car pair))))))

(ert-deftest nl-canvas-native-blend-test-damaged-shadows ()
  "Random damaged drop-shadows fail or draw as Lisp does."
  (skip-unless (nl-canvas-native-blend-test--native-p))
  (dotimes (seed (* 4 nl-canvas-native-blend-test--seeds))
    (let* ((next (nl-canvas-native-blend-test--random (+ 1500 seed)))
           (pick (lambda (list) (nth (funcall next (length list)) list)))
           (pair (nl-canvas-native-blend-test--pair
                  (1+ (funcall next 7)) (1+ (funcall next 5)) next))
           (ops (list (list 'drop-shadow
                            (funcall pick (list 0 2.5 -900 1e13 0.0e+NaN nil))
                            (funcall pick (list 0 -1.25 70 -1e300 "2"))
                            (funcall pick (list 0 1.5 -3 0.0e+NaN 1e9))
                            (funcall pick (list #x000000ff #x11223300 -1
                                                (ash 1 40) nil))))))
      (should (equal (nl-canvas-native-blend-test--outcome
                      (lambda () (nl-canvas--apply-filters (car pair) ops)))
                     (nl-canvas-native-blend-test--outcome
                      (lambda () (nl-canvas--apply-filters (cadr pair) ops)))))
      (nl-canvas-native-blend-test--same (car pair) (cadr pair)
                                         (list seed ops))
      (nl-canvas-native-release (car pair)))))

(ert-deftest nl-canvas-native-blend-test-filtered-drawing ()
  "Layered drawing keeps the layer native and gives the same picture."
  (skip-unless (nl-canvas-native-blend-test--native-p))
  (dotimes (seed nl-canvas-native-blend-test--seeds)
    (let ((next (nl-canvas-native-blend-test--random (+ 900 seed))))
      (let ((pair (nl-canvas-native-blend-test--pair 37 29 next))
            (mode (nth (funcall next 15) nl-canvas-native-blend-test--modes))
            (filter (nth (funcall next 3)
                         '("grayscale(60%) blur(1px)"
                           "drop-shadow(3px 2px 1px #d02060) sepia(40%)"
                           "hue-rotate(75deg) opacity(70%) invert(20%)")))
            (shadow (= (funcall next 2) 0)))
        (dolist (c pair)
          (nl-canvas-set-filter c filter)
          (nl-canvas-set-global-composite-operation c (symbol-name mode))
          (when shadow
            (nl-canvas-set-shadow-color c "rgba(20,90,200,0.6)")
            (nl-canvas-set-shadow-offset-x c 2.5)
            (nl-canvas-set-shadow-blur c 3))
          (nl-canvas-set-fill-style c "rgba(240,180,30,0.8)")
          (nl-canvas-fill-rect c 5 4 21 17))
        (nl-canvas-native-blend-test--same (car pair) (cadr pair)
                                           (list seed mode filter))
        (nl-canvas-native-release (car pair))))))

(provide 'nl-canvas-native-blend-test)
;;; nl-canvas-native-blend-test.el ends here
