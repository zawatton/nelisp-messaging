;;; nl-canvas-native-test.el --- Tests -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Every picture is drawn on a native canvas and on an ordinary one, and the
;; pixels must be the same.  Where machine code is not available the native
;; canvas is an ordinary one and only the fallback is tested.
;; NL_CANVAS_NATIVE_SEEDS sets the number of random scenes.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'nl-canvas)
(require 'nl-canvas-image)
(require 'nl-canvas-native)

(defconst nl-canvas-native-test--seeds
  (string-to-number (or (getenv "NL_CANVAS_NATIVE_SEEDS") "25")))

(defun nl-canvas-native-test--pixels (canvas)
  (nl-canvas-image-data-data
   (nl-canvas-get-image-data canvas 0 0 (nl-canvas-width canvas)
                             (nl-canvas-height canvas))))

(defun nl-canvas-native-test--random (seed)
  "Return a function giving integers below its argument, chosen by SEED."
  (let ((state (+ 12345 (* seed 7919))))
    (lambda (n)
      (setq state (logand (+ (* state 1103515245) 12345) #x7fffffff))
      (% (ash state -8) n))))

(defun nl-canvas-native-test--scene (c next)
  "Draw shapes chosen by NEXT on the 97 by 61 canvas C."
  (let ((number (lambda (n)
                  (let ((v (- (funcall next n) 15)))
                    (if (= (funcall next 2) 0) v
                      (+ v (/ (funcall next 64) 64.0)))))))
    (dotimes (_ 8)
      (nl-canvas-save c)
      (nl-canvas-set-global-alpha c (nth (funcall next 3) '(1.0 0.5 0.03)))
      (let ((style (nth (funcall next 5) '("#3060c0" "rgba(200,30,40,0.5)" "#0a0"
                                          "rgba(9,9,9,0.01)" "#fff"))))
        (nl-canvas-set-fill-style c style)
        (nl-canvas-set-stroke-style c style))
      (when (= (funcall next 5) 0)
        (nl-canvas-begin-path c)
        (nl-canvas-arc c 40 30 (+ 5 (funcall next 40)) 0 7)
        (nl-canvas-clip c))
      (when (= (funcall next 5) 0)
        (nl-canvas-begin-path c)
        (nl-canvas-rect c 5 7 (+ 5 (funcall next 60)) (+ 5 (funcall next 40)))
        (nl-canvas-clip c))
      (when (= (funcall next 4) 0) (nl-canvas-rotate c 0.1))
      (nl-canvas-begin-path c)
      (dotimes (_ (1+ (funcall next 3)))
        (nl-canvas-rect c (funcall number 110) (funcall number 75)
                        (funcall number 120) (funcall number 90)))
      (when (= (funcall next 2) 0)
        (nl-canvas-move-to c (funcall number 110) (funcall number 75))
        (dotimes (_ 4)
          (nl-canvas-line-to c (funcall number 110) (funcall number 75))))
      (pcase (funcall next 6)
        (0 (nl-canvas-set-line-width c (1+ (funcall next 7)))
           (nl-canvas-stroke c))
        (1 (nl-canvas-begin-path c)
           (nl-canvas-arc c (funcall number 130) (funcall number 100)
                          (1+ (funcall next 60)) 0 7)
           (nl-canvas-fill c))
        (2 (nl-canvas-fill-rect c (funcall next 110) (funcall next 75)
                                (funcall next 90) (funcall next 60)))
        (3 (nl-canvas-clear-rect c (funcall next 110) (funcall next 75)
                                 (funcall next 60) (funcall next 40)))
        (_ (nl-canvas-fill c nil (if (= (funcall next 2) 0) 'evenodd 'nonzero))))
      (nl-canvas-restore c))))

(defun nl-canvas-native-test--same (width height background draw)
  "Non-nil when DRAW gives the same pixels on both kinds of canvas."
  (let ((a (nl-canvas-create width height background))
        (b (nl-canvas-native-create width height background)))
    (funcall draw a)
    (funcall draw b)
    (prog1 (equal (nl-canvas-native-test--pixels a)
                  (nl-canvas-native-test--pixels b))
      (nl-canvas-native-release b))))

(defun nl-canvas-native-test--differing (count)
  (cl-loop for seed below count
           unless (nl-canvas-native-test--same
                   97 61 (if (= (% seed 3) 0) nil "#fff")
                   (lambda (c)
                     (nl-canvas-native-test--scene
                      c (nl-canvas-native-test--random seed))))
           collect seed))

(ert-deftest nl-canvas-native-random-scenes ()
  (let ((before nl-canvas-native-calls))
    (should-not (nl-canvas-native-test--differing nl-canvas-native-test--seeds))
    (when (nl-canvas-native-available-p)
      (should (> nl-canvas-native-calls before)))))

(ert-deftest nl-canvas-native-broken-constant-is-seen ()
  (skip-unless (nl-canvas-native-available-p))
  (unwind-protect
      (progn
        (setq nl-canvas-native--code nil)
        (let ((nl-canvas-native--rounding 0))
          (should (nl-canvas-native-test--differing 10))))
    (setq nl-canvas-native--code nil))
  (should-not (nl-canvas-native-test--differing 10)))

(ert-deftest nl-canvas-native-edge-cases ()
  (dolist (size '((1 . 1) (1 . 9) (9 . 1) (33 . 17)))
    (dolist (background '(nil "#fff" "rgba(10,20,30,0.4)"))
      (should
       (nl-canvas-native-test--same
        (car size) (cdr size) background
        (lambda (c)
          (nl-canvas-set-fill-style c "rgba(200,30,40,0.5)")
          (dolist (r '((-100 -100 10 10) (100 100 5 5) (-5 -5 200 200)
                       (0.5 0.25 1 1) (-1e9 0.5 2e9 3) (-1e30 -1e30 2e30 2e30)
                       (0 0 0.01 0.01)))
            (nl-canvas-begin-path c)
            (apply #'nl-canvas-rect c r)
            (nl-canvas-fill c))
          (nl-canvas-set-line-width c 1)
          (nl-canvas-set-stroke-style c "#123456")
          (nl-canvas-begin-path c)
          (nl-canvas-move-to c -20 -3)
          (nl-canvas-line-to c 40 20)
          (nl-canvas-line-to c 1e7 -1e7)
          (nl-canvas-stroke c)))))))

(ert-deftest nl-canvas-native-copies ()
  (let* ((before nl-canvas-native-calls)
         (draw
          (lambda (c)
            (let ((layer (nl-canvas-create-like c 40 30)))
              (nl-canvas-set-fill-style layer "rgba(10,200,40,0.5)")
              (nl-canvas-fill-rect layer 0 0 25 25)
              (nl-canvas-set-fill-style layer "#c00")
              (nl-canvas-fill-rect layer 10.5 10 25 15)
              (nl-canvas-set-image-smoothing c nil)
              (nl-canvas-draw-image c layer 0 0)
              (nl-canvas-draw-image c layer -7 -5)
              (nl-canvas-draw-image c layer 30 25)
              (nl-canvas-set-global-alpha c 0.3)
              (nl-canvas-draw-image c layer 5 6 20 10 11 12 20 10)
              (nl-canvas-draw-image c layer -3 -2 50 40 2 1 50 40)
              (nl-canvas-set-global-alpha c 1.0)
              (nl-canvas-set-image-smoothing c t)
              (nl-canvas-draw-image c layer 3 4)
              (nl-canvas--release-like layer)))))
    (dolist (background '(nil "#fff" "rgba(10,20,30,0.4)"))
      (should (nl-canvas-native-test--same 50 40 background draw)))
    (when (nl-canvas-native-available-p)
      (should (> nl-canvas-native-calls before)))))

(ert-deftest nl-canvas-native-window-bytes ()
  (dolist (background '(nil "#fff"))
    (let ((a (nl-canvas-create 31 19 background))
          (b (nl-canvas-native-create 31 19 background)))
      (dolist (c (list a b))
        (nl-canvas-set-fill-style c "rgba(200,30,40,0.5)")
        (nl-canvas-fill-rect c 3 3 20 10))
      (let ((want (make-string (* 4 31 19) 0)))
        (nl-canvas-image--convert-string a want #x336699 0 0 31 19)
        (if (not (nl-canvas-native-p b))
            (should (equal (nl-canvas-native-test--pixels a)
                           (nl-canvas-native-test--pixels b)))
          (let ((ready (nl-canvas--ready-bytes b)))
            (should (eq (nth 2 ready) (if background t 'no)))
            (should (equal (nl-canvas-image--ready-string b #x336699) want)))))
      (nl-canvas-native-release b))))

(ert-deftest nl-canvas-native-over-a-background ()
  "All alphas and many colours over some backgrounds, as in Lisp."
  (skip-unless (nl-canvas-native-available-p))
  (let* ((c (nl-canvas-native-create 256 40)) (data nil))
    (dotimes (y 40)
      (dotimes (x 256)
        (push (logior (ash (% (* (+ x 3) (+ y 7) 37) 256) 24)
                      (ash (% (* (+ x 1) (+ y 5) 91) 256) 16)
                      (ash (% (+ (* x 13) (* y 29)) 256) 8) x)
              data)))
    (let ((pixels (nl-canvas--pixels c)) (i 0))
      (dolist (p (nreverse data)) (aset pixels i p) (setq i (1+ i))))
    (should-not (nl-canvas-native--over c 0))
    (nl-canvas-native--upload
     c (nl-canvas--backend-data (nl-canvas--canvas-backend c)))
    (setf (nl-canvas-native--state-where
           (nl-canvas--backend-data (nl-canvas--canvas-backend c)))
          'both)
    (dolist (background '(0 #xffffff #x123456 #xfe01ff))
      (let ((lisp (make-string (* 4 256 40) 0)))
        (nl-canvas-image--convert-string c lisp background 0 0 256 40)
        (should (equal lisp (nl-canvas-native--over c background)))
        (should (equal lisp (nl-canvas-image--ready-string c background)))))
    (nl-canvas-native-release c)))

(ert-deftest nl-canvas-native-coverage-is-the-raster ()
  "Coverage of random shapes, against the rows of nl-canvas in Lisp."
  (skip-unless (nl-canvas-native-available-p))
  (let ((next (nl-canvas-native-test--random 5)) (used 0))
    (dotimes (i 60)
      (let* ((x (funcall next 40)) (y (funcall next 30))
             (w (1+ (funcall next 70))) (h (1+ (funcall next 50)))
             (coordinate (lambda (from size)
                           (+ from (/ (funcall next (* 64 size)) 64.0))))
             (polygon (vconcat (cl-loop repeat (+ 3 (funcall next 8))
                                        collect (funcall coordinate x w)
                                        collect (funcall coordinate y h))))
             (evenodd (= 1 (% i 2)))
             (lisp (make-string (* w h) 0)))
        (nl-canvas--raster
         (list polygon) evenodd (vector x y (+ x w) (+ y h)) (+ x w)
         (lambda (row from to cover)
           (while (< from to)
             (aset lisp (+ (* (- row y) w) (- from x)) (aref cover from))
             (setq from (1+ from)))))
        (when (string-match-p "[^\0]" lisp) (setq used (1+ used)))
        (should (equal lisp (nl-canvas-native-coverage
                             (list polygon) evenodd x y w h)))))
    (should (> used 50))
    (should-not (nl-canvas-native-coverage '([0 0 9 0 9 9]) nil -1 0 9 9))
    (should-not (nl-canvas-native-coverage '([0 0 9 0 9 9]) nil 0 0 0 9))))

;; Mixed drawing, which Lisp and machine code do in turn.
(defun nl-canvas-native-test--mixed (c)
  (let (out (g (nl-canvas-create-linear-gradient 0 0 40 0)))
    (nl-canvas-add-color-stop g 0 "red")
    (nl-canvas-add-color-stop g 1 "blue")
    (dotimes (i 6)
      (nl-canvas-set-fill-style c "rgba(10,200,30,0.5)")
      (nl-canvas-fill-rect c i 1.5 20 9)
      (nl-canvas-set-fill-style c g)
      (nl-canvas-fill-rect c 4 (* 3 i) 30 5)
      (when (= i 4) (nl-canvas-reset c))
      (push (nl-canvas-native-test--pixels c) out))
    out))

(ert-deftest nl-canvas-native-attached ()
  "An attached canvas draws the same and goes back after enough reads."
  (let ((want (nl-canvas-native-test--mixed (nl-canvas-create 40 30))))
    (dolist (limit '(nil 1 3))
      (let ((c (nl-canvas-create 40 30)))
        (when (nl-canvas-native-available-p)
          (should (nl-canvas-native-attach c t limit))
          (should (nl-canvas-native-p c)))
        (should (equal want (nl-canvas-native-test--mixed c)))
        (when (nl-canvas-native-available-p)
          (should (eq (nl-canvas-native-p c) (null limit))))
        (nl-canvas-native-release c)))))

(ert-deftest nl-canvas-native-attach-and-detach ()
  (let ((c (nl-canvas-create 20 20 "#123456"))
        (want (nl-canvas-create 20 20 "#123456")))
    (should (eq (nl-canvas-native-attach c)
                (and (nl-canvas-native-available-p) t)))
    (dolist (x (list c want))
      (nl-canvas-set-fill-style x "rgba(255,0,0,0.25)")
      (nl-canvas-fill-rect x 2 2.5 9 9))
    (nl-canvas-native-detach c)
    (should-not (nl-canvas-native-p c))
    (should (equal (nl-canvas-native-test--pixels c) (nl-canvas-native-test--pixels want)))
    (dolist (x (list c want)) (nl-canvas-fill-rect x 5 5 9 9))
    (should (equal (nl-canvas-native-test--pixels c) (nl-canvas-native-test--pixels want)))))

(ert-deftest nl-canvas-native-release ()
  (let ((c (nl-canvas-native-create 20 10 "#fff")))
    (skip-unless (nl-canvas-native-p c))
    (nl-canvas-native-release c)
    (nl-canvas-native-release c)
    (should-not (nl-canvas-native-p c))
    (should-error (nl-canvas-fill-rect c 0 0 1 1) :type 'nl-canvas-error)
    (should-error (nl-canvas-get-pixel c 0 0) :type 'nl-canvas-error)))

(ert-deftest nl-canvas-native-dropped-canvases-are-reclaimed ()
  (skip-unless (nl-canvas-native-available-p))
  (nl-canvas-native-reclaim)
  (let ((nl-canvas-native-reclaim-bytes (* 8 1024 1024))
        (before (length nl-canvas-native--registry)))
    (dotimes (_ 200) (nl-canvas-native-create 256 256))
    (should (< (- (length nl-canvas-native--registry) before) 100))))

;;; nl-canvas-native-test.el ends here
