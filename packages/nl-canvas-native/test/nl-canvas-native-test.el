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

;;;; Compositing, blur and shadows

(defconst nl-canvas-native-test--modes
  '(source-over source-in source-out source-atop destination-over
    destination-in destination-out destination-atop xor copy lighter))

(defun nl-canvas-native-test--pick (next list)
  (nth (funcall next (length list)) list))

(defun nl-canvas-native-test--noise (canvas next)
  "Put pixels chosen by NEXT into CANVAS, with many alphas of 0 and 255."
  (let ((pixels (nl-canvas--pixels canvas)))
    (dotimes (i (length pixels))
      (aset pixels i
            (logior (ash (funcall next 256) 24) (ash (funcall next 256) 16)
                    (ash (funcall next 256) 8)
                    (pcase (funcall next 6)
                      (0 0) (1 255) (2 1) (_ (funcall next 256))))))))

(defun nl-canvas-native-test--twins (w h next native)
  "Return a W by H canvas of noise, a native one when NATIVE is non-nil."
  (let ((c (if native (nl-canvas-native-create w h) (nl-canvas-create w h))))
    (nl-canvas-native-test--noise c next)
    c))

(defun nl-canvas-native-test--offset (next size)
  (if (= (funcall next 12) 0)
      (nl-canvas-native-test--pick next '(1000000000 -1000000000))
    (- (funcall next (* 3 size)) (* 3 (/ size 2)))))

(defun nl-canvas-native-test--composite (seed native)
  "Composite noise on noise by every mode; return the pixels."
  (let* ((next (nl-canvas-native-test--random seed))
         (w (1+ (funcall next 20))) (h (1+ (funcall next 14)))
         (c (nl-canvas-native-test--twins w h next native))
         (out nil))
    (when (= (% seed 2) 0)
      (nl-canvas-begin-path c)
      (nl-canvas-arc c (funcall next w) (funcall next h) (1+ (funcall next w)) 0 7)
      (nl-canvas-clip c))
    (dolist (mode nl-canvas-native-test--modes)
      (let* ((layer (nl-canvas-native-test--twins
                     (1+ (funcall next 24)) (1+ (funcall next 18)) next
                     (and (= (funcall next 2) 0) native)))
             (x (nl-canvas-native-test--offset next w))
             (y (nl-canvas-native-test--offset next h)))
        (nl-canvas--composite c layer x y mode)
        (push (nl-canvas-native-test--pixels c) out)
        (nl-canvas-native-release layer)))
    (nl-canvas-native-release c)
    out))

(defconst nl-canvas-native-test--sigmas '(0 0.01 0.5 1.9 2 5 20))

(defun nl-canvas-native-test--planes (seed native)
  "Blur a layer of noise and make its shadow; return the pixels."
  (let* ((next (nl-canvas-native-test--random seed))
         (w (if (= (% seed 5) 0) 1 (1+ (funcall next 30))))
         (h (if (= (% seed 5) 1) 1 (1+ (funcall next 20))))
         (sigma (nth (% seed 7) nl-canvas-native-test--sigmas))
         (layer (nl-canvas-native-test--twins w h next native))
         (offset (lambda () (/ (- (funcall next 4000) 2000) 256.0)))
         (dx (funcall offset)) (dy (funcall offset))
         (color (logior (ash (funcall next #x1000000) 8)
                        (nl-canvas-native-test--pick next '(0 1 128 255 255))))
         (shadow (nl-canvas--shadow-layer layer color dx dy sigma))
         (first (nl-canvas-native-test--pixels (car shadow))))
    (nl-canvas--blur-layer layer sigma)
    (prog1 (list first (cdr shadow) (nl-canvas-native-test--pixels layer))
      (nl-canvas-native-release (car shadow))
      (nl-canvas-native-release layer))))

(defun nl-canvas-native-test--effects (c next)
  "Draw on the canvas C with modes, shadows and blur chosen by NEXT."
  (let ((picture (nl-canvas-create-like c 12 9))
        (gradient (nl-canvas-create-linear-gradient 0 0 50 30)))
    (nl-canvas-add-color-stop gradient 0 "rgba(200,0,40,0.8)")
    (nl-canvas-add-color-stop gradient 1 "#06c")
    (nl-canvas-set-fill-style picture "rgba(10,200,40,0.5)")
    (nl-canvas-fill-rect picture 0 0 9 9)
    (nl-canvas-set-fill-style picture "#c00")
    (nl-canvas-fill-rect picture 2.5 3 9 4)
    (nl-canvas-set-fill-style c "rgba(30,60,90,0.7)")
    (nl-canvas-fill-rect c 5 3 40 25)
    (dotimes (_ 4)
      (nl-canvas-save c)
      (nl-canvas-set-global-composite-operation
       c (symbol-name (nl-canvas-native-test--pick
                       next nl-canvas-native-test--modes)))
      (nl-canvas-set-global-alpha
       c (nl-canvas-native-test--pick next '(1.0 1.0 0.5 0.03)))
      (nl-canvas-set-fill-style
       c (nl-canvas-native-test--pick
          next (list "#3060c0" "rgba(200,30,40,0.5)" gradient "#fff")))
      (when (= (funcall next 4) 0)
        (nl-canvas-begin-path c)
        (nl-canvas-arc c 25 18 (+ 5 (funcall next 25)) 0 7)
        (nl-canvas-clip c))
      (when (= (funcall next 5) 0)
        (nl-canvas-begin-path c)
        (nl-canvas-rect c 5.5 7 (+ 5 (funcall next 40)) (+ 5 (funcall next 25)))
        (nl-canvas-clip c))
      (when (< (funcall next 4) 3)
        (nl-canvas-set-shadow-color
         c (nl-canvas-native-test--pick
            next '("#000" "rgba(0,0,0,0.5)" "rgba(250,100,0,0.9)"
                   "rgba(0,0,0,0)")))
        (nl-canvas-set-shadow-blur
         c (* 2 (nl-canvas-native-test--pick
                 next '(0 0.01 0.5 1.9 2 2 5 20))))
        (nl-canvas-set-shadow-offset-x
         c (nl-canvas-native-test--pick next '(0 3 -4.5 7.3 -0.25 60)))
        (nl-canvas-set-shadow-offset-y
         c (nl-canvas-native-test--pick next '(0 2 -3.75 5.1 0.5 -40))))
      (when (= (funcall next 4) 0)
        (nl-canvas-set-filter
         c (nl-canvas-native-test--pick
            next '("blur(0.5px)" "blur(1.9px)" "blur(3px)" "blur(9px)"))))
      (pcase (funcall next 4)
        (0 (nl-canvas-draw-image c picture (- (funcall next 60) 8)
                                 (- (funcall next 40) 6)))
        (1 (nl-canvas-begin-path c)
           (nl-canvas-arc c (- (funcall next 90) 20) (- (funcall next 60) 15)
                          (1+ (funcall next 14)) 0 7)
           (nl-canvas-fill c))
        (_ (nl-canvas-fill-rect c (- (funcall next 90) 20.5)
                                (- (funcall next 60) 15)
                                (funcall next 30) (funcall next 20))))
      (nl-canvas-restore c))
    (nl-canvas--release-like picture)))

(defun nl-canvas-native-test--effects-same (seed)
  "Non-nil when scene SEED is the same on both, without downloads."
  (let* ((background (if (= (% seed 3) 0) nil "#fff"))
         (a (nl-canvas-create 53 37 background))
         (b (nl-canvas-native-create 53 37 background))
         (before nil))
    (nl-canvas-native-test--effects a (nl-canvas-native-test--random seed))
    (setq before nl-canvas-native-downloads)
    (nl-canvas-native-test--effects b (nl-canvas-native-test--random seed))
    (prog1 (and (or (not (nl-canvas-native-p b))
                    (= before nl-canvas-native-downloads))
                (equal (nl-canvas-native-test--pixels a)
                       (nl-canvas-native-test--pixels b)))
      (nl-canvas-native-release b))))

(defun nl-canvas-native-test--wrong (kind count &optional from)
  "The seeds below COUNT, from FROM, for which KIND differs from Lisp."
  (cl-loop
   for i below (- count (or from 0))
   for seed = (+ i (or from 0))
   unless (pcase kind
            ('scenes (nl-canvas-native-test--effects-same seed))
            ('composite (equal (nl-canvas-native-test--composite seed nil)
                               (nl-canvas-native-test--composite seed t)))
            ('planes (equal (nl-canvas-native-test--planes seed nil)
                            (nl-canvas-native-test--planes seed t))))
   collect seed))

(ert-deftest nl-canvas-native-composite-modes ()
  (should-not (nl-canvas-native-test--wrong 'composite
                                            nl-canvas-native-test--seeds)))

(ert-deftest nl-canvas-native-blur-and-shadow-layers ()
  (should-not (nl-canvas-native-test--wrong 'planes
                                            nl-canvas-native-test--seeds)))

(ert-deftest nl-canvas-native-effect-scenes ()
  (should-not (nl-canvas-native-test--wrong 'scenes
                                            nl-canvas-native-test--seeds)))

(ert-deftest nl-canvas-native-effects-constant-is-seen ()
  (skip-unless (nl-canvas-native-available-p))
  (unwind-protect
      (progn
        (setq nl-canvas-native--code nil)
        (let ((nl-canvas-native--rounding 0))
          (should (nl-canvas-native-test--wrong 'composite 4))
          (should (nl-canvas-native-test--wrong 'planes 8))))
    (setq nl-canvas-native--code nil))
  (should-not (nl-canvas-native-test--wrong 'planes 8)))

(defun nl-canvas-native-test--resident ()
  "The resident pages of this process, or 0."
  (condition-case nil
      (with-temp-buffer
        (insert-file-contents "/proc/self/statm")
        (string-to-number (nth 1 (split-string (buffer-string)))))
    (error 0)))

(ert-deftest nl-canvas-native-many-shadows ()
  (skip-unless (nl-canvas-native-available-p))
  (let* ((c (nl-canvas-native-create 120 90 "#fff"))
         (draw (lambda (n)
                 (dotimes (i n)
                   (nl-canvas-fill-rect c (% i 80) (% i 50)
                                        (+ 10 (% i 3)) 12)))))
    (nl-canvas-set-shadow-color c "rgba(0,0,0,0.5)")
    (nl-canvas-set-shadow-blur c 6)
    (funcall draw 10)
    (let ((entries (length nl-canvas-native--registry))
          (pages (nl-canvas-native-test--resident))
          (downloads nl-canvas-native-downloads))
      (funcall draw 300)
      (should (<= (length nl-canvas-native--registry) entries))
      (should (= downloads nl-canvas-native-downloads))
      (garbage-collect)
      (when (> pages 0)
        (let ((after (nl-canvas-native-test--resident)))
          (message "resident pages before and after: %d %d" pages after)
          ;; The Lisp heap and the kept mappings may grow, not the mappings
          ;; of all the shadows.
          (should (< (- after pages) 16384)))))
    (nl-canvas-native-release c)))

(ert-deftest nl-canvas-native-released-mappings ()
  "A reused mapping starts transparent, and few bytes of them are kept."
  (skip-unless (nl-canvas-native-available-p))
  (let ((c (nl-canvas-native-create 33 21 "#fff")))
    (nl-canvas-native-release c)
    (should-error (nl-canvas-native-test--pixels c))
    (let ((new (nl-canvas-native-create 30 20))
          (want (nl-canvas-create 30 20)))
      (dolist (x (list new want))
        (nl-canvas-set-fill-style x "rgba(1,2,3,0.5)")
        (nl-canvas-fill-rect x 2 2 5 5))
      (should (equal (nl-canvas-native-test--pixels new)
                     (nl-canvas-native-test--pixels want)))
      (nl-canvas-native-release new)))
  (dotimes (_ 12)
    (nl-canvas-native-release (nl-canvas-native-create 1024 1024)))
  (let ((held (mapcar (lambda (_) (nl-canvas-native-create 1024 1024))
                      '(1 2 3 4 5 6 7 8 9 10 11 12))))
    (mapc #'nl-canvas-native-release held))
  (should (<= (cl-loop for e in nl-canvas-native--free sum (cdr e))
              nl-canvas-native--free-limit)))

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
      (let ((c (nl-canvas-create 40 30))
            (nl-canvas-native-data-reads nil)) ; reads which copy back
        (when (nl-canvas-native-available-p)
          (should (nl-canvas-native-attach c t limit))
          (should (nl-canvas-native-p c)))
        (should (equal want (nl-canvas-native-test--mixed c)))
        (when (nl-canvas-native-available-p)
          (should (eq (nl-canvas-native-p c) (null limit))))
        (nl-canvas-native-release c)))))

(defun nl-canvas-native-test--clipped (c)
  "Draw on C through more clips of any shape than are remembered, twice."
  (dotimes (k 24)
    (nl-canvas-save c)
    (nl-canvas-begin-path c)
    (if (= (% k 2) 0)
        (nl-canvas-rect c (+ 2.3 (% k 12)) 3.6 30.5 20.2)
      (nl-canvas-arc c (+ 20 (% k 12)) 15 12.5 0 7))
    (nl-canvas-clip c)
    (nl-canvas-set-fill-style c (if (= (% k 3) 0) "#c04" "rgba(0,90,200,0.4)"))
    (nl-canvas-fill-rect c 0.5 (- k 3.5) 60 9)
    (nl-canvas-restore c)))

(ert-deftest nl-canvas-native-clip-masks ()
  "Drawing through clip masks is the same and stays in machine code."
  (let ((want (nl-canvas-create 60 40)) (c (nl-canvas-native-create 60 40))
        (downloads nl-canvas-native-downloads))
    (nl-canvas-native-test--clipped want)
    (nl-canvas-native-test--clipped c)
    (should (= downloads nl-canvas-native-downloads))
    (should (<= (length nl-canvas-native--masks) nl-canvas-native--masks-kept))
    (should (equal (nl-canvas-native-test--pixels c)
                   (nl-canvas-native-test--pixels want)))
    (nl-canvas-native-release c)))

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

;;;; Gradients

(defun nl-canvas-native-test--gradient (c next)
  "Return a gradient for the canvas C chosen by NEXT."
  (let* ((number (lambda ()
                   (let ((v (- (funcall next 130) 20)))
                     (pcase (funcall next 4)
                       (0 v) (1 (+ v 0.5)) (2 (+ v (/ (funcall next 97) 97.0)))
                       (_ (* v 0.001))))))
         (g
          (pcase (funcall next 8)
            ;; Exact ties on whole pixels.
            (0 (nl-canvas-create-linear-gradient 0 0 (+ 1023 (funcall next 2)) 0))
            (1 (nl-canvas-create-linear-gradient 0.5 0 1023.5 0))
            ;; Steep, tiny and degenerate.
            (2 (let ((x (funcall number)))
                 (nl-canvas-create-linear-gradient
                  x 3 (+ x (nth (funcall next 5) '(0 1e-7 1e-5 0.01 1.5))) 3)))
            ((or 3 4) (nl-canvas-create-linear-gradient
                       (funcall number) (funcall number)
                       (funcall number) (funcall number)))
            (5 (let ((x (funcall number)) (y (funcall number)))
                 (nl-canvas-create-radial-gradient
                  x y (funcall next 20) x y (funcall next 60))))
            ;; Two circles; the focus may be outside and qa zero.
            (6 (let ((x (funcall number)) (y (funcall number))
                     (r (funcall next 30)) (d (funcall next 40)))
                 (nl-canvas-create-radial-gradient
                  x y r (+ x d) y (+ r d))))
            (_ (nl-canvas-create-radial-gradient
                (funcall number) (funcall number) (funcall next 30)
                (funcall number) (funcall number) (funcall next 50))))))
    (ignore c)
    (dotimes (_ (funcall next 6))
      (nl-canvas-add-color-stop
       g (nth (funcall next 7) '(0 0.25 0.5 0.5 0.75 0.999 1))
       (nth (funcall next 6) '("#3060c0" "rgba(200,30,40,0.5)" "#0a0"
                               "rgba(9,9,9,0.01)" "rgba(250,250,0,0)" "#fff"))))
    g))

(defun nl-canvas-native-test--transform (c next)
  (pcase (funcall next 5)
    (0 (nl-canvas-rotate c (/ (funcall next 60) 10.0)))
    (1 (nl-canvas-transform c 1.2 0.3 -0.4 0.9 5 -3))
    (2 (nl-canvas-translate c (/ (funcall next 40) 7.0) (funcall next 9))
       (nl-canvas-scale c (nth (funcall next 3) '(0.1 1.7 -2))
                        (nth (funcall next 3) '(1 0.3 5))))))

(defun nl-canvas-native-test--clip (c next)
  (when (= (funcall next 4) 0)
    (nl-canvas-begin-path c)
    (nl-canvas-arc c 40 30 (+ 5 (funcall next 40)) 0 7)
    (nl-canvas-clip c)))

(defun nl-canvas-native-test--gradient-scene (c next)
  (dotimes (_ 5)
    (nl-canvas-save c)
    (nl-canvas-set-global-alpha c (nth (funcall next 3) '(1.0 0.5 0.03)))
    (nl-canvas-native-test--clip c next)
    (nl-canvas-native-test--transform c next)
    (let ((g (nl-canvas-native-test--gradient c next)))
      (nl-canvas-set-fill-style c g)
      (nl-canvas-set-stroke-style c g))
    (pcase (funcall next 5)
      (0 (nl-canvas-fill-rect c -20 -10 (+ 1 (funcall next 150))
                              (+ 1 (funcall next 100))))
      (1 (nl-canvas-begin-path c)
         (nl-canvas-arc c (funcall next 97) (funcall next 61)
                        (1+ (funcall next 60)) 0 7)
         (nl-canvas-fill c))
      (2 (nl-canvas-set-line-width c (1+ (funcall next 20)))
         (nl-canvas-begin-path c)
         (nl-canvas-move-to c (- (funcall next 120) 20) (funcall next 60))
         (nl-canvas-line-to c (funcall next 120) (- (funcall next 90) 15))
         (nl-canvas-stroke c))
      (3 (nl-canvas-begin-path c)
         (nl-canvas-move-to c (- (funcall next 200) 100) -5)
         (dotimes (_ 4)
           (nl-canvas-line-to c (- (funcall next 200) 50) (- (funcall next 120) 30)))
         (nl-canvas-fill c nil 'evenodd))
      (_ (nl-canvas-fill-rect c 0 0 97 61)))
    (nl-canvas-restore c)))

;;;; Pictures

(defun nl-canvas-native-test--source (next native)
  "Return a picture chosen by NEXT, drawn by machine code when NATIVE."
  (let* ((w (nth (funcall next 7) '(1 2 7 16 33 64 130)))
         (h (nth (funcall next 7) '(1 3 8 15 32 61 129)))
         (p (if native (nl-canvas-native-create w h) (nl-canvas-create w h))))
    (nl-canvas-native-test--paint-source p next)
    p))

(defun nl-canvas-native-test--paint-source (p next)
  (let ((w (nl-canvas-width p)) (h (nl-canvas-height p)))
    (dotimes (_ 12)
      (nl-canvas-set-fill-style
       p (format "rgba(%d,%d,%d,%s)" (funcall next 256) (funcall next 256)
                 (funcall next 256)
                 (nth (funcall next 5) '("1" "1" "0.5" "0.01" "0"))))
      (nl-canvas-fill-rect p (- (funcall next (1+ w)) 1) (- (funcall next (1+ h)) 1)
                           (1+ (funcall next (1+ w))) (1+ (funcall next (1+ h)))))))

(defun nl-canvas-native-test--picture-scene (c next sources)
  "Draw pictures of SOURCES on C as chosen by NEXT."
  (dotimes (_ 6)
    (nl-canvas-save c)
    (nl-canvas-set-global-alpha c (nth (funcall next 3) '(1.0 0.5 0.03)))
    (nl-canvas-native-test--clip c next)
    (when (= (funcall next 3) 0) (nl-canvas-native-test--transform c next))
    (when (= (funcall next 4) 0) (nl-canvas-set-image-smoothing c nil))
    (when (= (funcall next 8) 0) (nl-canvas-set-image-smoothing-quality c 'high))
    (let* ((s (nth (funcall next (length sources)) sources))
           (w (nl-canvas-width s))
           (h (nl-canvas-height s))
           (x (/ (- (funcall next 400) 100) 4.0))
           (y (/ (- (funcall next 240) 60) 4.0)))
      (pcase (funcall next 5)
        (0 (nl-canvas-draw-image c s x y))
        (1 (nl-canvas-draw-image c s (funcall next 60) (funcall next 40)))
        ;; Small, several halvings.
        (2 (nl-canvas-draw-image c s x y (/ (1+ (funcall next 60)) 5.0)
                                 (/ (1+ (funcall next 60)) 5.0)))
        (3 (nl-canvas-draw-image c s x y (1+ (funcall next 150))
                                 (1+ (funcall next 100))))
        (_ (nl-canvas-draw-image
            c s (/ (funcall next (* 4 w)) 4.0) (/ (funcall next (* 4 h)) 4.0)
            (/ (1+ (funcall next (* 4 w))) 4.0) (/ (1+ (funcall next (* 4 h))) 4.0)
            x y (- (funcall next 120) 20) (1+ (funcall next 80))))))
    (nl-canvas-restore c)))

(defun nl-canvas-native-test--differing-shades (count draw)
  "The seeds below COUNT for which (DRAW CANVAS NEXT) differs."
  (cl-loop for seed below count
           unless (nl-canvas-native-test--same
                   97 61 (nth (% seed 3) '(nil "#fff" "rgba(10,20,30,0.4)"))
                   (lambda (c)
                     (funcall draw c (nl-canvas-native-test--random seed))))
           collect seed))

(defun nl-canvas-native-test--pictures (c next)
  (let ((sources (cl-loop for i below 3
                          collect (nl-canvas-native-test--source
                                   next (= (% i 2) 0)))))
    (nl-canvas-native-test--picture-scene c next sources)
    ;; A source which changed between two draws.
    (dolist (s sources)
      (nl-canvas-native-test--paint-source s next))
    (nl-canvas-native-test--picture-scene c next sources)))

(ert-deftest nl-canvas-native-gradients ()
  (let ((before nl-canvas-native-calls))
    (should-not (nl-canvas-native-test--differing-shades
                 nl-canvas-native-test--seeds
                 #'nl-canvas-native-test--gradient-scene))
    (when (nl-canvas-native-available-p)
      (should (> nl-canvas-native-calls before)))))

(ert-deftest nl-canvas-native-scaled-pictures ()
  (should-not (nl-canvas-native-test--differing-shades
               nl-canvas-native-test--seeds
               #'nl-canvas-native-test--pictures)))

(ert-deftest nl-canvas-native-shading-stays-in-machine-code ()
  (skip-unless (nl-canvas-native-available-p))
  (let* ((c (nl-canvas-native-create 97 61 "#fff"))
         (s (nl-canvas-native-create 40 40 "#a05010"))
         (o (nl-canvas-create 40 40 "#105010"))
         (downloads nl-canvas-native-downloads)
         (g (nl-canvas-create-linear-gradient 0 0 97 61))
         (r (nl-canvas-create-radial-gradient 30 30 2 40 30 50))
         (calls nl-canvas-native-calls))
    (dolist (gradient (list g r))
      (nl-canvas-add-color-stop gradient 0 "#000")
      (nl-canvas-add-color-stop gradient 1 "rgba(1,200,3,0.5)")
      (nl-canvas-set-fill-style c gradient)
      (nl-canvas-fill-rect c 3 3 80 50))
    (dolist (p (list s o))
      (nl-canvas-rotate c 0.2)
      (nl-canvas-draw-image c p 3.5 4 70 50)
      (nl-canvas-draw-image c p 3 4 9 7)
      (nl-canvas-set-image-smoothing c nil)
      (nl-canvas-draw-image c p 3 4 60 50)
      (nl-canvas-set-image-smoothing c t))
    (should (= downloads nl-canvas-native-downloads))
    (should (>= (- nl-canvas-native-calls calls) 8))
    (nl-canvas-native-release c)
    (nl-canvas-native-release s)))

(ert-deftest nl-canvas-native-source-copies-are-bounded ()
  (skip-unless (nl-canvas-native-available-p))
  (let ((c (nl-canvas-native-create 30 30))
        (sources (cl-loop for i below 40 collect (nl-canvas-create 9 9 "#123456"))))
    (dolist (s sources)
      (nl-canvas-draw-image c s 1 2 20 20))
    (should (<= (length nl-canvas-native--sources)
                nl-canvas-native--sources-kept))
    (nl-canvas-native-release c)))

(ert-deftest nl-canvas-native-broken-shading-constant-is-seen ()
  (skip-unless (nl-canvas-native-available-p))
  (unwind-protect
      (progn
        (setq nl-canvas-native--code nil)
        (let ((nl-canvas-native--rounding 0))
          (should (nl-canvas-native-test--differing-shades
                   10 #'nl-canvas-native-test--gradient-scene))
          (should (nl-canvas-native-test--differing-shades
                   10 #'nl-canvas-native-test--pictures))))
    (setq nl-canvas-native--code nil)))

;;;; Edge lists and strokes

(defun nl-canvas-native-test--word (addr offset)
  "The signed integer of 8 bytes at OFFSET of ADDR."
  (let ((low (ptr-read-u32 addr offset))
        (high (ptr-read-u32 addr (+ offset 4))))
    (+ (* (if (>= high #x80000000) (- high #x100000000) high) #x100000000)
       low)))

(defun nl-canvas-native-test--coordinate (next)
  (let ((whole (- (funcall next 140) 30)))
    (float
     (pcase (funcall next 12)
       (0 whole)
       (1 (/ (float (- (funcall next 900) 300)) 6))       ; a sample
       (2 (/ (+ (- (funcall next 900) 300) 0.5) 6.0))     ; half way
       (3 (+ whole 0.5))
       (4 (+ whole (* 1e-9 (- (funcall next 5) 2))))
       (5 (* whole (if (= (funcall next 4) 0) 1e7 1000.0)))
       (6 (/ (float (funcall next 9)) 65536 2))
       (_ (+ whole (/ (funcall next 1000) 997.0)))))))

(defun nl-canvas-native-test--polygons (next)
  (let (polygons)
    (dotimes (_ (funcall next 5))
      (let* ((n (funcall next 7))
             (v (make-vector (* 2 n) 0.0))
             (level (nl-canvas-native-test--coordinate next)))
        (dotimes (i (* 2 n))
          (aset v i (if (and (= (% i 2) 1) (= (funcall next 5) 0))
                        level              ; horizontal edges
                      (nl-canvas-native-test--coordinate next))))
        (push v polygons)))
    polygons))

(defun nl-canvas-native-test--lisp-edges (polygons top bottom)
  "What `nl-canvas-native--edges' must give: rows of records, or `large'."
  (let ((ylo 1e30) (yhi -1e30) (large nil))
    (dolist (p polygons)
      (dotimes (i (length p))
        (when (> (abs (aref p i)) 1e9) (setq large t))
        (when (= (% i 2) 1)
          (setq ylo (min ylo (aref p i)) yhi (max yhi (aref p i))))))
    (if large
        'large
      (when (< ylo yhi)
        (setq top (max top (floor ylo))
              bottom (min bottom (ceiling yhi))))
      (if (not (and (< ylo yhi) (< top bottom)))
          nil
        (let ((buckets (make-vector (- bottom top) nil)))
          (dolist (p polygons)
            (nl-canvas--add-edges buckets p top bottom))
          (dotimes (r (length buckets))
            (dolist (e (aref buckets r))
              (unless (and (< (abs (aref e 2)) (ash 1 50))
                           (< (abs (aref e 3)) (ash 1 40)))
                (setq large t))))
          (cond (large 'large)
                ((cl-every #'null (append buckets nil)) nil)
                (t (list top (append buckets nil)))))))))

(defun nl-canvas-native-test--kernel-edges (polygons top bottom)
  (nl-canvas-native--outline-reset)
  (nl-canvas-native--outline-add polygons)
  (let ((sorted (nl-canvas-native--edges top bottom)))
    (cond
     ((not sorted) 'large)
     ((= (nth 2 sorted) 0) nil)
     (t (let ((counts (nth 3 sorted))
              (at (nth 4 sorted))
              (rows nil))
          (dotimes (r (- (nth 1 sorted) (nth 0 sorted)))
            (let (bucket)
              (dotimes (_ (ptr-read-u32 counts (* 8 r)))
                (push (vconcat (cl-loop for i below 5
                                        collect (nl-canvas-native-test--word
                                                 at (* 8 i))))
                      bucket)
                (setq at (+ at 40)))
              (push (nreverse bucket) rows)))
          (list (nth 0 sorted) (nreverse rows)))))))

(ert-deftest nl-canvas-native-edges-are-those-of-lisp ()
  (skip-unless (nl-canvas-native-available-p))
  (should-not
   (cl-loop
    for seed below (* 8 nl-canvas-native-test--seeds)
    unless (let* ((next (nl-canvas-native-test--random seed))
                  (polygons (nl-canvas-native-test--polygons next))
                  (top (funcall next 20))
                  (bottom (+ top (funcall next 80))))
             (or (= top bottom)
                 (equal (nl-canvas-native-test--lisp-edges polygons top bottom)
                        (nl-canvas-native-test--kernel-edges
                         polygons top bottom))))
    collect seed)))

(defun nl-canvas-native-test--outlines ()
  "The polygons which are in memory."
  (let ((addr (car nl-canvas-native--outline))
        (k 0)
        (polygons nil))
    (dotimes (_ nl-canvas-native--outline-polys)
      (let ((v (make-vector (* 2 (ptr-read-u32 addr (* 8 k))) 0.0)))
        (setq k (1+ k))
        (dotimes (i (length v))
          (aset v i (nl-ndarray-packed--peek addr k))
          (setq k (1+ k)))
        (push v polygons)))
    polygons))

(defun nl-canvas-native-test--path (c next)
  "Set line properties, a transform and a path on C, chosen by NEXT."
  (nl-canvas-set-line-width c (nth (funcall next 7) '(0.1 0.7 1 2 5 13 60)))
  (nl-canvas-set-line-cap c (nth (funcall next 3) '("butt" "square" "round")))
  (nl-canvas-set-line-join c (nth (funcall next 3) '("miter" "bevel" "round")))
  (nl-canvas-set-miter-limit c (nth (funcall next 4) '(0.5 1.5 10 40)))
  (nl-canvas-set-line-dash
   c (if (= (funcall next 4) 0) (vector (1+ (funcall next 9)) (1+ (funcall next 5)))
       (vector)))
  (nl-canvas-set-line-dash-offset c (- (funcall next 20) 5))
  (pcase (funcall next 5)
    (0 (nl-canvas-rotate c (/ (funcall next 60) 10.0)))
    (1 (nl-canvas-transform c 1.2 0.3 -0.4 0.9 5 -3))
    (2 (nl-canvas-scale c (nth (funcall next 3) '(0.1 1.7 -2))
                        (nth (funcall next 3) '(1 0.3 -5)))))
  (nl-canvas-begin-path c)
  (dotimes (_ (1+ (funcall next 3)))
    (let ((x (- (funcall next 90) 5)) (y (- (funcall next 60) 5)))
      (nl-canvas-move-to c x y)
      (dotimes (_ (funcall next 7))
        (pcase (funcall next 8)
          (0 nil)                        ; the same point again
          (1 (setq x (+ x (* 3e-8 (- (funcall next 9) 4)))))
          (2 (setq x (+ x 10)))
          (3 (setq x (- x 10)))          ; back on itself
          (4 (setq x (+ x 20) y (+ y (/ (funcall next 9) 100.0))))
          (_ (setq x (- (funcall next 90) 5)
                   y (+ (- (funcall next 60) 5) (/ (funcall next 64) 64.0)))))
        (nl-canvas-line-to c x y))
      (pcase (funcall next 4)
        (0 (nl-canvas-close-path c))
        (1 (nl-canvas-arc c x y (1+ (funcall next 20)) 0
                          (/ (funcall next 70) 10.0)))))))

(defun nl-canvas-native-test--set (polygons)
  (sort (mapcar (lambda (p) (prin1-to-string (append p nil))) polygons)
        #'string<))

(ert-deftest nl-canvas-native-stroke-pieces-are-those-of-lisp ()
  (skip-unless (nl-canvas-native-available-p))
  (should-not
   (cl-loop
    for seed below (* 4 nl-canvas-native-test--seeds)
    unless (let ((c (nl-canvas-create 90 60)))
             (nl-canvas-native-test--path c (nl-canvas-native-test--random seed))
             (let* ((st (nl-canvas--st c))
                    (m (nl-canvas--state-matrix st))
                    (inv (nl-canvas--invert m))
                    (lisp (nl-canvas--stroke-polygons
                           c (nl-canvas--canvas-path c))))
               (or (not inv)
                   (progn
                     (nl-canvas-native--outlines
                      (nl-canvas--canvas-path c) st m inv)
                     (equal (nl-canvas-native-test--set lisp)
                            (nl-canvas-native-test--set
                             (nl-canvas-native-test--outlines)))))))
    collect seed)))

(defun nl-canvas-native-test--stroke-scene (c next)
  (dotimes (_ 4)
    (nl-canvas-save c)
    (nl-canvas-native-test--clip c next)
    (nl-canvas-set-global-alpha c (nth (funcall next 3) '(1.0 0.5 0.03)))
    (if (= (funcall next 3) 0)
        (let ((g (if (= (funcall next 2) 0)
                     (nl-canvas-create-linear-gradient 0 0 90 40)
                   (nl-canvas-create-radial-gradient 40 30 2 45 30 60))))
          (nl-canvas-add-color-stop g 0 "#f00")
          (nl-canvas-add-color-stop g 1 "rgba(0,0,255,0.3)")
          (nl-canvas-set-stroke-style c g))
      (nl-canvas-set-stroke-style
       c (nth (funcall next 3) '("#3060c0" "rgba(200,30,40,0.5)" "#0a0"))))
    (when (= (funcall next 6) 0)
      (nl-canvas-set-global-composite-operation
       c (nth (funcall next 3) '("destination-out" "lighter" "source-atop"))))
    (when (= (funcall next 6) 0)
      (nl-canvas-set-shadow-color c "rgba(0,0,0,0.5)")
      (nl-canvas-set-shadow-blur c (funcall next 5))
      (nl-canvas-set-shadow-offset-x c 3))
    (nl-canvas-native-test--path c next)
    (nl-canvas-stroke c)
    (nl-canvas-restore c)))

(ert-deftest nl-canvas-native-stroke-scenes ()
  (let ((downloads nl-canvas-native-downloads))
    (should-not (nl-canvas-native-test--differing-shades
                 nl-canvas-native-test--seeds
                 #'nl-canvas-native-test--stroke-scene))
    ;; One download for the comparison of each picture.
    (should (<= (- nl-canvas-native-downloads downloads)
                nl-canvas-native-test--seeds))))

(ert-deftest nl-canvas-native-many-strokes ()
  (skip-unless (nl-canvas-native-available-p))
  (let* ((c (nl-canvas-native-create 120 90 "#fff"))
         (draw (lambda (n)
                 (dotimes (i n)
                   (nl-canvas-set-line-join c (if (= (% i 7) 0) "round" "miter"))
                   (nl-canvas-begin-path c)
                   (nl-canvas-move-to c 5 5)
                   (nl-canvas-line-to c (+ 30 (% i 50)) 60)
                   (nl-canvas-line-to c 100 (% i 80))
                   (nl-canvas-stroke c)))))
    (funcall draw 100)
    (garbage-collect)
    (let ((pages (nl-canvas-native-test--resident))
          (mapped (list nl-canvas-native--outline nl-canvas-native--work
                        nl-canvas-native--scratch)))
      (funcall draw 2000)
      (garbage-collect)
      (should (equal mapped (list nl-canvas-native--outline
                                  nl-canvas-native--work
                                  nl-canvas-native--scratch)))
      (should (< (- (nl-canvas-native-test--resident) pages) 4096)))
    (nl-canvas-native-release c)))

(ert-deftest nl-canvas-native-broken-line-constant-is-seen ()
  (skip-unless (nl-canvas-native-available-p))
  (unwind-protect
      (progn
        (setq nl-canvas-native--line-params nil)
        (let ((nl-canvas-native--line-half 0.25))
          (should (nl-canvas-native-test--differing-shades
                   10 #'nl-canvas-native-test--stroke-scene))))
    (setq nl-canvas-native--line-params nil))
  (should-not (nl-canvas-native-test--differing-shades
               10 #'nl-canvas-native-test--stroke-scene)))

;;; nl-canvas-native-test.el ends here
