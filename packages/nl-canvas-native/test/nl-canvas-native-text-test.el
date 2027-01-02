;;; nl-canvas-native-text-test.el --- Text by machine code against Lisp  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'nl-canvas)
(require 'nl-canvas-native)

(defvar nl-canvas-native-text-test-cases 40
  "Random cases of each comparison; raise it for a longer run.")

(defvar nl-canvas-native-text-test--seed 1)

(defun nl-canvas-native-text-test--random (n)
  (setq nl-canvas-native-text-test--seed
        (logand (+ (* nl-canvas-native-text-test--seed 1103515245) 12345)
                #x3fffffff))
  (mod (/ nl-canvas-native-text-test--seed 64) n))

(defun nl-canvas-native-text-test--range (low high)
  (+ low (* (- high low) (/ (nl-canvas-native-text-test--random 100000) 100000.0))))

(defun nl-canvas-native-text-test--pick (list)
  (nth (nl-canvas-native-text-test--random (length list)) list))

(defvar nl-canvas-native-text-test--fonts 'unknown)

(defun nl-canvas-native-text-test--fonts ()
  "Lists of font files to draw with, or nil."
  (when (eq nl-canvas-native-text-test--fonts 'unknown)
    (let ((latin (nl-canvas-find-font 'latin))
          (japanese (nl-canvas-find-font 'japanese))
          (cff "/usr/share/fonts/opentype/unifont/unifont_sample.otf"))
      (setq nl-canvas-native-text-test--fonts
            (delq nil
                  (list (and latin (delq nil (list latin japanese)))
                        (and japanese (list japanese))
                        (and (file-readable-p cff) (list cff)))))))
  nl-canvas-native-text-test--fonts)

(defun nl-canvas-native-text-test--ready-p ()
  (and (nl-canvas-native-available-p)
       (nl-canvas-native-text-test--fonts)
       (condition-case nil (nl-canvas-native--kernel 'glyphs) (error nil))))

(defun nl-canvas-native-text-test--text ()
  (let ((chars "AVTWayo.,()&@gjQ 0123456789 fijtL-_=/\\\"'%#あい漢字!?\t")
        (out nil))
    (dotimes (_ (nl-canvas-native-text-test--random 14))
      (push (aref chars (nl-canvas-native-text-test--random (length chars))) out))
    (apply #'string out)))

(defun nl-canvas-native-text-test--case ()
  "A random text with the settings to draw it: a plist."
  (let* ((plain (= 0 (nl-canvas-native-text-test--random 3)))
         (matrix
          (if plain
              (list 1.0 0.0 0.0 1.0 0.0 0.0)
            (let* ((angle (nl-canvas-native-text-test--range -3.2 3.2))
                   (sx (nl-canvas-native-text-test--pick '(1.0 0.5 2.25 -1.0 0.013)))
                   (sy (nl-canvas-native-text-test--pick '(1.0 1.7 -0.75 0.9)))
                   (skew (nl-canvas-native-text-test--range -0.5 0.5)))
              (list (* sx (cos angle)) (* sx (sin angle))
                    (* sy (- skew (sin angle))) (* sy (cos angle))
                    (nl-canvas-native-text-test--range -20 20)
                    (nl-canvas-native-text-test--range -20 20))))))
    (list :text (nl-canvas-native-text-test--text)
          :fonts (nl-canvas-native-text-test--pick (nl-canvas-native-text-test--fonts))
          :size (nl-canvas-native-text-test--pick
                 (list 10 16 31.5 73 (nl-canvas-native-text-test--range 1 120)))
          :matrix matrix
          :x (nl-canvas-native-text-test--range -10 120)
          :y (nl-canvas-native-text-test--range 0 110)
          :max (nl-canvas-native-text-test--pick '(nil nil 60 7.5 0 -3))
          :align (nl-canvas-native-text-test--pick '(start end left right center))
          :baseline (nl-canvas-native-text-test--pick
                     '(alphabetic top hanging middle ideographic bottom))
          :kerning (nl-canvas-native-text-test--pick '("normal" "none"))
          :letter (nl-canvas-native-text-test--pick '(0 0 2 -1.25))
          :word (nl-canvas-native-text-test--pick '(0 0 5))
          :alpha (nl-canvas-native-text-test--pick '(1.0 1.0 0.5 0.0))
          :style (nl-canvas-native-text-test--pick
                  '(solid solid glass linear radial conic empty))
          :clip (= 0 (nl-canvas-native-text-test--random 5)))))

(defun nl-canvas-native-text-test--setup (canvas case)
  "Give CANVAS the settings of CASE."
  (when (plist-get case :clip)
    (nl-canvas-reset-transform canvas)
    (nl-canvas-begin-path canvas)
    (nl-canvas-rect canvas 7.5 9.25 70 60)
    (nl-canvas-clip canvas))
  (apply #'nl-canvas-set-transform canvas (plist-get case :matrix))
  (nl-canvas-set-font canvas (plist-get case :size) (plist-get case :fonts))
  (nl-canvas-set-text-align canvas (plist-get case :align))
  (nl-canvas-set-text-baseline canvas (plist-get case :baseline))
  (nl-canvas-set-font-kerning canvas (plist-get case :kerning))
  (nl-canvas-set-letter-spacing canvas (plist-get case :letter))
  (nl-canvas-set-word-spacing canvas (plist-get case :word))
  (nl-canvas-set-global-alpha canvas (plist-get case :alpha))
  (nl-canvas-set-fill-style
   canvas
   (pcase (plist-get case :style)
     ('solid "#203050")
     ('glass "rgba(200,40,90,0.4)")
     ('empty (nl-canvas-create-linear-gradient 0 0 10 10))
     (kind (let ((g (pcase kind
                      ('linear (nl-canvas-create-linear-gradient 0 0 90 40))
                      ('radial (nl-canvas-create-radial-gradient
                                30 30 2 50 40 80))
                      (_ (nl-canvas-create-conic-gradient 0.3 50 40)))))
             (nl-canvas-add-color-stop g 0 "red")
             (nl-canvas-add-color-stop g 1 "rgba(0,0,255,0.5)")
             g)))))

(defun nl-canvas-native-text-test--draw (case way)
  "The pixels of CASE drawn by WAY: `kernel', `polygons' or `lisp'."
  (let ((canvas (if (eq way 'lisp)
                    (nl-canvas-create 110 100 "#f0f0e8")
                  (nl-canvas-native-create 110 100 "#f0f0e8"))))
    (when (eq way 'polygons)
      (setf (nl-canvas--backend-text (nl-canvas--canvas-backend canvas)) nil))
    (nl-canvas-native-text-test--setup canvas case)
    (nl-canvas-fill-text canvas (plist-get case :text) (plist-get case :x)
                         (plist-get case :y) (plist-get case :max))
    (prog1 (copy-sequence (nl-canvas--peek canvas))
      (unless (eq way 'lisp) (nl-canvas-native-release canvas)))))

(defun nl-canvas-native-text-test--words ()
  "The outlines in memory, as a list of 64-bit words."
  (let ((out nil))
    (dotimes (i nl-canvas-native--outline-used)
      (push (ptr-read-u64 (car nl-canvas-native--outline) (* 8 i)) out))
    (list nl-canvas-native--outline-polys nl-canvas-native--outline-points
          (nreverse out))))

(defun nl-canvas-native-text-test--outlines (case)
  "Return (KERNEL . LISP), the outlines of CASE both ways, or nil."
  (let ((canvas (nl-canvas-create 110 100)))
    (nl-canvas-native-text-test--setup canvas case)
    (let* ((text (plist-get case :text))
           (run (nl-canvas--text-run canvas text))
           (st (nl-canvas--st canvas))
           (width (aref run 0))
           (max (plist-get case :max))
           (squeeze (if (and max (< max width) (> width 0))
                        (/ (max 0 max) width)
                      1.0)))
      (when (and (> squeeze 0) (aref run 1))
        (let* ((dx (* squeeze (pcase (nl-canvas--state-text-align st)
                                ('center (- (/ width 2.0)))
                                ((or 'right 'end) (- width))
                                (_ 0.0))))
               (m (nl-canvas--multiply
                   (nl-canvas--state-matrix st) squeeze 0.0 0.0 1.0
                   (+ (plist-get case :x) dx)
                   (+ (plist-get case :y) (nl-canvas--baseline-shift canvas))))
               (kernel (and (nl-canvas-native-text--outlines run m)
                            (nl-canvas-native-text-test--words))))
          (nl-canvas-native--outline-reset)
          (nl-canvas-native--outline-add
           (nl-canvas--text-polygons canvas text (plist-get case :x)
                                     (plist-get case :y) max))
          (cons kernel (nl-canvas-native-text-test--words)))))))

(ert-deftest nl-canvas-native-text-outlines ()
  (skip-unless (nl-canvas-native-text-test--ready-p))
  (setq nl-canvas-native-text-test--seed 11)
  (let ((compared 0))
    (dotimes (i nl-canvas-native-text-test-cases)
      (let* ((case (nl-canvas-native-text-test--case))
             (both (nl-canvas-native-text-test--outlines case)))
        (when both
          (setq compared (1+ compared))
          (unless (equal (car both) (cdr both))
            (ert-fail (list 'case i case))))))
    (should (> compared (/ nl-canvas-native-text-test-cases 2)))))

(ert-deftest nl-canvas-native-text-pixels ()
  (skip-unless (nl-canvas-native-text-test--ready-p))
  (setq nl-canvas-native-text-test--seed 23)
  (dotimes (i (/ nl-canvas-native-text-test-cases 2))
    (let* ((case (nl-canvas-native-text-test--case))
           (kernel (nl-canvas-native-text-test--draw case 'kernel)))
      (unless (equal kernel (nl-canvas-native-text-test--draw case 'polygons))
        (ert-fail (list 'polygons i case)))
      (when (= 0 (% i 7))
        (unless (equal kernel (nl-canvas-native-text-test--draw case 'lisp))
          (ert-fail (list 'lisp i case)))))))

(ert-deftest nl-canvas-native-text-is-used ()
  (skip-unless (nl-canvas-native-text-test--ready-p))
  (let ((canvas (nl-canvas-native-create 80 40 "white"))
        (taken 0))
    (nl-canvas-set-font canvas 20 (car (nl-canvas-native-text-test--fonts)))
    (cl-letf* ((old (symbol-function 'nl-canvas-native-text--outlines))
               ((symbol-function 'nl-canvas-native-text--outlines)
                (lambda (&rest args)
                  (let ((r (apply old args)))
                    (when r (setq taken (1+ taken)))
                    r))))
      (nl-canvas-fill-text canvas "Wave" 2 30))
    (should (= taken 1))))

(ert-deftest nl-canvas-native-text-broken-constant-is-seen ()
  (skip-unless (nl-canvas-native-text-test--ready-p))
  (let ((case (list :text "ao&" :fonts (car (nl-canvas-native-text-test--fonts))
                    :size 90 :matrix (list 1.0 0.0 0.0 1.0 0.0 0.0) :x 1.0 :y 80.0
                    :max nil :align 'start :baseline 'alphabetic :kerning "none"
                    :letter 0 :word 0 :alpha 1.0 :style 'solid :clip nil))
        (saved (cl-remove-if (lambda (e) (eq (car e) 'glyphs))
                             nl-canvas-native--code)))
    (should (let ((both (nl-canvas-native-text-test--outlines case)))
              (equal (car both) (cdr both))))
    (unwind-protect
        (let ((nl-canvas-native-text--cubic-third 0.6666)
              (nl-canvas-native-text--params nil))
          (should-not (let ((both (nl-canvas-native-text-test--outlines case)))
                        (equal (car both) (cdr both)))))
      (setq nl-canvas-native--code saved))))

(ert-deftest nl-canvas-native-text-small-arena ()
  "Emptying the arena in the middle of the work changes nothing."
  (skip-unless (nl-canvas-native-text-test--ready-p))
  (setq nl-canvas-native-text-test--seed 37)
  (let ((old nl-canvas-native-text--limit))
    (unwind-protect
        (progn
          (set 'nl-canvas-native-text--limit 20000)
          (setq nl-canvas-native-text--used 0
                nl-canvas-native-text--generation
                (1+ nl-canvas-native-text--generation))
          (dotimes (i 12)
            (let ((case (nl-canvas-native-text-test--case)))
              (unless (equal (nl-canvas-native-text-test--draw case 'kernel)
                             (nl-canvas-native-text-test--draw case 'polygons))
                (ert-fail (list i case))))))
      (set 'nl-canvas-native-text--limit old))))

(ert-deftest nl-canvas-native-text-damaged-memory ()
  "Damaged glyphs and lists must not make the kernel leave its buffers."
  (skip-unless (nl-canvas-native-text-test--ready-p))
  (setq nl-canvas-native-text-test--seed 41)
  (let ((canvas (nl-canvas-create 20 20))
        (m (vector 1.0 0.0 0.0 1.0 0.0 0.0)))
    (nl-canvas-set-font canvas 16 (car (nl-canvas-native-text-test--fonts)))
    (dotimes (_ nl-canvas-native-text-test-cases)
      (setq nl-canvas-native-text--used 0
            nl-canvas-native-text--generation
            (1+ nl-canvas-native-text--generation))
      (let ((run (nl-canvas--text-run canvas "a&Wg o")))
        (should (nl-canvas-native-text--outlines run m))
        (let ((addr (car nl-canvas-native-text--arena))
              (words (/ nl-canvas-native-text--used 8)))
          (dotimes (_ (1+ (nl-canvas-native-text-test--random 6)))
            (ptr-write-u64 addr (* 8 (nl-canvas-native-text-test--random words))
                           (nl-canvas-native-text-test--pick
                            (list 0 1 2 6 7 8 (* 8 words) (- (* 8 words) 8)
                                  (ash 1 40) (1- (ash 1 62))
                                  #x7ff0000000000000)))))
        ;; It may draw or give up, but must come back.
        (nl-canvas-native-text--outlines run m)
        (should (<= nl-canvas-native--outline-used
                    (/ (cdr nl-canvas-native--outline) 8)))))
    (setq nl-canvas-native-text--used 0
          nl-canvas-native-text--generation
          (1+ nl-canvas-native-text--generation))))

(ert-deftest nl-canvas-native-text-changed-file ()
  "Bytes kept from a font file are read again after the file changed."
  (let ((file (make-temp-file "nl-canvas-range"))
        (nl-canvas--file-cache-age -10.0))
    (unwind-protect
        (progn
          (write-region "abcdef" nil file nil 'silent)
          (should (equal (nl-canvas--read-range file 1 3) "bcd"))
          (should (equal (nl-canvas--read-range file 1 3) "bcd"))
          (write-region "ABCDEFGH" nil file nil 'silent)
          (should (equal (nl-canvas--read-range file 1 3) "BCD")))
      (delete-file file))))

(provide 'nl-canvas-native-text-test)
;;; nl-canvas-native-text-test.el ends here
