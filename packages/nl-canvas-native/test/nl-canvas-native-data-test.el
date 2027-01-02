;;; nl-canvas-native-data-test.el --- Tests -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Image data and clip masks of a native canvas against those of an ordinary
;; one.  NL_CANVAS_NATIVE_DATA_SEEDS sets the number of random scenes,
;; NL_CANVAS_NATIVE_DATA_FIRST the first of them.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'nl-canvas)
(require 'nl-canvas-image)
(require 'nl-canvas-data)
(require 'nl-canvas-native)

(defconst nl-canvas-native-data-test--first
  (string-to-number (or (getenv "NL_CANVAS_NATIVE_DATA_FIRST") "0")))

(defconst nl-canvas-native-data-test--seeds
  (string-to-number (or (getenv "NL_CANVAS_NATIVE_DATA_SEEDS") "8")))

;; NeLisp has no `ert-info'.
(defmacro nl-canvas-native-data-test--info (message &rest body)
  "Run BODY, printing MESSAGE when it signals."
  (declare (indent 1))
  `(condition-case err
       (progn ,@body)
     ((error ert-test-failed)
      (message "%s" ,(car message))
      (signal (car err) (cdr err)))))

(defconst nl-canvas-native-data-test--width 37)

(defconst nl-canvas-native-data-test--height 23)

(defun nl-canvas-native-data-test--random (seed)
  "Return a function giving integers below its argument, chosen by SEED."
  (let ((state (+ 4321 (* seed 104729))))
    (lambda (n)
      (setq state (logand (+ (* state 1103515245) 12345) #x7fffffff))
      (% (ash state -8) n))))

(defun nl-canvas-native-data-test--pair ()
  "A native canvas and an ordinary one."
  (cons (nl-canvas-native-create nl-canvas-native-data-test--width
                                 nl-canvas-native-data-test--height)
        (nl-canvas-create nl-canvas-native-data-test--width
                          nl-canvas-native-data-test--height)))

(defun nl-canvas-native-data-test--same-picture (pair)
  (let ((a (nl-canvas-image-data-data
            (nl-canvas-get-image-data
             (car pair) 0 0 nl-canvas-native-data-test--width
             nl-canvas-native-data-test--height)))
        (b (nl-canvas-image-data-data
            (nl-canvas-get-image-data
             (cdr pair) 0 0 nl-canvas-native-data-test--width
             nl-canvas-native-data-test--height))))
    (equal (append a nil) (append b nil))))

(defun nl-canvas-native-data-test--bytes (next n)
  "A vector of N random bytes with many transparent and opaque pixels."
  (let ((v (make-vector n 0))
        (i 0))
    (while (< i n)
      (aset v i (funcall next 256))
      (when (= (% i 4) 3)
        (let ((k (funcall next 5)))
          (cond ((= k 0) (aset v i 0))
                ((= k 1) (aset v i 255)))))
      (setq i (1+ i)))
    v))

(defun nl-canvas-native-data-test--as (kind vector)
  "VECTOR as data of KIND."
  (pcase kind
    ('vector (copy-sequence vector))
    ('unibyte (apply #'unibyte-string (append vector nil)))
    ('multibyte (concat vector))))

(defun nl-canvas-native-data-test--try (function)
  "The value of FUNCTION, or the kind of its error."
  (condition-case err (progn (funcall function) 'done)
    (error (list 'error (car err)))))

(defun nl-canvas-native-data-test--put (pair next)
  "Put random image data, sometimes damaged, on both canvases of PAIR."
  (let* ((w (1+ (funcall next 45)))
         (h (1+ (funcall next 30)))
         (vector (nl-canvas-native-data-test--bytes next (* 4 w h)))
         (kind (nth (funcall next 3) '(vector unibyte multibyte)))
         (damage (funcall next 10))
         (number (lambda ()
                   (pcase (funcall next 12)
                     (0 1e300) (1 -1e300) (2 (+ 0.5 (funcall next 20)))
                     (3 (- (funcall next 5000000) 2500000))
                     (_ (- (funcall next 60) 20)))))
         (args (list (funcall number) (funcall number)))
         data)
    (when (= (funcall next 2) 0)
      (setq args (append args (list (funcall number) (funcall number)
                                    (funcall number) (funcall number)))))
    ;; Values and shapes which are no image data.
    (cond ((= damage 0) (aset vector (funcall next (length vector))
                              (nth (funcall next 4) '(300 -7 100000 256)))
           (setq kind 'vector))
          ((= damage 1) (aset vector (funcall next (length vector))
                              (nth (funcall next 3) '(1.5 nil t)))
           (setq kind 'vector)))
    (setq data (nl-canvas-native-data-test--as kind vector))
    (when (= damage 2)
      (setq data (if (= (funcall next 2) 0)
                     (append data nil)
                   (substring data 0 (1- (length data))))))
    (let ((image (nl-canvas--image-data-make :width w :height h :data data)))
      (list (nl-canvas-native-data-test--try
             (lambda () (apply #'nl-canvas-put-image-data (car pair) image args)))
            (nl-canvas-native-data-test--try
             (lambda () (apply #'nl-canvas-put-image-data (cdr pair) image args)))
            (list w h kind damage args)))))

(defun nl-canvas-native-data-test--get (canvas next)
  "Arguments of a random rectangle, read from CANVAS as NEXT chooses."
  (ignore canvas)
  (let ((number (lambda (n) (- (funcall next n) (/ n 3)))))
    (pcase (funcall next 10)
      (0 (list (funcall number 3000000) 0 (1+ (funcall next 9)) 3))
      (1 (list 0 0 nl-canvas-native-data-test--width
               nl-canvas-native-data-test--height))
      (2 (list 1 1 0 4))
      (_ (list (funcall number 70) (funcall number 50)
               (funcall number 80) (funcall number 60))))))

(ert-deftest nl-canvas-native-data-random-image-data ()
  (skip-unless (nl-canvas-native-available-p))
  (cl-loop
   for seed from nl-canvas-native-data-test--first
   repeat nl-canvas-native-data-test--seeds do
   (let ((next (nl-canvas-native-data-test--random seed))
         (pair (nl-canvas-native-data-test--pair))
         (downloads nil))
     (dotimes (step 6)
       (let ((put (nl-canvas-native-data-test--put pair next)))
         (nl-canvas-native-data-test--info ((format "seed %d step %d put %S" seed step (nth 2 put)))
           (should (equal (nth 0 put) (nth 1 put)))))
       (let* ((args (nl-canvas-native-data-test--get (car pair) next))
              (kind (if (= (funcall next 2) 0) 'vector 'string))
              (nl-canvas-image-data-type kind)
              ;; Pixels which are only in Lisp are read there, as a vector.
              (mapped (let ((back (nl-canvas--canvas-backend (car pair))))
                        (and back (not (eq (nl-canvas-native--state-where
                                            (nl-canvas--backend-data back))
                                           (quote lisp))))))
              a b)
         (setq downloads nl-canvas-native-downloads)
         (nl-canvas-native-data-test--info ((format "seed %d step %d get %S %S" seed step kind args))
           (should (equal (nl-canvas-native-data-test--try
                           (lambda ()
                             (setq a (apply #'nl-canvas-get-image-data
                                            (car pair) args))))
                          (nl-canvas-native-data-test--try
                           (lambda ()
                             (setq b (apply #'nl-canvas-get-image-data
                                            (cdr pair) args))))))
           (when a
             (should (= downloads nl-canvas-native-downloads))
             (should (= (nl-canvas-image-data-width a)
                        (nl-canvas-image-data-width b)))
             (should (= (nl-canvas-image-data-height a)
                        (nl-canvas-image-data-height b)))
             (when mapped
               (should (if (eq kind 'vector)
                           (vectorp (nl-canvas-image-data-data a))
                         (and (stringp (nl-canvas-image-data-data a))
                              (not (multibyte-string-p
                                    (nl-canvas-image-data-data a)))))))
             (should (equal (append (nl-canvas-image-data-data a) nil)
                            (append (nl-canvas-image-data-data b) nil)))))))
     (nl-canvas-native-data-test--info ((format "seed %d picture" seed))
       (should (nl-canvas-native-data-test--same-picture pair))))))

(ert-deftest nl-canvas-native-data-no-copy-back ()
  (skip-unless (nl-canvas-native-available-p))
  (let* ((canvas (car (nl-canvas-native-data-test--pair)))
         (downloads nl-canvas-native-downloads))
    (nl-canvas-set-fill-style canvas "rgba(1,2,3,0.5)")
    (nl-canvas-fill-rect canvas 1 1 20 10)
    (dotimes (_ 10)
      (let ((nl-canvas-image-data-type 'string))
        (nl-canvas-put-image-data
         canvas (nl-canvas-get-image-data canvas 0 0 37 23) 0 0)
        (nl-canvas-put-image-data
         canvas (nl-canvas-get-image-data canvas 2 2 5 5) 3 3))
      (nl-canvas-put-image-data
       canvas (nl-canvas-get-image-data canvas 0 0 37 23) 1 0 2 2 9 9))
    (should (= downloads nl-canvas-native-downloads))
    (should (nl-canvas--canvas-backend canvas))))

(defun nl-canvas-native-data-test--path (canvas next)
  "Make a path on CANVAS from the choices of NEXT."
  (let ((point (lambda (n)
                 (+ (- (funcall next (+ n 20)) 10)
                    (if (= (funcall next 3) 0) 0 (/ (funcall next 256) 256.0))))))
    (nl-canvas-begin-path canvas)
    (pcase (funcall next 7)
      (0 (nl-canvas-rect canvas (funcall point 37) (funcall point 23)
                         (funcall point 37) (funcall point 23)))
      (1 (nl-canvas-arc canvas (funcall point 37) (funcall point 23)
                        (1+ (funcall next 20)) 0 7))
      (2 (nl-canvas-rect canvas 3 2 (1+ (funcall next 30)) (1+ (funcall next 20))))
      (3 (nl-canvas-move-to canvas -1e7 (funcall point 23))
         (nl-canvas-line-to canvas 1e7 (funcall point 23))
         (nl-canvas-line-to canvas (funcall point 37) 1e7))
      (4 (nl-canvas-move-to canvas (funcall point 37) 5)
         (nl-canvas-line-to canvas (funcall point 37) 5))
      (_ (nl-canvas-move-to canvas (funcall point 37) (funcall point 23))
         (dotimes (_ (+ 2 (funcall next 6)))
           (nl-canvas-line-to canvas (funcall point 37) (funcall point 23)))
         (when (= (funcall next 2) 0)
           (nl-canvas-rect canvas 5 5 20 12))))))

(defun nl-canvas-native-data-test--clip-of (canvas)
  (let ((st (nl-canvas--st canvas)))
    (cons (append (nl-canvas--state-mask st) nil)
          (append (nl-canvas--state-bounds st) nil))))

(defun nl-canvas-native-data-test--clips (seed)
  "Clip both canvases as SEED chooses; return the first step which differs."
  (let ((pair (nl-canvas-native-data-test--pair))
        (bad nil)
        ;; No clip is taken from an earlier run.
        (nl-canvas--clips nil))
    (dotimes (step 5)
      (unless bad
        (dolist (c (list (car pair) (cdr pair)))
          (let ((next (nl-canvas-native-data-test--random (+ (* seed 31) step))))
            ;; Equal paths on the two canvases must both be rasterized.
            (setq nl-canvas--clips nil)
            (nl-canvas-native-data-test--path c next)
            (nl-canvas-clip c (if (= (funcall next 3) 0) "evenodd" "nonzero"))
            (nl-canvas-set-fill-style c (nth (funcall next 3)
                                             '("#a52" "rgba(0,90,200,0.4)" "#0f0")))
            (nl-canvas-fill-rect c (funcall next 10) (funcall next 10) 30.5 17)))
        (unless (and (equal (nl-canvas-native-data-test--clip-of (car pair))
                            (nl-canvas-native-data-test--clip-of (cdr pair)))
                     (nl-canvas-native-data-test--same-picture pair))
          (setq bad step))))
    bad))

(ert-deftest nl-canvas-native-data-random-clips ()
  (skip-unless (nl-canvas-native-available-p))
  (cl-loop
   for seed from nl-canvas-native-data-test--first
   repeat nl-canvas-native-data-test--seeds do
   (nl-canvas-native-data-test--info ((format "seed %d" seed))
     (should-not (nl-canvas-native-data-test--clips seed)))))

(ert-deftest nl-canvas-native-data-notices-a-broken-constant ()
  (skip-unless (nl-canvas-native-available-p))
  (let ((code nl-canvas-native-data--code)
        (nl-canvas-native--rounding 0))
    (unwind-protect
        (progn
          (setq nl-canvas-native-data--code nil)
          (should (cl-loop for seed below 40
                           thereis (nl-canvas-native-data-test--clips seed))))
      (setq nl-canvas-native-data--code code))))

(ert-deftest nl-canvas-native-data-kernels-stay-inside ()
  (skip-unless (nl-canvas-native-available-p))
  (let ((next (nl-canvas-native-data-test--random 99))
        (src (nl-canvas-native--map 4096))
        (dst (nl-canvas-native--map 4096))
        (swizzle (nl-canvas-native-data--kernel 'swizzle))
        (utf8 (nl-canvas-native-data--kernel 'utf8)))
    (unwind-protect
        (progn
          (dotimes (_ 300)
            ;; Rectangles of a 64 byte buffer, most of them too large.
            (let* ((cols (- (funcall next 12) 2))
                   (rows (- (funcall next 8) 2))
                   (stride (funcall next 40))
                   (offset (- (funcall next 80) 8))
                   (fits (and (> cols 0) (> rows 0) (>= offset 0)
                              (<= (+ offset (* (1- rows) stride) (* 4 cols)) 64))))
              (ptr-write-u64 dst 64 #x5a5a5a5a)
              (should (= (if fits 0 1)
                         (nl-canvas-native-data--call
                          swizzle
                          (nl-canvas-native-data--params
                           'src src 'srclen 64 'srcstride stride 'srcoff offset
                           'dst dst 'dstlen 64 'dststride stride 'dstoff offset
                           'cols cols 'rows rows))))
              (should (= (ptr-read-u64 dst 64) #x5a5a5a5a))))
          ;; Random bytes as UTF-8.
          (dotimes (_ 300)
            (let ((length (funcall next 40))
                  (count (funcall next 24)))
              (dotimes (i length)
                (ptr-write-u8 src i (if (= (funcall next 2) 0)
                                        (funcall next 256)
                                      (nth (funcall next 4) '(65 194 195 160)))))
              (ptr-write-u8 dst count 90)
              (nl-canvas-native-data--call
               utf8 (nl-canvas-native-data--params
                     'src src 'srclen length 'dst dst 'dstlen count 'n count))
              (should (= (ptr-read-u8 dst count) 90)))))
      (nl-canvas-native--unmap src 4096)
      (nl-canvas-native--unmap dst 4096))))

(ert-deftest nl-canvas-native-data-attached-stays-native ()
  (skip-unless (nl-canvas-native-available-p))
  (let ((canvas (nl-canvas-create 37 23)))
    (nl-canvas-native-attach canvas t 1)
    (nl-canvas-fill-rect canvas 1 1 20 10)
    (dotimes (_ 6)
      (nl-canvas-put-image-data
       canvas (nl-canvas-get-image-data canvas 0 0 37 23) 0 0))
    (should (nl-canvas-native-p canvas))
    (nl-canvas-native-release canvas)))

(ert-deftest nl-canvas-native-data-released ()
  (skip-unless (nl-canvas-native-available-p))
  (let ((canvas (car (nl-canvas-native-data-test--pair))))
    (nl-canvas-native-release canvas)
    (should-error (nl-canvas-get-image-data canvas 0 0 4 4))))

(ert-deftest nl-canvas-native-data-without-image-library ()
  "Reads need no copy of the picture where nl-canvas-image is not loaded."
  (skip-unless (nl-canvas-native-available-p))
  (let ((c (nl-canvas-native-create 20 10 "#fff"))
        (value nl-canvas-image-data-type))
    (unwind-protect
        (let ((before nl-canvas-native-downloads))
          (nl-canvas-set-fill-style c "red")
          (nl-canvas-fill-rect c 1 1 5 5)
          (makunbound 'nl-canvas-image-data-type)
          (should (vectorp (nl-canvas-image-data-data
                            (nl-canvas-get-image-data c 0 0 20 10))))
          (should (= before nl-canvas-native-downloads)))
      (setq nl-canvas-image-data-type value)
      (nl-canvas-native-release c))))

(provide 'nl-canvas-native-data-test)
;;; nl-canvas-native-data-test.el ends here
