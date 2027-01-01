;;; nl-webgl-fast.el --- span loops generated for common states -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; A program that declares the SHAPE of its fragment function (one texture,
;; the colour of its varyings, or a uniform colour) is drawn, without
;; blending, stencil, colour mask or a packed colour format, by a span loop
;; written for that state: it tests depth, interpolates, fetches and stores in
;; one body, without calling the fragment function.  The loop is generated once
;; per state and kept in the context.  It does the arithmetic of
;; `nl-webgl--span' and `nl-webgl--sample-level' in the same order, so the
;; pixels are the same.
;;
;; State slots: 35 SPAN-FUNCTION  36 TEXELS  37 UNIFORM-COLOUR (packed)

;;; Code:

(require 'nl-webgl-core)
(require 'nl-webgl-texture)
(require 'nl-webgl-program)
(require 'nl-webgl-raster)

(defvar nl-webgl-specialize t
  "Non-nil to use generated span loops for programs that declare their shape.")

(defvar nl-webgl--compile-spans nil
  "Non-nil once `nl-webgl-compile' was called: generated loops are compiled.")

(defun nl-webgl--compile-span-loops (gl)
  "Byte compile the span loops generated for GL, now and from now on.
Do nothing when GL has none, as when a GPU draws.  Loading the compiler takes
longer than compiled loops save in one picture."
  (let ((spans (nl-webgl--context-spans gl)))
    (when (and spans (not nl-webgl--compile-spans)
               (fboundp 'byte-compile) (require 'bytecomp nil t))
      (setq nl-webgl--compile-spans t)
      (setf (nl-webgl--context-spans gl) nil))))

(defun nl-webgl--mix-form (p q a b)
  "Return the form mixing the texel variables P and Q with weights B and A.
It is `nl-webgl--mix2' written out; equal texels mix to themselves."
  `(if (eql ,p ,q) ,p
     (logior
      (ash (logand (ash (+ (+ (* (logand (ash ,p -8) 16711935) ,b)
                              (* (logand (ash ,q -8) 16711935) ,a))
                           8388736)
                        -8)
                   16711935)
           8)
      (logand (ash (+ (+ (* (logand ,p 16711935) ,b) (* (logand ,q 16711935) ,a)) 8388736) -8)
              16711935))))

(defun nl-webgl--wrap-form (i n mode)
  "Return the form wrapping the index variable I into 0..N-1 as MODE says.
N is a number; REPEAT and MIRRORED_REPEAT only occur with powers of two."
  (cond ((= mode nl-webgl-REPEAT) `(logand ,i ,(1- n)))
        ((= mode nl-webgl-CLAMP_TO_EDGE) `(if (< ,i 0) 0 (if (< ,i ,n) ,i ,(1- n))))
        (t `(let ((m (logand ,i ,(1- (* 2 n)))))
              (if (< m ,n) m (- ,(1- (* 2 n)) m))))))

(defun nl-webgl--texture-form (w h linear ws wt)
  "Return the form giving the texel at the coordinates `s' and `tt'."
  `(progn
     (unless (and (< s 1000000.0) (> s -1000000.0)) (setq s 0.0))
     (unless (and (< tt 1000000.0) (> tt -1000000.0)) (setq tt 0.0))
     ,(cond
        ((not linear)
         `(let ((i (floor (* s ,w)))
                 (j (floor (* tt ,h))))
             (aref texels (+ (* ,(nl-webgl--wrap-form 'j h wt) ,w)
                             ,(nl-webgl--wrap-form 'i w ws)))))
        ;; One binding list: every level of nesting makes each variable
        ;; further out slower to reach.
        (t `(let* ((fu (- (floor (* s ,(* w 256))) 128))
                   (fv (- (floor (* tt ,(* h 256))) 128))
                   (i (ash fu -8))
                   (j (ash fv -8))
                   (i1 (1+ i))
                   (j1 (1+ j))
                   (x0 ,(nl-webgl--wrap-form 'i w ws))
                   (x1 ,(nl-webgl--wrap-form 'i1 w ws))
                   (y0 (* ,w ,(nl-webgl--wrap-form 'j h wt)))
                   (y1 (* ,w ,(nl-webgl--wrap-form 'j1 h wt)))
                   (p (aref texels (+ y0 x0)))
                   (q (aref texels (+ y0 x1)))
                   (r (aref texels (+ y1 x0)))
                   (u (aref texels (+ y1 x1)))
                   (a (logand fu 255))
                   (c (- 256 a))
                   (top ,(nl-webgl--mix-form 'p 'q 'a 'c))
                   (bottom ,(nl-webgl--mix-form 'r 'u 'a 'c))
                   (b (logand fv 255))
                   (e (- 256 b)))
              ,(nl-webgl--mix-form 'top 'bottom 'b 'e))))))

(defun nl-webgl--byte-form (f)
  "Return the form of the byte of the colour component F (a form)."
  `(let ((f ,f))
     (cond ((>= f 1.0) 255) ((> f 0.0) (round (* f 255.0))) (t 0))))

(defun nl-webgl--loop-form (key persp)
  "Return the pixel loop of the state KEY, with perspective when PERSP.
KEY is (KIND DEPTH-FUNC DEPTH-WRITE ALPHA . DETAIL)."
  (let* ((kind (nth 0 key))
         (dfunc (nth 1 key))
         (dwrite (nth 2 key))
         (alpha (nth 3 key))
         (detail (nthcdr 4 key))
         (value (lambda (r q)
                  (if persp `(* (+ ,r (* ,q n)) pw) `(+ ,r (* ,q n)))))
         (pixel
          (cond
           ((eq kind 'uniform) 'flat)
           ((eq kind 'texture)
            `(let ((s ,(funcall value 'r0 'q0))
                   (tt ,(funcall value 'r1 'q1)))
               ,(apply #'nl-webgl--texture-form (butlast detail))))
           (t `(logior
                (logior (ash ,(nl-webgl--byte-form (funcall value 'r0 'q0)) 24)
                        (ash ,(nl-webgl--byte-form (funcall value 'r1 'q1)) 16))
                (logior (ash ,(nl-webgl--byte-form (funcall value 'r2 'q2)) 8)
                        ,(if (= (car detail) 4)
                             (nl-webgl--byte-form (funcall value 'r3 'q3))
                           255))))))
         (store `(aset color (+ ci n) ,(if alpha pixel `(logior ,pixel 255))))
         (shade (if (and persp (not (eq kind 'uniform)))
                    `(let ((pw (/ 1.0 (+ wrow (* wx n))))) ,store)
                  store))
         (test (and dfunc
                    (nth dfunc '(nil (< z old) (= z old) (<= z old) (> z old) (/= z old)
                                     (>= z old) t)))))
    (if (not dfunc)
        `(while (< n count) ,shade (setq n (1+ n)))
      `(while (< n count)
         (let ((z (ash (+ zfix 524288) -20))
               (at (+ di n)))
           (if (< z 0) (setq z 0) (if (> z zmax) (setq z zmax)))
           (when ,(if (memq test '(nil t)) test `(let ((old (aref depth at))) ,test))
             ,(if dwrite `(aset depth at z) nil)
             ,shade))
         (setq n (1+ n) zfix (+ zfix zstep))))))

(defun nl-webgl--span-form (key)
  "Return the lambda form of the span function of the state KEY."
  (let* ((kind (nth 0 key))
         (dfunc (nth 1 key))
         (count (cond ((eq kind 'texture) 2)
                      ((eq kind 'varying) (nth 4 key))
                      (t 0)))
         (offset (cond ((eq kind 'uniform) 0)
                       ((eq kind 'texture) (nth 9 key))
                       (t (nth 5 key))))
         (planes nil))
    (dotimes (i count)
      (let ((k (+ offset i)))
        (push `(,(intern (format "q%d" i)) (aref (aref st 26) ,k)) planes)
        (push `(,(intern (format "r%d" i))
                (+ (+ (aref (aref st 25) ,k) (* (aref (aref st 26) ,k) dx))
                   (* (aref (aref st 27) ,k) dy)))
              planes)))
    ;; The interpreter searches a variable from the innermost binding outwards:
    ;; what a pixel reads most often is bound last.
    `(lambda (st y xl xr)
       (let ((left (- (aref st 32) (- xr xl))))
         (when (< left 0) (nl-webgl--fail "draw call covers too many pixels"))
         (aset st 32 left))
       (let* ((count (- xr xl))
              (dx (- (+ xl 0.5) (aref st 20)))
              (dy (- (+ y 0.5) (aref st 21)))
              ,@(when (eq kind 'uniform) '((flat (aref st 37))))
              ,@(when dfunc '((zmax (aref st 5)) (zstep (aref st 33))))
              ,@(when (eq kind 'texture) '((texels (aref st 36))))
              ,@(when dfunc '((depth (aref st 1)) (di (+ (* y (aref st 19)) xl))))
              (color (aref st 0))
              (ci (+ (+ (aref st 17) (* y (aref st 18))) xl))
              ,@(nreverse planes)
              (wx (aref st 23))
              (wrow (+ (+ (aref st 22) (* wx dx)) (* (aref st 24) dy)))
              ,@(when dfunc
                  '((zfix (round (* 1048576.0 (+ (+ (aref st 29) (* (aref st 30) dx))
                                                 (* (aref st 31) dy)))))))
              (n 0))
         ,(if (eq kind 'uniform)
              (nl-webgl--loop-form key nil)
            `(if (aref st 28)
                 ,(nl-webgl--loop-form key t)
               ,(nl-webgl--loop-form key nil)))))))

(defun nl-webgl--span-function (gl key)
  "Return the span function of the state KEY, generating it once for GL."
  (let ((found (assoc key (nl-webgl--context-spans gl))))
    (if found (cdr found)
      (let* ((form (nl-webgl--span-form key))
             (function (if nl-webgl--compile-spans
                           (let ((lexical-binding t)) (byte-compile form))
                         (eval form t))))
        (when (>= (length (nl-webgl--context-spans gl)) 64)
          (setf (nl-webgl--context-spans gl) nil))
        (push (cons key function) (nl-webgl--context-spans gl))
        function))))

(defun nl-webgl--specialize (gl program st)
  "Put into the draw state ST a generated span loop, when PROGRAM allows one."
  (let ((shape (nl-webgl--program-shape program)))
    (when (and nl-webgl-specialize shape
               (aref st 0) (not (aref st 2)) (not (aref st 7)) (not (aref st 10))
               (= (aref st 8) #xffffffff))
      (let* ((values (nl-webgl--program-values program))
             (dfunc (aref st 3))
             (head (list dfunc (and dfunc (aref st 4)) (and (aref st 9) t)))
             (key nil))
        (cond
         ((eq (car shape) 'varying)
          (setq key (cons 'varying (append head (list (nth 2 shape) (nth 1 shape))))))
         ((eq (car shape) 'uniform)
          (let ((at (nth 1 shape)))
            (aset st 37 (logior (logior (ash (nl-webgl--to-byte (aref values at)) 24)
                                        (ash (nl-webgl--to-byte (aref values (+ at 1))) 16))
                                (logior (ash (nl-webgl--to-byte (aref values (+ at 2))) 8)
                                        (nl-webgl--to-byte (aref values (+ at 3))))))
            (setq key (cons 'uniform head))))
         (t (let ((d (nl-webgl--sampler gl nil (aref values (nth 1 shape)))))
              ;; Only filtering that needs no level of detail.
              (when (and d (not (aref d 7)) (not (nl-webgl--needs-lod d)))
                (let ((level (aref (aref (aref d 5) 0) 0)))
                  (aset st 36 (aref level 4))
                  (let ((linear (aref d 0)))
                    (setq key (cons 'texture
                                  (append head (list (aref level 0) (aref level 1) linear
                                                     (aref d 3) (aref d 4)
                                                     (nth 2 shape)))))))))))
        (when key
          (aset st 35 (nl-webgl--span-function gl key)))))))

(provide 'nl-webgl-fast)
;;; nl-webgl-fast.el ends here
