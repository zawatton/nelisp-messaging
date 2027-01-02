;;; nl-canvas-native-blend.el --- Blend modes and filters in machine code -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The modes which are not Porter-Duff (`nl-canvas--blend'), the colour
;; filters (`nl-canvas--color-filter') and the drop-shadow filter for native
;; canvases.  Every kernel does the IEEE double operations of the Lisp code
;; in the same order, so the pixels are the same.  Whatever a kernel cannot
;; do exactly returns nil and Lisp does it.
;;
;; `nl-canvas-native' loads this file at its end.

;;; Code:

(require 'cl-lib)
(require 'nl-canvas)
(require 'nl-canvas-native)

(declare-function nl-ndarray-packed--poke "ext:nl-ndarray-packed")

(defconst nl-canvas-native-blend--hsl-modes
  '(hue saturation color luminosity))

;;;; Parameters

;; One page block of 8-byte slots: integers 0 to 11, slot 12 belongs to
;; `nl-canvas-native--mix', then scratch, constants and the tables.

(defconst nl-canvas-native-blend--slots
  '((tmp . 13) (mix0 . 14) (mix1 . 15) (mix2 . 16)
    (zero . 17) (one . 18) (two . 19) (half . 20) (quarter . 21) (four . 22)
    (twelve . 23) (sixteen . 24) (full . 25) (magic . 26)
    (lr . 27) (lg . 28) (lb . 29) (m0 . 30)))

(defconst nl-canvas-native-blend--norm 64 "Slot of the doubles i/255.0.")
(defconst nl-canvas-native-blend--ints 320 "Slot of the doubles i.")
(defconst nl-canvas-native-blend--bytes 576 "Slot of four tables of 256 words.")

(defvar nl-canvas-native-blend--params nil)

(defun nl-canvas-native-blend--params ()
  "Return the address of the parameter block, made once."
  (or nl-canvas-native-blend--params
      (let ((params (nl-canvas-native--map 12288)))
        (dolist (c '((zero . 0.0) (one . 1.0) (two . 2.0) (half . 0.5)
                     (quarter . 0.25) (four . 4.0) (twelve . 12.0)
                     (sixteen . 16.0) (full . 255.0)
                     (magic . 6755399441055744.0)
                     (lr . 0.3) (lg . 0.59) (lb . 0.11)))
          (nl-ndarray-packed--poke
           params (cdr (assq (car c) nl-canvas-native-blend--slots)) (cdr c)))
        (dotimes (i 256)
          (nl-ndarray-packed--poke params (+ nl-canvas-native-blend--norm i)
                                   (/ i 255.0))
          (nl-ndarray-packed--poke params (+ nl-canvas-native-blend--ints i)
                                   (float i)))
        (setq nl-canvas-native-blend--params params))))

;;;; Instructions

(defun nl-canvas-native-blend--p (name)
  "The memory operand of the slot NAME, a symbol or a number."
  (list 'm 'rbp nil 1
        (* 8 (if (integerp name) name
               (cdr (assq name nl-canvas-native-blend--slots))))))

(defun nl-canvas-native-blend--load (x name)
  (list 'vmovsd (list 'x x) (nl-canvas-native-blend--p name)))

(defun nl-canvas-native-blend--store (name x)
  (list 'vmovsd (nl-canvas-native-blend--p name) (list 'x x)))

(defun nl-canvas-native-blend--x (op d a b)
  (list op (list 'x d) (list 'x a) (list 'x b)))

(defun nl-canvas-native-blend--k (op d a name)
  "Apply OP to register A and the slot NAME into D; clobbers register 7."
  (list (nl-canvas-native-blend--load 7 name)
        (nl-canvas-native-blend--x op d a 7)))

(defun nl-canvas-native-blend--cmp (d a b predicate)
  "Set register D to all ones where A PREDICATE B."
  (list 'vcmppd (list 'x d) (list 'x a) (list 'x b) predicate))

(defun nl-canvas-native-blend--pick (d no yes mask)
  "Put into D register YES where MASK is set, else register NO."
  (list 'vblendvpd (list 'x d) (list 'x no) (list 'x yes) (list 'x mask)))

(defvar nl-canvas-native-blend--labels 0)

(defun nl-canvas-native-blend--round ()
  "Put register 3, rounded half to even and kept in 0 to 255, into rax."
  (let* ((n (setq nl-canvas-native-blend--labels
                  (1+ nl-canvas-native-blend--labels)))
         (high (intern (format ":high%d" n)))
         (done (intern (format ":done%d" n))))
    `(,@(nl-canvas-native-blend--k 'vaddpd 3 3 'magic)
      ,(nl-canvas-native-blend--store 'tmp 3)
      (mov rax ,(nl-canvas-native-blend--p 'tmp))
      (movabs rdx #x4338000000000000) (sub rax rdx)
      (cmp rax 0) (jge ,high) (xor32 rax rax)
      ,high
      (cmp rax 255) (jle ,done) (movabs rax 255)
      ,done)))

(defun nl-canvas-native-blend--byte (x table register shift)
  "Load into X the entry of TABLE for the byte at SHIFT of REGISTER."
  `((mov rax ,register)
    ,@(and (> shift 0) `((shr rax ,shift)))
    (and rax 255)
    (vmovsd (x ,x) (m rbp rax 8 ,(* 8 table)))))

;;;; The separable modes

(defun nl-canvas-native-blend--hard (b s)
  "Hard light of backdrop register B and source register S into register 2."
  `(,@(nl-canvas-native-blend--k 'vmulpd 3 b 'two)
    ,(nl-canvas-native-blend--x 'vmulpd 3 3 s)          ; (b*2)*s
    ,@(nl-canvas-native-blend--k 'vmulpd 4 s 'two)
    ,@(nl-canvas-native-blend--k 'vsubpd 4 4 'one)      ; 2s-1
    ,(nl-canvas-native-blend--x 'vaddpd 5 b 4)
    ,(nl-canvas-native-blend--x 'vmulpd 6 b 4)
    ,(nl-canvas-native-blend--x 'vsubpd 5 5 6)
    ,(nl-canvas-native-blend--load 7 'half)
    ,(nl-canvas-native-blend--cmp 6 s 7 2)              ; s <= 0.5
    ,(nl-canvas-native-blend--pick 2 5 3 6)))

(defun nl-canvas-native-blend--channel (mode)
  "Mix the source in register 0 with the backdrop in 1 into register 2.
MODE is a separable mode; registers 2 to 7, 14 and 15 are used."
  (pcase mode
    ('multiply (list (nl-canvas-native-blend--x 'vmulpd 2 1 0)))
    ('screen (list (nl-canvas-native-blend--x 'vaddpd 3 1 0)
                   (nl-canvas-native-blend--x 'vmulpd 4 1 0)
                   (nl-canvas-native-blend--x 'vsubpd 2 3 4)))
    ('darken (list (nl-canvas-native-blend--x 'vminpd 2 1 0)))
    ('lighten (list (nl-canvas-native-blend--x 'vmaxpd 2 1 0)))
    ('difference (list (nl-canvas-native-blend--x 'vsubpd 3 1 0)
                       (nl-canvas-native-blend--x 'vsubpd 4 0 1)
                       (nl-canvas-native-blend--x 'vmaxpd 2 3 4)))
    ('exclusion `(,(nl-canvas-native-blend--x 'vaddpd 3 1 0)
                  ,@(nl-canvas-native-blend--k 'vmulpd 4 1 'two)
                  ,(nl-canvas-native-blend--x 'vmulpd 4 4 0)
                  ,(nl-canvas-native-blend--x 'vsubpd 2 3 4)))
    ('hard-light (nl-canvas-native-blend--hard 1 0))
    ('overlay (nl-canvas-native-blend--hard 0 1))
    ('color-dodge
     `(,(nl-canvas-native-blend--load 14 'one)
       ,(nl-canvas-native-blend--load 15 'zero)
       ,(nl-canvas-native-blend--x 'vsubpd 3 14 0)
       ,(nl-canvas-native-blend--x 'vdivpd 3 1 3)
       ,(nl-canvas-native-blend--x 'vminpd 2 3 14)
       ,(nl-canvas-native-blend--cmp 4 14 0 2)          ; 1 <= cs
       ,(nl-canvas-native-blend--pick 2 2 14 4)
       ,(nl-canvas-native-blend--cmp 4 1 15 0)          ; cb = 0
       ,(nl-canvas-native-blend--pick 2 2 15 4)))
    ('color-burn
     `(,(nl-canvas-native-blend--load 14 'one)
       ,(nl-canvas-native-blend--load 15 'zero)
       ,(nl-canvas-native-blend--x 'vsubpd 3 14 1)
       ,(nl-canvas-native-blend--x 'vdivpd 3 3 0)
       ,(nl-canvas-native-blend--x 'vminpd 3 3 14)
       ,(nl-canvas-native-blend--x 'vsubpd 2 14 3)
       ,(nl-canvas-native-blend--cmp 4 0 15 0)          ; cs = 0
       ,(nl-canvas-native-blend--pick 2 2 15 4)
       ,(nl-canvas-native-blend--cmp 4 14 1 2)          ; 1 <= cb
       ,(nl-canvas-native-blend--pick 2 2 14 4)))
    ('soft-light
     `(;; The dark half into 3.
       ,@(nl-canvas-native-blend--k 'vmulpd 4 0 'two)
       ,(nl-canvas-native-blend--load 14 'one)
       ,(nl-canvas-native-blend--x 'vsubpd 3 14 4)      ; 1-2cs
       ,(nl-canvas-native-blend--x 'vmulpd 3 3 1)
       ,(nl-canvas-native-blend--x 'vsubpd 5 14 1)
       ,(nl-canvas-native-blend--x 'vmulpd 3 3 5)
       ,(nl-canvas-native-blend--x 'vsubpd 3 1 3)
       ;; D into 5.
       ,@(nl-canvas-native-blend--k 'vmulpd 5 1 'sixteen)
       ,@(nl-canvas-native-blend--k 'vsubpd 5 5 'twelve)
       ,(nl-canvas-native-blend--x 'vmulpd 5 5 1)
       ,@(nl-canvas-native-blend--k 'vaddpd 5 5 'four)
       ,(nl-canvas-native-blend--x 'vmulpd 5 5 1)
       (vsqrtpd (x 6) (x 1))
       ,(nl-canvas-native-blend--load 7 'quarter)
       ,(nl-canvas-native-blend--cmp 15 1 7 2)          ; cb <= 0.25
       ,(nl-canvas-native-blend--pick 5 6 5 15)
       ;; The light half into 4.
       ,(nl-canvas-native-blend--x 'vsubpd 4 4 14)      ; 2cs-1
       ,(nl-canvas-native-blend--x 'vsubpd 5 5 1)
       ,(nl-canvas-native-blend--x 'vmulpd 4 4 5)
       ,(nl-canvas-native-blend--x 'vaddpd 4 1 4)
       ,(nl-canvas-native-blend--load 7 'half)
       ,(nl-canvas-native-blend--cmp 6 0 7 2)           ; cs <= 0.5
       ,(nl-canvas-native-blend--pick 2 4 3 6)))))

;;;; The non-separable modes

(defun nl-canvas-native-blend--lum (d r g b)
  "Put the luminosity of the registers R, G and B into D."
  `(,@(nl-canvas-native-blend--k 'vmulpd d r 'lr)
    ,@(nl-canvas-native-blend--k 'vmulpd 6 g 'lg)
    ,(nl-canvas-native-blend--x 'vaddpd d d 6)
    ,@(nl-canvas-native-blend--k 'vmulpd 6 b 'lb)
    ,(nl-canvas-native-blend--x 'vaddpd d d 6)))

(defun nl-canvas-native-blend--extreme (op d r g b)
  (list (nl-canvas-native-blend--x op d r g)
        (nl-canvas-native-blend--x op d d b)))

(defun nl-canvas-native-blend--set-sat ()
  "Give the colour in registers 0 to 2 the saturation in register 6."
  `(,@(nl-canvas-native-blend--extreme 'vminpd 8 0 1 2)
    ,@(nl-canvas-native-blend--extreme 'vmaxpd 9 0 1 2)
    ,(nl-canvas-native-blend--x 'vsubpd 9 9 8)
    ,(nl-canvas-native-blend--load 7 'zero)
    ,(nl-canvas-native-blend--cmp 14 9 7 2)             ; range <= 0
    ,(nl-canvas-native-blend--x 'vdivpd 6 6 9)
    ,@(cl-loop for c in '(0 1 2) append
               (list (nl-canvas-native-blend--x 'vsubpd c c 8)
                     (nl-canvas-native-blend--x 'vmulpd c c 6)
                     (nl-canvas-native-blend--x 'vandnpd c 14 c)))))

(defun nl-canvas-native-blend--clip ()
  "Move registers 0 to 2 towards register 15 by register 6, where 14 is set."
  (cl-loop for c in '(0 1 2) append
           (list (nl-canvas-native-blend--x 'vsubpd 7 c 15)
                 (nl-canvas-native-blend--x 'vmulpd 7 7 6)
                 (nl-canvas-native-blend--x 'vaddpd 7 15 7)
                 (nl-canvas-native-blend--pick c c 7 14))))

(defun nl-canvas-native-blend--set-lum ()
  "Give the colour in registers 0 to 2 the luminosity in register 15."
  `(,@(nl-canvas-native-blend--lum 8 0 1 2)
    ,(nl-canvas-native-blend--x 'vsubpd 8 15 8)
    ,(nl-canvas-native-blend--x 'vaddpd 0 0 8)
    ,(nl-canvas-native-blend--x 'vaddpd 1 1 8)
    ,(nl-canvas-native-blend--x 'vaddpd 2 2 8)
    ,@(nl-canvas-native-blend--extreme 'vminpd 8 0 1 2)
    ,@(nl-canvas-native-blend--extreme 'vmaxpd 9 0 1 2)
    ,(nl-canvas-native-blend--load 7 'zero)
    ,(nl-canvas-native-blend--cmp 14 8 7 1)             ; low < 0
    ,(nl-canvas-native-blend--x 'vsubpd 6 15 8)
    ,(nl-canvas-native-blend--x 'vdivpd 6 15 6)
    ,@(nl-canvas-native-blend--clip)
    ,(nl-canvas-native-blend--load 7 'one)
    ,(nl-canvas-native-blend--cmp 14 7 9 1)             ; 1 < high
    ,(nl-canvas-native-blend--x 'vsubpd 6 7 15)
    ,(nl-canvas-native-blend--x 'vsubpd 7 9 15)
    ,(nl-canvas-native-blend--x 'vdivpd 6 6 7)
    ,@(nl-canvas-native-blend--clip)))

(defun nl-canvas-native-blend--mixed (mode)
  "Store the mixed colour of the non-separable MODE in the slots mix0 to mix2.
The source pixel is in r9, the destination pixel in rdi."
  (let* ((from-source (memq mode '(hue color)))
         (a (if from-source 'r9 'rdi))
         (b (if from-source 'rdi 'r9))
         (norm nl-canvas-native-blend--norm))
    `(,@(nl-canvas-native-blend--byte 0 norm a 16)
      ,@(nl-canvas-native-blend--byte 1 norm a 8)
      ,@(nl-canvas-native-blend--byte 2 norm a 0)
      ,@(nl-canvas-native-blend--byte 3 norm b 16)
      ,@(nl-canvas-native-blend--byte 4 norm b 8)
      ,@(nl-canvas-native-blend--byte 5 norm b 0)
      ;; The luminosity wanted is that of the backdrop, or of the source.
      ,@(if (eq mode 'saturation)
            (nl-canvas-native-blend--lum 15 0 1 2)
          (nl-canvas-native-blend--lum 15 3 4 5))
      ,@(when (memq mode '(hue saturation))
          `(,@(nl-canvas-native-blend--extreme 'vmaxpd 6 3 4 5)
            ,@(nl-canvas-native-blend--extreme 'vminpd 7 3 4 5)
            ,(nl-canvas-native-blend--x 'vsubpd 6 6 7)
            ,@(nl-canvas-native-blend--set-sat)))
      ,@(nl-canvas-native-blend--set-lum)
      ,(nl-canvas-native-blend--store 'mix0 0)
      ,(nl-canvas-native-blend--store 'mix1 1)
      ,(nl-canvas-native-blend--store 'mix2 2))))

;;;; The compositing kernel

(defun nl-canvas-native-blend--compute (mode hsl)
  "Blend r9 over rdi with MODE into r8; HSL says it is not separable."
  (let ((norm nl-canvas-native-blend--norm))
    `((mov rax r9) (shr rax 24) (vmovsd (x 8) (m rbp rax 8 ,(* 8 norm)))  ; sa
      (mov rax rdi) (shr rax 24) (vmovsd (x 9) (m rbp rax 8 ,(* 8 norm))) ; da
      ,(nl-canvas-native-blend--load 7 'one)
      ,(nl-canvas-native-blend--x 'vsubpd 10 7 8)
      ,(nl-canvas-native-blend--x 'vmulpd 10 9 10)
      ,(nl-canvas-native-blend--x 'vaddpd 10 8 10)      ; oa
      ,(nl-canvas-native-blend--x 'vsubpd 11 7 9)
      ,(nl-canvas-native-blend--x 'vmulpd 11 11 8)      ; (1-da)*sa
      ,(nl-canvas-native-blend--x 'vsubpd 12 7 8)
      ,(nl-canvas-native-blend--x 'vmulpd 12 12 9)      ; (1-sa)*da
      ,(nl-canvas-native-blend--x 'vmulpd 13 8 9)       ; sa*da
      ,@(and hsl (nl-canvas-native-blend--mixed mode))
      ,@(nl-canvas-native-blend--k 'vmulpd 3 10 'full)
      ,@(nl-canvas-native-blend--round)
      (shl rax 24) (mov r8 rax)
      ,@(cl-loop
         for shift in '(16 8 0)
         for slot in '(mix0 mix1 mix2)
         append
         `(,@(nl-canvas-native-blend--byte 0 norm 'r9 shift)
           ,@(nl-canvas-native-blend--byte 1 norm 'rdi shift)
           ,@(if hsl
                 (list (nl-canvas-native-blend--load 2 slot))
               (nl-canvas-native-blend--channel mode))
           ,(nl-canvas-native-blend--x 'vmulpd 3 11 0)
           ,(nl-canvas-native-blend--x 'vmulpd 4 12 1)
           ,(nl-canvas-native-blend--x 'vaddpd 3 3 4)
           ,(nl-canvas-native-blend--x 'vmulpd 4 13 2)
           ,(nl-canvas-native-blend--x 'vaddpd 3 3 4)
           ,(nl-canvas-native-blend--x 'vdivpd 3 3 10)
           ,@(nl-canvas-native-blend--k 'vmulpd 3 3 'full)
           ,@(nl-canvas-native-blend--round)
           ,@(and (> shift 0) `((shl rax ,shift)))
           (or r8 rax))))))

(defun nl-canvas-native-blend--program (mode hsl)
  "Combine a rectangle of a canvas with a layer by MODE.
Slots: 0 destination, 1 its row bytes, 2 pixels in a row, 3 rows, 4 source
address less destination address, 5 mask or 0, 6 its row bytes, 11 what slot
4 grows by in a row."
  (let ((p #'nl-canvas-native-blend--p)
        (round nl-canvas-native--rounding))
    `((push rbp) (push rbx) (push r12) (push r13) (push r14) (push r15)
      (mov rbp rdi)
      ;; The last pair of pixels in r14 and the result in r15; no pair with
      ;; a source that shows is zero.
      (xor32 r14 r14) (xor32 r15 r15)
      :row
      (mov rsi ,(funcall p 0)) (mov rbx ,(funcall p 2)) (mov r13 ,(funcall p 5))
      :pixel
      (movabs r10 255)
      (test r13 r13) (jz :full)
      (mov32 r10 (m r13)) (add r13 1) (and r10 255) (jz :next)
      :full
      (mov rax ,(funcall p 4)) (mov32 r9 (m rsi rax 1))
      (mov rax r9) (shr rax 24) (jz :next)
      (mov32 rdi (m rsi))
      (mov rax r9) (shl rax 32) (or rax rdi)
      (cmp rax r14) (jnz :compute)
      (mov r8 r15) (jmp :have)
      :compute
      (mov r14 rax)
      ,@(nl-canvas-native-blend--compute mode hsl)
      (mov r15 r8)
      :have
      (cmp r10 255) (jz :store)
      ;; The way r10/255 from rdi to r8, as the Porter-Duff kernel does.
      (movabs r11 255) (sub r11 r10)
      (mov rax rdi) (shr rax 24) (imul r11 rax)
      (mov r12 r8) (shr r12 24) (imul r12 r10)
      (mov rcx r11) (add rcx r12)
      (mov r9 r8) (xor32 r8 r8)
      (cmp rcx 128) (jl :store)
      (mov rax rcx) (add rax ,round)
      ,@(nl-canvas-native--div255)
      (shl rax 24) (mov r8 rax)
      ,@(nl-canvas-native--mix 'rdi 'r9 'r11 'r12 'l :store :store)
      :store (mov32 (m rsi) r8)
      :next
      (add rsi 4) (sub rbx 1) (jnz :pixel)
      (mov rax ,(funcall p 0)) (add rax ,(funcall p 1)) (mov ,(funcall p 0) rax)
      (mov rax ,(funcall p 4)) (add rax ,(funcall p 11)) (mov ,(funcall p 4) rax)
      (mov rax ,(funcall p 5)) (test rax rax) (jz :nomask)
      (add rax ,(funcall p 6)) (mov ,(funcall p 5) rax)
      :nomask
      (mov rax ,(funcall p 3)) (sub rax 1) (mov ,(funcall p 3) rax)
      (jnz :row)
      (pop r15) (pop r14) (pop r13) (pop r12) (pop rbx) (pop rbp)
      (xor32 rax rax) (ret))))

(defun nl-canvas-native--blend-separable-program (mode)
  (nl-canvas-native-blend--program mode nil))

(defun nl-canvas-native--blend-hsl-program (mode)
  (nl-canvas-native-blend--program mode t))

;;;; Compositing

(defun nl-canvas-native-blend--kernel-name (mode)
  (cond ((memq mode nl-canvas--separable-modes) (list 'blend-separable mode))
        ((memq mode nl-canvas-native-blend--hsl-modes) (list 'blend-hsl mode))))

(defun nl-canvas-native-blend--composite (canvas layer lx ly mode)
  "Blend LAYER with CANVAS as `nl-canvas--composite-cpu' does.
Return nil for the modes and arguments which this file does not handle."
  (let ((name (nl-canvas-native-blend--kernel-name mode)))
    (when (and name
               (not (eq canvas layer))
               (integerp lx) (integerp ly)
               (nl-canvas-native--ready-p name))
      (nl-canvas-native--with-state canvas state
        (let* ((st (nl-canvas--st canvas))
               (width (nl-canvas--canvas-width canvas))
               (height (nl-canvas--canvas-height canvas))
               (mask (nl-canvas--state-mask st))
               (bounds (nl-canvas--clip-bounds canvas))
               (lw (nl-canvas--canvas-width layer))
               (lh (nl-canvas--canvas-height layer))
               (left (max 0 (aref bounds 0) lx))
               (top (max 0 (aref bounds 1) ly))
               (right (min width (aref bounds 2) (+ lx lw)))
               (bottom (min height (aref bounds 3) (+ ly lh))))
          (when (and (< left right) (< top bottom))
            (let* ((from (nl-canvas-native--source-of layer))
                   (to (nl-canvas-native--upload canvas state))
                   (copy (and mask (nl-canvas-native--mask mask)))
                   (params (nl-canvas-native-blend--params))
                   (at (+ to (* 4 (+ (* top width) left))))
                   (source (+ from (* 4 (+ (* (- top ly) lw) (- left lx))))))
              (setf (nl-canvas-native--state-where state) 'native)
              (nl-canvas-native--set
               params at (* 4 width) (- right left) (- bottom top)
               (- source at) (if copy (+ copy (* top width) left) 0) width)
              (ptr-write-u64 params 88 (* 4 (- lw width)))
              (nl-canvas-native--call name params))))
        t))))

;;;; Colour filters

(defun nl-canvas-native--filter-matrix-program ()
  "Apply the matrix at m0 to the pixels at slot 0, slot 1 of them."
  (let ((p #'nl-canvas-native-blend--p)
        (m0 (cdr (assq 'm0 nl-canvas-native-blend--slots)))
        (ints nl-canvas-native-blend--ints))
    `((push rbp) (push r14) (push r15)
      (mov rbp rdi)
      (mov rsi ,(funcall p 0)) (mov rcx ,(funcall p 1))
      (xor32 r14 r14) (xor32 r15 r15)
      :pixel
      (mov32 r9 (m rsi))
      (mov rax r9) (shr rax 24) (jz :next)
      (cmp r9 r14) (jnz :compute)
      (mov r8 r15) (jmp :store)
      :compute
      (mov r14 r9)
      ,@(nl-canvas-native-blend--byte 0 ints 'r9 16)
      ,@(nl-canvas-native-blend--byte 1 ints 'r9 8)
      ,@(nl-canvas-native-blend--byte 2 ints 'r9 0)
      (mov r8 r9) (shr r8 24) (shl r8 24)
      ,@(cl-loop
         for shift in '(16 8 0)
         for row in '(0 3 6)
         append
         `(,@(nl-canvas-native-blend--k 'vmulpd 3 0 (+ m0 row))
           ,@(nl-canvas-native-blend--k 'vmulpd 4 1 (+ m0 row 1))
           ,(nl-canvas-native-blend--x 'vaddpd 3 3 4)
           ,@(nl-canvas-native-blend--k 'vmulpd 4 2 (+ m0 row 2))
           ,(nl-canvas-native-blend--x 'vaddpd 3 3 4)
           ,@(nl-canvas-native-blend--round)
           ,@(and (> shift 0) `((shl rax ,shift)))
           (or r8 rax)))
      (mov r15 r8)
      :store (mov32 (m rsi) r8)
      :next
      (add rsi 4) (sub rcx 1) (jnz :pixel)
      (pop r15) (pop r14) (pop rbp)
      (xor32 rax rax) (ret))))

(defun nl-canvas-native--filter-lookup-program ()
  "Replace alpha, red, green and blue of the pixels by their table entries."
  (let ((p #'nl-canvas-native-blend--p)
        (table (* 8 nl-canvas-native-blend--bytes)))
    `((push rbp)
      (mov rbp rdi)
      (mov rsi ,(funcall p 0)) (mov rcx ,(funcall p 1))
      :pixel
      (mov32 r9 (m rsi))
      (mov rax r9) (shr rax 24) (jz :next)
      (mov32 r8 (m rbp rax 4 ,table)) (shl r8 24)
      ,@(cl-loop
         for shift in '(16 8 0)
         for k from 1
         append
         `((mov rax r9) ,@(and (> shift 0) `((shr rax ,shift))) (and rax 255)
           (mov32 rdx (m rbp rax 4 ,(+ table (* 1024 k))))
           ,@(and (> shift 0) `((shl rdx ,shift))) (or r8 rdx)))
      (mov32 (m rsi) r8)
      :next
      (add rsi 4) (sub rcx 1) (jnz :pixel)
      (pop rbp)
      (xor32 rax rax) (ret))))

(defun nl-canvas-native-blend--small-p (v)
  "Non-nil when V is a number which the kernels can take."
  (and (numberp v) (< v 1e12) (> v -1e12)))

(defun nl-canvas-native-blend--run (layer kernel)
  "Run the filter KERNEL over the pixels of LAYER; the tables are written."
  (nl-canvas-native--with-state layer state
    (let ((pixels (nl-canvas-native--upload layer state))
          (params (nl-canvas-native-blend--params)))
      (nl-canvas-native--set params pixels
                             (* (nl-canvas--canvas-width layer)
                                (nl-canvas--canvas-height layer)))
      (setf (nl-canvas-native--state-where state) 'native)
      (nl-canvas-native--call kernel params)))
  t)

(defun nl-canvas-native-blend--table (k function)
  "Fill table K of the lookup kernel with FUNCTION of 0 to 255."
  (let ((params (nl-canvas-native-blend--params))
        (offset (+ (* 8 nl-canvas-native-blend--bytes) (* 1024 k))))
    (dotimes (c 256)
      (ptr-write-u32 params (+ offset (* 4 c)) (funcall function c)))))

(defun nl-canvas-native-blend--color (layer name v)
  "Apply the colour filter NAME with amount V as `nl-canvas--color-filter'."
  (when (nl-canvas-native-blend--small-p v)
    (cond
     ((memq name '(saturate grayscale sepia hue-rotate))
      (let ((matrix (nl-canvas--color-matrix name v)))
        (when (and (cl-every #'nl-canvas-native-blend--small-p matrix)
                   (nl-canvas-native--ready-p 'filter-matrix))
          (let ((params (nl-canvas-native-blend--params))
                (m0 (cdr (assq 'm0 nl-canvas-native-blend--slots))))
            (dotimes (i 9)
              (nl-ndarray-packed--poke params (+ m0 i)
                                       (float (aref matrix i)))))
          (nl-canvas-native-blend--run layer 'filter-matrix))))
     ((and (eq name 'opacity) (>= v 0) (<= v 1)
           (nl-canvas-native--ready-p 'filter-lookup))
      (nl-canvas-native-blend--table 0 (lambda (a) (round (* a v))))
      (dotimes (k 3)
        (nl-canvas-native-blend--table (1+ k) #'identity))
      (nl-canvas-native-blend--run layer 'filter-lookup))
     ((and (memq name '(brightness contrast invert))
           (nl-canvas-native--ready-p 'filter-lookup))
      (let ((table (make-vector 256 0)))
        (dotimes (c 256)
          (aset table c
                (max 0 (min 255 (round (cond ((eq name 'brightness) (* c v))
                                             ((eq name 'contrast)
                                              (+ (* (- c 127.5) v) 127.5))
                                             (t (+ (* 255 v)
                                                   (* c (- 1.0 (* 2 v)))))))))))
        (nl-canvas-native-blend--table 0 #'identity)
        (dotimes (k 3)
          (nl-canvas-native-blend--table (1+ k) (lambda (c) (aref table c)))))
      (nl-canvas-native-blend--run layer 'filter-lookup)))))

;;;; The drop-shadow filter

(defun nl-canvas-native-blend--drop-shadow (layer dx dy sigma color)
  "Put the shadow of LAYER under it, as `nl-canvas--apply-filters' does."
  (let ((st (nl-canvas--st layer)))
    (when (and (not (nl-canvas--state-mask st))
               (not (nl-canvas--state-bounds st))
               (nl-canvas-native--ready-p '(porter source-over))
               (nl-canvas-native--ready-p '(porter copy)))
      (cl-destructuring-bind (shadow x y)
          (nl-canvas--shadow-layer layer color dx dy sigma)
        (let ((under (nl-canvas-native--create
                      (nl-canvas--canvas-width layer)
                      (nl-canvas--canvas-height layer) 0)))
          (setf (nl-canvas--canvas-state under) (nl-canvas--state-make))
          (nl-canvas--composite under shadow x y 'source-over)
          (nl-canvas--composite under layer 0 0 'source-over)
          (nl-canvas--composite layer under 0 0 'copy)
          (nl-canvas-native-release under)
          (nl-canvas-native-release shadow)))
      t)))

(defun nl-canvas-native-blend--filter (layer name v)
  "Apply the filter NAME to the native canvas LAYER; nil leaves it to Lisp.
V is the amount of a colour filter, or (DX DY SIGMA COLOR) for `drop-shadow'."
  (if (eq name 'drop-shadow)
      (apply #'nl-canvas-native-blend--drop-shadow layer v)
    (nl-canvas-native-blend--color layer name v)))

(provide 'nl-canvas-native-blend)
;;; nl-canvas-native-blend.el ends here
