;;; nl-image-vp8-native.el --- Lossy WebP (VP8) in machine code -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The macroblocks of a VP8 key frame with the integer arithmetic of
;; nl-image-vp8.el, which reads the headers.  One kernel reads the modes and
;; the coefficients and rebuilds the planes, one runs the loop filters and one
;; converts to RGB.  `nl-image-vp8-native-picture' returns nil, having changed
;; nothing, when the kernels cannot be used.

;;; Code:

(require 'nl-image-common)
(require 'nl-image-native)
(require 'nl-image-vp8)

(declare-function ptr-read-bytes "ext:nelisp")
(declare-function ptr-write-bytes "ext:nelisp")
(declare-function ptr-write-u64 "ext:nelisp")

;;; The work area

(defconst nl-image-vp8-native--slots
  '((data . 0) (mbw . 8) (mbh . 16) (nparts . 24) (segp . 32) (skipp . 40)
    (segmented . 48) (absolute . 56) (level . 64) (deltap . 72) (ref0 . 80)
    (mode0 . 88) (yp . 96) (up . 104) (vp . 112) (ys . 120) (cs . 128)
    (filters . 136) (mx . 144) (my . 152) (nfiltered . 160) (segment . 168)
    (skip . 176) (ymode . 184) (uvmode . 192) (nonzero . 200) (blk . 208)
    (ctx . 216) (token . 224) (amodes . 232) (above . 240) (base . 248)
    ;; 256..615: the boolean decoders.
    (dc . 616) (ac . 624) (next . 632)
    ;; 640..863: factors and segment levels.
    (pos . 872) (cpos . 880) (i . 888) (pret . 896) (iret . 904) (catp . 912)
    (first . 920) (simple . 928) (sharp . 936) (interior . 944) (hev . 952)
    (mblimit . 960) (sublimit . 968) (filter . 976) (plane . 984) (j . 992)
    (size . 1000) (count . 1008) (limit . 1016)
    (along . 5640) (mbedge . 5648) (n . 5656) (stride . 5664) (origin . 5672)
    ;; Colour conversion.
    (width . 5680) (height . 5688) (ub . 5696) (vb . 5704) (out . 5712)
    (row . 5720) (near . 5728) (far . 5736) (k . 5744)))
(defconst nl-image-vp8-native--decoders 256)
(defconst nl-image-vp8-native--factors 640)
(defconst nl-image-vp8-native--seglevel 832)
(defconst nl-image-vp8-native--segprobs 864)
(defconst nl-image-vp8-native--norm-at 1024)
(defconst nl-image-vp8-native--bprobs 1280)
(defconst nl-image-vp8-native--probs 2200)
(defconst nl-image-vp8-native--bandsat 3264)
(defconst nl-image-vp8-native--zig 3288)
(defconst nl-image-vp8-native--cats 3312)
(defconst nl-image-vp8-native--left 3376)
(defconst nl-image-vp8-native--lmodes 3392)
(defconst nl-image-vp8-native--bmodes 3400)
(defconst nl-image-vp8-native--edgep 3424)
(defconst nl-image-vp8-native--tmp 3456)
(defconst nl-image-vp8-native--y2 3520)
(defconst nl-image-vp8-native--coef 3584)
(defconst nl-image-vp8-native--blocks 5120) ; 25 * (above left factor), 8 bytes each
(defconst nl-image-vp8-native--offs 5320)   ; 25 * coefficient offset, 2 bytes each
(defconst nl-image-vp8-native--bytes 8192)

;;; Program pieces

(defvar nl-image-vp8-native--labels 0)

(defun nl-image-vp8-native--label (name)
  (setq nl-image-vp8-native--labels (1+ nl-image-vp8-native--labels))
  (intern (format ":%s-%d" name nl-image-vp8-native--labels)))

(defun nl-image-vp8-native--s (name)
  (list 'm 'r15 nil 1 (cdr (assq name nl-image-vp8-native--slots))))

(defun nl-image-vp8-native--at (offset &optional index scale)
  (list 'm 'r15 index (or scale 1) offset))

(defconst nl-image-vp8-native--prologue
  '((push rbx) (push rbp) (push r12) (push r13) (push r14) (push r15) (mov r15 (m rdi))))
(defconst nl-image-vp8-native--epilogue
  '((pop r15) (pop r14) (pop r13) (pop r12) (pop rbp) (pop rbx) (ret)))

;; The boolean decoder: r8 value, r9 range, r10 count, r11 position, r12 the
;; data, r13 the address of the decoder's record.

(defun nl-image-vp8-native--load ()
  `((mov r8 (m r13)) (mov r9 (m r13 nil 1 8)) (mov r10 (m r13 nil 1 16))
    (mov r11 (m r13 nil 1 24)) (mov r12 ,(nl-image-vp8-native--s 'data))))

(defun nl-image-vp8-native--store ()
  '((mov (m r13) r8) (mov (m r13 nil 1 8) r9) (mov (m r13 nil 1 16) r10)
    (mov (m r13 nil 1 24) r11)))

(defun nl-image-vp8-native--bool (zero)
  "Read a boolean with the probability in rax.  Fall through on 1, jump to
ZERO on 0.  Uses rbx, rcx and rdx."
  (let ((top (nl-image-vp8-native--label "fill"))
        (ready (nl-image-vp8-native--label "ready"))
        (no (nl-image-vp8-native--label "no"))
        (yes (nl-image-vp8-native--label "yes")))
    `((cmp r10 0) (jge ,ready)
      ,top (cmp r10 24) (jge ,ready)
      (shl r8 8) (add r10 8)
      (cmp r11 (m r13 nil 1 32)) (jge ,top)
      (movzx8 rcx (m r12 r11)) (or r8 rcx) (add r11 1) (jmp ,top)
      ,ready
      (mov rdx r9) (sub rdx 1) (imul rdx rax) (shr rdx 8) (add rdx 1)
      (mov rcx r10) (mov rbx rdx) (shl rbx rcx)
      (cmp r8 rbx) (jl ,no)
      (sub r8 rbx) (sub r9 rdx)
      (movzx8 rcx (m r15 r9 1 ,nl-image-vp8-native--norm-at)) (shl r9 rcx) (sub r10 rcx)
      (jmp ,yes)
      ,no
      (mov r9 rdx)
      (movzx8 rcx (m r15 r9 1 ,nl-image-vp8-native--norm-at)) (shl r9 rcx) (sub r10 rcx)
      (jmp ,zero)
      ,yes)))

(defun nl-image-vp8-native--const (prob zero)
  `((movabs rax ,prob) ,@(nl-image-vp8-native--bool zero)))

(defun nl-image-vp8-native--mem (operand zero)
  `((movzx8 rax ,operand) ,@(nl-image-vp8-native--bool zero)))

;;; Modes

(defun nl-image-vp8-native--bmode ()
  "Read a subblock mode into rdi; r14 points to its nine probabilities."
  (let ((m (lambda (k zero) (nl-image-vp8-native--mem (list 'm 'r14 nil 1 k) zero)))
        (done (nl-image-vp8-native--label "bm"))
        (l (make-vector 12 nil)))
    (dotimes (i 12) (aset l i (nl-image-vp8-native--label "b")))
    `(,@(funcall m 0 (aref l 0))
      ,@(funcall m 1 (aref l 1))
      ,@(funcall m 2 (aref l 2))
      ,@(funcall m 3 (aref l 3))
      ,@(funcall m 6 (aref l 6))
      ,@(funcall m 7 (aref l 7))
      ,@(funcall m 8 (aref l 8))
      (movabs rdi 9) (jmp ,done)
      ,(aref l 8) (movabs rdi 8) (jmp ,done)
      ,(aref l 7) (movabs rdi 7) (jmp ,done)
      ,(aref l 6) (movabs rdi 4) (jmp ,done)
      ,(aref l 3)
      ,@(funcall m 4 (aref l 4))
      ,@(funcall m 5 (aref l 5))
      (movabs rdi 6) (jmp ,done)
      ,(aref l 5) (movabs rdi 5) (jmp ,done)
      ,(aref l 4) (movabs rdi 3) (jmp ,done)
      ,(aref l 2) (movabs rdi 2) (jmp ,done)
      ,(aref l 1) (movabs rdi 1) (jmp ,done)
      ,(aref l 0) (xor rdi rdi)
      ,done)))

(defun nl-image-vp8-native--modes ()
  (let ((s #'nl-image-vp8-native--s)
        (lmodes nl-image-vp8-native--lmodes)
        (seg nl-image-vp8-native--segprobs))
    `((lea r13 (m r15 nil 1 ,nl-image-vp8-native--decoders))
      ,@(nl-image-vp8-native--load)
      ;; Segment.
      (xor rax rax) (mov ,(funcall s 'segment) rax) (mov ,(funcall s 'skip) rax)
      (cmp ,(funcall s 'segp) 0) (jz :seg-done)
      ,@(nl-image-vp8-native--mem (nl-image-vp8-native--at seg) :seg-low)
      ,@(nl-image-vp8-native--mem (nl-image-vp8-native--at (+ seg 2)) :seg-2)
      (movabs rax 3) (mov ,(funcall s 'segment) rax) (jmp :seg-done)
      :seg-2 (movabs rax 2) (mov ,(funcall s 'segment) rax) (jmp :seg-done)
      :seg-low
      ,@(nl-image-vp8-native--mem (nl-image-vp8-native--at (+ seg 1)) :seg-done)
      (movabs rax 1) (mov ,(funcall s 'segment) rax)
      :seg-done
      (cmp ,(funcall s 'skipp) 0) (jl :skip-done)
      (mov rax ,(funcall s 'skipp))
      ,@(nl-image-vp8-native--bool :skip-done)
      (movabs rax 1) (mov ,(funcall s 'skip) rax)
      :skip-done
      ,@(nl-image-vp8-native--const 145 :y4)
      ,@(nl-image-vp8-native--const 156 :y01)
      ,@(nl-image-vp8-native--const 128 :y2)
      (movabs rdi 3) (jmp :yset)
      :y2 (movabs rdi 2) (jmp :yset)
      :y01
      ,@(nl-image-vp8-native--const 163 :y0)
      (movabs rdi 1) (jmp :yset)
      :y0 (xor rdi rdi) (jmp :yset)
      :y4 (movabs rdi 4)
      :yset
      (mov ,(funcall s 'ymode) rdi)
      (cmp rdi 4) (jnz :whole)
      (xor rsi rsi)
      :bmloop
      (mov rax ,(funcall s 'mx)) (shl rax 2) (mov rdx rsi) (and rdx 3) (add rax rdx)
      (mov rbx ,(funcall s 'amodes)) (movzx8 rax (m rbx rax)) ; above
      (lea rax (m rax rax 4)) (add rax rax)
      (mov rdx rsi) (shr rdx 2) (movzx8 rdx (m r15 rdx 1 ,lmodes)) (add rax rdx)
      (lea rax (m rax rax 8))
      (lea r14 (m r15 rax 1 ,nl-image-vp8-native--bprobs))
      ,@(nl-image-vp8-native--bmode)
      (mov rax rdi)
      (mov8 (m r15 rsi 1 ,nl-image-vp8-native--bmodes) rax)
      (mov rdx rsi) (shr rdx 2) (mov8 (m r15 rdx 1 ,lmodes) rax)
      (mov rbx ,(funcall s 'mx)) (shl rbx 2) (mov rdx rsi) (and rdx 3) (add rbx rdx)
      (add rbx ,(funcall s 'amodes)) (mov8 (m rbx) rax)
      (add rsi 1) (cmp rsi 16) (jl :bmloop)
      (jmp :uv)
      :whole
      ;; The subblock mode which stands for the whole one: 0 2 3 1.
      (movabs rax #x01030200) (mov rcx rdi) (shl rcx 3) (shr rax rcx) (and rax 255)
      (mov rbx ,(funcall s 'mx)) (shl rbx 2) (add rbx ,(funcall s 'amodes))
      (mov8 (m rbx) rax) (mov8 (m rbx nil 1 1) rax)
      (mov8 (m rbx nil 1 2) rax) (mov8 (m rbx nil 1 3) rax)
      (mov8 ,(nl-image-vp8-native--at lmodes) rax)
      (mov8 ,(nl-image-vp8-native--at (+ lmodes 1)) rax)
      (mov8 ,(nl-image-vp8-native--at (+ lmodes 2)) rax)
      (mov8 ,(nl-image-vp8-native--at (+ lmodes 3)) rax)
      :uv
      (xor rdi rdi)
      ,@(nl-image-vp8-native--const 142 :uvset)
      (movabs rdi 1)
      ,@(nl-image-vp8-native--const 114 :uvset)
      (movabs rdi 2)
      ,@(nl-image-vp8-native--const 183 :uvset)
      (movabs rdi 3)
      :uvset
      (mov ,(funcall s 'uvmode) rdi)
      ,@(nl-image-vp8-native--store))))

;;; Coefficients

(defun nl-image-vp8-native--p (next)
  "Set r14 to the probabilities for the index rdi and the context NEXT.
NEXT is a memory operand or nil for 0.  rbp is the base of the plane type."
  `((movzx8 rax (m r15 rdi 1 ,nl-image-vp8-native--bandsat))
    (lea r14 (m rax rax 4)) (lea r14 (m rax r14 2)) ; 11 * band
    (lea r14 (m r14 r14 2))                          ; 33 * band
    ,@(if next `((mov rax ,next) (lea rcx (m rax rax 4)) (lea rax (m rax rcx 2))
                 (add r14 rax)))
    (add r14 rbp)))

(defun nl-image-vp8-native--large ()
  "Read a magnitude above 1 into rsi; r14 points to the probabilities."
  (let ((p (lambda (k zero) (nl-image-vp8-native--mem (list 'm 'r14 nil 1 k) zero)))
        (catp (nl-image-vp8-native--s 'catp)))
    `(,@(funcall p 3 :small)
      ,@(funcall p 6 :mid)
      (xor rsi rsi)                     ; the category
      ,@(funcall p 8 :b1z)
      (movabs rsi 2)
      ,@(funcall p 10 :cat)
      (movabs rsi 3) (jmp :cat)
      :b1z
      ,@(funcall p 9 :cat)
      (movabs rsi 1)
      :cat
      (lea rax (m rsi rsi 2)) (shl rax 2)
      (lea rax (m r15 rax 1 ,nl-image-vp8-native--cats))
      (mov ,catp rax)
      (mov rcx rsi) (movabs rax 8) (shl rax rcx) (add rax 3)
      (mov ,(nl-image-vp8-native--s 'count) rax)
      (xor rsi rsi)
      :extra
      (mov rax ,catp) (movzx8 rax (m rax)) (test rax rax) (jz :extra-done)
      (add ,catp 1) (add rsi rsi)
      ,@(nl-image-vp8-native--bool :extra)
      (add rsi 1) (jmp :extra)
      :extra-done
      (add rsi ,(nl-image-vp8-native--s 'count)) (jmp :signed)
      :small
      ,@(funcall p 4 :two)
      (movabs rsi 3)
      ,@(funcall p 5 :signed)
      (movabs rsi 4) (jmp :signed)
      :two (movabs rsi 2) (jmp :signed)
      :mid
      ,@(funcall p 7 :five)
      (movabs rsi 7)
      ,@(nl-image-vp8-native--const 165 :low)
      (movabs rsi 9)
      :low
      ,@(nl-image-vp8-native--const 145 :signed)
      (add rsi 1) (jmp :signed)
      :five
      (movabs rsi 5)
      ,@(nl-image-vp8-native--const 159 :signed)
      (movabs rsi 6) (jmp :signed))))

(defun nl-image-vp8-native--block ()
  "Read the block whose number is in the slot blk; set rax when it has a token.
The slots base, dc, ac, ctx and first are set; rbp is the base of the type."
  (let ((s #'nl-image-vp8-native--s))
    `((mov rdi ,(funcall s 'first))
      ,@(nl-image-vp8-native--p (funcall s 'ctx))
      ,@(nl-image-vp8-native--mem '(m r14) :empty)
      :token
      (cmp rdi 16) (jge :full)
      ,@(nl-image-vp8-native--mem '(m r14 nil 1 1) :zero-token)
      (movabs rsi 1)
      (mov ,(funcall s 'next) rsi)
      ,@(nl-image-vp8-native--mem '(m r14 nil 1 2) :signed-one)
      (movabs rsi 2) (mov ,(funcall s 'next) rsi)
      ,@(nl-image-vp8-native--large)
      :signed-one (movabs rsi 1)
      :signed
      ,@(nl-image-vp8-native--const 128 :positive)
      (neg rsi)
      :positive
      (cmp rdi 0) (jg :use-ac)
      (imul rsi ,(funcall s 'dc)) (jmp :put)
      :use-ac (imul rsi ,(funcall s 'ac))
      :put
      (movzx8 rax (m r15 rdi 1 ,nl-image-vp8-native--zig))
      (mov rdx ,(funcall s 'base))
      (mov32 (m rdx rax 4) rsi)
      (add rdi 1)
      ,@(nl-image-vp8-native--p (funcall s 'next))
      (cmp rdi 16) (jge :full)
      ,@(nl-image-vp8-native--mem '(m r14) :full)
      (jmp :token)
      :zero-token
      (add rdi 1)
      ,@(nl-image-vp8-native--p nil)
      (jmp :token)
      :full (movabs rax 1) (jmp :block-done)
      :empty (xor rax rax)
      :block-done)))

(defun nl-image-vp8-native--wht ()
  "Inverse Walsh Hadamard transform of y2 into the DC places of coef."
  (let (out)
    (dotimes (i 4)
      (let ((in (lambda (k) (nl-image-vp8-native--at (+ nl-image-vp8-native--y2 (* 4 k)))))
            (tm (lambda (k) (nl-image-vp8-native--at (+ nl-image-vp8-native--tmp (* 4 k))))))
        (setq out
              (append
               out
               `((movsx32 rax ,(funcall in i)) (movsx32 rsi ,(funcall in (+ 12 i)))
                 (mov rdx rax) (add rax rsi) (sub rdx rsi) ; a, d
                 (movsx32 rbx ,(funcall in (+ 4 i))) (movsx32 rsi ,(funcall in (+ 8 i)))
                 (mov rcx rbx) (add rbx rsi) (sub rcx rsi) ; b, c
                 (mov rsi rax) (add rsi rbx) (mov32 ,(funcall tm i) rsi)
                 (mov rsi rcx) (add rsi rdx) (mov32 ,(funcall tm (+ 4 i)) rsi)
                 (sub rax rbx) (mov32 ,(funcall tm (+ 8 i)) rax)
                 (sub rdx rcx) (mov32 ,(funcall tm (+ 12 i)) rdx))))))
    (dotimes (i 4)
      (let* ((j (* 4 i))
             (tm (lambda (k) (nl-image-vp8-native--at (+ nl-image-vp8-native--tmp (* 4 (+ j k))))))
             (co (lambda (k) (nl-image-vp8-native--at
                              (+ nl-image-vp8-native--coef (* 4 16 (+ j k))))))
             (put (lambda (k) `((sar rsi 3) (mov32 ,(funcall co k) rsi)))))
        (setq out
              (append
               out
               `((movsx32 rax ,(funcall tm 0)) (movsx32 rsi ,(funcall tm 3))
                 (mov rdx rax) (add rax rsi) (add rax 3) ; a
                 (sub rdx rsi) (add rdx 3)               ; d
                 (movsx32 rbx ,(funcall tm 1)) (movsx32 rsi ,(funcall tm 2))
                 (mov rcx rbx) (add rbx rsi) (sub rcx rsi) ; b, c
                 (mov rsi rax) (add rsi rbx) ,@(funcall put 0)
                 (mov rsi rcx) (add rsi rdx) ,@(funcall put 1)
                 (mov rsi rax) (sub rsi rbx) ,@(funcall put 2)
                 (mov rsi rdx) (sub rsi rcx) ,@(funcall put 3))))))
    out))

(defun nl-image-vp8-native--coefficients ()
  (let ((s #'nl-image-vp8-native--s)
        (left nl-image-vp8-native--left)
        (blocks nl-image-vp8-native--blocks)
        (coef nl-image-vp8-native--coef))
    `((xor rax rax) (mov ,(funcall s 'nonzero) rax)
      (xor rcx rcx)
      :clear (mov (m r15 rcx 8 ,coef) rax) (add rcx 1) (cmp rcx 192) (jl :clear)
      (cmp ,(funcall s 'skip) 0) (jz :tokens)
      (movabs rcx 9) (cmp ,(funcall s 'ymode) 4) (jnz :sk) (movabs rcx 8)
      :sk
      (mov rbx ,(funcall s 'mx)) (lea rbx (m rbx rbx 8)) (add rbx ,(funcall s 'above))
      (xor rdx rdx)
      :skl (mov8 (m rbx rdx) rax) (mov8 (m r15 rdx 1 ,left) rax)
      (add rdx 1) (cmp rdx rcx) (jl :skl)
      (jmp :coef-done)
      :tokens
      (mov r13 ,(funcall s 'token))
      ,@(nl-image-vp8-native--load)
      (xor rax rax) (mov (m r15 nil 1 ,nl-image-vp8-native--y2) rax)
      ,@(let (z) (dotimes (i 7)
                   (push `(mov ,(nl-image-vp8-native--at (+ nl-image-vp8-native--y2 (* 8 (1+ i))))
                               rax)
                         z))
             z)
      (cmp ,(funcall s 'ymode) 4) (jnz :from0)
      (movabs rax 1)
      :from0 (mov ,(funcall s 'blk) rax)
      :blocks
      ;; type in rsi, first in rdi, base in rbx
      (mov rax ,(funcall s 'blk))
      (xor rdi rdi)
      (cmp rax 0) (jnz :not-y2)
      (movabs rsi 1) (lea rbx (m r15 nil 1 ,nl-image-vp8-native--y2)) (jmp :typed)
      :not-y2
      (movzx16 rbx (m r15 rax 2 ,nl-image-vp8-native--offs))
      (lea rbx (m r15 rbx 1 ,coef))
      (cmp rax 17) (jl :luma)
      (movabs rsi 2) (jmp :typed)
      :luma
      (movabs rsi 3) (cmp ,(funcall s 'ymode) 4) (jz :typed)
      (xor rsi rsi) (movabs rdi 1)
      :typed
      (mov ,(funcall s 'base) rbx) (mov ,(funcall s 'first) rdi)
      (movabs rbp 264) (imul rbp rsi) (add rbp r15) (add rbp ,nl-image-vp8-native--probs)
      ;; factors: segment * 48 + 8 * factor
      (movzx8 rcx (m r15 rax 8 ,(+ blocks 2)))
      (mov rdx ,(funcall s 'segment)) (lea rdx (m rdx rdx 2)) (shl rdx 1) (add rdx rcx)
      (mov rbx (m r15 rdx 8 ,nl-image-vp8-native--factors)) (mov ,(funcall s 'dc) rbx)
      (mov rbx (m r15 rdx 8 ,(+ nl-image-vp8-native--factors 8))) (mov ,(funcall s 'ac) rbx)
      ;; context
      (movzx8 rcx (m r15 rax 8 ,blocks))
      (mov rdx ,(funcall s 'mx)) (lea rdx (m rdx rdx 8)) (add rdx rcx)
      (add rdx ,(funcall s 'above)) (movzx8 rdx (m rdx))
      (movzx8 rcx (m r15 rax 8 ,(+ blocks 1)))
      (movzx8 rcx (m r15 rcx 1 ,left))
      (add rdx rcx) (mov ,(funcall s 'ctx) rdx)
      ,@(nl-image-vp8-native--block)
      (mov rdi ,(funcall s 'blk))
      (movzx8 rcx (m r15 rdi 8 ,blocks))
      (mov rdx ,(funcall s 'mx)) (lea rdx (m rdx rdx 8)) (add rdx rcx)
      (add rdx ,(funcall s 'above)) (mov8 (m rdx) rax)
      (movzx8 rcx (m r15 rdi 8 ,(+ blocks 1)))
      (mov8 (m r15 rcx 1 ,left) rax)
      (cmp rdi 0) (jz :after-y2)
      (or ,(funcall s 'nonzero) rax)
      (jmp :next-block)
      :after-y2
      ,@(nl-image-vp8-native--wht)
      ,@(let (z) (dotimes (i 16)
                   (push `(or rax ,(nl-image-vp8-native--at (+ coef (* 64 i)))) z))
             ;; The DC and the first AC coefficient, which is still zero.
             (cons '(xor rax rax) z))
      (test rax rax) (jz :next-block)
      (movabs rax 1) (mov ,(funcall s 'nonzero) rax)
      :next-block
      (add ,(funcall s 'blk) 1) (cmp ,(funcall s 'blk) 25) (jl :blocks)
      ,@(nl-image-vp8-native--store)
      :coef-done)))

;;; Transforms, prediction

(defun nl-image-vp8-native--clip (reg tmp)
  "Limit REG to 0..255; uses TMP."
  `((xor ,tmp ,tmp) (cmp ,reg 0) (cmovl ,reg ,tmp)
    (movabs ,tmp 255) (cmp ,reg ,tmp) (cmovg ,reg ,tmp)))

(defun nl-image-vp8-native--mul1 (dst src)
  `((movabs ,dst 20091) (imul ,dst ,src) (sar ,dst 16) (add ,dst ,src)))
(defun nl-image-vp8-native--mul2 (dst src)
  `((movabs ,dst 35468) (imul ,dst ,src) (sar ,dst 16)))

(defun nl-image-vp8-native--idct ()
  "Add the inverse DCT of the block at rsi to the pixels at rdi, stride rbp."
  (let ((tm (lambda (k) (nl-image-vp8-native--at (+ nl-image-vp8-native--tmp (* 4 k)))))
        (m1 #'nl-image-vp8-native--mul1)
        (m2 #'nl-image-vp8-native--mul2)
        out)
    (setq out `((mov rax (m rsi))
                ,@(let (z) (dotimes (i 7) (push `(or rax (m rsi nil 1 ,(* 8 (1+ i)))) z)) z)
                (test rax rax) (jz :idct-done)))
    (dotimes (i 4)
      (setq out
            (append
             out
             `((movsx32 r8 (m rsi nil 1 ,(* 4 i))) (movsx32 r9 (m rsi nil 1 ,(* 4 (+ 4 i))))
               (movsx32 r10 (m rsi nil 1 ,(* 4 (+ 8 i)))) (movsx32 r11 (m rsi nil 1 ,(* 4 (+ 12 i))))
               (mov rax r8) (add rax r10) (sub r8 r10)     ; a, b in r8
               ,@(funcall m2 'rbx 'r9) ,@(funcall m1 'rcx 'r11) (sub rbx rcx) ; c
               ,@(funcall m1 'rcx 'r9) ,@(funcall m2 'rdx 'r11) (add rcx rdx) ; d
               (mov rdx rax) (add rdx rcx) (mov32 ,(funcall tm i) rdx)
               (sub rax rcx) (mov32 ,(funcall tm (+ 12 i)) rax)
               (mov rdx r8) (add rdx rbx) (mov32 ,(funcall tm (+ 4 i)) rdx)
               (sub r8 rbx) (mov32 ,(funcall tm (+ 8 i)) r8)))))
    (setq out (append out '((mov r12 rdi))))
    (dotimes (row 4)
      (let* ((j (* 4 row))
             (pix (lambda (col reg)
                    `((movzx8 rdx (m r12 nil 1 ,col)) (sar ,reg 3) (add ,reg rdx)
                      ,@(nl-image-vp8-native--clip reg 'rdx)
                      (mov8 (m r12 nil 1 ,col) ,reg)))))
        (setq out
              (append
               out
               `((movsx32 r8 ,(funcall tm j)) (add r8 4) (movsx32 r9 ,(funcall tm (+ j 1)))
                 (movsx32 r10 ,(funcall tm (+ j 2))) (movsx32 r11 ,(funcall tm (+ j 3)))
                 (mov rax r8) (add rax r10) (sub r8 r10) ; a, b in r8
                 ,@(funcall m2 'rbx 'r9) ,@(funcall m1 'rcx 'r11) (sub rbx rcx) ; c
                 ,@(funcall m1 'rcx 'r9) ,@(funcall m2 'rdx 'r11) (add rcx rdx) ; d
                 (mov r9 rax) (add r9 rcx) (sub rax rcx)   ; a+d, a-d
                 (mov r10 r8) (add r10 rbx) (sub r8 rbx)   ; b+c, b-c
                 ,@(funcall pix 0 'r9) ,@(funcall pix 1 'r10)
                 ,@(funcall pix 2 'r8) ,@(funcall pix 3 'rax)
                 (add r12 rbp))))))
    (append out '(:idct-done))))

(defun nl-image-vp8-native--formula (mode r c)
  "How pixel R, C of a subblock of MODE 2 to 9 is made of the edge."
  (cond
   ((= mode 2) (list 'avg3 (+ 4 c) (+ 5 c) (+ 6 c)))
   ((= mode 3) (list 'avg3 (- 4 r) (- 3 r) (max 0 (- 2 r))))
   ((= mode 4) (let ((k (+ r c 5))) (list 'avg3 k (1+ k) (min 12 (+ k 2)))))
   ((= mode 5) (let ((k (+ (- 3 r) c))) (list 'avg3 k (+ k 1) (+ k 2))))
   ((= mode 6)
    (let ((z (- (* 2 c) r)))
      (cond ((>= z 0) (let ((k (+ 4 (- c (ash r -1)))))
                        (if (= (logand z 1) 0) (list 'avg2 k (1+ k)) (list 'avg3 (1- k) k (1+ k)))))
            ((= z -1) (list 'avg3 3 4 5))
            (t (let ((k (- 5 r))) (list 'avg3 (1- k) k (1+ k)))))))
   ((= mode 7)
    (let ((k (+ 5 c (ash r -1))))
      (cond ((and (= r 2) (= c 3)) (list 'avg3 9 10 11))
            ((and (= r 3) (= c 3)) (list 'avg3 10 11 12))
            ((= (logand r 1) 0) (list 'avg2 k (1+ k)))
            (t (list 'avg3 k (1+ k) (+ k 2))))))
   ((= mode 8)
    (let ((z (- (* 2 r) c)))
      (cond ((>= z 0) (let ((k (- 3 (- r (ash c -1)))))
                        (if (= (logand z 1) 0) (list 'avg2 k (1+ k)) (list 'avg3 k (1+ k) (+ k 2)))))
            ((= z -1) (list 'avg3 3 4 5))
            (t (let ((k (+ 3 c))) (list 'avg3 (1- k) k (1+ k)))))))
   (t
    (let ((z (+ c (* 2 r))))
      (cond ((> z 5) (list 'copy 0))
            ((= z 5) (list 'avg3 1 0 0))
            (t (let ((k (- 3 (ash z -1))))
                 (if (= (logand z 1) 0) (list 'avg2 k (1- k))
                   (list 'avg3 k (1- k) (- k 2))))))))))

(defun nl-image-vp8-native--predict4 ()
  "Fill the subblock at rdi, stride rbp, mode r8; rsi is above to the right."
  (let ((e (lambda (k) (nl-image-vp8-native--at (+ nl-image-vp8-native--edgep k))))
        out)
    (setq out '((mov r9 rdi) (sub r9 rbp)                  ; above
                (movzx8 rax (m r9 nil 1 -1))))
    (setq out (append out `((mov8 ,(funcall e 4) rax) (mov r10 rdi))))
    (dotimes (i 4)
      (setq out (append out `((movzx8 rax (m r10 nil 1 -1)) (mov8 ,(funcall e (- 3 i)) rax)
                              (add r10 rbp)
                              (movzx8 rax (m r9 nil 1 ,i)) (mov8 ,(funcall e (+ 5 i)) rax)
                              (movzx8 rax (m rsi nil 1 ,i)) (mov8 ,(funcall e (+ 9 i)) rax)))))
    (dotimes (m 9)
      (setq out (append out `((cmp r8 ,m) (jz ,(intern (format ":p4-%d" m)))))))
    (setq out (append out '((jmp :p4-9))))
    (dotimes (mode 10)
      (let ((code (list (intern (format ":p4-%d" mode)) )))
        (cond
         ((= mode 0)
          (setq code (append code `((movabs rax 4))))
          (dotimes (i 4)
            (setq code (append code `((movzx8 rdx ,(funcall e i)) (add rax rdx)
                                      (movzx8 rdx ,(funcall e (+ 5 i))) (add rax rdx)))))
          (setq code (append code '((shr rax 3))))))
        (dotimes (r 4)
          (dotimes (c 4)
            (setq code
                  (append
                   code
                   (cond
                    ((= mode 0) `((mov8 (m rdi nil 1 ,c) rax)))
                    ((= mode 1)
                     `((movzx8 rax ,(funcall e (- 3 r))) (movzx8 rdx ,(funcall e (+ 5 c)))
                       (add rax rdx) (movzx8 rdx ,(funcall e 4)) (sub rax rdx)
                       ,@(nl-image-vp8-native--clip 'rax 'rdx)
                       (mov8 (m rdi nil 1 ,c) rax)))
                    (t
                     (let ((f (nl-image-vp8-native--formula mode r c)))
                       (append
                        (pcase (car f)
                          ('copy `((movzx8 rax ,(funcall e (nth 1 f)))))
                          ('avg2 `((movzx8 rax ,(funcall e (nth 1 f)))
                                   (movzx8 rdx ,(funcall e (nth 2 f)))
                                   (add rax rdx) (add rax 1) (shr rax 1)))
                          (_ `((movzx8 rax ,(funcall e (nth 1 f)))
                               (movzx8 rdx ,(funcall e (nth 2 f)))
                               (add rax rdx) (add rax rdx)
                               (movzx8 rdx ,(funcall e (nth 3 f)))
                               (add rax rdx) (add rax 2) (shr rax 2))))
                        `((mov8 (m rdi nil 1 ,c) rax)))))))))
          (setq code (append code '((add rdi rbp)))))
        (setq out (append out code '((jmp :p4-done))))))
    (append out '(:p4-done))))

(defun nl-image-vp8-native--predict ()
  "Fill the block of size r8 at rdi, stride rbp, as mode r9 predicts it.
r10 is non-zero with a row above, r11 with a column to the left."
  `((mov rsi rdi) (sub rsi rbp)          ; above
    (cmp r9 1) (jz :pv) (cmp r9 2) (jz :ph) (cmp r9 3) (jz :ptm)
    ;; DC
    (xor rax rax) (movabs rcx 2) (cmp r8 16) (jnz :dcs) (movabs rcx 3)
    :dcs
    (cmp r10 0) (jz :noa)
    (xor rdx rdx)
    :sa (movzx8 rbx (m rsi rdx)) (add rax rbx) (add rdx 1) (cmp rdx r8) (jl :sa)
    (add rcx 1)
    :noa
    (cmp r11 0) (jz :nol)
    (xor rdx rdx) (mov rbx rdi)
    :sl (movzx8 r12 (m rbx nil 1 -1)) (add rax r12) (add rbx rbp) (add rdx 1)
    (cmp rdx r8) (jl :sl)
    (add rcx 1)
    :nol
    (mov rdx r10) (or rdx r11) (test rdx rdx) (jnz :have)
    (movabs rax 128) (jmp :dcfill)
    :have
    (movabs rdx 1) (shl rdx rcx) (shr rdx 1) (add rax rdx) (shr rax rcx)
    :dcfill
    (xor rdx rdx)
    :dy (xor rbx rbx)
    :dx (mov8 (m rdi rbx) rax) (add rbx 1) (cmp rbx r8) (jl :dx)
    (add rdi rbp) (add rdx 1) (cmp rdx r8) (jl :dy)
    (jmp :predicted)
    :pv
    (xor rdx rdx)
    :vy (xor rbx rbx)
    :vx (movzx8 rax (m rsi rbx)) (mov8 (m rdi rbx) rax) (add rbx 1) (cmp rbx r8) (jl :vx)
    (add rdi rbp) (add rdx 1) (cmp rdx r8) (jl :vy)
    (jmp :predicted)
    :ph
    (xor rdx rdx)
    :hy (xor rbx rbx) (movzx8 rax (m rdi nil 1 -1))
    :hx (mov8 (m rdi rbx) rax) (add rbx 1) (cmp rbx r8) (jl :hx)
    (add rdi rbp) (add rdx 1) (cmp rdx r8) (jl :hy)
    (jmp :predicted)
    :ptm
    (movzx8 r12 (m rsi nil 1 -1))        ; corner
    (xor rdx rdx)
    :ty (xor rbx rbx) (movzx8 r13 (m rdi nil 1 -1)) (sub r13 r12)
    :tx (movzx8 rax (m rsi rbx)) (add rax r13)
    ,@(nl-image-vp8-native--clip 'rax 'rcx)
    (mov8 (m rdi rbx) rax) (add rbx 1) (cmp rbx r8) (jl :tx)
    (add rdi rbp) (add rdx 1) (cmp rdx r8) (jl :ty)
    :predicted))

;;; The macroblocks

(defun nl-image-vp8-native--recon ()
  (let* ((s #'nl-image-vp8-native--s)
         (coef nl-image-vp8-native--coef)
         (whole (lambda (plane pos stride size mode ret)
                  `((mov rdi ,(funcall s pos)) (add rdi ,(funcall s plane))
                    (mov rbp ,(funcall s stride)) (movabs r8 ,size)
                    (mov r9 ,(funcall s mode))
                    (mov r10 ,(funcall s 'my)) (mov r11 ,(funcall s 'mx))
                    (movabs rax ,ret) (mov ,(funcall s 'pret) rax)
                    (jmp :predict))))
         ;; Block i (slot i) of a plane, its coefficients at block FIRST + i.
         (add (lambda (plane pos stride across first ret)
                `((mov rax ,(funcall s 'i))
                  (mov rsi rax) (add rsi ,first) (shl rsi 6)
                  (lea rsi (m r15 rsi 1 ,coef))
                  (mov rbp ,(funcall s stride))
                  (mov rdx rax) (shr rdx ,(if (= across 4) 2 1)) (imul rdx rbp) (shl rdx 2)
                  (mov rdi rax) (and rdi ,(1- across)) (shl rdi 2) (add rdi rdx)
                  (add rdi ,(funcall s pos)) (add rdi ,(funcall s plane))
                  (movabs rax ,ret) (mov ,(funcall s 'iret) rax)
                  (jmp :idct)))))
    `(;; pos = (1 + 16 my) ys + 16 mx + 1, likewise for chroma
      (mov rax ,(funcall s 'my)) (shl rax 4) (add rax 1) (imul rax ,(funcall s 'ys))
      (mov rdx ,(funcall s 'mx)) (shl rdx 4) (add rax rdx) (add rax 1)
      (mov ,(funcall s 'pos) rax)
      (mov rax ,(funcall s 'my)) (shl rax 3) (add rax 1) (imul rax ,(funcall s 'cs))
      (mov rdx ,(funcall s 'mx)) (shl rdx 3) (add rax rdx) (add rax 1)
      (mov ,(funcall s 'cpos) rax)
      (xor rax rax) (mov ,(funcall s 'i) rax)
      (cmp ,(funcall s 'ymode) 4) (jz :sub)
      ,@(funcall whole 'yp 'pos 'ys 16 'ymode 0)
      :pred-y
      (xor rax rax) (mov ,(funcall s 'i) rax)
      :iy ,@(funcall add 'yp 'pos 'ys 4 0 1)
      :iy-back (add ,(funcall s 'i) 1) (cmp ,(funcall s 'i) 16) (jl :iy)
      (jmp :chroma)
      :sub
      (mov rax ,(funcall s 'i))
      (mov rbp ,(funcall s 'ys))
      (mov rdx rax) (shr rdx 2) (imul rdx rbp) (shl rdx 2)
      (mov rdi rax) (and rdi 3) (shl rdi 2) (add rdi rdx)
      (add rdi ,(funcall s 'pos)) (add rdi ,(funcall s 'yp))
      ;; Above to the right; the right column borrows from the row above the
      ;; macroblock.
      (mov rsi rdi) (sub rsi rbp) (add rsi 4)
      (mov rdx rax) (and rdx 3) (cmp rdx 3) (jnz :own)
      (mov rsi ,(funcall s 'pos)) (add rsi ,(funcall s 'yp)) (sub rsi rbp) (add rsi 16)
      :own
      (movzx8 r8 (m r15 rax 1 ,nl-image-vp8-native--bmodes))
      (mov ,(funcall s 'origin) rdi)
      ,@(nl-image-vp8-native--predict4)
      (mov rax ,(funcall s 'i)) (shl rax 6) (lea rsi (m r15 rax 1 ,coef))
      (mov rdi ,(funcall s 'origin)) (mov rbp ,(funcall s 'ys))
      (xor rax rax) (mov ,(funcall s 'iret) rax)
      (jmp :idct)
      :sub-back
      (add ,(funcall s 'i) 1) (cmp ,(funcall s 'i) 16) (jl :sub)
      :chroma
      ,@(funcall whole 'up 'cpos 'cs 8 'uvmode 1)
      :pred-u
      ,@(funcall whole 'vp 'cpos 'cs 8 'uvmode 2)
      :pred-v
      (xor rax rax) (mov ,(funcall s 'i) rax)
      :ic ,@(funcall add 'up 'cpos 'cs 2 16 2)
      :iu-back ,@(funcall add 'vp 'cpos 'cs 2 20 3)
      :iv-back (add ,(funcall s 'i) 1) (cmp ,(funcall s 'i) 4) (jl :ic)
      (jmp :recon-done)
      :predict
      ,@(nl-image-vp8-native--predict)
      (cmp ,(funcall s 'pret) 0) (jz :pred-y)
      (cmp ,(funcall s 'pret) 1) (jz :pred-u)
      (jmp :pred-v)
      :idct
      ,@(nl-image-vp8-native--idct)
      (cmp ,(funcall s 'iret) 0) (jz :sub-back)
      (cmp ,(funcall s 'iret) 1) (jz :iy-back)
      (cmp ,(funcall s 'iret) 2) (jz :iu-back)
      (jmp :iv-back)
      :recon-done)))

(defun nl-image-vp8-native--strength ()
  (let ((s #'nl-image-vp8-native--s)
        (clamp '((xor rdx rdx) (cmp rax 0) (cmovl rax rdx)
                 (movabs rdx 63) (cmp rax rdx) (cmovg rax rdx))))
    `((mov rax ,(funcall s 'level))
      (cmp ,(funcall s 'segmented) 0) (jz :lclamp)
      (cmp ,(funcall s 'absolute) 0) (jz :lrel)
      (xor rax rax)
      :lrel
      (mov rdx ,(funcall s 'segment))
      (add rax (m r15 rdx 8 ,nl-image-vp8-native--seglevel))
      :lclamp ,@clamp
      (cmp ,(funcall s 'deltap) 0) (jz :lhave)
      (add rax ,(funcall s 'ref0))
      (cmp ,(funcall s 'ymode) 4) (jnz :nomode)
      (add rax ,(funcall s 'mode0))
      :nomode ,@clamp
      :lhave
      (cmp rax 0) (jle :lzero)
      (add ,(funcall s 'nfiltered) 1)
      (cmp ,(funcall s 'ymode) 4) (jz :inner)
      (cmp ,(funcall s 'nonzero) 0) (jz :lput)
      :inner (add rax 128) (jmp :lput)
      :lzero (xor rax rax)
      :lput
      (mov rdx ,(funcall s 'my)) (imul rdx ,(funcall s 'mbw)) (add rdx ,(funcall s 'mx))
      (add rdx ,(funcall s 'filters)) (mov8 (m rdx) rax))))

(defun nl-image-vp8-native--plane-init (slot stride rows)
  "Fill the plane at SLOT: 129, its first row 127."
  (let ((s #'nl-image-vp8-native--s)
        (a (nl-image-vp8-native--label "border"))
        (b (nl-image-vp8-native--label "fillp")))
    `((mov rdi ,(funcall s slot)) (mov rcx ,(funcall s stride))
      (xor rdx rdx) (movabs rax 127)
      ,a (mov8 (m rdi rdx) rax) (add rdx 1) (cmp rdx rcx) (jl ,a)
      (mov rbx ,(funcall s 'mbh)) (shl rbx ,rows) (add rbx 1) (imul rbx rcx)
      (movabs rax 129)
      ,b (mov8 (m rdi rdx) rax) (add rdx 1) (cmp rdx rbx) (jl ,b))))

(defun nl-image-native--vp8-decode-program ()
  (let ((s #'nl-image-vp8-native--s))
    (append
     nl-image-vp8-native--prologue
     (nl-image-vp8-native--plane-init 'yp 'ys 4)
     (nl-image-vp8-native--plane-init 'up 'cs 3)
     (nl-image-vp8-native--plane-init 'vp 'cs 3)
     `((mov r12 ,(funcall s 'data))
       (xor rax rax) (mov ,(funcall s 'my) rax) (mov ,(funcall s 'nfiltered) rax)
       (mov rdi ,(funcall s 'above)) (mov rcx ,(funcall s 'mbw)) (lea rcx (m rcx rcx 8))
       :za (mov8 (m rdi) rax) (add rdi 1) (sub rcx 1) (jnz :za)
       (mov rdi ,(funcall s 'amodes)) (mov rcx ,(funcall s 'mbw)) (shl rcx 2)
       :zm (mov8 (m rdi) rax) (add rdi 1) (sub rcx 1) (jnz :zm)
       :rows
       (xor rax rax)
       (mov ,(nl-image-vp8-native--at nl-image-vp8-native--left) rax)
       (mov8 ,(nl-image-vp8-native--at (+ nl-image-vp8-native--left 8)) 0)
       (mov32 ,(nl-image-vp8-native--at nl-image-vp8-native--lmodes) rax)
       (mov ,(funcall s 'mx) rax)
       ;; The partition of this row: my mod nparts.
       (mov rax ,(funcall s 'my)) (cqo) (mov rbx ,(funcall s 'nparts)) (idiv rbx)
       (add rdx 1) (lea rdx (m rdx rdx 4)) (shl rdx 3)
       (lea rdx (m r15 rdx 1 ,nl-image-vp8-native--decoders))
       (mov ,(funcall s 'token) rdx)
       :mbs)
     (nl-image-vp8-native--modes)
     (nl-image-vp8-native--coefficients)
     (nl-image-vp8-native--recon)
     (nl-image-vp8-native--strength)
     `((add ,(funcall s 'mx) 1)
       (mov rax ,(funcall s 'mx)) (cmp rax ,(funcall s 'mbw)) (jl :mbs)
       ;; Repeat the last pixel to the right for the next row's prediction.
       (add ,(funcall s 'my) 1)
       (mov rax ,(funcall s 'my)) (shl rax 4) (imul rax ,(funcall s 'ys))
       (mov rdx ,(funcall s 'mbw)) (shl rdx 4) (add rax rdx) (add rax ,(funcall s 'yp))
       (movzx8 rdx (m rax))
       (mov8 (m rax nil 1 1) rdx) (mov8 (m rax nil 1 2) rdx)
       (mov8 (m rax nil 1 3) rdx) (mov8 (m rax nil 1 4) rdx)
       (mov rax ,(funcall s 'my)) (cmp rax ,(funcall s 'mbh)) (jl :rows)
       (mov rax ,(funcall s 'nfiltered)))
     nl-image-vp8-native--epilogue)))

;;; Loop filters

(defun nl-image-vp8-native--limit127 (reg)
  "Limit REG to -128..127; uses rdx."
  `((movabs rdx -128) (cmp ,reg rdx) (cmovl ,reg rdx)
    (movabs rdx 127) (cmp ,reg rdx) (cmovg ,reg rdx)))

(defun nl-image-vp8-native--far (a b limit label)
  "Jump to LABEL when the absolute difference of A and B exceeds LIMIT."
  `((mov rax ,a) (sub rax ,b) (mov rdx rax) (neg rax) (cmovl rax rdx)
    (cmp rax ,limit) (jg ,label)))

(defun nl-image-vp8-native--u (reg memory)
  "Store the signed pixel REG, limited, at MEMORY."
  `((add ,reg 128) ,@(nl-image-vp8-native--clip reg 'rdx) (mov8 ,memory ,reg)))

(defun nl-image-vp8-native--edge ()
  "Filter the lines of one edge: rdi the first pixel after it, rsi the step
across, the slots along, count, limit, interior, hev and mbedge."
  (let* ((s #'nl-image-vp8-native--s)
         (c #'nl-image-vp8-native--limit127)
         (u #'nl-image-vp8-native--u)
         (ffar #'nl-image-vp8-native--far)
         (inner (funcall s 'interior))
         ;; p3..q3 as memory: rbx = rdi - 2 step, rcx = rdi + 2 step.
         (p3 '(m rbx r14 2)) (p2 '(m rbx r14 1)) (p1 '(m rdi r14 2)) (p0 '(m rdi r14 1))
         (q0 '(m rdi)) (q1 '(m rdi rsi 1)) (q2 '(m rdi rsi 2)) (q3 '(m rcx rsi 1))
         ;; a = c(((k w) + 63) >> 7), then q - a and p + a.
         (step (lambda (k q p qm pm)
                 `((movabs rax ,k) (imul rax rbp) (add rax 63) (sar rax 7)
                   ,@(funcall c 'rax)
                   (mov rbp rbp)
                   (sub ,q rax) ,@(funcall u q qm)
                   (add ,p rax) ,@(funcall u p pm)))))
    `((mov r14 rsi) (neg r14)
      :line
      (movzx8 r8 ,p1) (movzx8 r9 ,p0) (movzx8 r10 ,q0) (movzx8 r11 ,q1)
      (mov rax r9) (sub rax r10) (mov rdx rax) (neg rax) (cmovl rax rdx) (add rax rax)
      (mov rbx r8) (sub rbx r11) (mov rdx rbx) (neg rbx) (cmovl rbx rdx) (sar rbx 1)
      (add rax rbx) (cmp rax ,(funcall s 'limit)) (jg :skip-line)
      (cmp ,(funcall s 'simple) 0) (jz :normal)
      ;; Simple.
      (mov rax r8) (sub rax r11) ,@(funcall c 'rax)
      (mov rbx r10) (sub rbx r9) (lea rbx (m rbx rbx 2)) (add rax rbx) ,@(funcall c 'rax)
      (mov rbx rax) (add rbx 4) ,@(funcall c 'rbx) (sar rbx 3)
      (sub r10 rbx) ,@(nl-image-vp8-native--clip 'r10 'rdx) (mov8 ,q0 r10)
      (add rax 3) ,@(funcall c 'rax) (sar rax 3)
      (add r9 rax) ,@(nl-image-vp8-native--clip 'r9 'rdx) (mov8 ,p0 r9)
      (jmp :skip-line)
      :normal
      (lea rbx (m rdi r14 2)) (lea rcx (m rdi rsi 2))
      (movzx8 r12 ,p2) (movzx8 r13 ,q2)
      (movzx8 rbp ,p3)
      ,@(funcall ffar 'rbp 'r12 inner :skip-line)
      (movzx8 rbp ,q3)
      ,@(funcall ffar 'r12 'r8 inner :skip-line)
      ,@(funcall ffar 'r8 'r9 inner :skip-line)
      ,@(funcall ffar 'r11 'r10 inner :skip-line)
      ,@(funcall ffar 'r13 'r11 inner :skip-line)
      ,@(funcall ffar 'rbp 'r13 inner :skip-line)
      (sub r8 128) (sub r9 128) (sub r10 128) (sub r11 128) (sub r12 128) (sub r13 128)
      ;; high: |p1-p0| > hev or |q1-q0| > hev
      ,@(funcall ffar 'r8 'r9 (funcall s 'hev) :high)
      ,@(funcall ffar 'r11 'r10 (funcall s 'hev) :high)
      (cmp ,(funcall s 'mbedge) 0) (jz :inner-low)
      ;; Macroblock edge: w in rbp.
      (mov rbp r8) (sub rbp r11) ,@(funcall c 'rbp)
      (mov rax r10) (sub rax r9) (lea rax (m rax rax 2)) (add rbp rax) ,@(funcall c 'rbp)
      ,@(funcall step 27 'r10 'r9 q0 p0)
      ,@(funcall step 18 'r11 'r8 q1 p1)
      ,@(funcall step 9 'r13 'r12 q2 p2)
      (jmp :skip-line)
      :inner-low
      (mov rax r10) (sub rax r9) (lea rax (m rax rax 2)) ,@(funcall c 'rax)
      (mov rbx rax) (add rbx 3) ,@(funcall c 'rbx) (sar rbx 3)
      (add rax 4) ,@(funcall c 'rax) (sar rax 3)
      (sub r10 rax) ,@(funcall u 'r10 q0)
      (add r9 rbx) ,@(funcall u 'r9 p0)
      (add rax 1) (sar rax 1)
      (sub r11 rax) ,@(funcall u 'r11 q1)
      (add r8 rax) ,@(funcall u 'r8 p1)
      (jmp :skip-line)
      :high
      (mov rax r8) (sub rax r11) ,@(funcall c 'rax)
      (mov rbx r10) (sub rbx r9) (lea rbx (m rbx rbx 2)) (add rax rbx) ,@(funcall c 'rax)
      (mov rbx rax) (add rbx 3) ,@(funcall c 'rbx) (sar rbx 3)
      (add rax 4) ,@(funcall c 'rax) (sar rax 3)
      (sub r10 rax) ,@(funcall u 'r10 q0)
      (add r9 rbx) ,@(funcall u 'r9 p0)
      :skip-line
      (add rdi ,(funcall s 'along))
      (sub ,(funcall s 'count) 1) (jnz :line))))

(defun nl-image-native--vp8-filter-program ()
  (let ((s #'nl-image-vp8-native--s))
    (append
     nl-image-vp8-native--prologue
     `((xor rax rax) (mov ,(funcall s 'my) rax)
       :fy (xor rax rax) (mov ,(funcall s 'mx) rax)
       :fx
       (mov rax ,(funcall s 'my)) (imul rax ,(funcall s 'mbw)) (add rax ,(funcall s 'mx))
       (add rax ,(funcall s 'filters)) (movzx8 rax (m rax))
       (test rax rax) (jz :fnext)
       (mov ,(funcall s 'filter) rax)
       (and rax 63) (mov rbx rax)        ; level
       ;; interior
       (mov rcx ,(funcall s 'sharp)) (cmp rcx 0) (jle :ii)
       (cmp rcx 4) (jg :sh2)
       (shr rax 1) (jmp :shd)
       :sh2 (shr rax 2)
       :shd
       (movabs rdx 9) (sub rdx rcx) (cmp rax rdx) (cmovg rax rdx)
       :ii
       (movabs rdx 1) (cmp rax rdx) (cmovl rax rdx)
       (mov ,(funcall s 'interior) rax)
       (xor rdx rdx) (cmp rbx 15) (jl :hv) (movabs rdx 1) (cmp rbx 40) (jl :hv) (movabs rdx 2)
       :hv (mov ,(funcall s 'hev) rdx)
       (mov rdx rbx) (add rdx rdx) (add rdx rax) (mov ,(funcall s 'sublimit) rdx)
       (add rdx 4) (mov ,(funcall s 'mblimit) rdx)
       (xor rax rax) (mov ,(funcall s 'plane) rax)
       :planes
       (xor rax rax) (mov ,(funcall s 'j) rax)
       :edges
       ;; size, stride and origin of the plane
       (mov rax ,(funcall s 'plane))
       (movabs rcx 16) (mov rdx ,(funcall s 'ys)) (mov rbx ,(funcall s 'yp))
       (cmp rax 0) (jz :pl)
       (movabs rcx 8) (mov rdx ,(funcall s 'cs)) (mov rbx ,(funcall s 'up))
       (cmp rax 1) (jz :pl)
       (mov rbx ,(funcall s 'vp))
       :pl
       (mov ,(funcall s 'size) rcx) (mov ,(funcall s 'stride) rdx)
       ;; pos = (my size + 1) stride + mx size + 1
       (mov rax ,(funcall s 'my)) (imul rax rcx) (add rax 1) (imul rax rdx)
       (mov rsi ,(funcall s 'mx)) (imul rsi rcx) (add rax rsi) (add rax 1) (add rax rbx)
       (mov rdi rax)
       (mov ,(funcall s 'count) rcx)
       (mov rax ,(funcall s 'j)) (cmp rax 4) (jge :horizontal)
       ;; Edges crossed from left to right: step 1, along the stride.
       (movabs rsi 1) (mov ,(funcall s 'along) rdx)
       (cmp rax 0) (jnz :vinner)
       (cmp ,(funcall s 'mx) 0) (jz :enext)
       (jmp :mbedge)
       :vinner
       (shl rax 2) (cmp rax rcx) (jge :enext) (add rdi rax)
       (jmp :subedge)
       :horizontal
       (mov rsi rdx) (movabs rbx 1) (mov ,(funcall s 'along) rbx)
       (cmp rax 4) (jnz :hinner)
       (cmp ,(funcall s 'my) 0) (jz :enext)
       (jmp :mbedge)
       :hinner
       (sub rax 4) (shl rax 2) (cmp rax rcx) (jge :enext) (imul rax rdx) (add rdi rax)
       :subedge
       (mov rax ,(funcall s 'filter)) (cmp rax 128) (jl :enext)
       (mov rax ,(funcall s 'sublimit)) (mov ,(funcall s 'limit) rax)
       (xor rax rax) (mov ,(funcall s 'mbedge) rax)
       (jmp :go)
       :mbedge
       (mov rax ,(funcall s 'mblimit)) (mov ,(funcall s 'limit) rax)
       (movabs rax 1) (mov ,(funcall s 'mbedge) rax)
       :go)
     (nl-image-vp8-native--edge)
     `(:enext
       (add ,(funcall s 'j) 1) (cmp ,(funcall s 'j) 8) (jl :edges)
       (add ,(funcall s 'plane) 1)
       (cmp ,(funcall s 'simple) 0) (jnz :fnext)
       (cmp ,(funcall s 'plane) 3) (jl :planes)
       :fnext
       (add ,(funcall s 'mx) 1)
       (mov rax ,(funcall s 'mx)) (cmp rax ,(funcall s 'mbw)) (jl :fx)
       (add ,(funcall s 'my) 1)
       (mov rax ,(funcall s 'my)) (cmp rax ,(funcall s 'mbh)) (jl :fy)
       (xor rax rax))
     nl-image-vp8-native--epilogue)))

;;; Colour

(defun nl-image-vp8-native--upsample (slot out)
  "Fill the row at OUT from the chroma plane at SLOT, rows near and far."
  (let ((s #'nl-image-vp8-native--s)
        (top (nl-image-vp8-native--label "ux"))
        (end (nl-image-vp8-native--label "uend"))
        (done (nl-image-vp8-native--label "udone")))
    `((mov rsi ,(funcall s 'near)) (add rsi ,(funcall s slot))
      (mov rdi ,(funcall s 'far)) (add rdi ,(funcall s slot))
      (mov rbx ,(funcall s out))
      (movzx8 r8 (m rsi)) (movzx8 r9 (m rdi)) ; tl, l
      (lea rax (m r8 r8 2)) (add rax r9) (add rax 2) (shr rax 2) (mov8 (m rbx) rax)
      (movabs r10 1)
      (mov r11 ,(funcall s 'width)) (sub r11 1) (shr r11 1) ; last
      ,top (cmp r10 r11) (jg ,end)
      (movzx8 r12 (m rsi r10)) (movzx8 r13 (m rdi r10)) ; u, c
      (mov rax r8) (add rax r12) (add rax r9) (add rax r13) (add rax 8) ; avg
      (mov rcx r12) (add rcx r9) (add rcx rcx) (add rcx rax) (shr rcx 3)
      (add rcx r8) (shr rcx 1)
      (lea rdx (m rbx r10 2)) (mov8 (m rdx nil 1 -1) rcx)
      (mov rcx r8) (add rcx r13) (add rcx rcx) (add rcx rax) (shr rcx 3)
      (add rcx r12) (shr rcx 1)
      (mov8 (m rdx) rcx)
      (mov r8 r12) (mov r9 r13) (add r10 1) (jmp ,top)
      ,end
      (mov rcx ,(funcall s 'width)) (mov rdx rcx) (and rdx 1) (test rdx rdx) (jnz ,done)
      (lea rax (m r8 r8 2)) (add rax r9) (add rax 2) (shr rax 2)
      (add rbx rcx) (mov8 (m rbx nil 1 -1) rax)
      ,done)))

(defun nl-image-native--vp8-rgba-program ()
  (let ((s #'nl-image-vp8-native--s)
        (clip (lambda (disp)
                (let ((low (nl-image-vp8-native--label "low"))
                      (high (nl-image-vp8-native--label "high"))
                      (put (nl-image-vp8-native--label "put")))
                  `((cmp rax 0) (jl ,low) (cmp rax 16383) (jg ,high)
                    (shr rax 6) (jmp ,put)
                    ,low (xor rax rax) (jmp ,put)
                    ,high (movabs rax 255)
                    ,put (mov8 (m rdi nil 1 ,disp) rax))))))
    (append
     nl-image-vp8-native--prologue
     `((xor rax rax) (mov ,(funcall s 'row) rax)
       :y
       (mov rax ,(funcall s 'row)) (mov rdx rax) (add rdx 1) (shr rdx 1) ; k
       (mov rbx rdx)                     ; near
       (mov rcx rax) (and rcx 1) (test rcx rcx) (jz :even)
       (sub rbx 1)
       ;; odd row: far = k < ch ? k : near
       (mov rsi ,(funcall s 'height)) (add rsi 1) (shr rsi 1)
       (mov rdi rbx) (cmp rdx rsi) (cmovl rdi rdx) (jmp :nf)
       :even
       (xor rdi rdi) (test rax rax) (jz :nf)
       (mov rdi rdx) (sub rdi 1)
       :nf
       (add rbx 1) (imul rbx ,(funcall s 'cs)) (add rbx 1) (mov ,(funcall s 'near) rbx)
       (add rdi 1) (imul rdi ,(funcall s 'cs)) (add rdi 1) (mov ,(funcall s 'far) rdi))
     (nl-image-vp8-native--upsample 'up 'ub)
     (nl-image-vp8-native--upsample 'vp 'vb)
     `((mov rsi ,(funcall s 'row)) (add rsi 1) (imul rsi ,(funcall s 'ys)) (add rsi 1)
       (add rsi ,(funcall s 'yp))
       (mov rdi ,(funcall s 'row)) (imul rdi ,(funcall s 'width)) (shl rdi 2)
       (add rdi ,(funcall s 'out))
       (mov r8 ,(funcall s 'ub)) (mov r9 ,(funcall s 'vb))
       (xor r10 r10)
       :x
       (movzx8 r11 (m rsi r10)) (movabs rax 19077) (imul r11 rax) (shr r11 8) ; l
       (movzx8 r12 (m r8 r10)) (movzx8 r13 (m r9 r10))                         ; u, v
       (movabs rax 26149) (imul rax r13) (shr rax 8) (add rax r11) (add rax -14234)
       ,@(funcall clip 0)
       (movabs rax 6419) (imul rax r12) (shr rax 8) (mov rbx r11) (sub rbx rax)
       (movabs rax 13320) (imul rax r13) (shr rax 8) (sub rbx rax)
       (mov rax rbx) (add rax 8708)
       ,@(funcall clip 1)
       (movabs rax 33050) (imul rax r12) (shr rax 8) (add rax r11) (add rax -17685)
       ,@(funcall clip 2)
       (mov8 (m rdi nil 1 3) 255)
       (add rdi 4) (add r10 1) (cmp r10 ,(funcall s 'width)) (jl :x)
       (add ,(funcall s 'row) 1)
       (mov rax ,(funcall s 'row)) (cmp rax ,(funcall s 'height)) (jl :y)
       (xor rax rax))
     nl-image-vp8-native--epilogue)))

;;; Driving the kernels

(defconst nl-image-vp8-native--kernels '(vp8-decode vp8-filter vp8-rgba))
(defvar nl-image-vp8-native--usable 'unknown)

(defun nl-image-vp8-native-p ()
  "Non-nil when all kernels of the lossy decoder can be used."
  (and (nl-image-native-p)
       (progn
         (when (eq nl-image-vp8-native--usable 'unknown)
           (setq nl-image-vp8-native--usable
                 (condition-case nil
                     (progn (mapc #'nl-image-native--kernel nl-image-vp8-native--kernels) t)
                   (error nil))))
         nl-image-vp8-native--usable)))

(defun nl-image-vp8-native--bytes (address sequence)
  "Write the numbers of SEQUENCE as bytes at ADDRESS."
  (ptr-write-bytes address (apply #'unibyte-string
                                  (mapcar (lambda (v) (logand v 255)) (append sequence nil)))))

(defun nl-image-vp8-native--put (work name value)
  (ptr-write-u64 work (cdr (assq name nl-image-vp8-native--slots)) value))

(defun nl-image-vp8-native--tables (w)
  "Write the constant tables into the work area at W."
  (nl-image-vp8-native--bytes (+ w nl-image-vp8-native--norm-at) nl-image-vp8--norm)
  (nl-image-vp8-native--bytes (+ w nl-image-vp8-native--bprobs) nl-image-vp8--bmode-probs)
  (nl-image-vp8-native--bytes (+ w nl-image-vp8-native--bandsat) nl-image-vp8--bands)
  (nl-image-vp8-native--bytes (+ w nl-image-vp8-native--zig) nl-image-vp8--zigzag)
  (dotimes (cat 4)
    (let ((row (append (aref nl-image-vp8--cat-probs cat) nil)))
      (nl-image-vp8-native--bytes (+ w nl-image-vp8-native--cats (* 12 cat))
                                  (append row (make-list (- 12 (length row)) 0)))))
  ;; Block 0 is Y2, then 16 of luma and 8 of chroma.
  (dotimes (blk 25)
    (let* ((i (- blk 17))
           (entry (cond ((= blk 0) (list 8 8 2))
                        ((< blk 17) (list (% (1- blk) 4) (/ (1- blk) 4) 0))
                        (t (list (+ 4 (* 2 (/ i 4)) (% i 2))
                                 (+ 4 (* 2 (/ i 4)) (% (/ i 2) 2)) 4))))
           (offset (if (= blk 0) 0 (* 64 (1- blk)))))
      (nl-image-vp8-native--bytes (+ w nl-image-vp8-native--blocks (* 8 blk)) entry)
      (nl-image-vp8-native--bytes (+ w nl-image-vp8-native--offs (* 2 blk))
                                  (list offset (ash offset -8))))))

(defun nl-image-vp8-native--bounded-p (d data)
  "Non-nil when the window of the boolean decoder D stays within its range.
A partition which starts with the byte 255 puts the window outside; it then
grows without bound in Lisp, which 64 bits cannot follow."
  (let ((value (nl-image-vp8--bool-value d))
        (range (nl-image-vp8--bool-range d))
        (count (nl-image-vp8--bool-count d))
        (pos (nl-image-vp8--bool-pos d)))
    (if (= count -8)
        (not (and (< pos (nl-image-vp8--bool-end d)) (= (aref data pos) 255)))
      (if (>= count 0)
          (< value (ash range count))
        (< (ash value (- count)) range)))))

(defun nl-image-vp8-native-picture (f data)
  "Return the picture of the frame F read from DATA, or nil.
F is what `nl-image-vp8--header' returns.  The work is accounted as by
`nl-image-vp8--decode-planes' and `nl-image-vp8--rgba'."
  (let* ((decoders (cons (nl-image-vp8--frame-modes f)
                         (append (nl-image-vp8--frame-parts f) nil)))
         (low (apply #'min (mapcar #'nl-image-vp8--bool-pos decoders)))
         (high (apply #'max (mapcar #'nl-image-vp8--bool-end decoders))))
    (when (and (nl-image-vp8-native-p)
               (<= 0 low) (<= low high) (<= high (length data))
               (not (memq nil (mapcar (lambda (d) (nl-image-vp8-native--bounded-p d data))
                                      decoders))))
      (let* ((width (nl-image-vp8--frame-width f))
             (height (nl-image-vp8--frame-height f))
             (mbw (nl-image-vp8--frame-mbw f))
             (mbh (nl-image-vp8--frame-mbh f))
             (ys (+ (* mbw 16) 5))
             (cs (+ (* mbw 8) 1)))
        (nl-image--spend (* mbh mbw 1500))
        (let ((w (nl-image-native--buffer 'vp8-work nl-image-vp8-native--bytes))
              (bytes (nl-image-native--buffer 'vp8-data (max 1 (- high low))))
              (above (nl-image-native--buffer 'vp8-above (* 13 mbw)))
              (yp (nl-image-native--buffer 'vp8-y (* ys (1+ (* mbh 16)))))
              (up (nl-image-native--buffer 'vp8-u (* cs (1+ (* mbh 8)))))
              (vp (nl-image-native--buffer 'vp8-v (* cs (1+ (* mbh 8)))))
              (filters (nl-image-native--buffer 'vp8-filters (* mbw mbh)))
              (seg (nl-image-vp8--frame-segment-probs f))
              (k 0))
          (ptr-write-bytes bytes (substring data low high))
          (nl-image-vp8-native--tables w)
          (nl-image-vp8-native--bytes (+ w nl-image-vp8-native--probs)
                                      (nl-image-vp8--frame-probs f))
          (when seg
            (nl-image-vp8-native--bytes (+ w nl-image-vp8-native--segprobs) seg))
          (dolist (d decoders)
            (let ((at (+ w nl-image-vp8-native--decoders (* 40 k))))
              (ptr-write-u64 at 0 (nl-image-vp8--bool-value d))
              (ptr-write-u64 at 8 (nl-image-vp8--bool-range d))
              (ptr-write-u64 at 16 (nl-image-vp8--bool-count d))
              (ptr-write-u64 at 24 (- (nl-image-vp8--bool-pos d) low))
              (ptr-write-u64 at 32 (- (nl-image-vp8--bool-end d) low)))
            (setq k (1+ k)))
          (dotimes (s 4)
            (dotimes (i 6)
              (ptr-write-u64 w (+ nl-image-vp8-native--factors (* 48 s) (* 8 i))
                             (aref (aref (nl-image-vp8--frame-factors f) s) i)))
            (ptr-write-u64 w (+ nl-image-vp8-native--seglevel (* 8 s))
                           (aref (nl-image-vp8--frame-segment-level f) s)))
          (dolist (slot (list (cons 'data bytes) (cons 'mbw mbw) (cons 'mbh mbh)
                              (cons 'nparts (length (nl-image-vp8--frame-parts f)))
                              (cons 'segp (if seg 1 0))
                              (cons 'skipp (or (nl-image-vp8--frame-skip-prob f) -1))
                              (cons 'segmented (if (nl-image-vp8--frame-segmented f) 1 0))
                              (cons 'absolute (if (nl-image-vp8--frame-absolute f) 1 0))
                              (cons 'level (nl-image-vp8--frame-level f))
                              (cons 'deltap (if (nl-image-vp8--frame-delta-p f) 1 0))
                              (cons 'ref0 (aref (nl-image-vp8--frame-ref-delta f) 0))
                              (cons 'mode0 (aref (nl-image-vp8--frame-mode-delta f) 0))
                              (cons 'sharp (nl-image-vp8--frame-sharpness f))
                              (cons 'simple (if (nl-image-vp8--frame-simple f) 1 0))
                              (cons 'yp yp) (cons 'up up) (cons 'vp vp)
                              (cons 'ys ys) (cons 'cs cs) (cons 'filters filters)
                              (cons 'above above) (cons 'amodes (+ above (* 9 mbw)))
                              (cons 'width width) (cons 'height height)))
            (nl-image-vp8-native--put w (car slot) (cdr slot)))
          (let ((filtered (nl-image-native--call 'vp8-decode w)))
            (nl-image--spend (* filtered 500))
            (when (> filtered 0)
              (nl-image-native--call 'vp8-filter w)))
          (nl-image--spend (* 2 width height))
          (let* ((n (* 4 width height))
                 (out (nl-image-native--buffer 'vp8-rgba n))
                 (rows (nl-image-native--buffer 'vp8-rows (* 2 (+ width 1)))))
            (nl-image-vp8-native--put w 'out out)
            (nl-image-vp8-native--put w 'ub rows)
            (nl-image-vp8-native--put w 'vb (+ rows width 1))
            (nl-image-native--call 'vp8-rgba w)
            (nl-image--make-picture width height (vconcat (ptr-read-bytes out n)))))))))

(provide 'nl-image-vp8-native)
;;; nl-image-vp8-native.el ends here
