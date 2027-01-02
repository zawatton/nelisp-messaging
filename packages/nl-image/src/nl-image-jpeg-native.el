;;; nl-image-jpeg-native.el --- Machine code for the JPEG decoder -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The entropy decoding of a scan, the inverse DCT, the upsampling and the
;; colour conversion of nl-image-jpeg.el in x86-64 machine code, with the same
;; integer arithmetic.  The markers are still read by the Lisp code, which is
;; also the reference and the way for GNU Emacs.
;;
;; nl-image-jpeg.el calls `nl-image-jpeg-native-scan' and
;; `nl-image-jpeg-native-output'.  A state is handled by machine code from its
;; first scan on, or not at all.  The coefficients of every block are kept
;; (32 bit) and transformed at the end, also for sequential files.  A block
;; with a coefficient too large for 64 bit arithmetic, which only damaged
;; files have, is transformed by `nl-image-jpeg--idct'.
;;
;; The functions named nl-image-native--jpeg-*-program make the kernels for
;; `nl-image-native--kernel'.

;;; Code:

(require 'nl-image-common)
(require 'nl-image-native)
(eval-when-compile (require 'nl-image-jpeg))

(declare-function nl-image-jpeg--colorspace "nl-image-jpeg")
(declare-function nl-image-jpeg--idct "nl-image-jpeg")
(declare-function nl-image-jpeg--mcus "nl-image-jpeg")
(declare-function nl-image-jpeg--output "nl-image-jpeg")
(declare-function ptr-read-bytes "ext:nelisp")
(declare-function ptr-read-u32 "ext:nelisp")
(declare-function ptr-read-u64 "ext:nelisp")
(declare-function ptr-write-bytes "ext:nelisp")
(declare-function ptr-write-u32 "ext:nelisp")
(declare-function ptr-write-u64 "ext:nelisp")
(declare-function ptr-write-u8 "ext:nelisp")

;;;; Writing kernels

(defvar nl-image-jpeg-native--labels 0 "Count for `nl-image-jpeg-native--label'.")

(defun nl-image-jpeg-native--label (name)
  "Return a fresh label called NAME."
  (setq nl-image-jpeg-native--labels (1+ nl-image-jpeg-native--labels))
  (intern (format ":%s-%d" name nl-image-jpeg-native--labels)))

(defconst nl-image-jpeg-native--save
  '((push rbx) (push rbp) (push r12) (push r13) (push r14) (push r15)
    (mov rbp rdi)))

(defconst nl-image-jpeg-native--restore
  '((pop r15) (pop r14) (pop r13) (pop r12) (pop rbp) (pop rbx) (ret)))

(defun nl-image-jpeg-native--p (offset)
  "The parameter at OFFSET, as a memory operand."
  (list 'm 'rbp nil 1 offset))

;;;; Memory

(defun nl-image-native--jpeg-zero-program ()
  ;; 0 address, 8 number of 32 bit words.
  `((mov rax (m rdi)) (mov rcx (m rdi nil 1 8)) (xor32 rdx rdx)
    :loop (cmp rcx 0) (jle :done)
    (mov32 (m rax) rdx) (add rax 4) (sub rcx 1) (jmp :loop)
    :done (xor32 rax rax) (ret)))

;;;; Entropy decoding

;; Parameters of the scan kernels.
;;   0 data       8 length    16 position   24 MCUs        32 across
;;  40 components 48 ss       56 se         64 al          72 restart
;;  80 left       88 MCU      96 hit       104 mx         112 eobrun
;; 120 natural   128 p1      136 m1        144 my         152 ci
;; 160 j         168 run     176 new       184 eob
;; and for component i of the scan at 256+64i:
;;   0 coefficients  8 bw  16 ch  24 cv  32 blocks  40 DC table  48 AC table
;;  56 prediction
;; A Huffman table: 0 look (512 16 bit), 1024 maxcode (17 32 bit),
;; 1092 offset (17 32 bit), 1160 number of symbols, 1168 symbols.
;; r12 = buf, r13 = cnt, r14 = position, r15 = data, rbx = length,
;; r8 = block, r9 = k, r10 = table, r11 = component.

(defun nl-image-jpeg-native--fill ()
  "As `nl-image-jpeg--fill'; changes rax and rcx."
  (let ((loop (nl-image-jpeg-native--label "fill"))
        (append (nl-image-jpeg-native--label "append"))
        (adv (nl-image-jpeg-native--label "advance"))
        (marker (nl-image-jpeg-native--label "marker"))
        (done (nl-image-jpeg-native--label "filled")))
    `(,loop
      (cmp r13 32) (jg ,done)
      (xor32 rax rax)
      (mov rcx (m rbp nil 1 96)) (cmp rcx 0) (jnz ,append)
      (cmp r14 rbx) (jge ,marker)
      (movzx8 rax (m r15 r14))
      (cmp rax 255) (jnz ,adv)
      (lea rcx (m r14 nil 1 1)) (cmp rcx rbx) (jge ,marker)
      (movzx8 rcx (m r15 r14 1 1)) (test rcx rcx) (jnz ,marker)
      (add r14 2) (jmp ,append)
      ,adv (add r14 1) (jmp ,append)
      ,marker (mov8 (m rbp nil 1 96) 1) (xor32 rax rax)
      ,append
      (shl r12 24) (shr r12 16) (or r12 rax) (add r13 8)
      (jmp ,loop)
      ,done)))

(defun nl-image-jpeg-native--symbol (table)
  "Read a symbol with the table at the parameter offset TABLE of r11 to rax.
Changes rcx, rdx, rsi and r10."
  (let ((long (nl-image-jpeg-native--label "long"))
        (next (nl-image-jpeg-native--label "longer"))
        (done (nl-image-jpeg-native--label "symbol")))
    `(,@(nl-image-jpeg-native--fill)
      (mov r10 (m r11 nil 1 ,table))
      (lea rcx (m r13 nil 1 -9)) (mov rax r12) (shr rax rcx) (and rax 511)
      (movzx16 rax (m r10 rax 2))
      (test rax rax) (jz ,long)
      (mov rcx rax) (shr rcx 8) (sub r13 rcx) (and rax 255) (jmp ,done)
      ,long
      (xor32 rdx rdx) (add rdx 10)
      ,next
      (cmp rdx 16) (jg :bad-huffman)
      (mov rcx r13) (sub rcx rdx) (mov rax r12) (shr rax rcx)
      (mov rcx rdx) (xor32 rsi rsi) (add rsi 1) (shl rsi rcx) (sub rsi 1)
      (and rax rsi)
      (movsx32 rsi (m r10 rdx 4 1024))
      (cmp rax rsi)
      (jle ,(nl-image-jpeg-native--label-for long "found"))
      (add rdx 1) (jmp ,next)
      ,(nl-image-jpeg-native--label-for long "found")
      (movsx32 rsi (m r10 rdx 4 1092)) (add rax rsi)
      (cmp rax (m r10 nil 1 1160)) (jae :bad-huffman)
      (movzx8 rax (m r10 rax 1 1168))
      (sub r13 rdx)
      ,done)))

(defun nl-image-jpeg-native--label-for (label suffix)
  "Return the label LABEL with SUFFIX, the same at each call."
  (intern (concat (symbol-name label) "-" suffix)))

(defun nl-image-jpeg-native--bits ()
  "Read rdi bits (1 to 16, after a fill) to rax.  Changes rcx, rdx and rsi."
  `((sub r13 rdi) (mov rcx r13) (mov rax r12) (shr rax rcx)
    (mov rcx rdi) (xor32 rsi rsi) (add rsi 1) (shl rsi rcx)
    (lea rdx (m rsi nil 1 -1)) (and rax rdx)))

(defun nl-image-jpeg-native--extend ()
  "As `nl-image-jpeg--extend' of rdi bits, to rax."
  (let ((done (nl-image-jpeg-native--label "positive")))
    `(,@(nl-image-jpeg-native--bits)
      (shr rsi 1) (cmp rax rsi) (jge ,done) (sub rax rdx) ,done)))

(defun nl-image-jpeg-native--bit ()
  "Read one bit to rax.  Changes rcx."
  '((sub r13 1) (mov rcx r13) (mov rax r12) (shr rax rcx) (and rax 1)))

(defun nl-image-jpeg-native--dc-value ()
  "Read a DC difference and add it to the prediction; the result is in rax."
  (let ((zero (nl-image-jpeg-native--label "dczero"))
        (add (nl-image-jpeg-native--label "dcadd")))
    `(,@(nl-image-jpeg-native--symbol 40)
      (test rax rax) (jz ,zero)
      (cmp rax 16) (jg :bad-dc)
      (mov rdi rax)
      ,@(nl-image-jpeg-native--extend)
      (jmp ,add)
      ,zero (xor32 rax rax)
      ,add
      (add rax (m r11 nil 1 56)) (movsx16 rax rax)
      (mov (m r11 nil 1 56) rax))))

(defun nl-image-jpeg-native--store (k)
  "Store eax at the natural position of the coefficient K of the block r8."
  `((mov rdx (m rbp nil 1 120)) (movzx8 rcx (m rdx ,k))
    (mov32 (m r8 rcx 4) rax)))

(defun nl-image-jpeg-native--sequential ()
  (let ((loop (nl-image-jpeg-native--label "ac"))
        (zero (nl-image-jpeg-native--label "run"))
        (end (nl-image-jpeg-native--label "eob"))
        (skip (nl-image-jpeg-native--label "past"))
        (done (nl-image-jpeg-native--label "block")))
    `((xor32 rax rax)
      ,@(let (z)
          (dotimes (i 32)
            (push (list 'mov (list 'm 'r8 nil 1 (* 8 i)) 'rax) z))
          z)
      ,@(nl-image-jpeg-native--dc-value)
      (mov32 (m r8) rax)
      (xor32 r9 r9) (add r9 1)
      ,loop
      (cmp r9 64) (jge ,done)
      ,@(nl-image-jpeg-native--symbol 48)
      (mov rdi rax) (and rdi 15) (mov r10 rax) (shr r10 4)
      (test rdi rdi) (jz ,zero)
      ,@(nl-image-jpeg-native--extend)
      (add r9 r10) (cmp r9 64) (jge ,skip)
      ,@(nl-image-jpeg-native--store 'r9)
      ,skip (add r9 1) (jmp ,loop)
      ,zero
      (cmp r10 15) (jnz ,end)
      (add r9 16) (jmp ,loop)
      ,end
      ,done)))

(defun nl-image-jpeg-native--dc-first ()
  `(,@(nl-image-jpeg-native--dc-value)
    (mov rcx (m rbp nil 1 64)) (shl rax rcx) (movsx16 rax rax)
    (mov32 (m r8) rax)))

(defun nl-image-jpeg-native--dc-refine ()
  (let ((done (nl-image-jpeg-native--label "nobit")))
    `(,@(nl-image-jpeg-native--fill)
      ,@(nl-image-jpeg-native--bit)
      (test rax rax) (jz ,done)
      (movsx32 rax (m r8)) (mov rcx (m rbp nil 1 64))
      (xor32 rdx rdx) (add rdx 1) (shl rdx rcx) (or rax rdx)
      (mov32 (m r8) rax)
      ,done)))

(defun nl-image-jpeg-native--ac-first ()
  (let ((decode (nl-image-jpeg-native--label "decode"))
        (loop (nl-image-jpeg-native--label "ac"))
        (zero (nl-image-jpeg-native--label "run"))
        (end (nl-image-jpeg-native--label "eobrun"))
        (nobits (nl-image-jpeg-native--label "plain"))
        (skip (nl-image-jpeg-native--label "past"))
        (done (nl-image-jpeg-native--label "block")))
    `((mov rax (m rbp nil 1 112)) (test rax rax) (jz ,decode)
      (sub rax 1) (mov (m rbp nil 1 112) rax) (jmp ,done)
      ,decode
      (mov r9 (m rbp nil 1 48))
      ,loop
      (cmp r9 (m rbp nil 1 56)) (jg ,done)
      ,@(nl-image-jpeg-native--symbol 48)
      (mov rdi rax) (and rdi 15) (mov r10 rax) (shr r10 4)
      (test rdi rdi) (jz ,zero)
      ,@(nl-image-jpeg-native--extend)
      (add r9 r10) (cmp r9 64) (jge ,skip)
      (mov rcx (m rbp nil 1 64)) (shl rax rcx) (movsx16 rax rax)
      ,@(nl-image-jpeg-native--store 'r9)
      ,skip (add r9 1) (jmp ,loop)
      ,zero
      (cmp r10 15) (jnz ,end)
      (add r9 16) (jmp ,loop)
      ,end
      (mov rcx r10) (xor32 rax rax) (add rax 1) (shl rax rcx)
      (mov (m rbp nil 1 168) rax)
      (test r10 r10) (jz ,nobits)
      ,@(nl-image-jpeg-native--fill)
      (mov rdi r10)
      ,@(nl-image-jpeg-native--bits)
      (add rax (m rbp nil 1 168)) (mov (m rbp nil 1 168) rax)
      ,nobits
      (mov rax (m rbp nil 1 168)) (sub rax 1) (mov (m rbp nil 1 112) rax)
      ,done)))

(defun nl-image-jpeg-native--correct ()
  "Correct the nonzero coefficient rax at r8+4*rdi with one more bit."
  (let ((negative (nl-image-jpeg-native--label "negative"))
        (add (nl-image-jpeg-native--label "add"))
        (done (nl-image-jpeg-native--label "kept")))
    `((mov rsi rax)
      ,@(nl-image-jpeg-native--fill)
      ,@(nl-image-jpeg-native--bit)
      (test rax rax) (jz ,done)
      (mov rax rsi) (and rax (m rbp nil 1 128)) (test rax rax) (jnz ,done)
      (test rsi rsi) (js ,negative)
      (add rsi (m rbp nil 1 128)) (jmp ,add)
      ,negative (add rsi (m rbp nil 1 136))
      ,add (mov32 (m r8 rdi 4) rsi)
      ,done)))

(defun nl-image-jpeg-native--ac-refine ()
  (let ((loop (nl-image-jpeg-native--label "symbols"))
        (zero (nl-image-jpeg-native--label "nonew"))
        (minus (nl-image-jpeg-native--label "minus"))
        (over (nl-image-jpeg-native--label "over"))
        (noextra (nl-image-jpeg-native--label "noextra"))
        (zeros (nl-image-jpeg-native--label "zeros"))
        (isnew (nl-image-jpeg-native--label "nonzero"))
        (next (nl-image-jpeg-native--label "next"))
        (place (nl-image-jpeg-native--label "place"))
        (nostore (nl-image-jpeg-native--label "nostore"))
        (tail (nl-image-jpeg-native--label "tail"))
        (rest (nl-image-jpeg-native--label "rest"))
        (skip (nl-image-jpeg-native--label "skip"))
        (last (nl-image-jpeg-native--label "last"))
        (done (nl-image-jpeg-native--label "block")))
    `((mov r9 (m rbp nil 1 48))
      (mov rax (m rbp nil 1 112)) (test rax rax) (jnz ,tail)
      (xor32 rax rax) (mov (m rbp nil 1 184) rax)
      ,loop
      (mov rax (m rbp nil 1 184)) (test rax rax) (jnz ,tail)
      (cmp r9 (m rbp nil 1 56)) (jg ,tail)
      ,@(nl-image-jpeg-native--symbol 48)
      (mov rdi rax) (and rdi 15) (shr rax 4) (mov (m rbp nil 1 168) rax)
      (xor32 rax rax) (mov (m rbp nil 1 176) rax)
      (test rdi rdi) (jz ,zero)
      ,@(nl-image-jpeg-native--bit)
      (test rax rax) (jz ,minus)
      (mov rax (m rbp nil 1 128)) (mov (m rbp nil 1 176) rax) (jmp ,zeros)
      ,minus
      (mov rax (m rbp nil 1 136)) (mov (m rbp nil 1 176) rax) (jmp ,zeros)
      ,zero
      (mov rax (m rbp nil 1 168)) (cmp rax 15) (jz ,zeros)
      (mov rcx rax) (xor32 rax rax) (add rax 1) (shl rax rcx)
      (mov (m rbp nil 1 112) rax) (mov8 (m rbp nil 1 184) 1)
      (test rcx rcx) (jz ,noextra)
      ,@(nl-image-jpeg-native--fill)
      (mov rdi (m rbp nil 1 168))
      ,@(nl-image-jpeg-native--bits)
      (add rax (m rbp nil 1 112)) (mov (m rbp nil 1 112) rax)
      ,noextra
      (jmp ,loop)
      ;; Pass over the run of zeros, correcting the coefficients already set.
      ,zeros
      (cmp r9 (m rbp nil 1 56)) (jg ,place)
      (mov rdx (m rbp nil 1 120)) (movzx8 rdi (m rdx r9))
      (movsx32 rax (m r8 rdi 4))
      (test rax rax) (jz ,isnew)
      ,@(nl-image-jpeg-native--correct)
      (jmp ,next)
      ,isnew
      (mov rax (m rbp nil 1 168)) (sub rax 1) (mov (m rbp nil 1 168) rax)
      (test rax rax) (js ,place)
      ,next (add r9 1) (jmp ,zeros)
      ,place
      (mov rax (m rbp nil 1 176)) (test rax rax) (jz ,nostore)
      (cmp r9 64) (jge ,nostore)
      ,@(nl-image-jpeg-native--store 'r9)
      ,nostore (add r9 1) (jmp ,loop)
      ,tail
      (mov rax (m rbp nil 1 112)) (test rax rax) (jz ,done)
      ,rest
      (cmp r9 (m rbp nil 1 56)) (jg ,last)
      (mov rdx (m rbp nil 1 120)) (movzx8 rdi (m rdx r9))
      (movsx32 rax (m r8 rdi 4))
      (test rax rax) (jz ,skip)
      ,@(nl-image-jpeg-native--correct)
      ,skip (add r9 1) (jmp ,rest)
      ,last
      (mov rax (m rbp nil 1 112)) (sub rax 1) (mov (m rbp nil 1 112) rax)
      ,over
      ,done)))

(defun nl-image-jpeg-native--restart ()
  "As `nl-image-jpeg--restart', with the predictions of all four records."
  `((mov rax (m rbp nil 1 72)) (cmp rax 0) (jle :no-restart)
    (mov rax (m rbp nil 1 80)) (cmp rax 0) (jnz :count)
    (mov rsi r14)
    :seek
    (lea rax (m rsi nil 1 1)) (cmp rax rbx) (jge :no-marker)
    (movzx8 rax (m r15 rsi)) (cmp rax 255) (jnz :seek-1)
    (movzx8 rax (m r15 rsi 1 1))
    (cmp rax 255) (jz :seek-1)
    (cmp rax 0) (jz :seek-2)
    (cmp rax #xd0) (jl :no-marker)
    (cmp rax #xd7) (jg :no-marker)
    (lea r14 (m rsi nil 1 2))
    (xor32 rax rax) (mov (m rbp nil 1 96) rax) (jmp :restarted)
    :seek-1 (add rsi 1) (jmp :seek)
    :seek-2 (add rsi 2) (jmp :seek)
    :no-marker (mov8 (m rbp nil 1 96) 1)
    :restarted
    (xor32 r12 r12) (xor32 r13 r13)
    (xor32 rax rax) (mov (m rbp nil 1 112) rax)
    (mov (m rbp nil 1 312) rax) (mov (m rbp nil 1 376) rax)
    (mov (m rbp nil 1 440) rax) (mov (m rbp nil 1 504) rax)
    (mov rax (m rbp nil 1 72)) (mov (m rbp nil 1 80) rax)
    :count
    (mov rax (m rbp nil 1 80)) (sub rax 1) (mov (m rbp nil 1 80) rax)
    :no-restart))

(defun nl-image-jpeg-native--mcu-loop (body)
  "The kernel which runs BODY for every block of the scan."
  `(,@nl-image-jpeg-native--save
    (mov r15 (m rbp)) (mov rbx (m rbp nil 1 8)) (mov r14 (m rbp nil 1 16))
    (xor32 r12 r12) (xor32 r13 r13)
    :mcu
    (mov rax (m rbp nil 1 88)) (cmp rax (m rbp nil 1 24)) (jge :finished)
    ,@(nl-image-jpeg-native--restart)
    (mov rax (m rbp nil 1 88)) (cqo) (mov rcx (m rbp nil 1 32)) (idiv rcx)
    (mov (m rbp nil 1 104) rdx) (mov (m rbp nil 1 144) rax)
    (xor32 rax rax) (mov (m rbp nil 1 152) rax)
    :component
    (mov rax (m rbp nil 1 152)) (cmp rax (m rbp nil 1 40)) (jge :next-mcu)
    (shl rax 6) (lea r11 (m rbp rax 1 256))
    (xor32 rax rax) (mov (m rbp nil 1 160) rax)
    :block
    (mov rax (m r11 nil 1 16)) (imul rax (m r11 nil 1 24))
    (cmp (m rbp nil 1 160) rax) (jge :next-component)
    (mov rax (m rbp nil 1 160)) (cqo) (mov rcx (m r11 nil 1 16)) (idiv rcx)
    ;; rax = j / ch, rdx = j % ch
    (mov rcx (m rbp nil 1 144)) (imul rcx (m r11 nil 1 24)) (add rcx rax)
    (imul rcx (m r11 nil 1 8))
    (mov rax (m rbp nil 1 104)) (imul rax (m r11 nil 1 16)) (add rax rdx)
    (add rax rcx)
    (cmp rax (m r11 nil 1 32)) (jae :bad-block)
    (shl rax 8) (mov r8 (m r11)) (add r8 rax)
    ,@body
    (mov rax (m rbp nil 1 160)) (add rax 1) (mov (m rbp nil 1 160) rax)
    (jmp :block)
    :next-component
    (mov rax (m rbp nil 1 152)) (add rax 1) (mov (m rbp nil 1 152) rax)
    (jmp :component)
    :next-mcu
    (mov rax (m rbp nil 1 88)) (add rax 1) (mov (m rbp nil 1 88) rax)
    (jmp :mcu)
    :finished (mov (m rbp nil 1 16) r14) (xor32 rax rax) (jmp :return)
    :bad-huffman (xor32 rax rax) (add rax 1) (jmp :return)
    :bad-dc (xor32 rax rax) (add rax 2) (jmp :return)
    :bad-block (xor32 rax rax) (add rax 3)
    :return
    ,@nl-image-jpeg-native--restore))

(defun nl-image-native--jpeg-sequential-program ()
  (nl-image-jpeg-native--mcu-loop (nl-image-jpeg-native--sequential)))
(defun nl-image-native--jpeg-dc-first-program ()
  (nl-image-jpeg-native--mcu-loop (nl-image-jpeg-native--dc-first)))
(defun nl-image-native--jpeg-dc-refine-program ()
  (nl-image-jpeg-native--mcu-loop (nl-image-jpeg-native--dc-refine)))
(defun nl-image-native--jpeg-ac-first-program ()
  (nl-image-jpeg-native--mcu-loop (nl-image-jpeg-native--ac-first)))
(defun nl-image-native--jpeg-ac-refine-program ()
  (nl-image-jpeg-native--mcu-loop (nl-image-jpeg-native--ac-refine)))

;;;; Inverse DCT

;; 0 coefficients, 8 quantisation (64 32 bit), 16 plane, 24 bw, 32 blocks,
;; 40 next block, 48 row or column, 56 output position, 64 stride,
;; 128 the inputs x0..x7, 192 y1, 200 y2, 208 constants,
;; 512 ws (64 64 bit), 1024 the range table (1024 bytes).
;; Returns the number of blocks, or the block with a coefficient outside
;; 2^19, which the caller transforms.

(defconst nl-image-jpeg-native--constants
  '(4433 -15137 6270 -7373 -20995 9633 -16069 -3196 2446 16819 25172 12299))

(defun nl-image-jpeg-native--times (register constant)
  "Multiply REGISTER by CONSTANT."
  (let ((i 0) (c nl-image-jpeg-native--constants))
    (while (/= (car c) constant)
      (setq c (cdr c) i (1+ i)))
    (list 'imul register (nl-image-jpeg-native--p (+ 208 (* 8 i))))))

(defun nl-image-jpeg-native--pass (round shift emit)
  "One pass over x0..x7, adding ROUND and shifting by SHIFT.
EMIT is called with the output number and the register holding it."
  (cl-flet ((x (i) (nl-image-jpeg-native--p (+ 128 (* 8 i))))
            (times (r c) (nl-image-jpeg-native--times r c))
            (out (k r) `((sar ,r ,shift) ,@(funcall emit k r))))
    `((mov rax ,(x 2)) (add rax ,(x 6)) ,(times 'rax 4433)
      (mov rcx ,(x 6)) ,(times 'rcx -15137) (add rcx rax)
      (mov rdx ,(x 2)) ,(times 'rdx 6270) (add rdx rax)
      (mov rsi ,(x 0)) (add rsi ,(x 4)) (shl rsi 13)
      (mov rdi ,(x 0)) (sub rdi ,(x 4)) (shl rdi 13)
      (mov r8 rsi) (add r8 rdx) (add r8 ,round)
      (mov r9 rsi) (sub r9 rdx) (add r9 ,round)
      (mov r10 rdi) (add r10 rcx) (add r10 ,round)
      (mov r11 rdi) (sub r11 rcx) (add r11 ,round)
      (mov rax ,(x 7)) (mov rcx ,(x 5)) (mov rdx ,(x 3)) (mov rsi ,(x 1))
      (mov rdi rax) (add rdi rsi) ,(times 'rdi -7373)
      (mov ,(nl-image-jpeg-native--p 192) rdi)
      (mov rdi rcx) (add rdi rdx) ,(times 'rdi -20995)
      (mov ,(nl-image-jpeg-native--p 200) rdi)
      (mov rdi rax) (add rdi rdx)
      (mov r12 rcx) (add r12 rsi)
      (mov r13 rdi) (add r13 r12) ,(times 'r13 9633)
      ,(times 'rdi -16069) (add rdi r13)
      ,(times 'r12 -3196) (add r12 r13)
      ,(times 'rax 2446) (add rax ,(nl-image-jpeg-native--p 192)) (add rax rdi)
      ,(times 'rcx 16819) (add rcx ,(nl-image-jpeg-native--p 200)) (add rcx r12)
      ,(times 'rdx 25172) (add rdx ,(nl-image-jpeg-native--p 200)) (add rdx rdi)
      ,(times 'rsi 12299) (add rsi ,(nl-image-jpeg-native--p 192)) (add rsi r12)
      ,@(cl-loop for (k even odd sign) in '((0 r8 rsi add) (7 r8 rsi sub)
                                            (1 r10 rdx add) (6 r10 rdx sub)
                                            (2 r11 rcx add) (5 r11 rcx sub)
                                            (3 r9 rax add) (4 r9 rax sub))
                 append `((mov r12 ,even) (,sign r12 ,odd) ,@(out k 'r12))))))

(defun nl-image-native--jpeg-idct-program ()
  `(,@nl-image-jpeg-native--save
    :block
    (mov rax (m rbp nil 1 40)) (cmp rax (m rbp nil 1 32)) (jge :finished)
    (mov rbx rax) (shl rbx 8) (add rbx (m rbp))
    ;; Every coefficient within 2^19, or the caller takes the block.
    (xor32 rcx rcx)
    :check
    (movsx32 rdx (m rbx rcx 4)) (add rdx #x80000) (cmp rdx #x100000)
    (jae :return)
    (add rcx 1) (cmp rcx 64) (jl :check)
    ;; Columns.
    (xor32 r14 r14)
    :column
    (mov r15 (m rbp nil 1 8))
    ,@(cl-loop for k below 8 append
               `((movsx32 rax (m rbx r14 4 ,(* 32 k)))
                 (movsx32 rcx (m r15 r14 4 ,(* 32 k)))
                 (imul rax rcx)
                 (mov (m rbp nil 1 ,(+ 128 (* 8 k))) rax)))
    ,@(nl-image-jpeg-native--pass
       1024 11 (lambda (k r) `((mov (m rbp r14 8 ,(+ 512 (* 64 k))) ,r))))
    (add r14 1) (cmp r14 8) (jl :column)
    ;; Rows.  The block at (bx, by) starts at by*bw*64 + bx*8.
    (mov rax (m rbp nil 1 40)) (cqo) (mov rcx (m rbp nil 1 24)) (idiv rcx)
    (imul rax (m rbp nil 1 24)) (shl rax 6) (shl rdx 3) (add rax rdx)
    (add rax (m rbp nil 1 16)) (mov (m rbp nil 1 56) rax)
    (xor32 r14 r14)
    :row
    (mov rax r14) (shl rax 6)
    ,@(cl-loop for k below 8 append
               `((mov rcx (m rbp rax 1 ,(+ 512 (* 8 k))))
                 (mov (m rbp nil 1 ,(+ 128 (* 8 k))) rcx)))
    ,@(nl-image-jpeg-native--pass
       131072 18 (lambda (k r)
                   `((and ,r 1023) (movzx8 ,r (m rbp ,r 1 1024))
                     (mov rbx (m rbp nil 1 56))
                     (mov8 (m rbx nil 1 ,k) ,r))))
    (mov rax (m rbp nil 1 56)) (add rax (m rbp nil 1 64))
    (mov (m rbp nil 1 56) rax)
    (add r14 1) (cmp r14 8) (jl :row)
    (mov rax (m rbp nil 1 40)) (add rax 1) (mov (m rbp nil 1 40) rax)
    (jmp :block)
    :finished (mov rax (m rbp nil 1 32))
    :return
    (cmp rax (m rbp nil 1 32)) (jz :out)
    (mov rax (m rbp nil 1 40))
    :out
    ,@nl-image-jpeg-native--restore))

;;;; Upsampling and colour

;; 0 width, 8 height, 16 colour space (0 gray, 1 rgb, 2 cmyk, 3 ycbcr,
;; 4 ycck), 24 output, 32 components, 40 output bytes, 48 y, 56 i,
;; and for component i at 256+64i: 0 plane, 8 stride, 16 dsw, 24 dsh,
;; 32 he, 40 ve, 48 row buffer, 56 mode (0 replicate, 1 h2v1, 2 h2v2, 3 h1v2).
;; and at 512+32i: 0 plane bytes, 8 row bytes.
;; Returns 0, or 1 when a size does not fit its buffer.

(defun nl-image-jpeg-native--upsample ()
  "Fill the row buffer of the component at r15 for row y."
  ;; rsi = row of the plane, rdi = nearer row, r8 = output.
  `((mov rax (m rbp nil 1 48)) (cqo) (mov rcx (m r15 nil 1 40)) (idiv rcx)
    ;; rax = r = y / ve
    (mov r9 rax)
    (imul rax (m r15 nil 1 8)) (mov rsi (m r15)) (add rsi rax)
    (mov r8 (m r15 nil 1 48))
    (mov rax (m r15 nil 1 56))
    (cmp rax 1) (jz :h2v1)
    (cmp rax 0) (jz :replicate)
    ;; near = y even ? max(r-1,0) : min(r+1,dsh-1)
    (mov rax (m rbp nil 1 48)) (and rax 1) (jnz :below)
    (sub r9 1) (jns :near) (xor32 r9 r9) (jmp :near)
    :below
    (add r9 1) (mov rax (m r15 nil 1 24)) (sub rax 1) (cmp r9 rax) (cmovg r9 rax)
    :near
    (imul r9 (m r15 nil 1 8)) (mov rdi (m r15)) (add rdi r9)
    (mov rax (m r15 nil 1 56)) (cmp rax 2) (jz :h2v2)
    ;; h1v2: bias 1 on even rows, 2 on odd.
    (mov r10 (m rbp nil 1 48)) (and r10 1) (add r10 1)
    (xor32 r9 r9)
    :v-loop
    (cmp r9 (m r15 nil 1 16)) (jge :upsampled)
    (movzx8 rax (m rsi r9)) (lea rax (m rax rax 2))
    (movzx8 rcx (m rdi r9)) (add rax rcx) (add rax r10) (shr rax 2)
    (mov8 (m r8 r9) rax)
    (add r9 1) (jmp :v-loop)
    :replicate
    (xor32 r9 r9) (xor32 r10 r10) (mov r11 (m r15 nil 1 16)) (imul r11 (m r15 nil 1 32))
    (xor32 rdx rdx)
    :r-loop
    (cmp r9 r11) (jge :upsampled)
    (movzx8 rax (m rsi rdx)) (mov8 (m r8 r9) rax)
    (add r9 1) (add r10 1) (cmp r10 (m r15 nil 1 32)) (jl :r-loop)
    (xor32 r10 r10) (add rdx 1) (jmp :r-loop)
    :h2v1
    (movzx8 rax (m rsi)) (mov8 (m r8) rax)
    (lea rax (m rax rax 2)) (movzx8 rcx (m rsi nil 1 1))
    (add rax rcx) (add rax 2) (shr rax 2) (mov8 (m r8 nil 1 1) rax)
    (xor32 r9 r9) (add r9 1) (mov r10 (m r15 nil 1 16)) (sub r10 1)
    :h-loop
    (cmp r9 r10) (jge :h-last)
    (movzx8 rax (m rsi r9)) (lea rax (m rax rax 2))
    (movzx8 rcx (m rsi r9 1 -1)) (add rcx rax) (add rcx 1) (shr rcx 2)
    (mov8 (m r8 r9 2) rcx)
    (movzx8 rcx (m rsi r9 1 1)) (add rcx rax) (add rcx 2) (shr rcx 2)
    (mov8 (m r8 r9 2 1) rcx)
    (add r9 1) (jmp :h-loop)
    :h-last
    (movzx8 rax (m rsi r10))
    (mov8 (m r8 r10 2 1) rax)
    (lea rax (m rax rax 2)) (movzx8 rcx (m rsi r10 1 -1))
    (add rax rcx) (add rax 1) (shr rax 2) (mov8 (m r8 r10 2) rax)
    (jmp :upsampled)
    :h2v2
    ;; r11 = this, r12 = prev, r13 = next, r10 = last
    (movzx8 r11 (m rsi)) (lea r11 (m r11 r11 2))
    (movzx8 rax (m rdi)) (add r11 rax)
    (movzx8 r13 (m rsi nil 1 1)) (lea r13 (m r13 r13 2))
    (movzx8 rax (m rdi nil 1 1)) (add r13 rax)
    (mov rax r11) (shl rax 2) (add rax 8) (shr rax 4)
    (mov8 (m r8) rax)
    (lea rax (m r11 r11 2)) (add rax r13) (add rax 7) (shr rax 4)
    (mov8 (m r8 nil 1 1) rax)
    (mov r12 r11) (mov r11 r13)
    (xor32 r9 r9) (add r9 1) (mov r10 (m r15 nil 1 16)) (sub r10 1)
    :d-loop
    (cmp r9 r10) (jge :d-last)
    (movzx8 r13 (m rsi r9 1 1)) (lea r13 (m r13 r13 2))
    (movzx8 rax (m rdi r9 1 1)) (add r13 rax)
    (lea rax (m r11 r11 2)) (add rax r12) (add rax 8) (shr rax 4)
    (mov8 (m r8 r9 2) rax)
    (lea rax (m r11 r11 2)) (add rax r13) (add rax 7) (shr rax 4)
    (mov8 (m r8 r9 2 1) rax)
    (mov r12 r11) (mov r11 r13)
    (add r9 1) (jmp :d-loop)
    :d-last
    (lea rax (m r11 r11 2)) (add rax r12) (add rax 8) (shr rax 4)
    (mov8 (m r8 r10 2) rax)
    (mov rax r11) (shl rax 2) (add rax 7) (shr rax 4)
    (mov8 (m r8 r10 2 1) rax)
    :upsampled))

(defun nl-image-jpeg-native--clamp (register)
  "Clamp REGISTER to 0..255; rcx is 0 and rdx 255."
  `((cmp ,register rcx) (cmovl ,register rcx)
    (cmp ,register rdx) (cmovg ,register rdx)))

(defun nl-image-jpeg-native--invert (register)
  "rax = k - ((t + (t >> 8)) >> 8), t = REGISTER*k + 128; k is in rsi."
  `((imul ,register rsi) (add ,register 128)
    (mov rax ,register) (shr rax 8) (add rax ,register) (shr rax 8)
    (mov ,register rsi) (sub ,register rax)))

(defun nl-image-jpeg-native--convert ()
  "Write row y: the row buffers are r8 to r11, x is r15, the output r14."
  `((mov r8 (m rbp nil 1 304)) (mov r9 (m rbp nil 1 368))
    (mov r10 (m rbp nil 1 432)) (mov r11 (m rbp nil 1 496))
    (mov r14 (m rbp nil 1 48)) (imul r14 (m rbp)) (shl r14 2)
    (add r14 (m rbp nil 1 24))
    (xor32 r15 r15)
    :pixel
    (cmp r15 (m rbp)) (jge :converted)
    (mov rax (m rbp nil 1 16))
    (cmp rax 0) (jz :gray)
    (cmp rax 1) (jz :rgb)
    (cmp rax 2) (jz :cmyk)
    ;; YCbCr and YCCK: rdi = y, rax = cb - 128, rbx = cr - 128.
    (movzx8 rdi (m r8 r15)) (movzx8 rax (m r9 r15)) (sub rax 128)
    (movzx8 rbx (m r10 r15)) (sub rbx 128)
    ;; red r12, green r13, blue rsi
    (movabs rcx 91881) (mov r12 rbx) (imul r12 rcx) (add r12 32768) (sar r12 16)
    (add r12 rdi)
    (movabs rcx -22554) (mov r13 rax) (imul r13 rcx) (add r13 32768)
    (movabs rcx -46802) (imul rbx rcx) (add r13 rbx) (sar r13 16) (add r13 rdi)
    (movabs rcx 116130) (mov rsi rax) (imul rsi rcx) (add rsi 32768) (sar rsi 16)
    (add rsi rdi)
    (xor32 rcx rcx) (movabs rdx 255)
    ,@(nl-image-jpeg-native--clamp 'r12)
    ,@(nl-image-jpeg-native--clamp 'r13)
    ,@(nl-image-jpeg-native--clamp 'rsi)
    ;; Blue ends in rbx: rdi has no byte form.
    (mov rbx rsi)
    (mov rax (m rbp nil 1 16)) (cmp rax 4) (jz :ycck)
    (mov8 (m r14) r12) (mov8 (m r14 nil 1 1) r13) (mov8 (m r14 nil 1 2) rbx)
    (jmp :alpha)
    :ycck
    (movzx8 rsi (m r11 r15))
    ,@(nl-image-jpeg-native--invert 'r12)
    ,@(nl-image-jpeg-native--invert 'r13)
    ,@(nl-image-jpeg-native--invert 'rbx)
    (mov8 (m r14) r12) (mov8 (m r14 nil 1 1) r13) (mov8 (m r14 nil 1 2) rbx)
    (jmp :alpha)
    :cmyk
    (movzx8 rsi (m r11 r15))
    (movabs r12 255) (movzx8 rax (m r8 r15)) (sub r12 rax)
    (movabs r13 255) (movzx8 rax (m r9 r15)) (sub r13 rax)
    (movabs rbx 255) (movzx8 rax (m r10 r15)) (sub rbx rax)
    ,@(nl-image-jpeg-native--invert 'r12)
    ,@(nl-image-jpeg-native--invert 'r13)
    ,@(nl-image-jpeg-native--invert 'rbx)
    (mov8 (m r14) r12) (mov8 (m r14 nil 1 1) r13) (mov8 (m r14 nil 1 2) rbx)
    (jmp :alpha)
    :gray
    (movzx8 rax (m r8 r15))
    (mov8 (m r14) rax) (mov8 (m r14 nil 1 1) rax) (mov8 (m r14 nil 1 2) rax)
    (jmp :alpha)
    :rgb
    (movzx8 rax (m r8 r15)) (mov8 (m r14) rax)
    (movzx8 rax (m r9 r15)) (mov8 (m r14 nil 1 1) rax)
    (movzx8 rax (m r10 r15)) (mov8 (m r14 nil 1 2) rax)
    :alpha
    (mov8 (m r14 nil 1 3) 255)
    (add r14 4) (add r15 1) (jmp :pixel)
    :converted))

(defun nl-image-jpeg-native--output-check ()
  "Check the sizes of every component against its buffers."
  `((mov rax (m rbp nil 1 32)) (cmp rax 1) (jl :bad) (cmp rax 4) (jg :bad)
    (mov rax (m rbp)) (cmp rax 1) (jl :bad) (cmp rax 32768) (jg :bad)
    (mov rax (m rbp nil 1 8)) (cmp rax 1) (jl :bad) (cmp rax 32768) (jg :bad)
    (imul rax (m rbp)) (shl rax 2) (cmp rax (m rbp nil 1 40)) (jg :bad)
    (xor32 r14 r14)
    :check
    (mov rax r14) (shl rax 6) (lea r15 (m rbp rax 1 256))
    (mov rax r14) (shl rax 5) (lea r13 (m rbp rax 1 512))
    ;; 1 <= he, ve <= 4; 1 <= dsw <= stride; 1 <= dsh
    (mov rax (m r15 nil 1 32)) (cmp rax 1) (jl :bad) (cmp rax 4) (jg :bad)
    (mov rax (m r15 nil 1 40)) (cmp rax 1) (jl :bad) (cmp rax 4) (jg :bad)
    (mov rax (m r15 nil 1 16)) (cmp rax 1) (jl :bad)
    (cmp rax (m r15 nil 1 8)) (jg :bad)
    (imul rax (m r15 nil 1 32))
    (cmp rax (m rbp)) (jl :bad)
    (cmp rax (m r13 nil 1 8)) (jg :bad)
    (mov rax (m r15 nil 1 24)) (cmp rax 1) (jl :bad)
    (mov rcx rax) (imul rax (m r15 nil 1 8)) (cmp rax (m r13)) (jg :bad)
    ;; (height-1)/ve < dsh
    (imul rcx (m r15 nil 1 40)) (cmp rcx (m rbp nil 1 8)) (jl :bad)
    ;; The fancy modes need their shape.
    (mov rax (m r15 nil 1 56)) (cmp rax 1) (jz :wide) (cmp rax 2) (jz :wide)
    (cmp rax 3) (jnz :checked)
    (mov rax (m r15 nil 1 32)) (cmp rax 1) (jnz :bad) (jmp :checked)
    :wide
    (mov rax (m r15 nil 1 32)) (cmp rax 2) (jnz :bad)
    (mov rax (m r15 nil 1 16)) (cmp rax 3) (jl :bad)
    :checked
    (add r14 1) (cmp r14 (m rbp nil 1 32)) (jl :check)))

(defun nl-image-native--jpeg-output-program ()
  `(,@nl-image-jpeg-native--save
    ,@(nl-image-jpeg-native--output-check)
    (xor32 rax rax) (mov (m rbp nil 1 48) rax)
    :line
    (mov rax (m rbp nil 1 48)) (cmp rax (m rbp nil 1 8)) (jge :finished)
    (xor32 rax rax) (mov (m rbp nil 1 56) rax)
    :comp
    (mov rax (m rbp nil 1 56)) (cmp rax (m rbp nil 1 32)) (jge :convert)
    (shl rax 6) (lea r15 (m rbp rax 1 256))
    ,@(nl-image-jpeg-native--upsample)
    (mov rax (m rbp nil 1 56)) (add rax 1) (mov (m rbp nil 1 56) rax)
    (jmp :comp)
    :convert
    ,@(nl-image-jpeg-native--convert)
    (mov rax (m rbp nil 1 48)) (add rax 1) (mov (m rbp nil 1 48) rax)
    (jmp :line)
    :finished (xor32 rax rax) (jmp :return)
    :bad (xor32 rax rax) (add rax 1)
    :return
    ,@nl-image-jpeg-native--restore))

;;;; Lisp side

(defconst nl-image-jpeg-native--kernels
  '(jpeg-zero jpeg-sequential jpeg-dc-first jpeg-dc-refine jpeg-ac-first
    jpeg-ac-refine jpeg-idct jpeg-output))

(defvar nl-image-jpeg-native--failed nil "Non-nil when a kernel can't be assembled.")
(defvar nl-image-jpeg-native--state nil "The decoder state handled by machine code.")

(defun nl-image-jpeg-native--ready-p ()
  "Non-nil when all the kernels can be used."
  (and (nl-image-native-p)
       (not nl-image-jpeg-native--failed)
       (condition-case nil
           (progn (mapc #'nl-image-native--kernel nl-image-jpeg-native--kernels)
                  t)
         (error (setq nl-image-jpeg-native--failed t) nil))))

(defun nl-image-jpeg-native--coefficients (i)
  "The address of the coefficients of component I of the current state."
  (cdr (assq 'address (aref (cdr nl-image-jpeg-native--state) i))))

(defun nl-image-jpeg-native--start (st)
  "Take ST into machine code at its first scan, if possible."
  (setq nl-image-jpeg-native--state nil)
  (let ((data (nl-image-jpeg--state-data st))
        (comps (nl-image-jpeg--state-comps st)))
    (when (and (stringp data) (not (multibyte-string-p data))
               (nl-image-jpeg-native--ready-p))
      (ptr-write-bytes (nl-image-native--buffer 'jpeg-data (length data)) data)
      (let ((natural (nl-image-native--buffer 'jpeg-natural 64)))
        (dotimes (i 64)
          (ptr-write-u8 natural i (aref nl-image-jpeg--natural i))))
      (let ((records (make-vector (length comps) nil)))
        (dotimes (i (length comps))
          (let* ((c (aref comps i))
                 (blocks (* (nl-image-jpeg--comp-bw c) (nl-image-jpeg--comp-bh c)))
                 (address (nl-image-native--buffer
                           (aref [jpeg-coefs-0 jpeg-coefs-1 jpeg-coefs-2 jpeg-coefs-3] i)
                           (* 256 blocks))))
            (nl-image-native--call 'jpeg-zero address (* 64 blocks))
            (aset records i (list (cons 'address address)))))
        (setq nl-image-jpeg-native--state (cons st records))))))

(defun nl-image-jpeg-native--table (huff slot)
  "Copy the Huffman table HUFF to the place SLOT and return its address."
  (let ((a (+ (nl-image-native--buffer 'jpeg-huffman (* 8 1536)) (* slot 1536)))
        (look (nl-image-jpeg--huff-look huff))
        (maxcode (nl-image-jpeg--huff-maxcode huff))
        (offset (nl-image-jpeg--huff-offset huff))
        (syms (nl-image-jpeg--huff-syms huff))
        (i 0))
    (while (< i 256)
      (ptr-write-u32 a (* 4 i) (logior (aref look (* 2 i))
                                       (ash (aref look (1+ (* 2 i))) 16)))
      (setq i (1+ i)))
    (setq i 0)
    (while (< i 17)
      (ptr-write-u32 a (+ 1024 (* 4 i)) (logand (aref maxcode i) #xffffffff))
      (ptr-write-u32 a (+ 1092 (* 4 i)) (logand (aref offset i) #xffffffff))
      (setq i (1+ i)))
    (ptr-write-u64 a 1160 (length syms))
    (setq i 0)
    (while (< i (min 256 (length syms)))
      (ptr-write-u8 a (+ 1168 i) (aref syms i))
      (setq i (1+ i)))
    a))

(defun nl-image-jpeg-native--index (st comp)
  "Return the number of the component COMP of ST."
  (let ((comps (nl-image-jpeg--state-comps st))
        (i 0))
    (while (not (eq (aref comps i) comp))
      (setq i (1+ i)))
    i))

(defun nl-image-jpeg-native--mcus (st scan ss se ah al)
  "As `nl-image-jpeg--mcus', in machine code."
  (let* ((interleaved (> (length scan) 1))
         (c0 (aref scan 0))
         (across (if interleaved
                     (nl-image-jpeg--state-mcux st)
                   (/ (+ (nl-image-jpeg--comp-dsw c0) 7) 8)))
         (down (if interleaved
                   (nl-image-jpeg--state-mcuy st)
                 (/ (+ (nl-image-jpeg--comp-dsh c0) 7) 8)))
         (progressive (nl-image-jpeg--state-progressive st))
         (restart (nl-image-jpeg--state-restart st))
         (total (* across down))
         (data (nl-image-jpeg--state-data st))
         (per 0))
    (dotimes (i (length scan))
      (let ((c (aref scan i)))
        (setq per (+ per (if interleaved
                             (* (nl-image-jpeg--comp-h c) (nl-image-jpeg--comp-v c))
                           1)))))
    (when (and interleaved (> per 10))
      (nl-image--error 'bad-data "MCU too large"))
    (nl-image--spend (* total per (if progressive (1+ (- se ss)) 64)))
    (let ((kernel (cond ((not progressive) 'jpeg-sequential)
                        ((= ss 0) (if (= ah 0) 'jpeg-dc-first 'jpeg-dc-refine))
                        ((= ah 0) 'jpeg-ac-first)
                        (t 'jpeg-ac-refine)))
          (p (nl-image-native--buffer 'jpeg-scan 4096)))
      (dotimes (i (length scan))
        (let* ((c (aref scan i))
               (index (nl-image-jpeg-native--index st c))
               (at (+ 256 (* 64 i))))
          (ptr-write-u64 p at (nl-image-jpeg-native--coefficients index))
          (ptr-write-u64 p (+ at 8) (nl-image-jpeg--comp-bw c))
          (ptr-write-u64 p (+ at 16) (if interleaved (nl-image-jpeg--comp-h c) 1))
          (ptr-write-u64 p (+ at 24) (if interleaved (nl-image-jpeg--comp-v c) 1))
          (ptr-write-u64 p (+ at 32) (* (nl-image-jpeg--comp-bw c)
                                        (nl-image-jpeg--comp-bh c)))
          (ptr-write-u64 p (+ at 40)
                         (if (and (= ss 0) (= ah 0))
                             (nl-image-jpeg-native--table (nl-image-jpeg--comp-dc c) (* 2 i))
                           0))
          (ptr-write-u64 p (+ at 48)
                         (if (> se 0)
                             (nl-image-jpeg-native--table (nl-image-jpeg--comp-ac c)
                                                          (1+ (* 2 i)))
                           0))
          (ptr-write-u64 p (+ at 56) 0)))
      (ptr-write-u64 p 0 (nl-image-native--buffer 'jpeg-data (length data)))
      (ptr-write-u64 p 8 (length data))
      (ptr-write-u64 p 16 (nl-image-jpeg--state-pos st))
      (ptr-write-u64 p 24 total)
      (ptr-write-u64 p 32 across)
      (ptr-write-u64 p 40 (length scan))
      (ptr-write-u64 p 48 ss)
      (ptr-write-u64 p 56 se)
      (ptr-write-u64 p 64 al)
      (ptr-write-u64 p 72 restart)
      (ptr-write-u64 p 80 restart)
      (dolist (o '(88 96 104 112 144 152 160 168 176 184))
        (ptr-write-u64 p o 0))
      (ptr-write-u64 p 120 (nl-image-native--buffer 'jpeg-natural 64))
      (ptr-write-u64 p 128 (ash 1 al))
      (ptr-write-u64 p 136 (- (ash 1 al)))
      (let ((status (ptr-call (nl-image-native--kernel kernel) p 0 0 0 0 0)))
        (cond ((= status 1) (nl-image--error 'bad-data "bad Huffman code"))
              ((= status 2) (nl-image--error 'bad-data "bad DC code"))
              ((/= status 0) (nl-image--error 'bad-data "bad scan")))
        (setf (nl-image-jpeg--state-pos st) (ptr-read-u64 p 16))))))

(defun nl-image-jpeg-native-scan (st scan ss se ah al)
  "Read all the data of a scan of ST, see `nl-image-jpeg--mcus'."
  (when (= (nl-image-jpeg--state-scans st) 1)
    (nl-image-jpeg-native--start st))
  (if (eq (car nl-image-jpeg-native--state) st)
      (nl-image-jpeg-native--mcus st scan ss se ah al)
    (nl-image-jpeg--mcus st scan ss se ah al)))

(defun nl-image-jpeg-native--transform (c index)
  "Transform the coefficients of component C, number INDEX, into its plane."
  (let* ((bw (nl-image-jpeg--comp-bw c))
         (blocks (* bw (nl-image-jpeg--comp-bh c)))
         (coefs (nl-image-jpeg-native--coefficients index))
         (plane (nl-image-native--buffer
                 (aref [jpeg-plane-0 jpeg-plane-1 jpeg-plane-2 jpeg-plane-3] index)
                 (* 64 blocks)))
         (quant (or (nl-image-jpeg--comp-quant c) (make-vector 64 0)))
         (p (nl-image-native--buffer 'jpeg-idct 4096))
         (q (+ p 2048))
         (next 0))
    (dotimes (i 64)
      (ptr-write-u32 q (* 4 i) (aref quant i)))
    (dotimes (i 1024)
      (ptr-write-u8 p (+ 1024 i) (aref nl-image-jpeg--range i)))
    (let ((k nl-image-jpeg-native--constants) (o 208))
      (while k
        (ptr-write-u64 p o (car k))
        (setq k (cdr k) o (+ o 8))))
    (ptr-write-u64 p 0 coefs)
    (ptr-write-u64 p 8 q)
    (ptr-write-u64 p 16 plane)
    (ptr-write-u64 p 24 bw)
    (ptr-write-u64 p 32 blocks)
    (ptr-write-u64 p 64 (* 8 bw))
    (while (< next blocks)
      (ptr-write-u64 p 40 next)
      (setq next (ptr-call (nl-image-native--kernel 'jpeg-idct) p 0 0 0 0 0))
      (when (< next blocks)
        (nl-image-jpeg-native--huge-block coefs quant plane bw next)
        (setq next (1+ next))))
    plane))

(defun nl-image-jpeg-native--huge-block (coefs quant plane bw block)
  "Transform BLOCK of COEFS with the Lisp code and store it in PLANE."
  (let ((in (make-vector 64 0))
        (out (make-vector 64 0))
        (at (+ plane (* (/ block bw) bw 64) (* (% block bw) 8))))
    (dotimes (i 64)
      (let ((v (ptr-read-u32 coefs (+ (* 256 block) (* 4 i)))))
        (aset in i (if (>= v #x80000000) (- v #x100000000) v))))
    (nl-image-jpeg--idct in 0 quant (make-vector 64 0) out 0 8)
    (dotimes (y 8)
      (dotimes (x 8)
        (ptr-write-u8 at (+ (* y 8 bw) x) (aref out (+ (* 8 y) x)))))))

(defun nl-image-jpeg-native--picture (st)
  "As `nl-image-jpeg--output', in machine code."
  (let* ((comps (nl-image-jpeg--state-comps st))
         (width (nl-image-jpeg--state-width st))
         (height (nl-image-jpeg--state-height st))
         (hmax (nl-image-jpeg--state-hmax st))
         (vmax (nl-image-jpeg--state-vmax st))
         (ncomp (length comps))
         (space (nl-image-jpeg--colorspace st))
         (planes (make-vector ncomp 0)))
    (when (nl-image-jpeg--state-progressive st)
      (dotimes (i ncomp)
        (let ((c (aref comps i)))
          (nl-image--spend (* 64 (nl-image-jpeg--comp-bw c) (nl-image-jpeg--comp-bh c)))
          (aset planes i (nl-image-jpeg-native--transform c i)))))
    (nl-image--spend (* width height ncomp))
    (unless (nl-image-jpeg--state-progressive st)
      (dotimes (i ncomp)
        (aset planes i (nl-image-jpeg-native--transform (aref comps i) i))))
    (let* ((size (* 4 width height))
           (out (nl-image-native--buffer 'jpeg-out size))
           (row (+ width 64))
           (rows (nl-image-native--buffer 'jpeg-rows (* 4 row)))
           (p (nl-image-native--buffer 'jpeg-output 4096)))
      (ptr-write-u64 p 0 width)
      (ptr-write-u64 p 8 height)
      (ptr-write-u64 p 16 (cond ((eq space 'gray) 0) ((eq space 'rgb) 1)
                                ((eq space 'cmyk) 2) ((eq space 'ycbcr) 3) (t 4)))
      (ptr-write-u64 p 24 out)
      (ptr-write-u64 p 32 ncomp)
      (ptr-write-u64 p 40 size)
      (dotimes (i 4)
        (ptr-write-u64 p (+ 304 (* 64 i)) (+ rows (* i row))))
      (dotimes (i ncomp)
        (let* ((c (aref comps i))
               (he (/ hmax (nl-image-jpeg--comp-h c)))
               (ve (/ vmax (nl-image-jpeg--comp-v c)))
               (dsw (nl-image-jpeg--comp-dsw c))
               (at (+ 256 (* 64 i))))
          (ptr-write-u64 p at (aref planes i))
          (ptr-write-u64 p (+ at 8) (* 8 (nl-image-jpeg--comp-bw c)))
          (ptr-write-u64 p (+ at 16) dsw)
          (ptr-write-u64 p (+ at 24) (nl-image-jpeg--comp-dsh c))
          (ptr-write-u64 p (+ at 32) he)
          (ptr-write-u64 p (+ at 40) ve)
          (ptr-write-u64 p (+ at 56)
                         (cond ((and (= he 2) (<= ve 2) (> dsw 2)) (if (= ve 1) 1 2))
                               ((and (= he 1) (= ve 2)) 3)
                               (t 0)))
          (ptr-write-u64 p (+ 512 (* 32 i))
                         (* 64 (nl-image-jpeg--comp-bw c) (nl-image-jpeg--comp-bh c)))
          (ptr-write-u64 p (+ 520 (* 32 i)) row)))
      (unless (= (ptr-call (nl-image-native--kernel 'jpeg-output) p 0 0 0 0 0) 0)
        (nl-image--error 'bad-data "bad picture size"))
      (nl-image--make-picture width height (vconcat (ptr-read-bytes out size))))))

(defun nl-image-jpeg-native-output (st)
  "Return the picture of the decoded ST, see `nl-image-jpeg--output'."
  (if (eq (car nl-image-jpeg-native--state) st)
      (prog1 (nl-image-jpeg-native--picture st)
        (setq nl-image-jpeg-native--state nil))
    (nl-image-jpeg--output st)))

(provide 'nl-image-jpeg-native)
;;; nl-image-jpeg-native.el ends here
