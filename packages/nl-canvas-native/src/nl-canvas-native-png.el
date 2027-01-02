;;; nl-canvas-native-png.el --- PNG in machine code  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The same pixels, file bytes and errors as nl-canvas-png.el, which stays the
;; reference.  Loading this file sets the three function variables of that
;; one; each returns nil when Lisp has to do the work.
;;
;; All kernels take the address of one fixed work area in rdi: parameters at
;; its start, constant tables and Huffman tables behind them.  Data lie in
;; buffers which are reused and only grow.

;;; Code:

;; Loaded from the end of nl-canvas-native.el, after its `provide'.
(unless (featurep 'nl-canvas-native) (require 'nl-canvas-native))
(require 'nl-canvas-png)

(declare-function nl-canvas-native--kernel "nl-canvas-native")
(declare-function nl-canvas-native--sync "nl-canvas-native")
(declare-function nl-ndarray-packed-available-p "nl-ndarray-packed")
(declare-function nl-ndarray-packed--map "nl-ndarray-packed")
(declare-function syscall-direct "ext:nelisp")
(declare-function ptr-call "ext:nelisp")
(declare-function ptr-read-u32 "ext:nelisp")
(declare-function ptr-read-u64 "ext:nelisp")
(declare-function ptr-read-bytes "ext:nelisp")
(declare-function ptr-write-bytes "ext:nelisp")
(declare-function ptr-write-u32 "ext:nelisp")
(declare-function ptr-write-u64 "ext:nelisp")

(defvar nl-canvas-native-png-calls 0
  "How many times machine code did a PNG job to its end or to its error.")

;;;; The work area

;; Byte offsets.  The parameters are 8-byte slots at 0.
(defconst nl-canvas-native--png-count 512)      ; u64[16]
(defconst nl-canvas-native--png-next 640)       ; u64[16]
(defconst nl-canvas-native--png-lengths 1024)   ; u8[320]
(defconst nl-canvas-native--png-cl 1536)        ; u8[19]
(defconst nl-canvas-native--png-order 1600)     ; u8[19]
(defconst nl-canvas-native--png-len-base 1664)  ; u32[29]
(defconst nl-canvas-native--png-len-extra 1792) ; u32[29]
(defconst nl-canvas-native--png-dist-base 1920) ; u32[30]
(defconst nl-canvas-native--png-dist-extra 2048) ; u32[30]
(defconst nl-canvas-native--png-dist-code 2176) ; u32[30]
(defconst nl-canvas-native--png-palette 2304)   ; s64[256], -1 out of range
(defconst nl-canvas-native--png-literals 8192)  ; u64[288], code + 2^32 bits
(defconst nl-canvas-native--png-matches 12288)  ; u64[259], by length
(defconst nl-canvas-native--png-crc 16384)      ; u32[256]
(defconst nl-canvas-native--png-lit 32768)      ; u32[32768]
(defconst nl-canvas-native--png-dist 163840)    ; u32[32768]
(defconst nl-canvas-native--png-cltable 294912) ; u32[128]
(defconst nl-canvas-native--png-head 327680)    ; u32[65536]
(defconst nl-canvas-native--png-prev 589824)    ; u32[16384]
(defconst nl-canvas-native--png-work-bytes 655360)

(defconst nl-canvas-native--png-slots
  '(in inlen out size final hlit hdist total litbits distbits clbits tsize
    sum w h stride color depth key pix rotate outend alpha bpp far s1 s2 y
    start same ra rb x old distance run up mlen mdist mret dpart hash))

(defun nl-canvas-native--png-s (name)
  "The memory operand of the parameter NAME."
  (let ((i (cl-position name nl-canvas-native--png-slots)))
    (unless i (error "nl-canvas-native: no PNG parameter %S" name))
    (list 'm 'rbp nil 1 (* 8 i))))

(defvar nl-canvas-native--png-work nil "Address of the work area.")

(defun nl-canvas-native--png-table (offset size values)
  "Write VALUES as SIZE-byte integers (4 or 8) at OFFSET of the work area."
  (let ((o offset))
    (dolist (v values)
      (if (= size 4)
          (ptr-write-u32 nl-canvas-native--png-work o v)
        (ptr-write-u64 nl-canvas-native--png-work o v))
      (setq o (+ o size)))))

(defun nl-canvas-native--png-code (symbol)
  (let ((code (aref nl-canvas--lit-codes symbol)))
    (+ (car code) (ash (cdr code) 32))))

(defun nl-canvas-native--png-match-code (n)
  "The literal/length code with its extra bits for a copy of N bytes."
  (let* ((l (if (= n 258) 28 (nl-canvas--code-index nl-canvas--length-base n)))
         (code (aref nl-canvas--lit-codes (+ 257 l))))
    (+ (logior (car code)
               (ash (- n (aref nl-canvas--length-base l)) (cdr code)))
       (ash (+ (cdr code) (aref nl-canvas--length-extra l)) 32))))

(defun nl-canvas-native--png-work ()
  "The work area with its constant tables, made once."
  (unless nl-canvas-native--png-work
    (setq nl-canvas-native--png-work
          (nl-ndarray-packed--map nl-canvas-native--png-work-bytes))
    (let ((o nl-canvas-native--png-order))
      (dotimes (i 19)
        (ptr-write-u32 nl-canvas-native--png-work (+ o i)
                       (aref nl-canvas--code-order i))))
    (nl-canvas-native--png-table
     nl-canvas-native--png-len-base 4 (append nl-canvas--length-base nil))
    (nl-canvas-native--png-table
     nl-canvas-native--png-len-extra 4 (append nl-canvas--length-extra nil))
    (nl-canvas-native--png-table
     nl-canvas-native--png-dist-base 4 (append nl-canvas--dist-base nil))
    (nl-canvas-native--png-table
     nl-canvas-native--png-dist-extra 4 (append nl-canvas--dist-extra nil))
    (nl-canvas-native--png-table
     nl-canvas-native--png-dist-code 4
     (cl-loop for i below 30 collect (nl-canvas--reverse-bits i 5)))
    (nl-canvas-native--png-table
     nl-canvas-native--png-literals 8
     (cl-loop for i below 288 collect (nl-canvas-native--png-code i)))
    (nl-canvas-native--png-table
     (+ nl-canvas-native--png-matches 24) 8
     (cl-loop for n from 3 to 258
              collect (nl-canvas-native--png-match-code n)))
    (nl-canvas-native--png-table
     nl-canvas-native--png-crc 4 (append nl-canvas--crc-table nil)))
  nl-canvas-native--png-work)

(defun nl-canvas-native--png-set (name value)
  (ptr-write-u64 nl-canvas-native--png-work
                 (* 8 (cl-position name nl-canvas-native--png-slots))
                 value))

(defun nl-canvas-native--png-get (name)
  (ptr-read-u64 nl-canvas-native--png-work
                (* 8 (cl-position name nl-canvas-native--png-slots))))

;;;; Buffers

(defconst nl-canvas-native--png-keep (* 32 1024 1024)
  "Buffers larger than this are unmapped after the job.")

;; Each is nil or (ADDRESS . BYTES).
(defvar nl-canvas-native--png-input nil)
(defvar nl-canvas-native--png-raw nil)
(defvar nl-canvas-native--png-output nil)

(defun nl-canvas-native--png-buffer (symbol bytes)
  "The address of at least BYTES bytes in the buffer SYMBOL."
  (let ((buffer (symbol-value symbol)))
    (unless (and buffer (>= (cdr buffer) bytes))
      (when buffer
        (set symbol nil)
        (syscall-direct 11 (car buffer) (cdr buffer) 0 0 0 0))
      (let ((size (* 65536 (/ (+ bytes 65535 16) 65536))))
        (setq buffer (cons (nl-ndarray-packed--map size) size))
        (set symbol buffer)))
    (car buffer)))

(defun nl-canvas-native--png-trim ()
  (dolist (symbol '(nl-canvas-native--png-input nl-canvas-native--png-raw
                    nl-canvas-native--png-output))
    (let ((buffer (symbol-value symbol)))
      (when (and buffer (> (cdr buffer) nl-canvas-native--png-keep))
        (set symbol nil)
        (syscall-direct 11 (car buffer) (cdr buffer) 0 0 0 0)))))

;;;; CRC-32

(defun nl-canvas-native--png-crc-program ()
  "rdi data, rsi length, rdx table, rcx the register; return the CRC."
  '((mov rax rcx) (xor32 r8 r8) (cmp rsi 0) (jz :done)
    :byte
    (movzx8 rcx (m rdi r8)) (xor rcx rax) (and rcx 255)
    (mov32 rcx (m rdx rcx 4)) (shr rax 8) (xor rax rcx)
    (add r8 1) (cmp r8 rsi) (jb :byte)
    :done
    (movabs rcx #xffffffff) (xor rax rcx) (ret)))

;;;; Inflate

;; rsi input, r8 position, r9 input length, r10 bit buffer, r11 bits in it,
;; rdi output, r12 bytes written, r13 bytes expected, rbp the work area.

(defun nl-canvas-native--png-l (tag name)
  (intern (format ":%s-%s" tag name)))

(defun nl-canvas-native--png-take (count tag)
  "Read COUNT bits (a number, or rdx) into rax; clobbers rcx and rdx."
  (let ((fill (nl-canvas-native--png-l tag "fill"))
        (have (nl-canvas-native--png-l tag "have")))
    `(,@(unless (eq count 'rdx) `((movabs rdx ,count)))
      ,fill
      (cmp r11 rdx) (jge ,have)
      (cmp r8 r9) (jae :early)
      (movzx8 rax (m rsi r8)) (mov rcx r11) (shl rax rcx) (or r10 rax)
      (add r8 1) (add r11 8) (jmp ,fill)
      ,have
      (mov rax r10) (mov rcx rdx) (shr r10 rcx) (sub r11 rcx)
      (movabs rdx 1) (shl rdx rcx) (sub rdx 1) (and rax rdx))))

(defun nl-canvas-native--png-decode (table bits tag)
  "Read one symbol of TABLE, whose index has the slot BITS bits, into rax."
  (let ((fill (nl-canvas-native--png-l tag "fill"))
        (have (nl-canvas-native--png-l tag "have")))
    `((mov r14 ,(nl-canvas-native--png-s bits))
      ,fill
      (cmp r11 r14) (jge ,have)
      (cmp r8 r9) (jae ,have)
      (movzx8 rax (m rsi r8)) (mov rcx r11) (shl rax rcx) (or r10 rax)
      (add r8 1) (add r11 8) (jmp ,fill)
      ,have
      (mov rcx r14) (movabs rdx 1) (shl rdx rcx) (sub rdx 1) (and rdx r10)
      (movsx32 rax (m rbp rdx 4 ,table))
      (cmp rax 0) (jl :badcode)
      (mov rcx rax) (and rcx 15) (cmp rcx r11) (jg :badcode)
      (shr r10 rcx) (sub r11 rcx) (shr rax 4))))

(defun nl-canvas-native--png-build (table bits tag)
  "Make the decoder TABLE for the r14 code lengths at rbx; slot BITS gets its bits.
Clobbers rax, rcx, rdx and r15."
  (cl-flet ((l (name) (nl-canvas-native--png-l tag name))
            (s (name) (nl-canvas-native--png-s name)))
    (let ((count nl-canvas-native--png-count)
          (next nl-canvas-native--png-next))
      `((xor32 rax rax) (xor32 r15 r15)
        ,(l "zero")
        (mov (m rbp r15 8 ,count) rax) (add r15 1) (cmp r15 16) (jl ,(l "zero"))
        (xor32 rdx rdx) (xor32 r15 r15) (cmp r14 0) (jz ,(l "counted"))
        ,(l "count")
        (movzx8 rax (m rbx r15))
        (mov rcx (m rbp rax 8 ,count)) (add rcx 1) (mov (m rbp rax 8 ,count) rcx)
        (cmp rax rdx) (cmovg rdx rax)
        (add r15 1) (cmp r15 r14) (jl ,(l "count"))
        ,(l "counted")
        (xor32 rax rax) (mov (m rbp nil 1 ,count) rax)
        (movabs rcx 1) (movabs r15 1)
        ,(l "left")
        (add rcx rcx) (sub rcx (m rbp r15 8 ,count)) (js :oversubscribed)
        (add r15 1) (cmp r15 16) (jl ,(l "left"))
        (cmp rdx 1) (jge ,(l "max")) (movabs rdx 1)
        ,(l "max")
        (mov ,(s bits) rdx)
        (xor32 rcx rcx) (xor32 r15 r15)
        ,(l "next")
        (mov rax (m rbp r15 8 ,count)) (add rcx rax) (add rcx rcx)
        (mov (m rbp r15 8 ,(+ next 8)) rcx)
        (add r15 1) (cmp r15 15) (jl ,(l "next"))
        (mov rcx rdx) (movabs rax 1) (shl rax rcx) (mov ,(s 'tsize) rax)
        (movabs rdx -1) (xor32 r15 r15)
        ,(l "clear")
        (mov32 (m rbp r15 4 ,table) rdx) (add r15 1) (cmp r15 rax) (jl ,(l "clear"))
        (push r10) (push r11)
        (xor32 r15 r15) (cmp r14 0) (jz ,(l "done"))
        ,(l "symbol")
        (movzx8 rdx (m rbx r15)) (cmp rdx 0) (jz ,(l "skip"))
        (mov r10 (m rbp rdx 8 ,next))
        (mov rax r10) (add rax 1) (mov (m rbp rdx 8 ,next) rax)
        (xor32 rax rax) (mov rcx rdx)
        ,(l "reverse")
        (add rax rax) (mov r11 r10) (and r11 1) (or rax r11) (shr r10 1)
        (sub rcx 1) (jnz ,(l "reverse"))
        (mov r10 r15) (shl r10 4) (add r10 rdx)
        (mov rcx rdx) (movabs r11 1) (shl r11 rcx)
        ,(l "put")
        (cmp rax ,(s 'tsize)) (jge ,(l "skip"))
        (mov32 (m rbp rax 4 ,table) r10) (add rax r11) (jmp ,(l "put"))
        ,(l "skip")
        (add r15 1) (cmp r15 r14) (jl ,(l "symbol"))
        ,(l "done")
        (pop r11) (pop r10)))))

(defun nl-canvas-native--png-inflate-program ()
  "Inflate in+2 to out; return 0 or the number of the error."
  (cl-flet ((s (name) (nl-canvas-native--png-s name))
            (take (count tag) (nl-canvas-native--png-take count tag)))
    (let ((lengths nl-canvas-native--png-lengths)
          (lit nl-canvas-native--png-lit)
          (dist nl-canvas-native--png-dist))
      `((push rbx) (push rbp) (push r12) (push r13) (push r14) (push r15)
        (mov rbp rdi)
        (mov rsi ,(s 'in)) (mov r9 ,(s 'inlen))
        (mov rdi ,(s 'out)) (mov r13 ,(s 'size))
        (movabs r8 2) (xor32 r10 r10) (xor32 r11 r11) (xor32 r12 r12)
        :block
        ,@(take 1 'final) (mov ,(s 'final) rax)
        ,@(take 2 'type)
        (cmp rax 0) (jz :stored)
        (cmp rax 1) (jz :fixed)
        (cmp rax 2) (jz :dynamic)
        (movabs rax 4) (jmp :exit)
        ;; A stored block.
        :stored
        (mov rdx r11) (and rdx 7) ,@(take 'rdx 'align)
        ,@(take 16 'len) (mov r14 rax)
        ,@(take 16 'nlen) (xor rax r14) (cmp rax 65535) (jnz :badstored)
        (mov rax r12) (add rax r14) (cmp rax r13) (jg :toomuch)
        :copy
        (cmp r14 0) (jz :ended)
        ,@(take 8 'byte)
        (mov8 (m rdi r12) rax) (add r12 1) (sub r14 1) (jmp :copy)
        ;; The fixed codes.
        :fixed
        (xor32 rcx rcx) (movabs rax 8)
        :f8 (mov8 (m rbp rcx 1 ,lengths) rax) (add rcx 1) (cmp rcx 144) (jl :f8)
        (movabs rax 9)
        :f9 (mov8 (m rbp rcx 1 ,lengths) rax) (add rcx 1) (cmp rcx 256) (jl :f9)
        (movabs rax 7)
        :f7 (mov8 (m rbp rcx 1 ,lengths) rax) (add rcx 1) (cmp rcx 280) (jl :f7)
        (movabs rax 8)
        :f6 (mov8 (m rbp rcx 1 ,lengths) rax) (add rcx 1) (cmp rcx 288) (jl :f6)
        (movabs rax 5)
        :f5 (mov8 (m rbp rcx 1 ,lengths) rax) (add rcx 1) (cmp rcx 318) (jl :f5)
        (movabs rax 288) (mov ,(s 'hlit) rax)
        (movabs rax 30) (mov ,(s 'hdist) rax)
        (jmp :tables)
        ;; Codes sent with the block.
        :dynamic
        ,@(take 5 'hlit) (add rax 257) (mov ,(s 'hlit) rax)
        ,@(take 5 'hdist) (add rax 1) (mov ,(s 'hdist) rax)
        (add rax ,(s 'hlit)) (mov ,(s 'total) rax)
        ,@(take 4 'hclen) (add rax 4) (mov r14 rax)
        (xor32 rax rax) (xor32 rcx rcx)
        :clzero
        (mov8 (m rbp rcx 1 ,nl-canvas-native--png-cl) rax)
        (add rcx 1) (cmp rcx 19) (jl :clzero)
        (xor32 r15 r15)
        :clread
        ,@(take 3 'cl)
        (movzx8 rcx (m rbp r15 1 ,nl-canvas-native--png-order))
        (mov8 (m rbp rcx 1 ,nl-canvas-native--png-cl) rax)
        (add r15 1) (cmp r15 r14) (jl :clread)
        (lea rbx (m rbp nil 1 ,nl-canvas-native--png-cl)) (movabs r14 19)
        ,@(nl-canvas-native--png-build nl-canvas-native--png-cltable 'clbits 'bcl)
        (xor32 rbx rbx)            ; rbx: lengths read
        :lengths
        (cmp rbx ,(s 'total)) (jge :tables)
        ,@(nl-canvas-native--png-decode nl-canvas-native--png-cltable 'clbits 'dcl)
        (cmp rax 16) (jge :repeat)
        (mov r14 rax) (movabs r15 1) (jmp :run)
        :repeat
        (jnz :zeros)
        (cmp rbx 0) (jz :norepeat)
        (movzx8 r14 (m rbp rbx 1 ,(1- lengths)))
        ,@(take 2 'r16) (add rax 3) (mov r15 rax) (jmp :run)
        :zeros
        (xor32 r14 r14) (cmp rax 17) (jnz :long)
        ,@(take 3 'r17) (add rax 3) (mov r15 rax) (jmp :run)
        :long
        ,@(take 7 'r18) (add rax 11) (mov r15 rax)
        :run
        (mov rax rbx) (add rax r15) (cmp rax ,(s 'total)) (jg :toomany)
        :fillrun
        (mov8 (m rbp rbx 1 ,lengths) r14) (add rbx 1) (sub r15 1) (jnz :fillrun)
        (jmp :lengths)
        ;; Both decoders, from the lengths.
        :tables
        (lea rbx (m rbp nil 1 ,lengths)) (mov r14 ,(s 'hlit))
        ,@(nl-canvas-native--png-build lit 'litbits 'blit)
        (lea rbx (m rbp nil 1 ,lengths)) (add rbx ,(s 'hlit))
        (mov r14 ,(s 'hdist))
        ,@(nl-canvas-native--png-build dist 'distbits 'bdist)
        :symbol
        ,@(nl-canvas-native--png-decode lit 'litbits 'dlit)
        (cmp rax 256) (jz :ended) (jg :copylen)
        (cmp r12 r13) (jge :toomuch)
        (mov8 (m rdi r12) rax) (add r12 1) (jmp :symbol)
        :copylen
        (cmp rax 285) (jg :badlength)
        (mov r15 rax) (sub r15 257)
        (mov32 rdx (m rbp r15 4 ,nl-canvas-native--png-len-extra))
        ,@(take 'rdx 'extra)
        (mov32 rbx (m rbp r15 4 ,nl-canvas-native--png-len-base)) (add rbx rax)
        ,@(nl-canvas-native--png-decode dist 'distbits 'ddist)
        (cmp rax 29) (jg :baddistance)
        (mov r15 rax)
        (mov32 rdx (m rbp r15 4 ,nl-canvas-native--png-dist-extra))
        ,@(take 'rdx 'dextra)
        (mov32 rcx (m rbp r15 4 ,nl-canvas-native--png-dist-base)) (add rax rcx)
        (mov r15 r12) (sub r15 rax) (js :farback)   ; r15: from
        (mov rax r12) (add rax rbx) (cmp rax r13) (jg :toomuch)
        :back
        (movzx8 rax (m rdi r15)) (mov8 (m rdi r12) rax)
        (add r15 1) (add r12 1) (sub rbx 1) (jnz :back)
        (jmp :symbol)
        :ended
        (mov rax ,(s 'final)) (cmp rax 0) (jz :block)
        (cmp r12 r13) (jnz :shortdata)
        (mov rdx r11) (and rdx 7) ,@(take 'rdx 'last)
        (xor32 rbx rbx)
        ,@(cl-loop for i below 4 append
                   `(,@(take 8 (intern (format "sum%d" i)))
                     (shl rbx 8) (add rbx rax)))
        ;; Adler-32 of the output: r14 a, r15 b, r12 index.
        (movabs r14 1) (xor32 r15 r15) (xor32 r12 r12) (movabs r9 65521)
        :sumblock
        (cmp r12 r13) (jge :sumdone)
        (mov rcx r12) (add rcx 65536) (cmp rcx r13) (cmovg rcx r13)
        :sumbyte
        (movzx8 rax (m rdi r12)) (add r14 rax) (add r15 r14)
        (add r12 1) (cmp r12 rcx) (jl :sumbyte)
        (mov rax r14) (xor32 rdx rdx) (div r9) (mov r14 rdx)
        (mov rax r15) (xor32 rdx rdx) (div r9) (mov r15 rdx)
        (jmp :sumblock)
        :sumdone
        (mov rax r15) (shl rax 16) (add rax r14)
        (cmp rax rbx) (jnz :badsum)
        (xor32 rax rax) (jmp :exit)
        :early (movabs rax 1) (jmp :exit)
        :badstored (movabs rax 2) (jmp :exit)
        :toomuch (movabs rax 3) (jmp :exit)
        :oversubscribed (movabs rax 5) (jmp :exit)
        :badcode (movabs rax 6) (jmp :exit)
        :norepeat (movabs rax 7) (jmp :exit)
        :toomany (movabs rax 8) (jmp :exit)
        :badlength (movabs rax 9) (jmp :exit)
        :baddistance (movabs rax 10) (jmp :exit)
        :farback (movabs rax 11) (jmp :exit)
        :shortdata (movabs rax 12) (jmp :exit)
        :badsum (movabs rax 13)
        :exit
        (pop r15) (pop r14) (pop r13) (pop r12) (pop rbp) (pop rbx) (ret)))))

(defconst nl-canvas-native--png-errors
  [nil "compressed data ends early" "bad stored block" "too much data"
   "bad block type" "over-subscribed Huffman code" "bad Huffman code"
   "repeat without a length" "too many code lengths" "bad length code"
   "bad distance code" "distance too far back" "picture data is short"
   "bad Adler-32"])

;;;; Unfiltering

(defun nl-canvas-native--png-unfilter-program ()
  "rdi rows, rsi height, rdx stride, rcx bytes per pixel.
Return -1, or the first filter type which is not known."
  (let ((abs (lambda (reg from)
               `((mov ,reg ,from) (neg ,reg) (cmovl ,reg ,from)))))
    `((push rbx) (push rbp) (push r12) (push r13) (push r14) (push r15)
      (mov rbx rcx) (mov r12 rdx) (mov r9 rdi) (xor32 r8 r8)
      :row
      (cmp r8 rsi) (jge :done)
      (movzx8 r10 (m r9)) (cmp r10 4) (jg :unknown)
      (add r9 1)
      (mov rbp r9) (sub rbp r12) (sub rbp 1)    ; the row above
      (xor32 r11 r11)
      (cmp r10 0) (jz :next)
      (cmp r10 1) (jz :sub)
      (cmp r10 2) (jz :up)
      (cmp r10 3) (jz :average)
      ;; Paeth: r13 a, r14 b, r15 c.
      :paeth
      (xor32 r13 r13) (xor32 r14 r14) (xor32 r15 r15)
      (cmp r11 rbx) (jl :p1)
      (mov rax r11) (sub rax rbx) (movzx8 r13 (m r9 rax))
      (cmp r8 0) (jz :p2)
      (movzx8 r15 (m rbp rax))
      :p1
      (cmp r8 0) (jz :p2)
      (movzx8 r14 (m rbp r11))
      :p2
      (mov rdx r14) (sub rdx r15)               ; b - c
      (mov rcx r13) (sub rcx r15)               ; a - c
      (mov rax rdx) (add rax rcx)               ; a + b - 2c
      (mov rdi rax) (neg rax) (cmovl rax rdi)   ; pc
      (mov rdi rdx) (neg rdx) (cmovl rdx rdi)   ; pa
      (mov rdi rcx) (neg rcx) (cmovl rcx rdi)   ; pb
      (cmp rdx rcx) (jg :notleft)
      (cmp rdx rax) (jg :notleft)
      (mov rdx r13) (jmp :padd)
      :notleft
      (mov rdx r14) (cmp rcx rax) (jle :padd)
      (mov rdx r15)
      :padd
      (movzx8 rax (m r9 r11)) (add rax rdx) (mov8 (m r9 r11) rax)
      (add r11 1) (cmp r11 r12) (jl :paeth)
      (jmp :next)
      :sub
      (mov r11 rbx)
      :subbyte
      (cmp r11 r12) (jge :next)
      (mov rax r11) (sub rax rbx) (movzx8 rdx (m r9 rax))
      (movzx8 rax (m r9 r11)) (add rax rdx) (mov8 (m r9 r11) rax)
      (add r11 1) (jmp :subbyte)
      :up
      (cmp r8 0) (jz :next)
      :upbyte
      (movzx8 rdx (m rbp r11))
      (movzx8 rax (m r9 r11)) (add rax rdx) (mov8 (m r9 r11) rax)
      (add r11 1) (cmp r11 r12) (jl :upbyte)
      (jmp :next)
      :average
      (xor32 rdx rdx)
      (cmp r11 rbx) (jl :a1)
      (mov rax r11) (sub rax rbx) (movzx8 rdx (m r9 rax))
      :a1
      (cmp r8 0) (jz :a2)
      (movzx8 rax (m rbp r11)) (add rdx rax)
      :a2
      (shr rdx 1)
      (movzx8 rax (m r9 r11)) (add rax rdx) (mov8 (m r9 r11) rax)
      (add r11 1) (cmp r11 r12) (jl :average)
      :next
      (add r9 r12) (add r8 1) (jmp :row)
      :unknown
      (mov rax r10) (jmp :exit)
      :done
      (movabs rax -1)
      :exit
      (pop r15) (pop r14) (pop r13) (pop r12) (pop rbp) (pop rbx) (ret))
    ))

;;;; Pixels

(defun nl-canvas-native--png-convert-program ()
  "Unfiltered rows at in to #xRRGGBBAA words at out; 1 for a bad palette index."
  (cl-flet ((s (name) (nl-canvas-native--png-s name)))
    (let ((loop-of
           (lambda (tag body)
             (let ((label (nl-canvas-native--png-l tag "x")))
               `(,(nl-canvas-native--png-l tag "go")
                 ,label
                 ,@body
                 (mov32 (m rdi) rax) (add rdi 4)
                 (add rbx 1) (cmp rbx r12) (jl ,label)
                 (jmp :next))))))
      `((push rbx) (push rbp) (push r12) (push r13) (push r14) (push r15)
        (mov rbp rdi)
        (mov rsi ,(s 'in)) (mov rdi ,(s 'out))
        (mov r12 ,(s 'w)) (mov r13 ,(s 'h))
        (mov r14 ,(s 'key))
        (xor32 r8 r8)
        :row
        (cmp r8 r13) (jge :done)
        (add rsi 1)
        (mov r9 rsi) (xor32 rbx rbx)
        (mov rax ,(s 'color))
        (cmp rax 0) (jz :grey-go)
        (cmp rax 2) (jz :rgb-go)
        (cmp rax 4) (jz :greyalpha-go)
        (cmp rax 6) (jz :rgba-go)
        (mov rax ,(s 'depth)) (cmp rax 8) (jnz :packed-go)
        ,@(funcall loop-of 'index
                   `((movzx8 rax (m r9 rbx))
                     (mov rax (m rbp rax 8 ,nl-canvas-native--png-palette))
                     (cmp rax 0) (jl :bad)))
        ,@(funcall loop-of 'packed
                   `((mov rax rbx) (imul rax ,(s 'depth)) (mov rcx rax)
                     (and rcx 7) (shr rax 3) (movzx8 rdx (m r9 rax))
                     ;; shift = 8 - depth - (bit & 7)
                     (movabs rax 8) (sub rax ,(s 'depth)) (sub rax rcx)
                     (mov rcx rax) (shr rdx rcx)
                     (mov rcx ,(s 'depth)) (movabs rax 1) (shl rax rcx)
                     (sub rax 1) (and rax rdx)
                     (mov rax (m rbp rax 8 ,nl-canvas-native--png-palette))
                     (cmp rax 0) (jl :bad)))
        ,@(funcall loop-of 'grey
                   `((movzx8 rax (m r9 rbx)) (movabs rdx 255)
                     (xor32 rcx rcx) (cmp rax r14) (cmovz rdx rcx)
                     (movabs rcx #x1010100) (imul rax rcx) (add rax rdx)))
        ,@(funcall loop-of 'greyalpha
                   `((movzx8 rax (m r9 rbx 2)) (movabs rcx #x1010100)
                     (imul rax rcx) (movzx8 rdx (m r9 rbx 2 1)) (add rax rdx)))
        ,@(funcall loop-of 'rgb
                   `((lea rcx (m rbx rbx 2))
                     (movzx8 rax (m r9 rcx)) (shl rax 8)
                     (movzx8 rdx (m r9 rcx 1 1)) (add rax rdx) (shl rax 8)
                     (movzx8 rdx (m r9 rcx 1 2)) (add rax rdx)
                     (movabs rdx 255) (xor32 rcx rcx)
                     (cmp rax r14) (cmovz rdx rcx)
                     (shl rax 8) (add rax rdx)))
        ,@(funcall loop-of 'rgba
                   `((movzx8 rax (m r9 rbx 4)) (shl rax 8)
                     (movzx8 rdx (m r9 rbx 4 1)) (add rax rdx) (shl rax 8)
                     (movzx8 rdx (m r9 rbx 4 2)) (add rax rdx) (shl rax 8)
                     (movzx8 rdx (m r9 rbx 4 3)) (add rax rdx)))
        :next
        (add rsi ,(s 'stride)) (add r8 1) (jmp :row)
        :bad (movabs rax 1) (jmp :exit)
        :done (xor32 rax rax)
        :exit
        (pop r15) (pop r14) (pop r13) (pop r12) (pop rbp) (pop rbx) (ret)))))

;;;; The encoder

;; r15 output, r14 bit buffer, r13 bits in it, r12 the pixel words, rbx x,
;; rsi the pixel, rbp the work area.

(defun nl-canvas-native--png-put (tag)
  "Append the code in rax (code + 2^32 bits) to the output; clobbers rcx, rdx."
  (let ((done (nl-canvas-native--png-l tag "done")))
    `((mov rdx rax) (shr rdx 32) (mov32 rax rax)
      (mov rcx r13) (shl rax rcx) (or r14 rax) (add r13 rdx)
      (cmp r13 32) (jl ,done)
      (cmp r15 ,(nl-canvas-native--png-s 'outend)) (jae :full)
      (mov32 (m r15) r14) (add r15 4) (shr r14 32) (sub r13 32)
      ,done)))

(defun nl-canvas-native--png-literal (tag)
  "Write the literal whose symbol is in rax."
  `((mov rax (m rbp rax 8 ,nl-canvas-native--png-literals))
    ,@(nl-canvas-native--png-put tag)))

(defun nl-canvas-native--png-common (tag)
  "Put into r8 how many pixels from rax and from rdx are equal, at most rcx."
  (let ((again (nl-canvas-native--png-l tag "again"))
        (done (nl-canvas-native--png-l tag "done")))
    `((xor32 r8 r8)
      ,again
      (cmp r8 rcx) (jge ,done)
      (mov32 r9 (m rax r8 4)) (mov32 r10 (m rdx r8 4))
      (cmp r9 r10) (jnz ,done)
      (add r8 1) (jmp ,again)
      ,done)))

(defun nl-canvas-native--png-encode-program ()
  "Write the zlib stream of the pixel words; return its length, or -1."
  (cl-flet ((s (name) (nl-canvas-native--png-s name))
            (put (tag) (nl-canvas-native--png-put tag))
            (literal (tag) (nl-canvas-native--png-literal tag))
            (common (tag) (nl-canvas-native--png-common tag)))
    `((push rbx) (push rbp) (push r12) (push r13) (push r14) (push r15)
      (mov rbp rdi)
      (mov r12 ,(s 'pix)) (mov r15 ,(s 'out))
      (mov r11 ,(s 'w)) (imul r11 ,(s 'h))      ; pixels
      (mov rax ,(s 'rotate)) (cmp rax 0) (jz :scan)
      (xor32 rsi rsi)
      :rotate
      (mov32 rax (m r12 rsi 4)) (mov rdx rax) (shl rax 8) (shr rdx 24)
      (or rax rdx) (mov32 (m r12 rsi 4) rax)
      (add rsi 1) (cmp rsi r11) (jl :rotate)
      :scan
      (xor32 rsi rsi) (xor32 rdi rdi)
      :opaque
      (movzx8 rax (m r12 rsi 4)) (cmp rax 255) (jnz :translucent)
      (add rsi 1) (cmp rsi r11) (jl :opaque)
      (movabs rax 3) (jmp :format)
      :translucent
      (movabs rdi 1) (movabs rax 4)
      :format
      (mov ,(s 'alpha) rdi) (mov ,(s 'bpp) rax)
      (imul rax ,(s 'w)) (add rax 1) (mov ,(s 'stride) rax)
      (xor32 rdx rdx) (cmp rax 32768) (jg :far)
      (movabs rdx 1)
      :far
      (mov ,(s 'far) rdx)
      (xor32 rax rax) (xor32 rcx rcx)
      :heads
      (mov (m rbp rcx 8 ,nl-canvas-native--png-head) rax)
      (add rcx 1) (cmp rcx 32768) (jl :heads)
      (movabs rax 1) (mov ,(s 's1) rax)
      (xor32 rax rax) (mov ,(s 's2) rax) (mov ,(s 'y) rax)
      ;; #x78 #x01, then the bits 1 and 01 of one final fixed block.
      (movabs r14 #x30178) (movabs r13 19)
      :row
      (mov rax ,(s 'y)) (cmp rax ,(s 'h)) (jge :end)
      (imul rax ,(s 'w)) (mov ,(s 'start) rax)
      (xor32 rax rax) (mov ,(s 'same) rax)
      (cmp rax ,(s 'far)) (jz :fresh)
      (cmp rax ,(s 'y)) (jz :fresh)
      ;; Count the rows which repeat the one above: r8.
      (xor32 r8 r8)
      :repeats
      (mov rax ,(s 'y)) (add rax r8) (cmp rax ,(s 'h)) (jge :counted)
      (imul rax ,(s 'w)) (lea rax (m r12 rax 4))
      (mov rdx ,(s 'w)) (shl rdx 2) (mov r9 rax) (sub r9 rdx)
      (xor32 rcx rcx)
      :rowcmp
      (mov32 rdx (m rax rcx 4)) (mov32 r10 (m r9 rcx 4))
      (cmp rdx r10) (jnz :counted)
      (add rcx 1) (cmp rcx ,(s 'w)) (jl :rowcmp)
      (add r8 1) (jmp :repeats)
      :counted
      (cmp r8 0) (jz :fresh)
      (mov ,(s 'same) r8)
      (imul r8 ,(s 'stride)) (mov ,(s 'mlen) r8)
      (mov rax ,(s 'stride)) (mov ,(s 'mdist) rax)
      (xor32 rax rax) (mov ,(s 'mret) rax) (jmp :match)
      ;; A row of its own: the sums of its bytes, then its pixels.
      :fresh
      (mov rax ,(s 'start)) (lea rsi (m r12 rax 4))
      (xor32 r8 r8) (xor32 r9 r9) (xor32 rcx rcx)
      :sum
      (mov32 rax (m rsi rcx 4))
      (mov rdx rax) (shr rdx 24) (add r8 rdx) (add r9 r8)
      (mov rdx rax) (shr rdx 16) (and rdx 255) (add r8 rdx) (add r9 r8)
      (mov rdx rax) (shr rdx 8) (and rdx 255) (add r8 rdx) (add r9 r8)
      (mov rdx ,(s 'alpha)) (cmp rdx 0) (jz :summed)
      (and rax 255) (add r8 rax) (add r9 r8)
      :summed
      (add rcx 1) (cmp rcx ,(s 'w)) (jl :sum)
      (mov ,(s 'ra) r8) (mov ,(s 'rb) r9)
      (xor32 rax rax) ,@(literal 'filter)
      (xor32 rbx rbx)
      :pixel
      (cmp rbx ,(s 'w)) (jge :rowend)
      (mov rsi ,(s 'start)) (add rsi rbx)
      (xor32 rax rax) (mov ,(s 'run) rax) (mov ,(s 'up) rax)
      (mov ,(s 'old) rax) (mov ,(s 'distance) rax)
      (cmp rbx 0) (jz :norun)
      (lea rax (m r12 rsi 4)) (mov rdx rax) (sub rdx 4)
      (mov rcx ,(s 'w)) (sub rcx rbx)
      ,@(common 'run)
      (mov ,(s 'run) r8)
      :norun
      (mov rax ,(s 'far)) (cmp rax 0) (jz :noup)
      (mov rax ,(s 'y)) (cmp rax 0) (jz :noup)
      (lea rax (m r12 rsi 4)) (mov rdx ,(s 'w)) (shl rdx 2)
      (mov rcx rax) (sub rcx rdx) (mov rdx rcx)
      (mov rcx ,(s 'w)) (sub rcx rbx)
      ,@(common 'up)
      (mov ,(s 'up) r8)
      :noup
      (mov rax ,(s 'run)) (cmp rax 8) (jge :choose)
      (mov rax ,(s 'up)) (cmp rax 8) (jge :choose)
      (mov rax rbx) (add rax 1) (cmp rax ,(s 'w)) (jge :choose)
      ;; The pair of pixels here: r8 its key, r9 its chain, rdi a position.
      (mov32 r8 (m r12 rsi 4)) (movabs rax 1000003) (imul r8 rax)
      (mov32 rax (m r12 rsi 4 4)) (add r8 rax)
      (mov r9 r8) (movabs rax #x2545f4914f6cdd1d) (imul r9 rax) (shr r9 48)
      (mov32 rdi (m rbp r9 4 ,nl-canvas-native--png-head))
      :chain
      (cmp rdi 0) (jz :insert)
      (sub rdi 1)
      (mov rax rsi) (sub rax rdi) (cmp rax 10923) (jg :missing)
      (mov32 rax (m r12 rdi 4)) (movabs rdx 1000003) (imul rax rdx)
      (mov32 rdx (m r12 rdi 4 4)) (add rax rdx)
      (cmp rax r8) (jz :found)
      (mov rax rdi) (and rax 16383)
      (mov32 rdi (m rbp rax 4 ,nl-canvas-native--png-prev))
      (jmp :chain)
      :missing
      (movabs rdi -1) (jmp :remember)
      :insert
      (movabs rdi -1) (jmp :remember)
      :found
      :remember
      (mov rax rsi) (and rax 16383)
      (mov32 rdx (m rbp r9 4 ,nl-canvas-native--png-head))
      (mov32 (m rbp rax 4 ,nl-canvas-native--png-prev) rdx)
      (mov rdx rsi) (add rdx 1)
      (mov32 (m rbp r9 4 ,nl-canvas-native--png-head) rdx)
      (cmp rdi 0) (jl :choose)
      ;; r9 the row of the earlier pair, r10 its column, r8 the distance.
      (mov rax rdi) (xor32 rdx rdx) (mov rcx ,(s 'w)) (div rcx)
      (mov r9 rax) (mov r10 rdx)
      (mov r8 ,(s 'y)) (imul r8 ,(s 'stride))
      (mov rax rbx) (imul rax ,(s 'bpp)) (add r8 rax)
      (imul r9 ,(s 'stride)) (sub r8 r9)
      (mov rax r10) (imul rax ,(s 'bpp)) (sub r8 rax)
      (cmp r8 32768) (jg :choose)
      (mov ,(s 'distance) r8)
      (mov rcx ,(s 'w)) (sub rcx rbx)
      (mov rax ,(s 'w)) (sub rax r10) (cmp rax rcx) (cmovl rcx rax)
      (lea rax (m r12 rsi 4)) (lea rdx (m r12 rdi 4))
      ,@(common 'old)
      (mov ,(s 'old) r8)
      :choose
      (mov r8 ,(s 'old)) (cmp r8 1) (jle :notold)
      (cmp r8 ,(s 'run)) (jle :notold)
      (cmp r8 ,(s 'up)) (jle :notold)
      (mov rax ,(s 'distance)) (jmp :copy)
      :notold
      (mov r8 ,(s 'up)) (cmp r8 0) (jz :notup)
      (cmp r8 ,(s 'run)) (jl :notup)
      (mov rax ,(s 'stride)) (jmp :copy)
      :notup
      (mov r8 ,(s 'run)) (cmp r8 0) (jz :plain)
      (mov rax ,(s 'bpp))
      :copy                          ; r8 pixels from rax bytes back
      (mov ,(s 'mdist) rax) (add rbx r8)
      (imul r8 ,(s 'bpp)) (mov ,(s 'mlen) r8)
      (movabs rax 1) (mov ,(s 'mret) rax) (jmp :match)
      :plain
      (movzx8 rax (m r12 rsi 4 3)) ,@(literal 'red)
      (movzx8 rax (m r12 rsi 4 2)) ,@(literal 'green)
      (movzx8 rax (m r12 rsi 4 1)) ,@(literal 'blue)
      (mov rax ,(s 'alpha)) (cmp rax 0) (jz :plainend)
      (movzx8 rax (m r12 rsi 4)) ,@(literal 'alpha)
      :plainend
      (add rbx 1) (jmp :pixel)
      ;; The Adler-32 of the stream takes in this row and its repeats.
      :rowend
      (movabs r8 1) (mov rax ,(s 'same)) (cmp rax 1) (cmovg r8 rax)
      (mov rax ,(s 'y)) (add rax r8) (mov ,(s 'y) rax)
      (movabs r9 65521)
      :adler
      (mov rax ,(s 'stride)) (imul rax ,(s 's1)) (add rax ,(s 's2))
      (add rax ,(s 'rb)) (xor32 rdx rdx) (div r9) (mov ,(s 's2) rdx)
      (mov rax ,(s 's1)) (add rax ,(s 'ra)) (xor32 rdx rdx) (div r9)
      (mov ,(s 's1) rdx)
      (sub r8 1) (jnz :adler)
      (jmp :row)
      ;; A copy of mlen bytes from mdist back; mret says where to go on.
      :match
      (mov rax ,(s 'mdist)) (movabs rcx 29)
      :distindex
      (mov32 rdx (m rbp rcx 4 ,nl-canvas-native--png-dist-base))
      (cmp rdx rax) (jle :distfound)
      (sub rcx 1) (jmp :distindex)
      :distfound
      (sub rax rdx) (shl rax 5)
      (mov32 rdx (m rbp rcx 4 ,nl-canvas-native--png-dist-code)) (or rax rdx)
      (mov32 rdx (m rbp rcx 4 ,nl-canvas-native--png-dist-extra)) (add rdx 5)
      (shl rdx 32) (or rax rdx) (mov ,(s 'dpart) rax)
      :piece
      (mov rax ,(s 'mlen)) (cmp rax 258) (jle :last)
      (movabs rax 258)
      (mov rdx ,(s 'mlen)) (cmp rdx 261) (jge :last)
      (movabs rax 255)
      :last
      (mov rdx ,(s 'mlen)) (sub rdx rax) (mov ,(s 'mlen) rdx)
      (mov rax (m rbp rax 8 ,nl-canvas-native--png-matches))
      ,@(put 'mlength)
      (mov rax ,(s 'dpart))
      ,@(put 'mdistance)
      (mov rax ,(s 'mlen)) (cmp rax 0) (jg :piece)
      (mov rax ,(s 'mret)) (cmp rax 1) (jz :pixel)
      (jmp :rowend)
      :end
      (movabs rax 256) ,@(literal 'stop)
      :tail
      (cmp r13 0) (jle :sumout)
      (cmp r15 ,(s 'outend)) (jae :full)
      (mov8 (m r15) r14) (add r15 1) (shr r14 8) (sub r13 8) (jmp :tail)
      :sumout
      (cmp r15 ,(s 'outend)) (jae :full)
      (mov rax ,(s 's2)) (shl rax 16) (add rax ,(s 's1))
      ,@(cl-loop for shift in '(24 16 8 0) append
                 `((mov rdx rax) ,@(and (> shift 0) `((shr rdx ,shift)))
                   (mov8 (m r15) rdx) (add r15 1)))
      (mov rax r15) (sub rax ,(s 'out)) (jmp :exit)
      :full
      (movabs rax -1)
      :exit
      (pop r15) (pop r14) (pop r13) (pop r12) (pop rbp) (pop rbx) (ret))))

;;;; Calls

(defvar nl-canvas-native--png-available 'unknown)

(defun nl-canvas-native--png-available-p ()
  "Non-nil when the PNG kernels can be assembled and run here."
  (when (eq nl-canvas-native--png-available 'unknown)
    (setq nl-canvas-native--png-available
          (and (fboundp 'ptr-call)
               (fboundp 'nl-ndarray-packed-available-p)
               (nl-ndarray-packed-available-p)
               (condition-case nil
                   (progn (mapc #'nl-canvas-native--kernel
                                '(png-crc png-inflate png-unfilter
                                          png-convert png-encode))
                          (nl-canvas-native--png-work)
                          t)
                 (error nil)))))
  nl-canvas-native--png-available)

(defun nl-canvas-native--png-run (name a &optional b c d)
  (ptr-call (nl-canvas-native--kernel name) a (or b 0) (or c 0) (or d 0) 0 0))

(defun nl-canvas-native--png-bytes-p (string)
  "Non-nil when the bytes of STRING are its characters."
  (= (string-bytes string) (length string)))

(defconst nl-canvas-native--png-crc-least 256
  "Shorter strings are summed in Lisp.")

(defun nl-canvas-native--png-crc32 (string start)
  "The CRC-32 of STRING continuing from START, or nil."
  (let ((n (length string)))
    (and (>= n nl-canvas-native--png-crc-least)
         (nl-canvas-native--png-bytes-p string)
         (or (null start) (and (integerp start) (>= start 0) (<= start #xffffffff)))
         (nl-canvas-native--png-available-p)
         (let ((addr (nl-canvas-native--png-buffer 'nl-canvas-native--png-input n)))
           (ptr-write-bytes addr string)
           (prog1 (nl-canvas-native--png-run
                   'png-crc addr n
                   (+ nl-canvas-native--png-work nl-canvas-native--png-crc)
                   (logxor (or start 0) #xffffffff))
             (nl-canvas-native--png-trim))))))

;; The loops in Lisp: `nl-canvas-compile' byte compiles them.

(defun nl-canvas-native--png-fetch (addr pixels)
  "Fill the vector PIXELS from the 32-bit words at ADDR."
  (let* ((n (length pixels))
         (four (- n (% n 4)))
         (i 0) (o 0))
    (while (< i four)
      (aset pixels i (ptr-read-u32 addr o))
      (aset pixels (+ i 1) (ptr-read-u32 addr (+ o 4)))
      (aset pixels (+ i 2) (ptr-read-u32 addr (+ o 8)))
      (aset pixels (+ i 3) (ptr-read-u32 addr (+ o 12)))
      (setq i (+ i 4) o (+ o 16)))
    (while (< i n)
      (aset pixels i (ptr-read-u32 addr o))
      (setq i (1+ i) o (+ o 4)))))

(defun nl-canvas-native--png-store (addr pixels)
  "Write the vector PIXELS as 32-bit words at ADDR."
  (let* ((n (length pixels))
         (four (- n (% n 4)))
         (i 0) (o 0))
    (while (< i four)
      (ptr-write-u32 addr o (aref pixels i))
      (ptr-write-u32 addr (+ o 4) (aref pixels (+ i 1)))
      (ptr-write-u32 addr (+ o 8) (aref pixels (+ i 2)))
      (ptr-write-u32 addr (+ o 12) (aref pixels (+ i 3)))
      (setq i (+ i 4) o (+ o 16)))
    (while (< i n)
      (ptr-write-u32 addr o (aref pixels i))
      (setq i (1+ i) o (+ o 4)))))

(defun nl-canvas-native--png-palette (palette trans)
  "Write the 256 palette words."
  (let ((colors (/ (length palette) 3))
        (o nl-canvas-native--png-palette))
    (dotimes (i 256)
      (ptr-write-u64
       nl-canvas-native--png-work o
       (if (< i colors)
           (+ (* (aref palette (* i 3)) 16777216)
              (* (aref palette (+ (* i 3) 1)) 65536)
              (* (aref palette (+ (* i 3) 2)) 256)
              (if (and trans (< i (length trans))) (aref trans i) 255))
         -1))
      (setq o (+ o 8)))))

(defun nl-canvas-native--png-pixels (data w h color depth palette trans)
  "The pixel vector of a picture with the zlib stream DATA, or nil.
The header was checked by `nl-canvas--decode-png'; errors are its own."
  (when (and (nl-canvas-native--png-bytes-p data)
             (or (null palette) (nl-canvas-native--png-bytes-p palette))
             (or (null trans) (nl-canvas-native--png-bytes-p trans))
             (nl-canvas-native--png-available-p))
    (unless (and (> (length data) 6)
                 (= (logand (aref data 0) 15) 8)
                 (= (% (+ (* 256 (aref data 0)) (aref data 1)) 31) 0)
                 (= (logand (aref data 1) 32) 0))
      (nl-canvas--error 'png "not a zlib stream"))
    (let* ((channels (cond ((= color 0) 1) ((= color 2) 3) ((= color 3) 1)
                           ((= color 4) 2) (t 4)))
           (stride (/ (+ (* w channels depth) 7) 8))
           (size (* h (1+ stride)))
           (in (nl-canvas-native--png-buffer 'nl-canvas-native--png-input
                                             (length data)))
           (raw (nl-canvas-native--png-buffer 'nl-canvas-native--png-raw size))
           code)
      (unwind-protect
          (progn
            (ptr-write-bytes in data)
            (nl-canvas-native--png-set 'in in)
            (nl-canvas-native--png-set 'inlen (length data))
            (nl-canvas-native--png-set 'out raw)
            (nl-canvas-native--png-set 'size size)
            (setq code (nl-canvas-native--png-run 'png-inflate
                                                  nl-canvas-native--png-work))
            (setq nl-canvas-native-png-calls (1+ nl-canvas-native-png-calls))
            (unless (= code 0)
              (nl-canvas--error 'png (aref nl-canvas-native--png-errors code)))
            (setq code (nl-canvas-native--png-run
                        'png-unfilter raw h stride (if (= depth 8) channels 1)))
            (unless (= code -1)
              (nl-canvas--error 'png "unknown filter %d" code))
            (let ((out (nl-canvas-native--png-buffer
                        'nl-canvas-native--png-output (* 4 w h)))
                  (pixels (make-vector (* w h) 0)))
              (when (= color 3) (nl-canvas-native--png-palette palette trans))
              (nl-canvas-native--png-set 'in raw)
              (nl-canvas-native--png-set 'out out)
              (nl-canvas-native--png-set 'w w)
              (nl-canvas-native--png-set 'h h)
              (nl-canvas-native--png-set 'stride stride)
              (nl-canvas-native--png-set 'color color)
              (nl-canvas-native--png-set 'depth depth)
              (nl-canvas-native--png-set
               'key (cond ((and trans (= color 0) (>= (length trans) 2))
                           (aref trans 1))
                          ((and trans (= color 2) (>= (length trans) 6))
                           (+ (* (aref trans 1) 65536) (* (aref trans 3) 256)
                              (aref trans 5)))
                          (t -1)))
              (unless (= 0 (nl-canvas-native--png-run
                            'png-convert nl-canvas-native--png-work))
                (nl-canvas--error 'png "palette index out of range"))
              (nl-canvas-native--png-fetch out pixels)
              pixels))
        (nl-canvas-native--png-trim)))))

(defun nl-canvas-native--png-ready (canvas)
  "Bytes which CANVAS has ready and which are exactly its pixels, or nil."
  (let* ((backend (nl-canvas--canvas-backend canvas))
         (ready (cond ((nl-canvas--canvas-frame canvas)
                       (nl-canvas--canvas-frame canvas))
                      ((and backend (eq (nl-canvas--backend-sync backend)
                                        #'nl-canvas-native--sync))
                       (nl-canvas--ready-bytes canvas)))))
    (and ready
         (not (nth 1 ready))
         (= (length (car ready))
            (* 4 (nl-canvas--canvas-width canvas)
               (nl-canvas--canvas-height canvas)))
         (nl-canvas-native--png-bytes-p (car ready))
         (car ready))))

(defun nl-canvas-native--png-encode (canvas)
  "CANVAS as a PNG file, or nil."
  (when (nl-canvas-native--png-available-p)
    (let* ((w (nl-canvas--canvas-width canvas))
           (h (nl-canvas--canvas-height canvas))
           (n (* w h))
           (bytes (nl-canvas-native--png-ready canvas))
           (pixels (and (not bytes) (nl-canvas--peek canvas))))
      (when (and (> n 0) (or bytes (= (length pixels) n)))
        (unwind-protect
            (let* ((pix (nl-canvas-native--png-buffer
                         'nl-canvas-native--png-raw (* 4 n)))
                   (room (+ (* 5 n) (* 2 h) 1024))
                   (out (nl-canvas-native--png-buffer
                         'nl-canvas-native--png-output room))
                   length alpha)
              (if bytes
                  (ptr-write-bytes pix bytes)
                (nl-canvas-native--png-store pix pixels))
              (nl-canvas-native--png-set 'pix pix)
              (nl-canvas-native--png-set 'rotate (if bytes 1 0))
              (nl-canvas-native--png-set 'w w)
              (nl-canvas-native--png-set 'h h)
              (nl-canvas-native--png-set 'out out)
              (nl-canvas-native--png-set 'outend (+ out room -16))
              (setq length (nl-canvas-native--png-run
                            'png-encode nl-canvas-native--png-work))
              (when (> length 0)
                (setq alpha (= (nl-canvas-native--png-get 'alpha) 1))
                (setq nl-canvas-native-png-calls (1+ nl-canvas-native-png-calls))
                (let ((zlib (ptr-read-bytes out length)))
                  (concat nl-canvas--png-magic
                          (nl-canvas--chunk
                           "IHDR" (concat (nl-canvas--be32 w) (nl-canvas--be32 h)
                                          (unibyte-string 8 (if alpha 6 2) 0 0 0)))
                          (nl-canvas--chunk "IDAT" zlib)
                          (nl-canvas--chunk "IEND" "")))))
          (nl-canvas-native--png-trim))))))

(when (boundp 'nl-canvas--hot-functions)
  (dolist (f '(nl-canvas-native--png-fetch nl-canvas-native--png-store))
    (add-to-list 'nl-canvas--hot-functions f)))

(when (and (fboundp 'ptr-call) (fboundp 'nl-ndarray-packed--map))
  (setq nl-canvas--crc32-function #'nl-canvas-native--png-crc32
        nl-canvas--pixels-function #'nl-canvas-native--png-pixels
        nl-canvas--encode-function #'nl-canvas-native--png-encode))

(provide 'nl-canvas-native-png)
;;; nl-canvas-native-png.el ends here
