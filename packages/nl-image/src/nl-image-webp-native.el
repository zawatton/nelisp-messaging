;;; nl-image-webp-native.el --- Lossless WebP in machine code -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; VP8L with the exact results of nl-image-webp.el: the same pixels, the same
;; errors in the same order and the same accounting of work.  Lisp reads the
;; transform list and the few bits in front of each image; one kernel reads the
;; prefix codes and decodes the pixels, and small kernels undo the transforms.
;; Every entry point returns nil when machine code cannot be used, before any
;; state of the caller is changed, and the Lisp code then does the work.

;;; Code:

(require 'nl-image-common)
(require 'nl-image-native)
(require 'nl-image-webp)

(declare-function ptr-read-bytes "ext:nelisp")
(declare-function ptr-write-bytes "ext:nelisp")
(declare-function ptr-read-u32 "ext:nelisp")
(declare-function ptr-read-u64 "ext:nelisp")
(declare-function ptr-write-u32 "ext:nelisp")
(declare-function ptr-write-u64 "ext:nelisp")
(declare-function nl-image-webp--make-bits "nl-image-webp")
(declare-function nl-image-webp--read "nl-image-webp")
(declare-function nl-image-webp--add "nl-image-webp")
(declare-function nl-image-webp--check-end "nl-image-webp")
(declare-function nl-image-webp--vp8l-size "nl-image-webp")
(declare-function nl-image-webp--bits-data "nl-image-webp")
(declare-function nl-image-webp--bits-pos "nl-image-webp")
(declare-function nl-image-webp--bits-end "nl-image-webp")
(declare-function nl-image-webp--bits-buf "nl-image-webp")
(declare-function nl-image-webp--bits-cnt "nl-image-webp")
(declare-function nl-image-webp--bits-over "nl-image-webp")
(defvar nl-image-webp--order)
(defvar nl-image-webp--distance-map)

;;; Work area of the image kernel

;; 64-bit slots first, then scratch arrays.
(defconst nl-image-webp-native--slots
  '((buf . 0) (cnt . 8) (pos . 16) (end . 24) (over . 32) (data . 40)
    (width . 48) (total . 56) (cbits . 64) (meta . 72) (mbits . 80)
    (mwidth . 88) (ngroups . 96) (tables . 104) (cap . 112) (cache . 120)
    (out . 128) (work . 136) (groups . 144) (used . 152) (csize . 160)
    (g . 168) (k . 176) (alpha . 184) (ret . 192) (bn . 200) (bdst . 208)
    (btotal . 216) (sym . 224) (left . 232) (prev . 240) (tmp . 248)
    (bsrc . 10112) (bcap . 10120) (len . 10128) (i . 10136)))
(defconst nl-image-webp-native--count 256)
(defconst nl-image-webp-native--next 384)
(defconst nl-image-webp-native--sub 512)
(defconst nl-image-webp-native--offsets 768)
(defconst nl-image-webp-native--metalen 1792)
(defconst nl-image-webp-native--morder 1824)
(defconst nl-image-webp-native--dmap 1856)
(defconst nl-image-webp-native--metatable 2096)
(defconst nl-image-webp-native--lengths 3120)
(defconst nl-image-webp-native--codes 5456)
(defconst nl-image-webp-native--bytes 12288)

(defconst nl-image-webp-native--max-entries (* 16 1024 1024)
  "Table entries above which the Lisp code does the work.")

;;; Program pieces

(defvar nl-image-webp-native--labels 0)

(defun nl-image-webp-native--label (name)
  (setq nl-image-webp-native--labels (1+ nl-image-webp-native--labels))
  (intern (format ":%s-%d" name nl-image-webp-native--labels)))

(defun nl-image-webp-native--s (name)
  "Return the memory operand of the slot NAME."
  (list 'm 'r15 nil 1 (cdr (assq name nl-image-webp-native--slots))))

(defun nl-image-webp-native--fill ()
  "Have 32 bits in r8; r9 is their count, r10 the position, r11 the data."
  (let ((top (nl-image-webp-native--label "fill"))
        (pad (nl-image-webp-native--label "pad"))
        (next (nl-image-webp-native--label "fnext"))
        (done (nl-image-webp-native--label "fdone")))
    `(,top
      (cmp r9 32) (jge ,done)
      (cmp r10 ,(nl-image-webp-native--s 'end)) (jge ,pad)
      (movzx8 rax (m r11 r10)) (mov rcx r9) (shl rax rcx) (or r8 rax)
      (add r10 1) (jmp ,next)
      ,pad
      (add ,(nl-image-webp-native--s 'over) 1)
      (cmp ,(nl-image-webp-native--s 'over) 16) (jg :err1)
      ,next
      (add r9 8) (jmp ,top)
      ,done)))

(defun nl-image-webp-native--read (n)
  "Read N bits (a number, or a memory operand) into rax; uses rcx."
  (let ((have (nl-image-webp-native--label "have")))
    `(,@(if (integerp n) `((movabs rcx ,n)) `((mov rcx ,n)))
      (cmp r9 rcx) (jge ,have)
      ,@(nl-image-webp-native--fill)
      ,@(if (integerp n) `((movabs rcx ,n)) `((mov rcx ,n)))
      ,have
      (movabs rax 1) (shl rax rcx) (sub rax 1) (and rax r8)
      (shr r8 rcx) (sub r9 rcx))))

(defun nl-image-webp-native--symbol ()
  "Read into rax a symbol of the table at rsi; uses rcx, rdx and rbx."
  (let ((have (nl-image-webp-native--label "shave"))
        (leaf (nl-image-webp-native--label "leaf")))
    `((cmp r9 16) (jge ,have)
      ,@(nl-image-webp-native--fill)
      ,have
      (mov rax r8) (and rax 255) (mov32 rax (m rsi rax 4))
      (mov rcx rax) (shr rcx 31) (jz ,leaf)
      (mov rcx rax) (and rcx 15)
      (movabs rbx 1) (shl rbx rcx) (sub rbx 1)
      (mov rdx r8) (shr rdx 8) (and rdx rbx)
      (shr rax 4) (and rax #x7ffffff) (add rax rdx)
      (mov32 rax (m rsi rax 4))
      ,leaf
      (mov rcx rax) (shr rcx 16) (shr r8 rcx) (sub r9 rcx) (and rax 65535))))

(defun nl-image-webp-native--spend (amount)
  "Take the register AMOUNT from the work left."
  `((sub ,(nl-image-webp-native--s 'work) ,amount) (js :err8)))

(defun nl-image-webp-native--zero (offset count)
  "Clear COUNT (a register) bytes at OFFSET of the work area; uses rax, rdx."
  (let ((top (nl-image-webp-native--label "zero"))
        (done (nl-image-webp-native--label "zdone")))
    `((xor rax rax) (xor rdx rdx)
      ,top (cmp rdx ,count) (jge ,done)
      (mov8 (m r15 rdx 1 ,offset) rax) (add rdx 1) (jmp ,top)
      ,done)))

(defun nl-image-webp-native--build ()
  "Make a table from the lengths at [bsrc] like `nl-image-webp--build'."
  (let ((s #'nl-image-webp-native--s)
        (count nl-image-webp-native--count)
        (next nl-image-webp-native--next)
        (sub nl-image-webp-native--sub)
        (offsets nl-image-webp-native--offsets)
        (codes nl-image-webp-native--codes))
    `(:build
      (mov rax ,(funcall s 'bn)) (add rax 256)
      ,@(nl-image-webp-native--spend 'rax)
      (xor rax rax) (xor rcx rcx)
      :bz (mov (m r15 rcx 8 ,count) rax) (add rcx 1) (cmp rcx 16) (jl :bz)
      (mov rsi ,(funcall s 'bsrc)) (mov rdi ,(funcall s 'bn))
      (xor r12 r12) (xor r13 r13) (xor r14 r14) (xor rbx rbx)
      :bcount
      (cmp rbx rdi) (jge :bcounted)
      (movzx8 rcx (m rsi rbx)) (test rcx rcx) (jz :bcnext)
      (add (m r15 rcx 8 ,count) 1) (add r12 1) (mov r13 rbx)
      (movabs rax 32768) (shr rax rcx) (add r14 rax)
      :bcnext (add rbx 1) (jmp :bcount)
      :bcounted
      (cmp r12 1) (jnz :bmany)
      (movabs rbx 256) (cmp ,(funcall s 'bcap) rbx) (jl :err9)
      (mov ,(funcall s 'btotal) rbx)
      (mov rsi ,(funcall s 'bdst)) (xor rcx rcx)
      :bone (mov32 (m rsi rcx 4) r13) (add rcx 1) (cmp rcx 256) (jl :bone)
      (jmp :bret)
      :bmany
      (cmp r14 32768) (jnz :err2)
      ;; The first code of every length.
      (xor rax rax) (movabs rcx 1)
      :bnx (mov (m r15 rcx 8 ,next) rax) (add rax (m r15 rcx 8 ,count))
      (add rax rax) (add rcx 1) (cmp rcx 16) (jl :bnx)
      (movabs rcx 256) ,@(nl-image-webp-native--zero sub 'rcx)
      (mov rsi ,(funcall s 'bsrc)) (xor rbx rbx)
      :brev
      (cmp rbx rdi) (jge :breved)
      (movzx8 rcx (m rsi rbx)) (test rcx rcx) (jz :brnext)
      (mov rax (m r15 rcx 8 ,next)) (add (m r15 rcx 8 ,next) 1)
      (xor rdx rdx) (mov r12 rcx)
      :brbit (add rdx rdx) (mov r13 rax) (and r13 1) (or rdx r13) (shr rax 1)
      (sub r12 1) (jnz :brbit)
      (mov16 (m r15 rbx 2 ,codes) rdx)
      (cmp rcx 8) (jle :brnext)
      (and rdx 255) (sub rcx 8)
      (movzx8 rax (m r15 rdx 1 ,sub)) (cmp rax rcx) (jge :brnext)
      (mov8 (m r15 rdx 1 ,sub) rcx)
      :brnext (add rbx 1) (jmp :brev)
      :breved
      ;; Where the second level tables go.
      (movabs r12 256) (xor rbx rbx)
      :boff
      (movzx8 rcx (m r15 rbx 1 ,sub)) (test rcx rcx) (jz :bofn)
      (mov32 (m r15 rbx 4 ,offsets) r12)
      (movabs rax 1) (shl rax rcx) (add r12 rax)
      :bofn (add rbx 1) (cmp rbx 256) (jl :boff)
      (cmp ,(funcall s 'bcap) r12) (jl :err9)
      ,@(nl-image-webp-native--spend 'r12)
      (mov ,(funcall s 'btotal) r12)
      (mov rsi ,(funcall s 'bdst)) (xor rbx rbx)
      :blink
      (movzx8 rcx (m r15 rbx 1 ,sub)) (test rcx rcx) (jz :bln)
      (mov32 rax (m r15 rbx 4 ,offsets)) (shl rax 4) (or rax rcx)
      (movabs rdx #x80000000) (or rax rdx)
      (mov32 (m rsi rbx 4) rax)
      :bln (add rbx 1) (cmp rbx 256) (jl :blink)
      (xor rbx rbx)
      :bent
      (cmp rbx rdi) (jge :bret)
      (mov rax ,(funcall s 'bsrc))
      (movzx8 rcx (m rax rbx)) (test rcx rcx) (jz :bentn)
      (movzx16 rdx (m r15 rbx 2 ,codes))
      (mov r13 rcx) (shl r13 16) (or r13 rbx) ; the entry
      (cmp rcx 8) (jg :blong)
      (movabs r14 1) (shl r14 rcx)
      :bshort (cmp rdx 256) (jge :bentn)
      (mov32 (m rsi rdx 4) r13) (add rdx r14) (jmp :bshort)
      :blong
      (mov rax rdx) (and rax 255) (shr rdx 8) ; low and i
      (sub rcx 8) (movabs r14 1) (shl r14 rcx) ; step
      (movzx8 rcx (m r15 rax 1 ,sub)) (movabs r12 1) (shl r12 rcx) ; size
      (mov32 rax (m r15 rax 4 ,offsets)) (lea rax (m rsi rax 4))
      :blf (cmp rdx r12) (jge :bentn)
      (mov32 (m rax rdx 4) r13) (add rdx r14) (jmp :blf)
      :bentn (add rbx 1) (jmp :bent)
      :bret
      (cmp ,(funcall s 'ret) 0) (jz :built-meta) (jmp :built-main))))

(defun nl-image-webp-native--read-codes ()
  "Read the five prefix codes of every group like `nl-image-webp--read-code'."
  (let ((s #'nl-image-webp-native--s)
        (lengths nl-image-webp-native--lengths)
        (metalen nl-image-webp-native--metalen))
    `((xor rax rax) (mov ,(funcall s 'g) rax) (mov ,(funcall s 'used) rax)
      :group (mov rax ,(funcall s 'g)) (cmp rax ,(funcall s 'ngroups)) (jge :pixels)
      (xor rax rax) (mov ,(funcall s 'k) rax)
      :code
      (mov rax ,(funcall s 'k))
      (movabs rbx 256)
      (test rax rax) (jnz :a1)
      (movabs rbx 280) (add rbx ,(funcall s 'csize))
      :a1 (cmp rax 4) (jnz :a2) (movabs rbx 40)
      :a2 (mov ,(funcall s 'alpha) rbx)
      ,@(nl-image-webp-native--zero lengths 'rbx)
      ,@(nl-image-webp-native--read 1)
      (test rax rax) (jz :full)
      ;; The simple form.
      ,@(nl-image-webp-native--read 1)
      (mov ,(funcall s 'left) rax)
      ,@(nl-image-webp-native--read 1)
      (movabs rbx 1) (test rax rax) (jz :sbits) (movabs rbx 8)
      :sbits (mov ,(funcall s 'tmp) rbx)
      ,@(nl-image-webp-native--read (funcall s 'tmp))
      (cmp rax ,(funcall s 'alpha)) (jge :err3)
      (mov8 (m r15 rax 1 ,lengths) 1)
      (cmp ,(funcall s 'left) 0) (jz :main)
      ,@(nl-image-webp-native--read 8)
      (cmp rax ,(funcall s 'alpha)) (jge :err3)
      (mov8 (m r15 rax 1 ,lengths) 1)
      (jmp :main)
      :full
      (movabs rbx 19) ,@(nl-image-webp-native--zero metalen 'rbx)
      ,@(nl-image-webp-native--read 4)
      (add rax 4) (mov ,(funcall s 'left) rax)
      (xor rax rax) (mov ,(funcall s 'i) rax)
      :ml (mov rax ,(funcall s 'i)) (cmp rax ,(funcall s 'left)) (jge :mld)
      ,@(nl-image-webp-native--read 3)
      (mov rdx ,(funcall s 'i))
      (movzx8 rdx (m r15 rdx 1 ,nl-image-webp-native--morder))
      (mov8 (m r15 rdx 1 ,metalen) rax)
      (add ,(funcall s 'i) 1) (jmp :ml)
      :mld
      (lea rax (m r15 nil 1 ,metalen)) (mov ,(funcall s 'bsrc) rax)
      (movabs rax 19) (mov ,(funcall s 'bn) rax)
      (lea rax (m r15 nil 1 ,nl-image-webp-native--metatable)) (mov ,(funcall s 'bdst) rax)
      (movabs rax 256) (mov ,(funcall s 'bcap) rax)
      (xor rax rax) (mov ,(funcall s 'ret) rax)
      (jmp :build)
      :built-meta
      ,@(nl-image-webp-native--read 1)
      (test rax rax) (jz :lall)
      ,@(nl-image-webp-native--read 3)
      (add rax rax) (add rax 2) (mov ,(funcall s 'tmp) rax)
      ,@(nl-image-webp-native--read (funcall s 'tmp))
      (add rax 2) (jmp :lhave)
      :lall (mov rax ,(funcall s 'alpha))
      :lhave
      (cmp rax ,(funcall s 'alpha)) (jg :err4)
      (mov ,(funcall s 'left) rax)
      (xor rax rax) (mov ,(funcall s 'sym) rax)
      (movabs rax 8) (mov ,(funcall s 'prev) rax)
      :cl (mov rax ,(funcall s 'sym)) (cmp rax ,(funcall s 'alpha)) (jge :main)
      (cmp ,(funcall s 'left) 0) (jle :main)
      (sub ,(funcall s 'left) 1)
      (lea rsi (m r15 nil 1 ,nl-image-webp-native--metatable))
      ,@(nl-image-webp-native--symbol)
      (cmp rax 16) (jge :rep)
      (mov rdx ,(funcall s 'sym))
      (mov8 (m r15 rdx 1 ,lengths) rax)
      (add ,(funcall s 'sym) 1)
      (test rax rax) (jz :cl)
      (mov ,(funcall s 'prev) rax) (jmp :cl)
      :rep
      (mov ,(funcall s 'i) rax)
      (cmp rax 16) (jnz :r17)
      ,@(nl-image-webp-native--read 2)
      (add rax 3) (mov r12 ,(funcall s 'prev)) (jmp :rfill)
      :r17 (cmp rax 17) (jnz :r18)
      ,@(nl-image-webp-native--read 3)
      (add rax 3) (xor r12 r12) (jmp :rfill)
      :r18
      ,@(nl-image-webp-native--read 7)
      (add rax 11) (xor r12 r12)
      :rfill
      (mov rdx ,(funcall s 'sym))
      (mov rbx rax) (add rbx rdx)
      (cmp rbx ,(funcall s 'alpha)) (jg :err5)
      :rf (mov8 (m r15 rdx 1 ,lengths) r12) (add rdx 1) (sub rax 1) (jnz :rf)
      (mov ,(funcall s 'sym) rdx)
      (jmp :cl)
      :main
      (lea rax (m r15 nil 1 ,lengths)) (mov ,(funcall s 'bsrc) rax)
      (mov rax ,(funcall s 'alpha)) (mov ,(funcall s 'bn) rax)
      (mov rax ,(funcall s 'used)) (mov rbx ,(funcall s 'cap)) (sub rbx rax)
      (mov ,(funcall s 'bcap) rbx)
      (shl rax 2) (add rax ,(funcall s 'tables)) (mov ,(funcall s 'bdst) rax)
      (movabs rax 1) (mov ,(funcall s 'ret) rax)
      (jmp :build)
      :built-main
      ;; groups[5g+k] = used
      (mov rax ,(funcall s 'g)) (lea rax (m rax rax 4)) (add rax ,(funcall s 'k))
      (mov rbx ,(funcall s 'groups)) (mov rdx ,(funcall s 'used))
      (mov32 (m rbx rax 4) rdx)
      (add rdx ,(funcall s 'btotal)) (mov ,(funcall s 'used) rdx)
      (add ,(funcall s 'k) 1) (cmp ,(funcall s 'k) 5) (jl :code)
      (add ,(funcall s 'g) 1) (jmp :group))))

(defun nl-image-webp-native--table (k)
  "Point rsi at the table K of the group whose offsets are at r13."
  `((mov32 rsi (m r13 nil 1 ,(* 4 k))) (shl rsi 2)
    (add rsi ,(nl-image-webp-native--s 'tables))))

(defun nl-image-webp-native--insert ()
  "Put the colour in rdi into the cache; uses rax, rcx and rdx."
  (let ((none (nl-image-webp-native--label "nocache")))
    `((cmp ,(nl-image-webp-native--s 'cbits) 0) (jz ,none)
      (movabs rax #x1e35a7bd) (imul rax rdi) (shl rax 32)
      (movabs rcx 64) (sub rcx ,(nl-image-webp-native--s 'cbits)) (shr rax rcx)
      (mov rdx ,(nl-image-webp-native--s 'cache))
      (mov32 (m rdx rax 4) rdi)
      ,none)))

(defun nl-image-webp-native--prefix ()
  "Turn the prefix symbol in rdi into its value in rax, reading more bits."
  (let ((small (nl-image-webp-native--label "small"))
        (done (nl-image-webp-native--label "pdone")))
    `((cmp rdi 4) (jl ,small)
      (mov rax rdi) (sub rax 2) (shr rax 1)
      (mov ,(nl-image-webp-native--s 'tmp) rax)
      ,@(nl-image-webp-native--read (nl-image-webp-native--s 'tmp))
      (and rdi 1) (add rdi 2)
      (mov rcx ,(nl-image-webp-native--s 'tmp)) (shl rdi rcx)
      (add rax rdi) (add rax 1) (jmp ,done)
      ,small (mov rax rdi) (add rax 1)
      ,done)))

(defun nl-image-webp-native--pixels ()
  "Decode the pixels; r12 is the position, r13 the group, r14 the output."
  (let ((s #'nl-image-webp-native--s))
    `(:pixels
      (mov rax ,(funcall s 'total))
      ,@(nl-image-webp-native--spend 'rax)
      (mov rax ,(funcall s 'cache)) (xor rdx rdx) (xor rcx rcx)
      :cz (cmp rcx ,(funcall s 'csize)) (jge :czd)
      (mov32 (m rax rcx 4) rdx) (add rcx 1) (jmp :cz)
      :czd
      (xor r12 r12) (mov r13 ,(funcall s 'groups)) (mov r14 ,(funcall s 'out))
      :pix
      (cmp r12 ,(funcall s 'total)) (jge :done)
      (cmp ,(funcall s 'meta) 0) (jz :nometa)
      (mov rax r12) (cqo) (mov rbx ,(funcall s 'width)) (idiv rbx)
      (mov rcx ,(funcall s 'mbits)) (shr rax rcx) (shr rdx rcx)
      (imul rax ,(funcall s 'mwidth)) (add rax rdx)
      (mov rbx ,(funcall s 'meta)) (mov32 rax (m rbx rax 4))
      (lea rax (m rax rax 4)) (shl rax 2) (add rax ,(funcall s 'groups))
      (mov r13 rax)
      :nometa
      ,@(nl-image-webp-native--table 0)
      ,@(nl-image-webp-native--symbol)
      (cmp rax 256) (jge :notlit)
      (mov rdi rax) (shl rdi 8)
      ,@(nl-image-webp-native--table 1)
      ,@(nl-image-webp-native--symbol)
      (shl rax 16) (or rdi rax)
      ,@(nl-image-webp-native--table 2)
      ,@(nl-image-webp-native--symbol)
      (or rdi rax)
      ,@(nl-image-webp-native--table 3)
      ,@(nl-image-webp-native--symbol)
      (shl rax 24) (or rdi rax)
      (mov32 (m r14 r12 4) rdi) (add r12 1)
      ,@(nl-image-webp-native--insert)
      (jmp :pix)
      :notlit
      (cmp rax 280) (jge :cached)
      (mov rdi rax) (sub rdi 256)
      ,@(nl-image-webp-native--prefix)
      (mov ,(funcall s 'len) rax)
      ,@(nl-image-webp-native--table 4)
      ,@(nl-image-webp-native--symbol)
      (mov rdi rax)
      ,@(nl-image-webp-native--prefix)
      (cmp rax 120) (jle :near)
      (sub rax 120) (jmp :dist)
      :near
      (movsx8 rbx (m r15 rax 2 ,(- nl-image-webp-native--dmap 1))) ; dy
      (movsx8 rax (m r15 rax 2 ,(- nl-image-webp-native--dmap 2))) ; dx
      (imul rbx ,(funcall s 'width)) (add rax rbx)
      (cmp rax 1) (jge :dist) (movabs rax 1)
      :dist
      (mov rsi r12) (sub rsi rax) (js :err6)    ; from
      (mov rbx r12) (add rbx ,(funcall s 'len)) ; end
      (cmp rbx ,(funcall s 'total)) (jg :err6)
      :copy (cmp r12 rbx) (jge :pix)
      (mov32 rdi (m r14 rsi 4)) (mov32 (m r14 r12 4) rdi)
      ,@(nl-image-webp-native--insert)
      (add r12 1) (add rsi 1) (jmp :copy)
      :cached
      (sub rax 280) (cmp rax ,(funcall s 'csize)) (jge :err7)
      (mov rdx ,(funcall s 'cache)) (mov32 rdi (m rdx rax 4))
      (mov32 (m r14 r12 4) rdi) (add r12 1)
      ,@(nl-image-webp-native--insert)
      (jmp :pix))))

(defun nl-image-native--webp-image-program ()
  (let ((s #'nl-image-webp-native--s))
    (append
     `((push rbx) (push rbp) (push r12) (push r13) (push r14) (push r15)
       (mov r15 (m rdi))
       (mov r8 ,(funcall s 'buf)) (mov r9 ,(funcall s 'cnt))
       (mov r10 ,(funcall s 'pos)) (mov r11 ,(funcall s 'data)))
     (nl-image-webp-native--read-codes)
     (nl-image-webp-native--pixels)
     (nl-image-webp-native--build)
     `(:done
       (mov ,(funcall s 'buf) r8) (mov ,(funcall s 'cnt) r9)
       (mov ,(funcall s 'pos) r10)
       (xor rax rax) (jmp :exit))
     (apply #'append
            (mapcar (lambda (n)
                      `(,(intern (format ":err%d" n)) (movabs rax ,n) (jmp :exit)))
                    '(1 2 3 4 5 6 7 8 9)))
     `(:exit (pop r15) (pop r14) (pop r13) (pop r12) (pop rbp) (pop rbx) (ret)))))

;;; Transform kernels; each takes its numbers from the parameter block

(defun nl-image-webp-native--abs (reg tmp)
  `((mov ,tmp ,reg) (neg ,reg) (cmovl ,reg ,tmp)))

(defun nl-image-webp-native--average (a b tmp)
  "Put the average of the colours A and B into A; B is kept, TMP is lost."
  ;; The mask is sign extended; A has nothing above 32 bits.
  `((mov ,tmp ,a) (and ,tmp ,b) (xor ,a ,b) (and ,a #xfefefefe)
    (shr ,a 1) (add ,a ,tmp)))

(defun nl-image-webp-native--clip (reg)
  "Limit REG to 0..255; uses r12."
  `((xor r12 r12) (cmp ,reg 0) (cmovl ,reg r12)
    (movabs r12 255) (cmp ,reg r12) (cmovg ,reg r12)))

(defun nl-image-native--webp-unpredict-program ()
  ;; data width height modes bits
  ;; r8 pixel address, r9 width*4, r10 x, r11 y, r13 bits, r14 width.
  (let ((avg #'nl-image-webp-native--average))
    (append
     `((push rbx) (push rbp) (push r12) (push r13) (push r14) (push r15)
       (mov r8 (m rdi)) (mov r14 (m rdi nil 1 8)) (mov rbp (m rdi nil 1 16))
       (mov r15 (m rdi nil 1 24)) (mov r13 (m rdi nil 1 32))
       (mov r9 r14) (shl r9 2)
       (push r15)                       ; the modes
       ;; The first pixel, then the first row.
       (mov32 rax (m r8)) (movabs rbx #xff000000) ,@(nl-image-webp-native--add4)
       (mov32 (m r8) rax)
       (movabs r10 1)
       :row0 (cmp r10 r14) (jge :row0d)
       (add r8 4)
       (mov32 rax (m r8)) (mov32 rbx (m r8 nil 1 -4)) ,@(nl-image-webp-native--add4)
       (mov32 (m r8) rax)
       (add r10 1) (jmp :row0)
       :row0d
       (add r8 4)
       (movabs r11 1)
       :row (cmp r11 rbp) (jge :out)
       ;; (y >> bits) * mw
       (mov rcx r13) (movabs rax 1) (shl rax rcx) (add rax r14) (sub rax 1)
       (shr rax rcx) (mov rbx r11) (shr rbx rcx) (imul rax rbx)
       (mov rsi (m rsp)) (lea rsi (m rsi rax 4))
       (mov rdi r8) (sub rdi r9)          ; the pixel above
       (mov32 rax (m r8)) (mov32 rbx (m rdi)) ,@(nl-image-webp-native--add4)
       (mov32 (m r8) rax)
       (movabs r10 1)
       :col (cmp r10 r14) (jge :rowend)
       (add r8 4) (add rdi 4)
       (mov rcx r13) (mov rax r10) (shr rax rcx)
       (mov32 rax (m rsi rax 4)) (shr rax 8) (and rax 15)
       (cmp rax 1) (jnz :m2) (mov32 rax (m r8 nil 1 -4)) (jmp :add)
       :m2 (cmp rax 2) (jnz :m3) (mov32 rax (m rdi)) (jmp :add)
       :m3 (cmp rax 3) (jnz :m4) (mov32 rax (m rdi nil 1 4)) (jmp :add)
       :m4 (cmp rax 4) (jnz :m5) (mov32 rax (m rdi nil 1 -4)) (jmp :add)
       :m5 (cmp rax 5) (jnz :m6)
       (mov32 rax (m r8 nil 1 -4)) (mov32 rbx (m rdi nil 1 4))
       ,@(funcall avg 'rax 'rbx 'rcx)
       (mov32 rbx (m rdi)) ,@(funcall avg 'rax 'rbx 'rcx) (jmp :add)
       :m6 (cmp rax 6) (jnz :m7)
       (mov32 rax (m r8 nil 1 -4)) (mov32 rbx (m rdi nil 1 -4))
       ,@(funcall avg 'rax 'rbx 'rcx) (jmp :add)
       :m7 (cmp rax 7) (jnz :m8)
       (mov32 rax (m r8 nil 1 -4)) (mov32 rbx (m rdi))
       ,@(funcall avg 'rax 'rbx 'rcx) (jmp :add)
       :m8 (cmp rax 8) (jnz :m9)
       (mov32 rax (m rdi nil 1 -4)) (mov32 rbx (m rdi))
       ,@(funcall avg 'rax 'rbx 'rcx) (jmp :add)
       :m9 (cmp rax 9) (jnz :m10)
       (mov32 rax (m rdi)) (mov32 rbx (m rdi nil 1 4))
       ,@(funcall avg 'rax 'rbx 'rcx) (jmp :add)
       :m10 (cmp rax 10) (jnz :m11)
       (mov32 rax (m r8 nil 1 -4)) (mov32 rbx (m rdi nil 1 -4))
       ,@(funcall avg 'rax 'rbx 'rcx)
       (mov32 rbx (m rdi)) (mov32 rdx (m rdi nil 1 4))
       ,@(funcall avg 'rbx 'rdx 'rcx)
       ,@(funcall avg 'rax 'rbx 'rcx) (jmp :add)
       :m11 (cmp rax 11) (jnz :m12)
       ;; Select: rbx counts, rdx shift.
       (xor rbx rbx) (xor rdx rdx)
       :sel
       (mov rcx rdx)
       (mov32 r12 (m rdi nil 1 -4)) (shr r12 rcx) (and r12 255) ; c
       (mov32 rax (m rdi)) (shr rax rcx) (and rax 255) (sub rax r12)
       ,@(nl-image-webp-native--abs 'rax 'r15) (add rbx rax)
       (mov32 rax (m r8 nil 1 -4)) (shr rax rcx) (and rax 255) (sub rax r12)
       ,@(nl-image-webp-native--abs 'rax 'r15) (sub rbx rax)
       (add rdx 8) (cmp rdx 32) (jl :sel)
       (mov32 rax (m rdi))
       (cmp rbx 0) (jge :add)
       (mov32 rax (m r8 nil 1 -4)) (jmp :add)
       :m12 (cmp rax 12) (jnz :m13)
       (xor rbx rbx) (xor rdx rdx)
       :cf
       (mov rcx rdx)
       (mov32 rax (m r8 nil 1 -4)) (shr rax rcx) (and rax 255)
       (mov32 r12 (m rdi)) (shr r12 rcx) (and r12 255) (add rax r12)
       (mov32 r12 (m rdi nil 1 -4)) (shr r12 rcx) (and r12 255) (sub rax r12)
       ,@(nl-image-webp-native--clip 'rax)
       (shl rax rcx) (or rbx rax)
       (add rdx 8) (cmp rdx 32) (jl :cf)
       (mov rax rbx) (jmp :add)
       :m13 (cmp rax 13) (jnz :mblack)
       (mov32 rax (m r8 nil 1 -4)) (mov32 rbx (m rdi))
       ,@(funcall avg 'rax 'rbx 'rcx)
       (mov r15 rax)                    ; the average
       (xor rbx rbx) (xor rdx rdx)
       :ch
       (mov rcx rdx)
       (mov rax r15) (shr rax rcx) (and rax 255)
       (mov32 r12 (m rdi nil 1 -4)) (shr r12 rcx) (and r12 255)
       (mov rcx rax) (sub rcx r12)      ; x - b
       (mov r12 rcx) (shr r12 63) (add rcx r12) (sar rcx 1) (add rax rcx)
       ,@(nl-image-webp-native--clip 'rax)
       (mov rcx rdx) (shl rax rcx) (or rbx rax)
       (add rdx 8) (cmp rdx 32) (jl :ch)
       (mov rax rbx) (jmp :add)
       :mblack (movabs rax #xff000000)
       :add
       (mov32 rbx (m r8))
       ,@(nl-image-webp-native--add4)
       (mov32 (m r8) rax)
       (add r10 1) (jmp :col)
       :rowend
       (add r8 4) (add r11 1) (jmp :row)
       :out
       (pop r15) (pop r15) (pop r14) (pop r13) (pop r12) (pop rbp) (pop rbx)
       (xor rax rax) (ret)))))

(defun nl-image-webp-native--add4 ()
  "Add the four bytes of rbx to those of rax; uses rcx, rdx and r12."
  '((movabs rcx #xff00ff00) (movabs rdx #x00ff00ff)
    (mov r12 rbx) (and r12 rcx) (and rbx rdx)
    (and rcx rax) (and rdx rax)
    (add rcx r12) (add rdx rbx)
    (movabs rax #xff00ff00) (and rax rcx)
    (movabs rbx #x00ff00ff) (and rdx rbx)
    (or rax rdx)))

(defun nl-image-native--webp-uncolor-program ()
  ;; data width height elements bits
  (let ((delta (lambda (m c)
                 ;; (signed m * signed c) >> 5 into rax
                 `((movsx8 rax ,m) (movsx8 rbx ,c) (imul rax rbx) (sar rax 5)))))
    `((push rbx) (push rbp) (push r12) (push r13) (push r14) (push r15)
      (mov r8 (m rdi)) (mov r9 (m rdi nil 1 8)) (mov rbp (m rdi nil 1 16))
      (mov r15 (m rdi nil 1 24)) (mov r13 (m rdi nil 1 32))
      (xor r11 r11)
      :row (cmp r11 rbp) (jge :out)
      (mov rcx r13) (movabs rax 1) (shl rax rcx) (add rax r9) (sub rax 1)
      (shr rax rcx) (mov rbx r11) (shr rbx rcx) (imul rax rbx)
      (lea rsi (m r15 rax 4))
      (xor r10 r10)
      :col (cmp r10 r9) (jge :rowend)
      (mov rcx r13) (mov rax r10) (shr rax rcx)
      (lea rdi (m rsi rax 4))           ; the element
      (mov32 r12 (m r8))                ; p
      ;; red = (p>>16) + delta(e0, green)
      ,@(funcall delta '(m rdi) '(m r8 nil 1 1))
      (movzx8 r14 (m r8 nil 1 2)) (add r14 rax) (and r14 255)
      ,@(funcall delta '(m rdi nil 1 1) '(m r8 nil 1 1))
      (movzx8 rdx (m r8)) (add rdx rax)
      (mov8 (m r8 nil 1 2) r14)
      ,@(funcall delta '(m rdi nil 1 2) '(m r8 nil 1 2))
      (add rdx rax)
      (mov8 (m r8) rdx)
      (add r8 4) (add r10 1) (jmp :col)
      :rowend (add r11 1) (jmp :row)
      :out
      (pop r15) (pop r14) (pop r13) (pop r12) (pop rbp) (pop rbx)
      (xor rax rax) (ret))))

(defun nl-image-native--webp-subgreen-program ()
  ;; data count
  '((mov r8 (m rdi)) (mov r9 (m rdi nil 1 8))
    :top (cmp r9 0) (jle :out)
    (movzx8 rax (m r8 nil 1 1))
    (movzx8 rcx (m r8)) (add rcx rax) (mov8 (m r8) rcx)
    (movzx8 rcx (m r8 nil 1 2)) (add rcx rax) (mov8 (m r8 nil 1 2) rcx)
    (add r8 4) (sub r9 1) (jmp :top)
    :out (xor rax rax) (ret)))

(defun nl-image-native--webp-unindex-program ()
  ;; src dst width height palette count bits
  '((push rbx) (push rbp) (push r12) (push r13) (push r14) (push r15)
    (mov r8 (m rdi)) (mov r9 (m rdi nil 1 8)) (mov r10 (m rdi nil 1 16))
    (mov rbp (m rdi nil 1 24)) (mov r15 (m rdi nil 1 32))
    (mov r14 (m rdi nil 1 40)) (mov r13 (m rdi nil 1 48))
    ;; pw
    (mov rcx r13) (movabs r12 1) (shl r12 rcx) (add r12 r10) (sub r12 1)
    (shr r12 rcx) (shl r12 2)
    (xor r11 r11)
    :row (cmp r11 rbp) (jge :out)
    (xor rsi rsi)
    :col (cmp rsi r10) (jge :rowend)
    (mov rcx r13) (mov rax rsi) (shr rax rcx)
    (mov32 rdx (m r8 rax 4))
    ;; shift = 8 + (x & mask) * bpp
    (movabs rbx 1) (shl rbx rcx) (sub rbx 1) (and rbx rsi) ; x & mask
    (movabs rdi 8) (shr rdi rcx)        ; bpp
    (imul rbx rdi) (add rbx 8)
    (mov rcx rbx) (shr rdx rcx)
    (mov rcx rdi) (movabs rax 1) (shl rax rcx) (sub rax 1) (and rdx rax)
    (xor rax rax)
    (cmp rdx r14) (jge :store)
    (mov32 rax (m r15 rdx 4))
    :store (mov32 (m r9) rax) (add r9 4) (add rsi 1) (jmp :col)
    :rowend (add r8 r12) (add r11 1) (jmp :row)
    :out
    (pop r15) (pop r14) (pop r13) (pop r12) (pop rbp) (pop rbx)
    (xor rax rax) (ret)))

(defun nl-image-native--webp-rgba-program ()
  ;; argb dst count: swap the first and third byte.
  '((mov r8 (m rdi)) (mov r9 (m rdi nil 1 8)) (mov r10 (m rdi nil 1 16))
    :top (cmp r10 0) (jle :out)
    (movzx8 rax (m r8 nil 1 2)) (mov8 (m r9) rax)
    (movzx8 rax (m r8 nil 1 1)) (mov8 (m r9 nil 1 1) rax)
    (movzx8 rax (m r8)) (mov8 (m r9 nil 1 2) rax)
    (movzx8 rax (m r8 nil 1 3)) (mov8 (m r9 nil 1 3) rax)
    (add r8 4) (add r9 4) (sub r10 1) (jmp :top)
    :out (xor rax rax) (ret)))

;;; Driving the kernels from Lisp

(defconst nl-image-webp-native--kernels
  '(webp-image webp-unpredict webp-uncolor webp-subgreen webp-unindex webp-rgba))

(defvar nl-image-webp-native--usable 'unknown)

(defun nl-image-webp-native-p ()
  "Non-nil when all kernels of the lossless decoder can be used."
  (and (nl-image-native-p)
       (progn
         (when (eq nl-image-webp-native--usable 'unknown)
           (setq nl-image-webp-native--usable
                 (condition-case nil
                     (progn (mapc #'nl-image-native--kernel nl-image-webp-native--kernels) t)
                   (error nil))))
         nl-image-webp-native--usable)))

(defvar nl-image-webp-native--base 0
  "Position in the file of the first byte copied for the kernel.")
(defvar nl-image-webp-native--tables 65536
  "Table entries for which memory has been needed so far.")

(defun nl-image-webp-native--setup ()
  "Return the work area, its fixed tables filled."
  (let ((w (nl-image-native--buffer 'webp-work nl-image-webp-native--bytes)))
    (dotimes (i 19)
      (ptr-write-bytes (+ w nl-image-webp-native--morder i)
                       (unibyte-string (aref nl-image-webp--order i))))
    (ptr-write-bytes (+ w nl-image-webp-native--dmap)
                     (apply #'unibyte-string
                            (mapcar (lambda (v) (logand v 255))
                                    (append nl-image-webp--distance-map nil))))
    w))

(defun nl-image-webp-native--error (code)
  (if (= code 8)
      (nl-image--error 'limit "too much work")
    (nl-image--error 'bad-data
                     (aref [nil "lossless data ends early" "bad prefix code"
                                "bad prefix symbol" "bad code length count"
                                "code lengths overflow" "bad back reference"
                                "bad cache index"]
                           code))))

(defun nl-image-webp-native--run (br width total cbits meta mbits mwidth ngroups out)
  "Run the image kernel on BR, writing TOTAL pixels at OUT."
  (let ((w (nl-image-webp-native--setup))
        (groups (nl-image-native--buffer 'webp-groups (* 20 ngroups)))
        (cache (nl-image-native--buffer 'webp-cache 8192))
        (status 9))
    (while (= status 9)
      (let ((tables (nl-image-native--buffer 'webp-tables
                                             (* 4 nl-image-webp-native--tables)))
            (offset 0))
        (dolist (v (list (nl-image-webp--bits-buf br)
                         (nl-image-webp--bits-cnt br)
                         (- (nl-image-webp--bits-pos br) nl-image-webp-native--base)
                         (- (nl-image-webp--bits-end br) nl-image-webp-native--base)
                         (nl-image-webp--bits-over br)
                         (nl-image-native--buffer 'webp-data 1)
                         width total cbits meta mbits mwidth ngroups tables
                         nl-image-webp-native--tables cache out nl-image--work
                         groups 0 (if (> cbits 0) (ash 1 cbits) 0)))
          (ptr-write-u64 w offset v)
          (setq offset (+ offset 8)))
        ;; `over' is kept up to date by the kernel itself.
        (setq status (nl-image-native--call 'webp-image w))
        (when (= status 9)
          (when (>= nl-image-webp-native--tables nl-image-webp-native--max-entries)
            (throw 'nl-image-webp-native--lisp nil))
          (setq nl-image-webp-native--tables (* 2 nl-image-webp-native--tables)))))
    (if (= status 8)
        (progn (setq nl-image--work -1) (nl-image-webp-native--error 8))
      (unless (= status 0) (nl-image-webp-native--error status)))
    (setq nl-image--work (ptr-read-u64 w 136))
    (setf (nl-image-webp--bits-buf br) (ptr-read-u64 w 0)
          (nl-image-webp--bits-cnt br) (ptr-read-u64 w 8)
          (nl-image-webp--bits-pos br) (+ (ptr-read-u64 w 16) nl-image-webp-native--base)
          (nl-image-webp--bits-over br) (ptr-read-u64 w 32))))

(defun nl-image-webp-native--image (br width height top name)
  "Like `nl-image-webp--image', into the buffer NAME; return its address."
  (let* ((cbits (if (= (nl-image-webp--read br 1) 1) (nl-image-webp--read br 4) 0))
         (meta 0) (mbits 0) (mwidth 0) (ngroups 1))
    (when (> cbits 11)
      (nl-image--error 'bad-data "bad colour cache size"))
    (when (and top (= (nl-image-webp--read br 1) 1))
      (setq mbits (+ 2 (nl-image-webp--read br 3))
            mwidth (ash (+ width (ash 1 mbits) -1) (- mbits)))
      (let ((mh (ash (+ height (ash 1 mbits) -1) (- mbits))))
        (setq meta (nl-image-webp-native--image br mwidth mh nil 'webp-meta))
        (let ((o 0) (end (* 4 mwidth mh)))
          (while (< o end)
            (let ((g (logand (ash (ptr-read-u32 meta o) -8) #xffff)))
              (ptr-write-u32 meta o g)
              (when (>= g ngroups) (setq ngroups (1+ g))))
            (setq o (+ o 4)))))
      (when (> ngroups 4096)
        (nl-image--error 'limit "too many groups of prefix codes")))
    (let* ((total (* width height))
           ;; A buffer is not taken for work which is not allowed.
           (out (nl-image-native--buffer name (if (> total nl-image--work) 4 (* 4 total)))))
      (nl-image-webp-native--run br width total cbits meta mbits mwidth ngroups out)
      out)))

(defun nl-image-webp-native--transformed (br width height)
  "Like `nl-image-webp--stream'; return the address of the ARGB values."
  (let ((transforms nil) (seen 0) (xsize width))
    (while (= (nl-image-webp--read br 1) 1)
      (let ((type (nl-image-webp--read br 2)))
        (when (/= (logand seen (ash 1 type)) 0)
          (nl-image--error 'bad-data "a transform appears twice"))
        (setq seen (logior seen (ash 1 type)))
        (cond
         ((< type 2)
          (let* ((bits (+ 2 (nl-image-webp--read br 3)))
                 (tw (ash (+ xsize (ash 1 bits) -1) (- bits)))
                 (th (ash (+ height (ash 1 bits) -1) (- bits))))
            (push (list type xsize
                        (nl-image-webp-native--image br tw th nil
                                                     (if (= type 0) 'webp-modes 'webp-elements))
                        bits)
                  transforms)))
         ((= type 2) (push (list type xsize) transforms))
         (t
          (let* ((n (1+ (nl-image-webp--read br 8)))
                 (palette (nl-image-webp-native--image br n 1 nil 'webp-palette))
                 (bits (cond ((> n 16) 0) ((> n 4) 1) ((> n 2) 2) (t 3))))
            (let ((prev (ptr-read-u32 palette 0)) (i 1))
              (while (< i n)
                (setq prev (nl-image-webp--add (ptr-read-u32 palette (* 4 i)) prev))
                (ptr-write-u32 palette (* 4 i) prev)
                (setq i (1+ i))))
            (push (list type xsize palette bits n) transforms)
            (setq xsize (ash (+ xsize (ash 1 bits) -1) (- bits))))))))
    (let ((data (nl-image-webp-native--image br xsize height t 'webp-main))
          (pixels (* xsize height)))
      (dolist (tr transforms)
        (let ((type (car tr))
              (w (nth 1 tr)))
          (nl-image--spend (* w height))
          (cond
           ((= type 0) (nl-image-native--call 'webp-unpredict data w height (nth 2 tr) (nth 3 tr)))
           ((= type 1) (nl-image-native--call 'webp-uncolor data w height (nth 2 tr) (nth 3 tr)))
           ((= type 2) (nl-image-native--call 'webp-subgreen data pixels))
           (t
            (let ((full (nl-image-native--buffer 'webp-full (* 4 w height))))
              (nl-image-native--call 'webp-unindex data full w height
                                     (nth 2 tr) (nth 4 tr) (nth 3 tr))
              (setq data full
                    pixels (* w height)))))))
      data)))

(defun nl-image-webp-native--stream (br width height)
  "Decode the stream at BR into memory and move BR past it.
Return the address of the WIDTH*HEIGHT ARGB values, or nil with BR and the
work left unchanged when the Lisp code has to do it."
  (when (nl-image-webp-native-p)
    (let* ((data (nl-image-webp--bits-data br))
           (pos (nl-image-webp--bits-pos br))
           (end (nl-image-webp--bits-end br))
           (work nl-image--work)
           (done nil)
           (b (nl-image-webp--make-bits data pos end)))
      (when (and (<= 0 pos) (<= pos end) (<= end (length data)))
        (setf (nl-image-webp--bits-buf b) (nl-image-webp--bits-buf br)
              (nl-image-webp--bits-cnt b) (nl-image-webp--bits-cnt br)
              (nl-image-webp--bits-over b) (nl-image-webp--bits-over br))
        (ptr-write-bytes (nl-image-native--buffer 'webp-data (max 1 (- end pos)))
                         (substring data pos end))
        (let* ((nl-image-webp-native--base pos)
               (address (catch 'nl-image-webp-native--lisp
                          (prog1 (nl-image-webp-native--transformed b width height)
                            (setq done t)))))
          (if (not done)
              (progn (setq nl-image--work work) nil)
            (setf (nl-image-webp--bits-buf br) (nl-image-webp--bits-buf b)
                  (nl-image-webp--bits-cnt br) (nl-image-webp--bits-cnt b)
                  (nl-image-webp--bits-pos br) (nl-image-webp--bits-pos b)
                  (nl-image-webp--bits-over br) (nl-image-webp--bits-over b))
            address))))))

(defun nl-image-webp-native-argb (br width height)
  "Like `nl-image-webp--stream', or nil when Lisp has to do it."
  (let ((address (nl-image-webp-native--stream br width height)))
    (and address (nl-image-native--vector address (* width height)))))

(defun nl-image-webp-native-picture (data start end)
  "Like `nl-image-webp--vp8l', or nil when Lisp has to do it."
  (when (nl-image-webp-native-p)
    (let* ((size (nl-image-webp--vp8l-size data start end))
           (br (nl-image-webp--make-bits data (+ start 5) end)))
      (nl-image--check-size (car size) (cdr size))
      (let ((argb (nl-image-webp-native--stream br (car size) (cdr size))))
        (when argb
          (nl-image-webp--check-end br)
          (let* ((n (* (car size) (cdr size)))
                 (rgba (nl-image-native--buffer 'webp-rgba (* 4 n))))
            (nl-image-native--call 'webp-rgba argb rgba n)
            (nl-image--make-picture (car size) (cdr size)
                                    (vconcat (ptr-read-bytes rgba (* 4 n))))))))))

(provide 'nl-image-webp-native)
;;; nl-image-webp-native.el ends here
