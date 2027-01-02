;;; nl-canvas-native.el --- nl-canvas drawing in machine code -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `nl-canvas-native-create' makes a canvas whose pixels are 32-bit words
;; #xAARRGGBB (not premultiplied) in a private memory mapping.  Paths and
;; rectangles in one colour or a linear or radial gradient, pictures (copied,
;; scaled or rotated) and the frame string for a window are then done by small
;; x86-64 routines with the same integer and double arithmetic as nl-canvas.
;; Everything else (patterns, conic gradients, cubic pictures, effects) is drawn
;; by nl-canvas in Lisp: the pixels are brought back to the Lisp vector first,
;; and sent to the mapping again by the next native operation.  Where machine code cannot be used the function returns an
;; ordinary canvas.
;;
;; Release a canvas with `nl-canvas-native-release'.  Canvases which are only
;; dropped are reclaimed after a garbage collection, from time to time.

;;; Code:

(require 'cl-lib)
(require 'nl-canvas)
(require 'nl-ndarray-packed nil t)     ; its assembler; without it all is Lisp

(declare-function nl-ndarray-packed-available-p "nl-ndarray-packed")
(declare-function nl-ndarray-packed--assemble "nl-ndarray-packed")
(declare-function nl-ndarray-packed--load "nl-ndarray-packed")
(declare-function nl-ndarray-packed--map "nl-ndarray-packed")
(declare-function syscall-direct "ext:nelisp")
(declare-function ptr-call "ext:nelisp")
(declare-function ptr-read-bytes "ext:nelisp")
(declare-function ptr-read-u32 "ext:nelisp")
(declare-function ptr-write-u32 "ext:nelisp")
(declare-function ptr-write-u64 "ext:nelisp")

(defvar nl-canvas-native-calls 0 "How many times machine code was called.")
(defvar nl-canvas-native-uploads 0
  "How many times a whole picture went from Lisp to the mapping.")
(defvar nl-canvas-native-downloads 0
  "How many times a whole picture came back from the mapping to Lisp.")

(defvar nl-canvas-native-reclaim-bytes (* 64 1024 1024)
  "Mapped bytes after which dropped canvases are looked for.")

(defvar nl-canvas-native--rounding 127
  "Rounding constant of the alpha blend; a test breaks it.")

;; WHERE is `native' (the mapping is current), `lisp' (the vector is) or `both'.
;; ADDR is nil once the canvas was released.
(cl-defstruct (nl-canvas-native--state
               (:constructor nl-canvas-native--state-make) (:copier nil))
  addr bytes where width height
  (reads 0)                      ; times Lisp took the picture back
  limit                          ; reads after which Lisp keeps it, or nil
  refused                        ; non-nil after a style or picture for Lisp
  (styles 0)                     ; the reads which these caused
  leave)                         ; function called when Lisp keeps it, or nil

;;;; Kernels

;; `rbp' holds the address of the parameter block; a slot is 8 bytes.
(defconst nl-canvas-native--slots
  '(pix width left top right bottom evenodd color sa counts edges active cross
    delta area row nact edgep k weight first last nc to opaque low high mask
    ;; The kernels which are not solid; `sa' is then the global alpha.
    cov tmp table zero half one magic two52 top-index scale two
    m0 m1 m2 m3 m4 m5 py2 py3
    gx gy gdx gdy gd2 q step r0 dr r0dr r0r0 qa flat
    src stride sleft stop sright sbottom dleft dtop dright dbottom
    tx ua ub rowa rowb wx0 wx1 wy0 wy1))

(defun nl-canvas-native--p (name)
  "The memory operand of the parameter NAME of the paint kernel."
  (let ((i (cl-position name nl-canvas-native--slots)))
    (unless i (error "nl-canvas-native: no parameter %S" name))
    (list 'm 'rbp nil 1 (* 8 i))))

(defun nl-canvas-native--div255 ()
  "Divide rax by 255, rounding down; rax is below 65536.  Clobbers rdx."
  '((mov rdx rax) (shr rdx 8) (add rax rdx) (add rax 1) (shr rax 8)))

(defun nl-canvas-native--blend (tag)
  "Blend colour r9 (#x00RRGGBB) with alpha r10 (1..255) onto the pixel at rsi.
TAG makes the labels unique.  Clobbers rax, rcx, rdx, rdi, r8 and r11."
  (let ((opaque-end (intern (format ":%s-done" tag)))
        (translucent (intern (format ":%s-translucent" tag)))
        (blend (intern (format ":%s-any" tag)))
        (round nl-canvas-native--rounding))
    (append
     `((cmp r10 255) (jl ,translucent)
       (movabs rax #xff000000) (or rax r9) (mov32 (m rsi) rax) (jmp ,opaque-end)
       ,translucent
       (mov32 rdi (m rsi))
       (mov rax rdi) (shr rax 24) (cmp rax 255) (jnz ,blend)
       (mov r11 r10) (neg r11) (add r11 255)
       (movabs r8 #xff000000))
     (cl-loop
      for shift in '(0 8 16) append
      `((mov rax r9) ,@(and (> shift 0) `((shr rax ,shift))) (and rax 255)
        (imul rax r10)
        (mov rdx rdi) ,@(and (> shift 0) `((shr rdx ,shift))) (and rdx 255)
        (imul rdx r11) (add rax rdx) (add rax ,round)
        ,@(nl-canvas-native--div255)
        ,@(and (> shift 0) `((shl rax ,shift))) (or r8 rax)))
     `((mov32 (m rsi) r8) (jmp ,opaque-end)
       ;; A destination which is not opaque; rax is its alpha.
       ,blend
       (mov r11 r10) (neg r11) (add r11 255)
       (imul rax r11) (add rax ,round)
       ,@(nl-canvas-native--div255)
       (mov r11 rax)                     ; w
       (mov rcx r10) (add rcx rax)       ; oa
       (mov r8 rcx) (shl r8 24))
     (cl-loop
      for shift in '(0 8 16) append
      `((mov rax r9) ,@(and (> shift 0) `((shr rax ,shift))) (and rax 255)
        (imul rax r10)
        (mov rdx rdi) ,@(and (> shift 0) `((shr rdx ,shift))) (and rdx 255)
        (imul rdx r11) (add rax rdx)
        (mov rdx rcx) (shr rdx 1) (add rax rdx)
        (xor32 rdx rdx) (div rcx)
        ,@(and (> shift 0) `((shl rax ,shift))) (or r8 rax)))
     `((mov32 (m rsi) r8)
       ,opaque-end))))

;; The other kinds use doubles in the low half of xmm registers.  Numbers move
;; between the two sorts of register through the slot `tmp'.

(defun nl-canvas-native--load (x name)
  (list 'vmovsd (list 'x x) (nl-canvas-native--p name)))

(defun nl-canvas-native--apply (op x name)
  "Apply OP to register X and the parameter NAME; clobbers xmm7."
  (list (nl-canvas-native--load 7 name) (list op (list 'x x) (list 'x x) '(x 7))))

(defun nl-canvas-native--double (x)
  "Put the integer in rax, from 0 below 2^52, into register X.
Clobbers rax, rdx and xmm7."
  `((movabs rdx #x4330000000000000) (or rax rdx)
    (mov ,(nl-canvas-native--p 'tmp) rax)
    ,(nl-canvas-native--load x 'tmp)
    ,@(nl-canvas-native--apply 'vsubpd x 'two52)))

(defun nl-canvas-native--floor ()
  "Put the floor of xmm0, below 2^50 in size, into rax.
Clobbers rdx, xmm1, xmm2 and xmm7."
  `(,(nl-canvas-native--load 7 'magic)
    (vaddpd (x 1) (x 0) (x 7)) (vsubpd (x 1) (x 1) (x 7))
    (vcmppd (x 2) (x 0) (x 1) 1)        ; rounded up
    ,(nl-canvas-native--load 7 'one)
    (vandpd (x 2) (x 2) (x 7)) (vsubpd (x 1) (x 1) (x 2))
    ,@(nl-canvas-native--apply 'vaddpd 1 'magic)
    (vmovsd ,(nl-canvas-native--p 'tmp) (x 1))
    (mov rax ,(nl-canvas-native--p 'tmp))
    (movabs rdx #x4338000000000000) (sub rax rdx)))

(defun nl-canvas-native--look-up ()
  "Put into rax the colour of the gradient at the position in xmm0."
  `(,@(nl-canvas-native--apply 'vmulpd 0 'top-index)
    ,@(nl-canvas-native--apply 'vaddpd 0 'half)
    ,@(nl-canvas-native--apply 'vminpd 0 'top-index)
    ,@(nl-canvas-native--apply 'vmaxpd 0 'zero)
    ,@(nl-canvas-native--floor)
    (mov rdx ,(nl-canvas-native--p 'table))
    (mov32 rax (m rdx rax 4))))

(defun nl-canvas-native--row-start (kind)
  "What KIND computes at the start of a row; rbx is its first column.
Clobbers rax, rdx and the xmm registers."
  (cl-flet ((p (name) (nl-canvas-native--p name))
            (lx (x name) (nl-canvas-native--load x name))
            (op (o x name) (nl-canvas-native--apply o x name)))
    (pcase kind
      ('linear
       ;; q = ((ux - x0) * dx + (uy - y0) * dy) / d2 at the first column.
       `((mov rax rbx) ,@(nl-canvas-native--double 0)
         ,@(op 'vaddpd 0 'half)
         (mov rax ,(p 'row)) ,@(nl-canvas-native--double 1)
         ,@(op 'vaddpd 1 'half)
         ,(lx 2 'm0) (vmulpd (x 2) (x 2) (x 0))
         ,(lx 3 'm2) (vmulpd (x 3) (x 3) (x 1))
         (vaddpd (x 2) (x 2) (x 3)) ,@(op 'vaddpd 2 'm4)
         ,@(op 'vsubpd 2 'gx) ,@(op 'vmulpd 2 'gdx)
         ,(lx 4 'm1) (vmulpd (x 4) (x 4) (x 0))
         ,(lx 5 'm3) (vmulpd (x 5) (x 5) (x 1))
         (vaddpd (x 4) (x 4) (x 5)) ,@(op 'vaddpd 4 'm5)
         ,@(op 'vsubpd 4 'gy) ,@(op 'vmulpd 4 'gdy)
         (vaddpd (x 2) (x 2) (x 4)) ,@(op 'vdivpd 2 'gd2)
         (vmovsd ,(p 'q) (x 2))))
      ((or 'radial 'smooth 'nearest)
       `((mov rax ,(p 'row)) ,@(nl-canvas-native--double 0)
         ,@(op 'vaddpd 0 'half)
         ,(lx 1 'm2) (vmulpd (x 1) (x 1) (x 0)) (vmovsd ,(p 'py2) (x 1))
         ,(lx 1 'm3) (vmulpd (x 1) (x 1) (x 0)) (vmovsd ,(p 'py3) (x 1)))))))

(defun nl-canvas-native--column-end (kind)
  (when (eq kind 'linear)
    ;; Every column adds the step, painted or not, as in Lisp.
    `(,(nl-canvas-native--load 0 'q)
      ,@(nl-canvas-native--apply 'vaddpd 0 'step)
      (vmovsd ,(nl-canvas-native--p 'q) (x 0)))))

(defun nl-canvas-native--position ()
  "Put where column rbx falls into xmm3 and xmm4, by the matrix."
  (cl-flet ((lx (x name) (nl-canvas-native--load x name))
            (op (o x name) (nl-canvas-native--apply o x name)))
    `((mov rax rbx) ,@(nl-canvas-native--double 0)
      ,@(op 'vaddpd 0 'half)
      ,(lx 3 'm0) (vmulpd (x 3) (x 3) (x 0))
      ,@(op 'vaddpd 3 'py2) ,@(op 'vaddpd 3 'm4)
      ,(lx 4 'm1) (vmulpd (x 4) (x 4) (x 0))
      ,@(op 'vaddpd 4 'py3) ,@(op 'vaddpd 4 'm5))))

(defun nl-canvas-native--radial ()
  "Put into rax the colour of a radial gradient, or jump to :no-paint."
  (cl-flet ((p (name) (nl-canvas-native--p name))
            (lx (x name) (nl-canvas-native--load x name))
            (op (o x name) (nl-canvas-native--apply o x name)))
    ;; Jump to LABEL unless zero <= r0 + V * dr.
    (cl-flet ((unless-inside (v label)
                `(,(lx 1 'dr) (vmulpd (x 1) (x 1) (x ,v))
                  ,@(op 'vaddpd 1 'r0)
                  ,(lx 2 'zero) (vcmppd (x 1) (x 2) (x 1) 2)
                  (vmovsd ,(p 'tmp) (x 1)) (mov rax ,(p 'tmp))
                  (test rax rax) (jz ,label))))
      `(,@(nl-canvas-native--position)
        ,@(op 'vsubpd 3 'gx) ,@(op 'vsubpd 4 'gy) ; ux, uy
        ,(lx 5 'gdx) (vmulpd (x 5) (x 3) (x 5))
        ,(lx 6 'gdy) (vmulpd (x 6) (x 4) (x 6))
        (vaddpd (x 5) (x 5) (x 6)) ,@(op 'vaddpd 5 'r0dr) ; qb
        (vmulpd (x 3) (x 3) (x 3)) (vmulpd (x 4) (x 4) (x 4))
        (vaddpd (x 6) (x 3) (x 4)) ,@(op 'vsubpd 6 'r0r0) ; qc
        (mov rax ,(p 'flat)) (test rax rax) (jz :quadratic)
        ,(lx 1 'zero) (vcmppd (x 1) (x 5) (x 1) 0)
        (vmovsd ,(p 'tmp) (x 1)) (mov rax ,(p 'tmp)) (test rax rax) (jnz :no-paint)
        ,(lx 1 'two) (vmulpd (x 1) (x 1) (x 5))
        (vdivpd (x 0) (x 6) (x 1))
        ,@(unless-inside 0 :no-paint)
        (jmp :found)
        :quadratic
        (vmulpd (x 1) (x 5) (x 5))
        ,(lx 2 'qa) (vmulpd (x 2) (x 2) (x 6))
        (vsubpd (x 1) (x 1) (x 2))
        ,(lx 2 'zero) (vcmppd (x 2) (x 2) (x 1) 2)
        (vmovsd ,(p 'tmp) (x 2)) (mov rax ,(p 'tmp)) (test rax rax) (jz :no-paint)
        (vsqrtpd (x 1) (x 1))
        (vaddpd (x 3) (x 5) (x 1)) ,@(op 'vdivpd 3 'qa)
        (vsubpd (x 4) (x 5) (x 1)) ,@(op 'vdivpd 4 'qa)
        (vmaxpd (x 0) (x 3) (x 4)) (vminpd (x 5) (x 3) (x 4))
        ,@(unless-inside 0 :smaller)
        (jmp :found)
        :smaller
        (vmaxpd (x 0) (x 5) (x 5))
        ,@(unless-inside 0 :no-paint)
        :found
        ,@(nl-canvas-native--look-up)))))

(defun nl-canvas-native--clamp (low high tag)
  "Make rax the larger of the parameter LOW and the smaller of it and HIGH."
  (let ((a (intern (format ":%s-high" tag)))
        (b (intern (format ":%s-low" tag))))
    `((cmp rax ,(nl-canvas-native--p high)) (jle ,a)
      (mov rax ,(nl-canvas-native--p high))
      ,a
      (cmp rax ,(nl-canvas-native--p low)) (jge ,b)
      (mov rax ,(nl-canvas-native--p low))
      ,b)))

(defun nl-canvas-native--nearest ()
  "Put into rax the source pixel under column rbx."
  (cl-flet ((p (name) (nl-canvas-native--p name))
            (op (o x name) (nl-canvas-native--apply o x name)))
    `(,@(nl-canvas-native--position)
      ,@(op 'vminpd 3 'dright) ,@(op 'vmaxpd 3 'dleft)
      (vmaxpd (x 0) (x 3) (x 3))
      ,@(nl-canvas-native--floor)
      (mov ,(p 'ua) rax)
      ,@(op 'vminpd 4 'dbottom) ,@(op 'vmaxpd 4 'dtop)
      (vmaxpd (x 0) (x 4) (x 4))
      ,@(nl-canvas-native--floor)
      (imul rax ,(p 'stride)) (add rax ,(p 'ua))
      (mov rdx ,(p 'src))
      (mov32 rax (m rdx rax 4)))))

(defun nl-canvas-native--sum (tag wx wy)
  "Add the pixel in rcx, with weight alpha * WX * WY, to r8, r9, r10 and r11.
WX and WY are parameters or nil; TAG makes the label unique.
Clobbers rax and rdx."
  (let ((none (intern (format ":%s-none" tag))))
    `((mov rax rcx) (shr rax 24) (jz ,none)
      ,@(and wx `((imul rax ,(nl-canvas-native--p wx))))
      ,@(and wy `((imul rax ,(nl-canvas-native--p wy))))
      (add r11 rax)
      (mov rdx rcx) (shr rdx 16) (and rdx 255) (imul rdx rax) (add r8 rdx)
      (mov rdx rcx) (shr rdx 8) (and rdx 255) (imul rdx rax) (add r9 rdx)
      (mov rdx rcx) (and rdx 255) (imul rdx rax) (add r10 rdx)
      ,none)))

(defun nl-canvas-native--mean (round shift)
  "Put into rax the pixel which the sums in r8 to r11 stand for; r11 > 0.
Its alpha is (r11 + ROUND) >> SHIFT."
  `((mov rax r8) (xor32 rdx rdx) (div r11) (shl rax 16) (mov r8 rax)
    (mov rax r9) (xor32 rdx rdx) (div r11) (shl rax 8) (or r8 rax)
    (mov rax r10) (xor32 rdx rdx) (div r11) (or r8 rax)
    (mov rax r11) (add rax ,round) (shr rax ,shift) (shl rax 24) (or rax r8)))

(defun nl-canvas-native--smooth ()
  "Put into rax the mix of the four source pixels around column rbx."
  (cl-flet ((p (name) (nl-canvas-native--p name))
            (op (o x name) (nl-canvas-native--apply o x name)))
    `(,@(nl-canvas-native--position)
      ,@(op 'vsubpd 3 'half) ,@(op 'vmulpd 3 'scale)
      ,@(op 'vsubpd 4 'half) ,@(op 'vmulpd 4 'scale)
      ;; Across: the two columns and their weights.
      (vmaxpd (x 0) (x 3) (x 3))
      ,@(nl-canvas-native--floor)
      (mov rdx rax) (and rdx 255) (mov ,(p 'wx1) rdx)
      (mov r8 rdx) (neg r8) (add r8 256) (mov ,(p 'wx0) r8)
      (sar rax 8) (mov r8 rax)
      ,@(nl-canvas-native--clamp 'sleft 'sright 'ua)
      (mov ,(p 'ua) rax)
      (mov rax r8) (add rax 1)
      ,@(nl-canvas-native--clamp 'sleft 'sright 'ub)
      (mov ,(p 'ub) rax)
      ;; Down: the two rows and their weights.
      (vmaxpd (x 0) (x 4) (x 4))
      ,@(nl-canvas-native--floor)
      (mov rdx rax) (and rdx 255) (mov ,(p 'wy1) rdx)
      (mov r8 rdx) (neg r8) (add r8 256) (mov ,(p 'wy0) r8)
      (sar rax 8) (mov r8 rax)
      ,@(nl-canvas-native--clamp 'stop 'sbottom 'va)
      (imul rax ,(p 'stride)) (shl rax 2) (add rax ,(p 'src))
      (mov ,(p 'rowa) rax)
      (mov rax r8) (add rax 1)
      ,@(nl-canvas-native--clamp 'stop 'sbottom 'vb)
      (imul rax ,(p 'stride)) (shl rax 2) (add rax ,(p 'src))
      (mov ,(p 'rowb) rax)
      (xor32 r8 r8) (xor32 r9 r9) (xor32 r10 r10) (xor32 r11 r11)
      ,@(cl-loop
         for (tag row column wx wy) in '((k0 rowa ua wx0 wy0)
                                         (k1 rowa ub wx1 wy0)
                                         (k2 rowb ua wx0 wy1)
                                         (k3 rowb ub wx1 wy1))
         append `((mov rdi ,(p row)) (mov rdx ,(p column))
                  (mov32 rcx (m rdi rdx 4))
                  ,@(nl-canvas-native--sum tag wx wy)))
      (test r11 r11) (jz :no-paint)
      ,@(nl-canvas-native--mean 32768 16))))

(defun nl-canvas-native--shade (kind)
  "Paint a column of KIND whose coverage, after the mask, is in rax."
  `((mov ,(nl-canvas-native--p 'cov) rax)
    ,@(pcase kind
        ('linear `(,(nl-canvas-native--load 0 'q)
                   ,@(nl-canvas-native--look-up)))
        ('radial (nl-canvas-native--radial))
        ('nearest (nl-canvas-native--nearest))
        ('smooth (nl-canvas-native--smooth)))
    ;; rax is #xAARRGGBB.
    (mov r9 rax) (and r9 #xffffff) (shr rax 24)
    (imul rax ,(nl-canvas-native--p 'sa)) (add rax ,nl-canvas-native--rounding)
    ,@(nl-canvas-native--div255)
    (imul rax ,(nl-canvas-native--p 'cov)) (add rax ,nl-canvas-native--rounding)
    ,@(nl-canvas-native--div255)
    (test rax rax) (jz :no-paint)
    (mov r10 rax)
    ,@(nl-canvas-native--blend 'paint)))

(defun nl-canvas-native--linear-program ()
  (nl-canvas-native--paint-program 'linear))
(defun nl-canvas-native--radial-program ()
  (nl-canvas-native--paint-program 'radial))
(defun nl-canvas-native--smooth-program ()
  (nl-canvas-native--paint-program 'smooth))
(defun nl-canvas-native--nearest-program ()
  (nl-canvas-native--paint-program 'nearest))

;; Parameters: source, destination, width and height of the source, width and
;; height of the destination, the two source rows and the two columns.
(defun nl-canvas-native--halve-program ()
  "Average 2 by 2 pixels, as `nl-canvas--halve' does."
  `((push rbp) (push rbx) (push r12) (push r13)
    (mov rbp rdi)
    (xor32 rbx rbx) (mov r13 (m rbp nil 1 8))
    :row
    ,@(cl-loop
       for (k slot) in '((0 48) (1 56))
       append (let ((ok (intern (format ":row%d" k))))
                `((mov rax rbx) (add rax rbx) ,@(and (= k 1) '((add rax 1)))
                  (mov rdx (m rbp nil 1 24)) (sub rdx 1)
                  (cmp rax rdx) (jle ,ok) (mov rax rdx) ,ok
                  (imul rax (m rbp nil 1 16)) (shl rax 2) (add rax (m rbp))
                  (mov (m rbp nil 1 ,slot) rax))))
    (xor32 r12 r12)
    :pixel
    ,@(cl-loop
       for (k slot) in '((0 64) (1 72))
       append (let ((ok (intern (format ":column%d" k))))
                `((mov rax r12) (add rax r12) ,@(and (= k 1) '((add rax 1)))
                  (mov rdx (m rbp nil 1 16)) (sub rdx 1)
                  (cmp rax rdx) (jle ,ok) (mov rax rdx) ,ok
                  (mov (m rbp nil 1 ,slot) rax))))
    (xor32 r8 r8) (xor32 r9 r9) (xor32 r10 r10) (xor32 r11 r11)
    ,@(cl-loop
       for (tag row column) in '((h0 48 64) (h1 48 72) (h2 56 64) (h3 56 72))
       append `((mov rdi (m rbp nil 1 ,row)) (mov rdx (m rbp nil 1 ,column))
                (mov32 rcx (m rdi rdx 4))
                ,@(nl-canvas-native--sum tag nil nil)))
    (xor32 rax rax) (test r11 r11) (jz :store)
    ,@(nl-canvas-native--mean 2 2)
    :store
    (mov32 (m r13) rax) (add r13 4)
    (add r12 1) (cmp r12 (m rbp nil 1 32)) (jl :pixel)
    (add rbx 1) (cmp rbx (m rbp nil 1 40)) (jl :row)
    (pop r13) (pop r12) (pop rbx) (pop rbp)
    (xor32 rax rax) (ret)))

(defun nl-canvas-native--paint-program (&optional kind)
  "Sweep all rows of the edges and paint them, as `nl-canvas--raster' does.
KIND says where the colour of a column comes from: nil for the solid colour,
else `linear' or `radial' gradient, or a `smooth' or `nearest' picture."
  (cl-flet ((p (name) (nl-canvas-native--p name)))
    `((push rbp) (push rbx) (push r12) (push r13)
      (mov rbp rdi)
      (mov rax ,(p 'top)) (mov ,(p 'row) rax)
      (xor32 rax rax) (mov ,(p 'nact) rax)
      (mov rax ,(p 'edges)) (mov ,(p 'edgep) rax)
      :row
      ;; Append the edges which start in this row to the active ones.
      (mov rax ,(p 'row)) (sub rax ,(p 'top))
      (mov rcx ,(p 'counts)) (mov rcx (m rcx rax 8))
      (mov rsi ,(p 'nact)) (mov rdx ,(p 'edgep)) (mov rdi ,(p 'active))
      :add (test rcx rcx) (jz :added)
      (mov (m rdi rsi 8) rdx) (add rsi 1) (add rdx 40) (sub rcx 1) (jmp :add)
      :added
      (mov ,(p 'nact) rsi) (mov ,(p 'edgep) rdx)
      (test rsi rsi) (jz :next-row)
      ;; Every sample is the same when all edges are upright through the row.
      (movabs rax 6) (imul rax ,(p 'row)) (mov r8 rax) (mov rdx rax) (add rdx 6)
      (xor32 rcx rcx) (movabs r13 1)
      :upright
      (mov r9 (m rdi rcx 8))
      (mov rax (m r9 nil 1 24)) (test rax rax) (jnz :weighed)
      (mov rax (m r9)) (cmp rax r8) (jg :weighed)
      (mov rax (m r9 nil 1 8)) (cmp rax rdx) (jl :weighed)
      (add rcx 1) (cmp rcx rsi) (jl :upright)
      (movabs r13 6)
      :weighed
      (mov ,(p 'weight) r13)
      (mov rax ,(p 'right)) (mov ,(p 'first) rax)
      (mov rax ,(p 'left)) (mov ,(p 'last) rax)
      (xor32 rax rax) (mov ,(p 'k) rax)
      :sample
      (movabs rax 6) (imul rax ,(p 'row)) (add rax ,(p 'k)) (mov r10 rax)
      (xor32 r11 r11) (xor32 rcx rcx)
      :edge
      (mov rdi ,(p 'active)) (mov r9 (m rdi rcx 8))
      (mov rax (m r9)) (cmp r10 rax) (jl :skip)
      (mov rax (m r9 nil 1 8)) (cmp r10 rax) (jge :skip)
      (mov rax (m r9 nil 1 16)) (mov rdx rax) (add rdx (m r9 nil 1 24))
      (mov (m r9 nil 1 16) rdx)
      (sar rax 8)
      (mov rdx ,(p 'low)) (cmp rax rdx) (jge :low-ok) (mov rax rdx) :low-ok
      (mov rdx ,(p 'high)) (cmp rax rdx) (jle :high-ok) (mov rax rdx) :high-ok
      (shl rax 2)
      (mov rdx (m r9 nil 1 32)) (cmp rdx 0) (jle :insert) (add rax 1)
      :insert
      ;; Insertion sort of the crossings.
      (mov rdi ,(p 'cross)) (mov rdx r11)
      :sift (test rdx rdx) (jz :put)
      (mov r8 (m rdi rdx 8 -8)) (cmp r8 rax) (jle :put)
      (mov (m rdi rdx 8) r8) (sub rdx 1) (jmp :sift)
      :put (mov (m rdi rdx 8) rax) (add r11 1)
      :skip
      (add rcx 1) (cmp rcx ,(p 'nact)) (jl :edge)
      (test r11 r11) (jz :sampled)
      (mov ,(p 'nc) r11)
      ;; rcx counts the crossings, r8 the winding, r9 the start of the span.
      (xor32 rcx rcx) (xor32 r8 r8) (movabs r9 -1)
      (mov rbx ,(p 'delta)) (mov r12 ,(p 'area))
      :walk
      (mov rdi ,(p 'cross)) (mov rax (m rdi rcx 8))
      (mov rdx rax) (sar rax 2) (and rdx 1) (jz :minus)
      (add r8 1) (jmp :wound)
      :minus (sub r8 1)
      :wound
      (mov rdx ,(p 'evenodd)) (test rdx rdx) (jz :nonzero)
      (mov rdx r8) (and rdx 1) (jz :outside) (jmp :inside)
      :nonzero (test r8 r8) (jz :outside)
      :inside
      (cmp r9 0) (jge :walked) (mov r9 rax) (jmp :walked)
      :outside
      (cmp r9 0) (jl :walked)
      (cmp rax r9) (jle :close)
      ;; The span from r9 to rax.
      (mov r10 r9) (sar r10 8)
      (mov rdx rax) (sar rdx 8)
      (cmp r10 rdx) (jnz :many)
      (mov rsi rax) (sub rsi r9) (imul rsi r13)
      (add rsi (m r12 r10 8)) (mov (m r12 r10 8) rsi)
      (jmp :touched)
      :many
      (mov rsi r9) (and rsi 255) (neg rsi) (add rsi 256) (imul rsi r13)
      (add rsi (m r12 r10 8)) (mov (m r12 r10 8) rsi)
      (mov rsi r13) (shl rsi 8)
      (add rsi (m rbx r10 8 8)) (mov (m rbx r10 8 8) rsi)
      (mov rsi (m rbx rdx 8)) (mov r11 r13) (shl r11 8) (sub rsi r11)
      (mov (m rbx rdx 8) rsi)
      (mov rsi rax) (and rsi 255) (imul rsi r13)
      (add rsi (m r12 rdx 8)) (mov (m r12 rdx 8) rsi)
      :touched
      (cmp r10 ,(p 'first)) (jge :first-ok) (mov ,(p 'first) r10) :first-ok
      (cmp rdx ,(p 'last)) (jle :close) (mov ,(p 'last) rdx)
      :close (movabs r9 -1)
      :walked
      (add rcx 1) (cmp rcx ,(p 'nc)) (jl :walk)
      :sampled
      (mov rax ,(p 'k)) (add rax ,(p 'weight)) (mov ,(p 'k) rax)
      (cmp rax 6) (jl :sample)
      ;; Coverage of the touched columns, and paint.
      (mov rax ,(p 'first)) (cmp rax ,(p 'right)) (jge :drop)
      (mov rbx rax)
      (mov rax ,(p 'last)) (add rax 1) (cmp rax ,(p 'right)) (jle :to-ok)
      (mov rax ,(p 'right))
      :to-ok (mov ,(p 'to) rax)
      (xor32 r12 r12)
      (mov rax ,(p 'row)) (imul rax ,(p 'width)) (add rax rbx) (shl rax 2)
      (add rax ,(p 'pix)) (mov rsi rax)
      ,@(nl-canvas-native--row-start kind)
      :column
      (cmp rbx ,(p 'last)) (jg :columns-done)
      (mov rdi ,(p 'delta)) (add r12 (m rdi rbx 8))
      (xor32 rcx rcx) (mov (m rdi rbx 8) rcx)
      (mov rdi ,(p 'area)) (mov rax (m rdi rbx 8)) (mov (m rdi rbx 8) rcx)
      (add rax r12)
      (cmp rbx ,(p 'to)) (jge :no-paint)
      (test rax rax) (jz :no-paint)
      ;; rax * 255 / 1536
      (mov rdx rax) (shl rax 8) (sub rax rdx)
      (xor32 rdx rdx) (movabs r8 1536) (div r8)
      (test rax rax) (jz :no-paint)
      ;; The clip mask has one byte for each pixel.
      (mov rcx ,(p 'mask)) (test rcx rcx) (jz :unmasked)
      (mov rdx rsi) (sub rdx ,(p 'pix)) (shr rdx 2)
      (mov32 rcx (m rcx rdx 1)) (and rcx 255)
      (imul rax rcx) (add rax ,nl-canvas-native--rounding)
      ,@(nl-canvas-native--div255)
      (test rax rax) (jz :no-paint)
      :unmasked
      ,@(if kind
            (nl-canvas-native--shade kind)
          `((cmp rax 255) (jnz :partial)
            (mov rdx ,(p 'sa)) (cmp rdx 255) (jnz :partial)
            (mov rdx ,(p 'opaque)) (mov32 (m rsi) rdx) (jmp :no-paint)
            :partial
            (imul rax ,(p 'sa)) (add rax ,nl-canvas-native--rounding)
            ,@(nl-canvas-native--div255)
            (test rax rax) (jz :no-paint)
            (mov r10 rax) (mov r9 ,(p 'color))
            ,@(nl-canvas-native--blend 'paint)))
      :no-paint
      ,@(nl-canvas-native--column-end kind)
      (add rsi 4) (add rbx 1) (jmp :column)
      :columns-done
      (mov rdi ,(p 'delta)) (mov rax ,(p 'last)) (xor32 rcx rcx)
      (mov (m rdi rax 8 8) rcx)
      :drop
      ;; Forget the edges which end in this row.
      (movabs rax 6) (imul rax ,(p 'row)) (add rax 6)
      (xor32 r8 r8) (xor32 rcx rcx)
      (mov rsi ,(p 'nact)) (mov rdi ,(p 'active))
      :keep
      (cmp rcx rsi) (jge :kept)
      (mov rdx (m rdi rcx 8)) (mov r9 (m rdx nil 1 8)) (cmp r9 rax) (jle :gone)
      (mov (m rdi r8 8) rdx) (add r8 1)
      :gone (add rcx 1) (jmp :keep)
      :kept (mov ,(p 'nact) r8)
      :next-row
      (mov rax ,(p 'row)) (add rax 1) (mov ,(p 'row) rax)
      (cmp rax ,(p 'bottom)) (jl :row)
      (pop r13) (pop r12) (pop rbx) (pop rbp)
      (xor32 rax rax) (ret))))

;; Parameters: destination, source, destination stride, source stride (bytes),
;; width, height (pixels, both above 0), global alpha.
(defun nl-canvas-native--copy-program ()
  "Draw a rectangle of another picture with source-over."
  `((push rbp) (push rbx) (push r12) (push r13)
    (mov rbp rdi)
    :row
    (mov rsi (m rbp)) (mov r13 (m rbp nil 1 8)) (mov rbx (m rbp nil 1 32))
    :pixel
    (mov32 r9 (m r13))
    (mov rax r9) (shr rax 24) (imul rax (m rbp nil 1 48))
    (add rax ,nl-canvas-native--rounding)
    ,@(nl-canvas-native--div255)
    (test rax rax) (jz :skip)
    (mov r10 rax) (and r9 #xffffff)
    ,@(nl-canvas-native--blend 'copy)
    :skip
    (add rsi 4) (add r13 4) (sub rbx 1) (jnz :pixel)
    (mov rax (m rbp)) (add rax (m rbp nil 1 16)) (mov (m rbp) rax)
    (mov rax (m rbp nil 1 8)) (add rax (m rbp nil 1 24)) (mov (m rbp nil 1 8) rax)
    (mov rax (m rbp nil 1 40)) (sub rax 1) (mov (m rbp nil 1 40) rax)
    (jnz :row)
    (pop r13) (pop r12) (pop rbx) (pop rbp)
    (xor32 rax rax) (ret)))

;; Parameters: destination, stride (bytes), width, height, value.
(defun nl-canvas-native--fill-program ()
  "Set a rectangle to one value."
  '((mov r8 (m rdi)) (mov rdx (m rdi nil 1 24)) (mov rax (m rdi nil 1 32))
    :row
    (mov rsi r8) (mov rcx (m rdi nil 1 16))
    :pixel
    (mov32 (m rsi) rax) (add rsi 4) (sub rcx 1) (jnz :pixel)
    (add r8 (m rdi nil 1 8)) (sub rdx 1) (jnz :row)
    (xor32 rax rax) (ret)))

;; rdi pixels, rsi count (above 0): the AND of all alpha bytes.
(defun nl-canvas-native--opaque-program ()
  '((movabs rax #xffffffff)
    :pixel
    (mov32 rdx (m rdi)) (and rax rdx) (add rdi 4) (sub rsi 1) (jnz :pixel)
    (shr rax 24) (ret)))

;; Parameters: destination, source, count (above 0), background #xRRGGBB.
(defun nl-canvas-native--show-program ()
  "Put pixels over an opaque background, as `nl-canvas-image--over' does."
  `((push rbx) (push r12)
    (mov r8 (m rdi)) (mov rsi (m rdi nil 1 8)) (mov rcx (m rdi nil 1 16))
    (mov r9 (m rdi nil 1 24)) (movabs r10 #xff000000) (or r10 r9)
    :pixel
    (mov32 rax (m rsi)) (mov r11 rax) (shr r11 24)
    (cmp r11 255) (jz :put)
    (test r11 r11) (jnz :blend)
    (mov rax r10) (jmp :put)
    :blend
    (mov r12 rax) (mov rbx r11) (neg rbx) (add rbx 255)
    (movabs rdi #xff000000)
    ,@(cl-loop
       for shift in '(0 8 16) append
       `((mov rax r12) ,@(and (> shift 0) `((shr rax ,shift))) (and rax 255)
         (imul rax r11)
         (mov rdx r9) ,@(and (> shift 0) `((shr rdx ,shift))) (and rdx 255)
         (imul rdx rbx) (add rax rdx) (add rax 128)
         (mov rdx rax) (shr rdx 8) (add rax rdx) (shr rax 8)
         ,@(and (> shift 0) `((shl rax ,shift))) (or rdi rax)))
    (mov rax rdi)
    :put
    (mov32 (m r8) rax) (add r8 4) (add rsi 4) (sub rcx 1) (jnz :pixel)
    (pop r12) (pop rbx) (xor32 rax rax) (ret)))

;; Parameters: destination, source, count of four pixels (above 0).
(defun nl-canvas-native--alpha-program ()
  "Collect the alpha bytes of pixels."
  '((mov r8 (m rdi)) (mov rsi (m rdi nil 1 8)) (mov rcx (m rdi nil 1 16))
    :four
    (mov32 rax (m rsi)) (shr rax 24)
    (mov32 rdx (m rsi nil 1 4)) (shr rdx 24) (shl rdx 8) (or rax rdx)
    (mov32 rdx (m rsi nil 1 8)) (shr rdx 24) (shl rdx 16) (or rax rdx)
    (mov32 rdx (m rsi nil 1 12)) (shr rdx 24) (shl rdx 24) (or rax rdx)
    (mov32 (m r8) rax) (add r8 4) (add rsi 16) (sub rcx 1) (jnz :four)
    (xor32 rax rax) (ret)))

;;;; Compositing, blur and shadows

;; Their parameters are 8-byte integers from the start of the parameter block;
;; (nl-canvas-native--at N) is parameter N.

(defun nl-canvas-native--at (i)
  (list 'm 'rbp nil 1 (* 8 i)))

(defun nl-canvas-native--mix (d r wd wr tag zero done)
  "Finish mixing two pixels: D and R are registers, WD and WR their weights.
rcx holds the sum of the weights.  The result goes to r8.  Jumps to DONE.
A sum below 128 gives 0 at ZERO.  Clobbers rax and rdx; parameter 12."
  (append
   `((cmp rcx 128) (jl ,zero)
     (mov rax rcx) (shr rax 1) (mov ,(nl-canvas-native--at 12) rax))
   (cl-loop
    for shift in '(0 8 16)
    for ok = (intern (format ":%s%d" tag shift))
    append
    `((mov rax ,r) ,@(and (> shift 0) `((shr rax ,shift))) (and rax 255)
      (imul rax ,wr)
      (mov rdx ,d) ,@(and (> shift 0) `((shr rdx ,shift))) (and rdx 255)
      (imul rdx ,wd) (add rax rdx) (add rax ,(nl-canvas-native--at 12))
      (xor32 rdx rdx) (div rcx)
      (cmp rax 255) (jle ,ok) (movabs rax 255) ,ok
      ,@(and (> shift 0) `((shl rax ,shift))) (or r8 rax)))
   `((jmp ,done))))

(defun nl-canvas-native--factor (register kind other)
  "Put the Porter-Duff factor KIND into REGISTER; OTHER holds the other alpha."
  (pcase kind
    ('one `((movabs ,register 255)))
    ('zero `((xor32 ,register ,register)))
    ('other `((mov ,register ,other)))
    (_ `((movabs ,register 255) (sub ,register ,other)))))

;; Parameters: 0 first pixel of the row, 1 stride in bytes, 2 columns, 3 rows,
;; 4 source row, 5 mask row or 0, 6 mask stride, 7 source column of the first
;; pixel plus the columns, 8 source row index, 9 source height - 1,
;; 10 source width - 1, 11 source stride in bytes; 12 and 13 are used.
(defun nl-canvas-native--porter-program (mode)
  "Combine a rectangle with the source by the Porter-Duff MODE."
  (let* ((factors (cdr (assq mode nl-canvas--porter-duff)))
         (fa (car factors))
         (fb (cadr factors))
         (over (eq mode 'source-over))
         (round nl-canvas-native--rounding)
         (p #'nl-canvas-native--at))
    `((push rbp) (push rbx) (push r12) (push r13)
      (mov rbp rdi)
      :row
      (mov rsi ,(funcall p 0)) (mov rbx ,(funcall p 2)) (mov r13 ,(funcall p 5))
      (mov rax ,(funcall p 8)) (cmp rax ,(funcall p 9)) (ja :outside)
      (mov rax ,(funcall p 7)) (jmp :column)
      :outside (movabs rax #x10000000000)
      :column (mov ,(funcall p 13) rax)
      :pixel
      (movabs r10 255)
      (test r13 r13) (jz :full)
      (mov32 r10 (m r13)) (add r13 1) (and r10 255) (jz :next)
      :full
      (mov rax ,(funcall p 13)) (sub rax rbx)
      (cmp rax ,(funcall p 10)) (ja :empty)
      (mov rdx ,(funcall p 4)) (mov32 r9 (m rdx rax 4)) (jmp :got)
      :empty (xor32 r9 r9)
      :got
      ,@(unless (memq mode nl-canvas--clearing-modes)
          '((mov rax r9) (shr rax 24) (jz :next)))
      (mov32 rdi (m rsi))
      ,@(when over
          `((cmp r10 255) (jnz :general)
            (mov r8 r9)
            (mov rax r9) (shr rax 24) (cmp rax 255) (jz :store)
            (mov rdx rdi) (shr rdx 24) (jz :store)
            (cmp rdx 255) (jnz :general)
            ;; An opaque destination: rax is the source alpha.
            (mov r11 rax) (movabs r12 255) (sub r12 rax)
            (movabs r8 #xff000000)
            ,@(cl-loop
               for shift in '(0 8 16) append
               `((mov rax r9) ,@(and (> shift 0) `((shr rax ,shift)))
                 (and rax 255) (imul rax r11)
                 (mov rdx rdi) ,@(and (> shift 0) `((shr rdx ,shift)))
                 (and rdx 255) (imul rdx r12) (add rax rdx) (add rax ,round)
                 ,@(nl-canvas-native--div255)
                 ,@(and (> shift 0) `((shl rax ,shift))) (or r8 rax)))
            (jmp :store)
            :general))
      (mov rax r9) (shr rax 24)                 ; sa
      (mov rdx rdi) (shr rdx 24)                ; da
      ,@(nl-canvas-native--factor 'r11 fa 'rdx) (imul r11 rax)
      ,@(nl-canvas-native--factor 'r12 fb 'rax) (imul r12 rdx)
      (mov rcx r11) (add rcx r12)
      (cmp rcx 128) (jl :nothing)
      (cmp rcx 65025) (jl :small)
      (movabs rcx 65025) (movabs r8 #xff000000) (jmp :channels)
      :small
      (mov rax rcx) (add rax ,round)
      ,@(nl-canvas-native--div255)
      (shl rax 24) (mov r8 rax)
      :channels
      ,@(nl-canvas-native--mix 'rdi 'r9 'r12 'r11 'p :nothing :mix)
      :nothing (xor32 r8 r8)
      :mix
      (cmp r10 255) (jz :store)
      ;; The way r10/255 from rdi to r8.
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
      (mov rax ,(funcall p 5)) (test rax rax) (jz :nomask)
      (add rax ,(funcall p 6)) (mov ,(funcall p 5) rax)
      :nomask
      (mov rax ,(funcall p 4)) (add rax ,(funcall p 11)) (mov ,(funcall p 4) rax)
      (mov rax ,(funcall p 8)) (add rax 1) (mov ,(funcall p 8) rax)
      (mov rax ,(funcall p 3)) (sub rax 1) (mov ,(funcall p 3) rax)
      (jnz :row)
      (pop r13) (pop r12) (pop rbx) (pop rbp)
      (xor32 rax rax) (ret))))

;; Parameters: pixels, the planes of red, green, blue and alpha, count.
(defun nl-canvas-native--planes-program ()
  "Split pixels into premultiplied planes, scaled by 255."
  `((mov rsi (m rdi)) (mov r8 (m rdi nil 1 8)) (mov r9 (m rdi nil 1 16))
    (mov r10 (m rdi nil 1 24)) (mov r11 (m rdi nil 1 32))
    (mov rcx (m rdi nil 1 40))
    :pixel
    (mov32 rax (m rsi)) (mov rdi rax) (shr rdi 24)
    ,@(cl-loop
       for shift in '(16 8 0)
       for plane in '(r8 r9 r10)
       append `((mov rdx rax) ,@(and (> shift 0) `((shr rdx ,shift)))
                (and rdx 255) (imul rdx rdi)
                (mov32 (m ,plane) rdx) (add ,plane 4)))
    (mov rdx rdi) (shl rdx 8) (sub rdx rdi)
    (mov32 (m r11) rdx) (add r11 4) (add rsi 4) (sub rcx 1) (jnz :pixel)
    (xor32 rax rax) (ret)))

;; Parameters as for `planes'.
(defun nl-canvas-native--unplanes-program ()
  "Put the premultiplied planes together into pixels."
  `((push rbx) (push r12) (push r13)
    (mov rsi (m rdi)) (mov r8 (m rdi nil 1 8)) (mov r9 (m rdi nil 1 16))
    (mov r10 (m rdi nil 1 24)) (mov r11 (m rdi nil 1 32))
    (mov rbx (m rdi nil 1 40))
    :pixel
    (mov32 rcx (m r11)) (mov rax rcx) (add rax ,nl-canvas-native--rounding)
    (movabs rdi 255) (xor32 rdx rdx) (div rdi)
    (xor32 r12 r12) (test rax rax) (jz :store)
    (cmp rax 255) (jle :alpha) (movabs rax 255)
    :alpha
    (shl rax 24) (mov r12 rax)
    (mov r13 rcx) (shr r13 1)
    ,@(cl-loop
       for shift in '(16 8 0)
       for plane in '(r8 r9 r10)
       for ok = (intern (format ":c%d" shift))
       append `((mov32 rax (m ,plane)) (mov rdx rax) (shl rax 8) (sub rax rdx)
                (add rax r13) (xor32 rdx rdx) (div rcx)
                (cmp rax 255) (jle ,ok) (movabs rax 255) ,ok
                ,@(and (> shift 0) `((shl rax ,shift))) (or r12 rax)))
    :store
    (mov32 (m rsi) r12)
    (add rsi 4) (add r8 4) (add r9 4) (add r10 4) (add r11 4)
    (sub rbx 1) (jnz :pixel)
    (pop r13) (pop r12) (pop rbx) (xor32 rax rax) (ret)))

;; Parameters: in, out, values along a line, lines, bytes between values,
;; bytes between lines, weights (8 bytes each), their number, half of it.
(defun nl-canvas-native--convolve-program ()
  "Convolve a plane, as `nl-canvas--convolve' does."
  (let ((p #'nl-canvas-native--at))
    `((push rbp) (push rbx) (push r12) (push r13)
      (mov rbp rdi)
      (mov r8 ,(funcall p 0)) (mov r9 ,(funcall p 1)) (mov r12 ,(funcall p 3))
      (mov r13 ,(funcall p 6))
      :line
      (xor32 rbx rbx) (mov rdi r9)
      :value
      (mov rcx ,(funcall p 8)) (sub rcx rbx) (jns :first) (xor32 rcx rcx)
      :first
      (mov r11 ,(funcall p 2)) (add r11 ,(funcall p 8)) (sub r11 rbx)
      (cmp r11 ,(funcall p 7)) (jle :end) (mov r11 ,(funcall p 7))
      :end
      (mov rsi rbx) (add rsi rcx) (sub rsi ,(funcall p 8))
      (imul rsi ,(funcall p 4)) (add rsi r8)
      (xor32 r10 r10)
      :term
      (cmp rcx r11) (jge :sum)
      (mov32 rax (m rsi)) (imul rax (m r13 rcx 8)) (add r10 rax)
      (add rsi ,(funcall p 4)) (add rcx 1) (jmp :term)
      :sum
      (mov rax r10) (add rax 32768) (shr rax 16) (mov32 (m rdi) rax)
      (add rdi ,(funcall p 4)) (add rbx 1) (cmp rbx ,(funcall p 2)) (jl :value)
      (add r8 ,(funcall p 5)) (add r9 ,(funcall p 5)) (sub r12 1) (jnz :line)
      (pop r13) (pop r12) (pop rbx) (pop rbp)
      (xor32 rax rax) (ret))))

;; Parameters: in, out, values along a line, lines, bytes between values,
;; bytes between lines, left, right, left + right + 1, half of that.
(defun nl-canvas-native--box-program ()
  "Average along lines, as `nl-canvas--box-rows' does."
  (let ((p #'nl-canvas-native--at))
    `((push rbp) (push rbx) (push r12) (push r13)
      (mov rbp rdi)
      (mov r8 ,(funcall p 0)) (mov r9 ,(funcall p 1)) (mov r12 ,(funcall p 3))
      :line
      (xor32 r10 r10) (mov rsi r8)
      (mov rcx ,(funcall p 2)) (cmp rcx ,(funcall p 7)) (jle :prime)
      (mov rcx ,(funcall p 7))
      :prime
      (test rcx rcx) (jz :primed)
      (mov32 rax (m rsi)) (add r10 rax) (add rsi ,(funcall p 4)) (sub rcx 1)
      (jmp :prime)
      :primed
      (mov r11 ,(funcall p 7)) (imul r11 ,(funcall p 4)) (add r11 r8)
      (mov rax ,(funcall p 6)) (add rax 1) (imul rax ,(funcall p 4))
      (mov r13 r8) (sub r13 rax)
      (mov rdi r9) (xor32 rbx rbx)
      :value
      (mov rax rbx) (add rax ,(funcall p 7)) (cmp rax ,(funcall p 2))
      (jge :noadd)
      (mov32 rax (m r11)) (add r10 rax)
      :noadd
      (cmp rbx ,(funcall p 6)) (jle :nosub)
      (mov32 rax (m r13)) (sub r10 rax)
      :nosub
      (mov rax r10) (add rax ,(funcall p 9)) (xor32 rdx rdx)
      (mov rcx ,(funcall p 8)) (div rcx) (mov32 (m rdi) rax)
      (add r11 ,(funcall p 4)) (add r13 ,(funcall p 4)) (add rdi ,(funcall p 4))
      (add rbx 1) (cmp rbx ,(funcall p 2)) (jl :value)
      (add r8 ,(funcall p 5)) (add r9 ,(funcall p 5)) (sub r12 1) (jnz :line)
      (pop r13) (pop r12) (pop rbx) (pop rbp)
      (xor32 rax rax) (ret))))

;; Parameters: pixels, the plane where the first one goes, width, height,
;; bytes of a plane row, alpha of the colour, the weights of the four places.
(defun nl-canvas-native--spread-program ()
  "Add the alpha of pixels, times a colour's, to four places of a plane."
  (let ((p #'nl-canvas-native--at))
    `((push rbp) (push rbx) (push r12) (push r13)
      (mov rbp rdi)
      (mov rsi ,(funcall p 0)) (mov r8 ,(funcall p 1)) (mov r12 ,(funcall p 3))
      (mov r10 ,(funcall p 4))
      :row
      (mov r9 r8) (mov rbx ,(funcall p 2))
      :pixel
      (mov32 rax (m rsi)) (shr rax 24) (jz :next)
      (imul rax ,(funcall p 5)) (mov rdi rax)
      ,@(cl-loop
         for weight in '(6 7 8 9)
         for place in '((m r9) (m r9 nil 1 4) (m r9 r10) (m r9 r10 1 4))
         append `((mov rax rdi) (imul rax ,(funcall p weight)) (shr rax 16)
                  (mov32 rdx ,place) (add rax rdx) (mov32 ,place rax)))
      :next
      (add rsi 4) (add r9 4) (sub rbx 1) (jnz :pixel)
      (add r8 r10) (sub r12 1) (jnz :row)
      (pop r13) (pop r12) (pop rbx) (pop rbp)
      (xor32 rax rax) (ret))))

;; Parameters: plane, pixels which are zero, count, colour #xRRGGBB.
(defun nl-canvas-native--tint-program ()
  "Give a colour to a plane of alpha values scaled by 255."
  `((mov rsi (m rdi)) (mov r8 (m rdi nil 1 8)) (mov rcx (m rdi nil 1 16))
    (mov r9 (m rdi nil 1 24)) (movabs r10 255)
    :pixel
    (mov32 rax (m rsi)) (add rax ,nl-canvas-native--rounding)
    (xor32 rdx rdx) (div r10)
    (test rax rax) (jz :next)
    (cmp rax 255) (jle :put) (mov rax r10)
    :put
    (shl rax 24) (or rax r9) (mov32 (m r8) rax)
    :next
    (add rsi 4) (add r8 4) (sub rcx 1) (jnz :pixel)
    (xor32 rax rax) (ret)))

(defvar nl-canvas-native--code nil "Alist of kernel name and address.")

(defun nl-canvas-native--kernel (name)
  "The address of the kernel NAME, a symbol or (SYMBOL ARGUMENT...)."
  (or (cdr (assoc name nl-canvas-native--code))
      (let ((p (nl-ndarray-packed--load
                (nl-ndarray-packed--assemble
                 (apply (intern (format "nl-canvas-native--%s-program"
                                        (if (consp name) (car name) name)))
                        (if (consp name) (cdr name) nil))))))
        (push (cons name p) nl-canvas-native--code)
        p)))

(defun nl-canvas-native--ready-p (name)
  "Non-nil when the kernel NAME could be assembled; without it Lisp draws."
  (condition-case nil
      (progn (nl-canvas-native--kernel name) t)
    (error nil)))

;;;; Memory

(defvar nl-canvas-native--params nil "Address of the parameter block.")
(defvar nl-canvas-native--scratch nil "(ADDRESS . BYTES) for the edges of one call.")
(defvar nl-canvas-native--columns nil
  "(ADDRESS . COLUMNS): delta and area, all zero between calls.")
(defvar nl-canvas-native--registry nil
  "List of (WEAK-TABLE ADDRESS . BYTES), one for each mapping of a canvas.
The table has the state of the canvas as its only key.")
(defvar nl-canvas-native--since-reclaim 0)

(defun nl-canvas-native--map (bytes)
  (nl-ndarray-packed--map bytes))

(defun nl-canvas-native--unmap (addr bytes)
  (syscall-direct 11 addr bytes 0 0 0 0))

(defun nl-canvas-native--params ()
  (or nl-canvas-native--params
      (setq nl-canvas-native--params (nl-canvas-native--map 4096))))

(defun nl-canvas-native--set (addr &rest values)
  "Write VALUES as consecutive 8-byte integers at ADDR."
  (let ((offset 0))
    (dolist (v values)
      (ptr-write-u64 addr offset v)
      (setq offset (+ offset 8)))))

(defun nl-canvas-native--scratch (bytes)
  "Return the address of at least BYTES of scratch memory."
  (unless (and nl-canvas-native--scratch
               (>= (cdr nl-canvas-native--scratch) bytes))
    (when nl-canvas-native--scratch
      (nl-canvas-native--unmap (car nl-canvas-native--scratch)
                               (cdr nl-canvas-native--scratch))
      (setq nl-canvas-native--scratch nil))
    (let ((size (* 4096 (/ (+ bytes 4095) 4096))))
      (setq nl-canvas-native--scratch
            (cons (nl-canvas-native--map size) size))))
  (car nl-canvas-native--scratch))

(defun nl-canvas-native--column-memory (width)
  "Return (ADDRESS . COLUMNS) for a canvas WIDTH pixels wide."
  (unless (and nl-canvas-native--columns
               (>= (cdr nl-canvas-native--columns) (+ width 2)))
    (when nl-canvas-native--columns
      (nl-canvas-native--unmap (car nl-canvas-native--columns)
                               (* 16 (cdr nl-canvas-native--columns)))
      (setq nl-canvas-native--columns nil))
    (let ((n (* 512 (/ (+ width 2 511) 512))))
      (setq nl-canvas-native--columns
            (cons (nl-canvas-native--map (* 16 n)) n))))
  nl-canvas-native--columns)

(defconst nl-canvas-native--free-limit (* 32 1024 1024)
  "Most bytes of released mappings which are kept.")

(defvar nl-canvas-native--free nil
  "Mappings of released canvases, newest first: (ADDRESS . BYTES).
Layers are made and freed many times a frame, and a new mapping costs the
page faults of filling it.")

(defun nl-canvas-native--free (addr bytes)
  "Keep the mapping at ADDR for another canvas, or unmap it."
  (if (> bytes nl-canvas-native--free-limit)
      (nl-canvas-native--unmap addr bytes)
    (push (cons addr bytes) nl-canvas-native--free)
    (let ((total 0)
          (tail nl-canvas-native--free)
          (last nil))
      (while (and tail (<= (+ total (cdar tail)) nl-canvas-native--free-limit))
        (setq total (+ total (cdar tail))
              last tail
              tail (cdr tail)))
      (dolist (entry tail)
        (nl-canvas-native--unmap (car entry) (cdr entry)))
      (setcdr last nil))))

(defun nl-canvas-native--take (bytes used)
  "Return a released mapping of BYTES with its first USED bytes zero, or nil."
  (let ((entry (rassq bytes nl-canvas-native--free)))
    (when entry
      (setq nl-canvas-native--free (delq entry nl-canvas-native--free))
      (nl-canvas-native--fill-rect (car entry) (/ used 4) 0 0 (/ used 4) 1 0)
      (car entry))))

(defun nl-canvas-native-reclaim ()
  "Unmap the canvases which nothing refers to any more."
  (garbage-collect)
  (setq nl-canvas-native--since-reclaim 0)
  (setq nl-canvas-native--registry
        (cl-remove-if (lambda (entry)
                        (when (= (hash-table-count (car entry)) 0)
                          (nl-canvas-native--unmap (cadr entry) (cddr entry))
                          t))
                      nl-canvas-native--registry)))

(defun nl-canvas-native--addr (state)
  (or (nl-canvas-native--state-addr state)
      (nl-canvas--error 'bad-argument "the canvas was released")))

(defun nl-canvas-native--call (name a &optional b)
  (setq nl-canvas-native-calls (1+ nl-canvas-native-calls))
  (ptr-call (nl-canvas-native--kernel name) a (or b 0) 0 0 0 0))

;;;; Moving pixels

(defun nl-canvas-native--upload (canvas state)
  "Make the mapping of CANVAS current before drawing into it."
  (let ((addr (nl-canvas-native--addr state)))
    (when (eq (nl-canvas-native--state-where state) 'lisp)
      (let* ((pixels (nl-canvas--canvas-pixels canvas))
             (n (length pixels))
             (i 0) (o 0))
        ;; Filling a string byte by byte takes forty times as long.
        (while (< i n)
          (let ((p (aref pixels i)))
            (ptr-write-u32 addr o (logior (ash (logand p 255) 24) (ash p -8))))
          (setq i (1+ i) o (+ o 4)))
        (setq nl-canvas-native-uploads (1+ nl-canvas-native-uploads))))
    addr))

(defun nl-canvas-native--sync (canvas write)
  (let* ((state (nl-canvas--backend-data (nl-canvas--canvas-backend canvas)))
         (addr (nl-canvas-native--addr state)))
    (when (eq (nl-canvas-native--state-where state) 'native)
      (let* ((pixels (nl-canvas--canvas-pixels canvas))
             (n (length pixels))
             (i 0) (o 0))
        (while (< i n)
          (let ((w (ptr-read-u32 addr o)))
            (aset pixels i (logior (ash (logand w #xffffff) 8) (ash w -24))))
          (setq i (1+ i) o (+ o 4))))
      (setq nl-canvas-native-downloads (1+ nl-canvas-native-downloads))
      (setf (nl-canvas-native--state-where state) 'both)
      (setf (nl-canvas-native--state-reads state)
            (1+ (nl-canvas-native--state-reads state)))
      (when (nl-canvas-native--state-refused state)
        (setf (nl-canvas-native--state-styles state)
              (1+ (nl-canvas-native--state-styles state)))))
    (setf (nl-canvas-native--state-refused state) nil)
    (when write
      (setf (nl-canvas-native--state-where state) 'lisp))
    ;; The picture is in Lisp now, so an attached canvas can stay there.
    (when (and (nl-canvas-native--state-limit state)
               (>= (nl-canvas-native--state-reads state)
                   (nl-canvas-native--state-limit state)))
      (nl-canvas-native-release canvas)
      (setf (nl-canvas--canvas-backend canvas) nil)
      (when (nl-canvas-native--state-leave state)
        (funcall (nl-canvas-native--state-leave state) canvas
                 (if (> (* 2 (nl-canvas-native--state-styles state))
                        (nl-canvas-native--state-reads state))
                     'style
                   'read))))))

(defmacro nl-canvas-native--with-state (canvas state &rest body)
  (declare (indent 2))
  `(let ((,state (nl-canvas--backend-data (nl-canvas--canvas-backend ,canvas))))
     (nl-canvas-native--addr ,state)
     ,@body))

;;;; Hooks

(defun nl-canvas-native--discard (canvas)
  (nl-canvas-native--with-state canvas state
    (setf (nl-canvas-native--state-where state) 'lisp)))

(defun nl-canvas-native--fill-rect (addr width left top right bottom value)
  "Set the rectangle of the mapping at ADDR, WIDTH pixels wide, to VALUE."
  (when (and (< left right) (< top bottom))
    (let ((params (nl-canvas-native--params)))
      (nl-canvas-native--set params
                             (+ addr (* 4 (+ (* top width) left)))
                             (* 4 width) (- right left) (- bottom top) value)
      (nl-canvas-native--call 'fill params))))

(defun nl-canvas-native--argb (color)
  (logior (ash (logand color 255) 24) (ash color -8)))

(defun nl-canvas-native--fill (canvas rect color)
  (nl-canvas-native--with-state canvas state
    (let* ((width (nl-canvas--canvas-width canvas))
           (height (nl-canvas--canvas-height canvas))
           (left (max 0 (aref rect 0)))
           (top (max 0 (aref rect 1)))
           (right (min width (aref rect 2)))
           (bottom (min height (aref rect 3))))
      (when (and (< left right) (< top bottom))
        (if (and (= left 0) (= top 0) (= right width) (= bottom height))
            (setf (nl-canvas-native--state-where state) 'native)
          (nl-canvas-native--upload canvas state)
          (setf (nl-canvas-native--state-where state) 'native))
        (nl-canvas-native--fill-rect (nl-canvas-native--addr state) width
                                     left top right bottom
                                     (nl-canvas-native--argb color)))
      t)))

(defconst nl-canvas-native--x-limit (ash 1 50))
(defconst nl-canvas-native--dx-limit (ash 1 40))

(defun nl-canvas-native--paint (canvas polygons evenodd style)
  (nl-canvas-native--with-state canvas state
    (let* ((st (nl-canvas--st canvas))
           (drawn
            (cond
             ((integerp style)
              (nl-canvas-native--solid canvas state polygons evenodd style
                                       (nl-canvas--state-alpha st)
                                       (nl-canvas--clip-bounds canvas)
                                       (nl-canvas--state-mask st)))
             ((nl-canvas--pattern-p style) nil)
             (t (nl-canvas-native--gradient canvas state polygons evenodd
                                            style)))))
      (setf (nl-canvas-native--state-refused state) (not drawn))
      drawn)))

(defun nl-canvas-native--plain-p (limit values)
  "Non-nil when every number of VALUES is 0 or of an ordinary size below LIMIT.
Denormals, infinities and NaN are not."
  (cl-every (lambda (v) (or (= v 0) (and (< (abs v) limit) (> (abs v) 1e-100))))
            values))

(defun nl-canvas-native--matrix-p (inv)
  "Non-nil when positions by the matrix INV stay far below 2^40."
  (and (nl-canvas-native--plain-p 1e7 (list (aref inv 0) (aref inv 1)
                                            (aref inv 2) (aref inv 3)))
       (nl-canvas-native--plain-p 1e11 (list (aref inv 4) (aref inv 5)))))

(defun nl-canvas-native--constants (params inv)
  "Write the constants and the matrix INV which the shading kernels use."
  (nl-canvas-native--doubles
   params 'zero 0.0 'half 0.5 'one 1.0 'magic 6755399441055744.0
   'two52 4503599627370496.0 'top-index 1023.0 'scale 256.0 'two 2.0
   'm0 (aref inv 0) 'm1 (aref inv 1) 'm2 (aref inv 2) 'm3 (aref inv 3)
   'm4 (aref inv 4) 'm5 (aref inv 5)))

(defun nl-canvas-native--slot (name)
  (cl-position name nl-canvas-native--slots))

(defun nl-canvas-native--doubles (params &rest plist)
  "Write the doubles of PLIST, names and values, into the parameter block."
  (while plist
    (nl-ndarray-packed--poke params (nl-canvas-native--slot (pop plist))
                             (float (pop plist)))))

(defun nl-canvas-native--integers (params &rest plist)
  "Like `nl-canvas-native--doubles' for integers."
  (while plist
    (ptr-write-u64 params (* 8 (nl-canvas-native--slot (pop plist)))
                   (pop plist))))

(defconst nl-canvas-native--tables-kept 8)

(defvar nl-canvas-native--tables nil
  "The colour tables used last, newest first: (LUT . ADDRESS).")

(defun nl-canvas-native--table (lut)
  "Return the address of a copy of the colours LUT of a gradient.
A gradient which changes gets a new vector, so the last copies are kept."
  (let ((found (assq lut nl-canvas-native--tables)))
    (unless found
      (let ((addr (nl-canvas-native--map 4096)))
        (dotimes (i 1024)
          (ptr-write-u32 addr (* 4 i) (nl-canvas-native--argb (aref lut i))))
        (setq found (cons lut addr))
        (push found nl-canvas-native--tables)
        (let ((old (nth nl-canvas-native--tables-kept nl-canvas-native--tables)))
          (when old
            (nl-canvas-native--unmap (cdr old) 4096)
            (setcdr (nthcdr (1- nl-canvas-native--tables-kept)
                            nl-canvas-native--tables)
                    nil)))))
    (unless (eq found (car nl-canvas-native--tables))
      (setq nl-canvas-native--tables
            (cons found (delq found nl-canvas-native--tables))))
    (cdr found)))

(defun nl-canvas-native--shaded (canvas state polygons evenodd kind extra)
  "Paint POLYGONS with the kernel KIND; EXTRA writes its parameters."
  (let* ((st (nl-canvas--st canvas))
         (width (nl-canvas--canvas-width canvas))
         (bounds (nl-canvas--clip-bounds canvas)))
    (nl-canvas-native--sweep
     (lambda ()
       (prog1 (nl-canvas-native--upload canvas state)
         (setf (nl-canvas-native--state-where state) 'native)))
     width (max 0 (aref bounds 0)) (max 0 (aref bounds 1))
     (min width (aref bounds 2))
     (min (nl-canvas--canvas-height canvas) (aref bounds 3))
     polygons evenodd 0 (nl-canvas--state-alpha st) (nl-canvas--state-mask st)
     kind extra)))

(defun nl-canvas-native--gradient (canvas state polygons evenodd gradient)
  "Paint POLYGONS with GRADIENT.  Return nil when Lisp has to do it."
  (let* ((kind (nl-canvas--gradient-kind gradient))
         (inv (nl-canvas--invert (nl-canvas--state-matrix (nl-canvas--st canvas))))
         (lut (nl-canvas--lut gradient))
         (coords (nl-canvas--gradient-coords gradient)))
    (cond
     ((not (memq kind '(linear radial))) nil)
     ;; Lisp draws nothing then.
     ((not (and inv (nl-canvas--gradient-stops gradient))) t)
     ((not (and (nl-canvas-native--matrix-p inv)
                (nl-canvas-native--plain-p 1e9 coords)))
      nil)
     ((eq kind 'linear)
      (let* ((x0 (nth 0 coords))
             (y0 (nth 1 coords))
             (dx (- (nth 2 coords) x0))
             (dy (- (nth 3 coords) y0))
             (d2 (+ (* dx dx) (* dy dy))))
        (cond
         ((not (> d2 0)) t)
         ((not (and (> d2 1e-12) (nl-canvas-native--ready-p 'linear))) nil)
         (t
          (let ((step (/ (+ (* (aref inv 0) dx) (* (aref inv 1) dy)) d2))
                (table (nl-canvas-native--table lut)))
            (nl-canvas-native--shaded
             canvas state polygons evenodd 'linear
             (lambda (params)
               (nl-canvas-native--constants params inv)
               (nl-canvas-native--integers params 'table table)
               (nl-canvas-native--doubles
                params 'gx x0 'gy y0 'gdx dx 'gdy dy 'gd2 d2 'step step))))))))
     (t
      (when (nl-canvas-native--ready-p 'radial)
        (let* ((x0 (nth 0 coords)) (y0 (nth 1 coords)) (r0 (nth 2 coords))
               (dx (- (nth 3 coords) x0))
               (dy (- (nth 4 coords) y0))
               (dr (- (nth 5 coords) r0))
               (qa (- (+ (* dx dx) (* dy dy)) (* dr dr)))
               (table (nl-canvas-native--table lut)))
          (nl-canvas-native--shaded
           canvas state polygons evenodd 'radial
           (lambda (params)
             (nl-canvas-native--constants params inv)
             (nl-canvas-native--integers
              params 'table table 'flat (if (< (abs qa) 1e-9) 1 0))
             (nl-canvas-native--doubles
              params 'gx x0 'gy y0 'gdx dx 'gdy dy 'r0 r0 'dr dr
              'r0dr (* r0 dr) 'r0r0 (* r0 r0) 'qa qa)))))))))

;;;; Pictures

(defconst nl-canvas-native--sources-kept 16)
;; A copy also keeps its picture and a Lisp copy alive, four times the size.
(defconst nl-canvas-native--sources-bytes (* 32 1024 1024))

(defvar nl-canvas-native--sources nil
  "Copies of ordinary pictures, newest first: (PIXELS COPY ADDRESS . BYTES).
COPY holds what the mapping was made from.")

(defun nl-canvas-native--source (pixels)
  "Return the address of a mapping holding PIXELS, or nil when it is too large."
  (let ((found (assq pixels nl-canvas-native--sources))
        (n (length pixels)))
    (unless (and found (equal (nth 1 found) pixels))
      (unless found
        (let ((size (* 4096 (/ (+ (* 4 n) 4095) 4096))))
          (when (<= size nl-canvas-native--sources-bytes)
            (while (and nl-canvas-native--sources
                        (or (>= (length nl-canvas-native--sources)
                                nl-canvas-native--sources-kept)
                            (> (+ size (cl-loop for e in nl-canvas-native--sources
                                                sum (cdddr e)))
                               nl-canvas-native--sources-bytes)))
              (let ((old (car (last nl-canvas-native--sources))))
                (setq nl-canvas-native--sources
                      (delq old nl-canvas-native--sources))
                (nl-canvas-native--unmap (nth 2 old) (cdddr old))))
            (setq found (cons pixels (cons nil (cons (nl-canvas-native--map size)
                                                     size))))
            (push found nl-canvas-native--sources))))
      (when found
        (let ((addr (nth 2 found)) (i 0) (o 0))
          (while (< i n)
            (ptr-write-u32 addr o (nl-canvas-native--argb (aref pixels i)))
            (setq i (1+ i) o (+ o 4))))
        (setcar (cdr found) (copy-sequence pixels))))
    (when found
      (unless (eq found (car nl-canvas-native--sources))
        (setq nl-canvas-native--sources
              (cons found (delq found nl-canvas-native--sources))))
      (nth 2 found))))

(defvar nl-canvas-native--halves (vector nil nil)
  "Two (ADDRESS . BYTES) which halved pictures are written into in turn.")

(defun nl-canvas-native--half (i bytes)
  (let ((m (aref nl-canvas-native--halves i)))
    (unless (and m (>= (cdr m) bytes))
      (when m
        (nl-canvas-native--unmap (car m) (cdr m))
        (aset nl-canvas-native--halves i nil))
      (let ((size (* 4096 (/ (+ bytes 4095) 4096))))
        (setq m (cons (nl-canvas-native--map size) size))
        (aset nl-canvas-native--halves i m)))
    (car m)))

(defun nl-canvas-native--halved (addr sizes)
  "Halve the picture at ADDR through SIZES, ((W H) (NW NH) ...), and return it."
  (let ((i 0))
    (while (cdr sizes)
      (let* ((from (car sizes))
             (to (cadr sizes))
             (out (nl-canvas-native--half i (* 4 (car to) (cadr to))))
             (params (nl-canvas-native--params)))
        (nl-canvas-native--set params addr out (car from) (cadr from)
                               (car to) (cadr to))
        (nl-canvas-native--call 'halve params)
        (setq addr out
              i (- 1 i)
              sizes (cdr sizes))))
    addr))

(defun nl-canvas-native--scaled (canvas state image sx sy sw sh dx dy dw dh)
  "Draw IMAGE as `nl-canvas--draw-picture-cpu' does, or return nil for Lisp."
  (let* ((st (nl-canvas--st canvas))
         (full (nl-canvas--multiply
                (nl-canvas--multiply (nl-canvas--state-matrix st)
                                     (/ dw (float sw)) 0.0 0.0 (/ dh (float sh))
                                     (float dx) (float dy))
                1.0 0.0 0.0 1.0 (- (float sx)) (- (float sy))))
         (inv (nl-canvas--invert full))
         (stride (nl-canvas--canvas-width image))
         (rows (nl-canvas--canvas-height image))
         (left (floor sx))
         (top (floor sy))
         (right (1- (ceiling (+ sx sw))))
         (bottom (1- (ceiling (+ sy sh))))
         (smooth (nl-canvas--state-smoothing st))
         (sizes (list (list stride rows))))
    (cond
     ((eq image canvas) nil)
     ((not inv) t)
     (t
      ;; The sizes of `nl-canvas--halve', without the pixels yet.
      (while (and smooth
                  (< (sqrt (+ (expt (aref full 0) 2) (expt (aref full 1) 2))) 0.5)
                  (< (sqrt (+ (expt (aref full 2) 2) (expt (aref full 3) 2))) 0.5)
                  (> stride 1) (> rows 1)
                  inv)
        (let* ((nw (max 1 (/ stride 2)))
               (nh (max 1 (/ rows 2)))
               (kx (/ stride (float nw)))
               (ky (/ rows (float nh))))
          (setq full (nl-canvas--multiply full kx 0.0 0.0 ky 0.0 0.0)
                inv (nl-canvas--invert full)
                left (floor (/ left kx)) top (floor (/ top ky))
                right (min (1- nw) (floor (/ right kx)))
                bottom (min (1- nh) (floor (/ bottom ky)))
                stride nw rows nh)
          (push (list nw nh) sizes)))
      (cond
       ((not (and inv
                  (nl-canvas-native--matrix-p inv)
                  (< -1 left stride) (< -2 right stride)
                  (< -1 top rows) (< -2 bottom rows)
                  ;; Lisp samples these with its cubic filter.
                  (not (and smooth
                            (eq (nl-canvas--state-smoothing-quality st) 'high)
                            (>= (+ (expt (aref full 0) 2) (expt (aref full 1) 2))
                                1.0001)
                            (>= (+ (expt (aref full 2) 2) (expt (aref full 3) 2))
                                1.0001)))
                  (nl-canvas-native--ready-p (if smooth 'smooth 'nearest))
                  (or (not (cdr sizes)) (nl-canvas-native--ready-p 'halve))))
        nil)
       ((<= (nl-canvas--state-alpha st) 0) t)
       (t
        (let* ((backend (nl-canvas--canvas-backend image))
               (source (and backend
                            (eq (nl-canvas--backend-sync backend)
                                #'nl-canvas-native--sync)
                            (nl-canvas--backend-data backend)))
               (from (if source
                         (prog1 (nl-canvas-native--upload image source)
                           (when (eq (nl-canvas-native--state-where source) 'lisp)
                             (setf (nl-canvas-native--state-where source) 'both)))
                       (nl-canvas-native--source (nl-canvas--peek image)))))
          (when from
            (setq from (nl-canvas-native--halved from (nreverse sizes)))
            (let ((p (lambda (x y)
                       (let ((q (nl-canvas--device canvas x y)))
                         (list (car q) (cdr q))))))
              (nl-canvas-native--shaded
               canvas state
               (list (vconcat (funcall p dx dy) (funcall p (+ dx dw) dy)
                              (funcall p (+ dx dw) (+ dy dh))
                              (funcall p dx (+ dy dh))))
               nil (if smooth 'smooth 'nearest)
               (lambda (params)
                 (nl-canvas-native--constants params inv)
                 (nl-canvas-native--integers
                  params 'src from 'stride stride 'sleft left 'stop top
                  'sright right 'sbottom bottom)
                 (nl-canvas-native--doubles
                  params 'dleft left 'dtop top
                  'dright right 'dbottom bottom))))))))))))

(defconst nl-canvas-native--masks-kept 8
  "How many masks are kept, as many as nl-canvas remembers clips.")

(defvar nl-canvas-native--masks nil
  "The clip masks used last, newest first: (MASK ADDRESS . BYTES).")

(defun nl-canvas-native--mask (mask)
  "Return the address of a copy of the clip MASK with one byte for a pixel.
A mask is never changed once made, so the last copies are kept."
  (let ((found (assq mask nl-canvas-native--masks)))
    (unless found
      (let* ((n (length mask))
             (whole (- n (% n 4)))
             ;; The kernel reads four bytes at a time.
             (size (* 4096 (/ (+ n 4 4095) 4096)))
             (addr (nl-canvas-native--map size)) ; zeros
             (i 0))
        (while (< i whole)
          (let ((w (logior (aref mask i) (ash (aref mask (+ i 1)) 8)
                           (ash (aref mask (+ i 2)) 16)
                           (ash (aref mask (+ i 3)) 24))))
            (unless (eq w 0) (ptr-write-u32 addr i w)))
          (setq i (+ i 4)))
        (when (< i n)
          (let ((w 0) (shift 0))
            (while (< i n)
              (setq w (logior w (ash (aref mask i) shift))
                    i (1+ i) shift (+ shift 8)))
            (ptr-write-u32 addr whole w)))
        (setq found (cons mask (cons addr size)))
        (push found nl-canvas-native--masks)
        (let ((old (nth nl-canvas-native--masks-kept nl-canvas-native--masks)))
          (when old
            (nl-canvas-native--unmap (cadr old) (cddr old))
            (setcdr (nthcdr (1- nl-canvas-native--masks-kept)
                            nl-canvas-native--masks)
                    nil)))))
    (unless (eq found (car nl-canvas-native--masks))
      (setq nl-canvas-native--masks
            (cons found (delq found nl-canvas-native--masks))))
    (cadr found)))

(defun nl-canvas-native--solid (canvas state polygons evenodd style alpha bounds
                                     mask)
  "Paint POLYGONS in the colour STYLE.  Return nil when Lisp has to do it."
  (let* ((width (nl-canvas--canvas-width canvas))
         (height (nl-canvas--canvas-height canvas))
         (left (max 0 (aref bounds 0)))
         (top (max 0 (aref bounds 1)))
         (right (min width (aref bounds 2)))
         (bottom (min height (aref bounds 3)))
         (sa (/ (+ (* (logand style 255) alpha) 127) 255)))
    (nl-canvas-native--sweep
     (lambda ()
       (prog1 (nl-canvas-native--upload canvas state)
         (setf (nl-canvas-native--state-where state) 'native)))
     width left top right bottom polygons evenodd (ash style -8) sa mask)))

(defun nl-canvas-native--sweep (surface width left top right bottom
                                        polygons evenodd color sa
                                        &optional mask kind extra)
  "Paint POLYGONS in COLOR, #xRRGGBB, with the alpha SA inside a rectangle.
SURFACE is called when there is something to paint and returns the address of
the pixel 0, 0 of a picture WIDTH pixels wide.  MASK is its clip mask or nil.
KIND is the kernel, `paint' by default; for another one SA is the global alpha
and EXTRA, called with the parameter block, writes what it needs.
Return nil when the numbers are too large for the machine code."
  (let ((ylo 1e30) (yhi -1e30))
    (dolist (p polygons)
      (let ((i 1) (n (length p)))
        (while (< i n)
          (let ((y (aref p i)))
            (when (< y ylo) (setq ylo y))
            (when (> y yhi) (setq yhi y)))
          (setq i (+ i 2)))))
    (when (< ylo yhi)
      (setq top (max top (floor (max ylo -1e9)))
            bottom (min bottom (ceiling (min yhi 1e9)))))
    (if (not (and (> sa 0) (< ylo yhi) (< top bottom) (< left right)))
        t
      (let ((buckets (make-vector (- bottom top) nil))
            (edges 0) (ok t))
        (dolist (p polygons)
          (nl-canvas--add-edges buckets p top bottom))
        (dotimes (r (length buckets))
          (dolist (e (aref buckets r))
            (setq edges (1+ edges))
            (unless (and (< (abs (aref e 2)) nl-canvas-native--x-limit)
                         (< (abs (aref e 3)) nl-canvas-native--dx-limit))
              (setq ok nil))))
        (cond
         ((not ok) nil)
         ((= edges 0) t)
         (t
          (let* ((addr (funcall surface))
                 (columns (nl-canvas-native--column-memory right))
                 (rows (length buckets))
                 (counts (nl-canvas-native--scratch (+ (* 8 rows) (* 56 edges))))
                 (first (+ counts (* 8 rows)))
                 (active (+ first (* 40 edges)))
                 (params (nl-canvas-native--params))
                 (at first))
            (dotimes (r rows)
              (let ((n 0))
                (dolist (e (aref buckets r))
                  (nl-canvas-native--set at (aref e 0) (aref e 1) (aref e 2)
                                         (aref e 3) (aref e 4))
                  (setq at (+ at 40) n (1+ n)))
                (ptr-write-u64 counts (* 8 r) n)))
            ;; In the order of `nl-canvas-native--slots'.
            (nl-canvas-native--set
             params addr width left top right bottom (if evenodd 1 0)
             color sa counts first active (+ active (* 8 edges))
             (car columns) (+ (car columns) (* 8 (cdr columns)))
             0 0 0 0 0 0 0 0 0
             (logior #xff000000 color) (* left 256) (* right 256)
             (if mask (nl-canvas-native--mask mask) 0))
            (when extra (funcall extra params))
            (nl-canvas-native--call (or kind 'paint) params)
            t)))))))

;;;; Coverage for other back ends

(defvar nl-canvas-native--surface nil "(ADDRESS . BYTES) for coverage.")

(defun nl-canvas-native--surface (bytes)
  "Return the address of at least BYTES of memory for coverage."
  (unless (and nl-canvas-native--surface
               (>= (cdr nl-canvas-native--surface) bytes))
    (when nl-canvas-native--surface
      (nl-canvas-native--unmap (car nl-canvas-native--surface)
                               (cdr nl-canvas-native--surface))
      (setq nl-canvas-native--surface nil))
    (let ((size (* 65536 (/ (+ bytes 65535) 65536))))
      (setq nl-canvas-native--surface
            (cons (nl-canvas-native--map size) size))))
  (car nl-canvas-native--surface))

(defun nl-canvas-native-coverage (polygons evenodd x y w h &optional top)
  "Return the coverage of POLYGONS in the rectangle X Y W H, one byte a pixel.
The polygons are vectors [X0 Y0 X1 Y1 ...].  TOP, Y by default, is the first
row of the clip: the edges are followed from there, as nl-canvas does it.
Return nil when machine code is not available or the numbers are too large."
  (when (and (nl-canvas-native-available-p)
             (>= x 0) (>= y 0) (> w 0) (> h 0) (<= (+ x w) 32767))
    (let ((first y))
      (when (and top (< top y))
        (dolist (p polygons)
          (let ((i 1) (n (length p)))
            (while (< i n)
              (when (< (aref p i) first)
                (setq first (max 0 top (floor (max (aref p i) -1e9)))))
              (setq i (+ i 2))))))
      (let* ((skip (* w (- y first)))   ; pixels above the rectangle
             (size (+ skip (* w h)))
             (words (* 4 (/ (+ (* w h) 3) 4))))
        (when (<= size 16777216)
          (let* ((pix (nl-canvas-native--surface (+ (* 4 (+ skip words)) words)))
                 (out (+ pix (* 4 (+ skip words))))
                 (params (nl-canvas-native--params)))
            (nl-canvas-native--fill-rect pix (+ skip words)
                                         0 0 (+ skip words) 1 0)
            ;; The alpha of an opaque shape on nothing is its coverage.
            (when (nl-canvas-native--sweep
                   (lambda () (- pix (* 4 (+ (* first w) x))))
                   w x first (+ x w) (+ y h) polygons evenodd 0 255)
              (nl-canvas-native--set params out (+ pix (* 4 skip)) (/ words 4))
              (nl-canvas-native--call 'alpha params)
              (ptr-read-bytes out (* w h)))))))))

(defun nl-canvas-native--whole (v)
  "V as an integer when it is one, else nil."
  (cond ((integerp v) v)
        ((and (< (abs v) 1e9) (= v (ftruncate v))) (truncate v))))

(defun nl-canvas-native--copy (canvas state image sx sy sw sh dx dy dw dh)
  "Draw IMAGE unscaled on whole pixels; return nil for anything else."
    (let* ((st (nl-canvas--st canvas))
           (m (nl-canvas--state-matrix st))
           (backend (nl-canvas--canvas-backend image))
           (source (and backend (not (eq image canvas))
                        (eq (nl-canvas--backend-sync backend)
                            #'nl-canvas-native--sync)
                        (nl-canvas--backend-data backend))))
      (when (and source
                 (not (nl-canvas--state-mask st))
                 (= (aref m 0) 1) (= (aref m 1) 0)
                 (= (aref m 2) 0) (= (aref m 3) 1)
                 (= sw dw) (= sh dh))
        (let ((x (nl-canvas-native--whole (+ dx (aref m 4))))
              (y (nl-canvas-native--whole (+ dy (aref m 5))))
              (u (nl-canvas-native--whole sx))
              (v (nl-canvas-native--whole sy))
              (w (nl-canvas-native--whole sw))
              (h (nl-canvas-native--whole sh)))
          (when (and x y u v w h)
            (let* ((width (nl-canvas--canvas-width canvas))
                   (stride (nl-canvas--canvas-width image))
                   (bounds (nl-canvas--clip-bounds canvas))
                   ;; Source columns and rows that exist, moved to the target.
                   (left (max 0 (aref bounds 0) x (- x u)))
                   (top (max 0 (aref bounds 1) y (- y v)))
                   (right (min width (aref bounds 2) (+ x w)
                               (+ x (- stride u))))
                   (bottom (min (nl-canvas--canvas-height canvas) (aref bounds 3)
                                (+ y h)
                                (+ y (- (nl-canvas--canvas-height image) v))))
                   (alpha (nl-canvas--state-alpha st)))
              (when (and (< left right) (< top bottom) (> alpha 0))
                (let ((from (nl-canvas-native--upload image source))
                      (to (nl-canvas-native--upload canvas state))
                      (params (nl-canvas-native--params)))
                  (nl-canvas-native--set
                   params
                   (+ to (* 4 (+ (* top width) left)))
                   (+ from (* 4 (+ (* (+ (- top y) v) stride) (- left x) u)))
                   (* 4 width) (* 4 stride) (- right left) (- bottom top) alpha)
                  (when (eq (nl-canvas-native--state-where source) 'lisp)
                    (setf (nl-canvas-native--state-where source) 'both))
                  (setf (nl-canvas-native--state-where state) 'native)
                  (nl-canvas-native--call 'copy params)))
              t))))))

(defun nl-canvas-native--picture (canvas image sx sy sw sh dx dy dw dh)
  (nl-canvas-native--with-state canvas state
    (let ((drawn (or (nl-canvas-native--copy canvas state image
                                             sx sy sw sh dx dy dw dh)
                     (nl-canvas-native--scaled canvas state image
                                               sx sy sw sh dx dy dw dh))))
      (setf (nl-canvas-native--state-refused state) (not drawn))
      drawn)))

(defun nl-canvas-native--source-of (layer)
  "Return the address of a mapping holding the picture of LAYER."
  (let ((backend (nl-canvas--canvas-backend layer)))
    (if (and backend
             (eq (nl-canvas--backend-sync backend) #'nl-canvas-native--sync))
        (let* ((state (nl-canvas--backend-data backend))
               (addr (nl-canvas-native--upload layer state)))
          (when (eq (nl-canvas-native--state-where state) 'lisp)
            (setf (nl-canvas-native--state-where state) 'both))
          addr)
      (let* ((pixels (nl-canvas--peek layer))
             (n (length pixels))
             (addr (nl-canvas-native--scratch (* 4 n)))
             (i 0) (o 0))
        (while (< i n)
          (ptr-write-u32 addr o (nl-canvas-native--argb (aref pixels i)))
          (setq i (1+ i) o (+ o 4)))
        addr))))

(defun nl-canvas-native--composite (canvas layer lx ly mode)
  "Combine LAYER with CANVAS as `nl-canvas--composite-cpu' does.
Return nil for the modes and arguments which Lisp has to handle."
  (when (and (assq mode nl-canvas--porter-duff)
             (not (eq canvas layer))
             (integerp lx) (integerp ly)
             (nl-canvas-native--ready-p (list 'porter mode)))
    (nl-canvas-native--with-state canvas state
      (let* ((st (nl-canvas--st canvas))
             (width (nl-canvas--canvas-width canvas))
             (height (nl-canvas--canvas-height canvas))
             (mask (nl-canvas--state-mask st))
             (bounds (nl-canvas--clip-bounds canvas))
             (lw (nl-canvas--canvas-width layer))
             (lh (nl-canvas--canvas-height layer))
             (left (max 0 (aref bounds 0)))
             (top (max 0 (aref bounds 1)))
             (right (min width (aref bounds 2)))
             (bottom (min height (aref bounds 3))))
        (unless (memq mode nl-canvas--clearing-modes)
          (setq left (max left lx) right (min right (+ lx lw))
                top (max top ly) bottom (min bottom (+ ly lh))))
        (when (and (< left right) (< top bottom))
          (let* ((from (nl-canvas-native--source-of layer))
                 (to (nl-canvas-native--upload canvas state))
                 (copy (and mask (nl-canvas-native--mask mask)))
                 ;; A layer far away gives numbers too large for the kernel.
                 (apart (or (>= lx right) (<= (+ lx lw) left)
                            (>= ly bottom) (<= (+ ly lh) top)))
                 (sx (if apart 0 (- left lx)))
                 (sy (if apart (ash 1 40) (- top ly)))
                 (params (nl-canvas-native--params)))
            (setf (nl-canvas-native--state-where state) 'native)
            (nl-canvas-native--set
             params (+ to (* 4 (+ (* top width) left))) (* 4 width)
             (- right left) (- bottom top)
             (+ from (if apart 0 (* 4 lw sy)))
             (if copy (+ copy (* top width) left) 0) width
             (+ sx (- right left)) sy (1- lh) (1- lw) (* 4 lw))
            (nl-canvas-native--call (list 'porter mode) params))))
      t)))

(defun nl-canvas-native--blur-ready-p ()
  (cl-every #'nl-canvas-native--ready-p
            '(planes convolve box unplanes spread tint fill)))

(defun nl-canvas-native--pass (kernel &rest values)
  (let ((params (nl-canvas-native--params)))
    (apply #'nl-canvas-native--set params values)
    (nl-canvas-native--call kernel params)))

(defun nl-canvas-native--blur-plane (plane other weights w h sigma)
  "Blur the W by H plane at PLANE as `nl-canvas--blur-plane' does.
OTHER is the address of a second plane, WEIGHTS that of room for a kernel."
  (when (> sigma 0.03)
    (if (< sigma 2.0)
        (let* ((r (ceiling (* 3.0 sigma)))
               (values nil)
               (total 0.0))
          (dotimes (i (1+ (* 2 r)))
            (let ((v (exp (/ (- (expt (- i r) 2)) (* 2.0 sigma sigma)))))
              (push v values)
              (setq total (+ total v))))
          (apply #'nl-canvas-native--set weights
                 (mapcar (lambda (v) (round (* 65536 (/ v total)))) values))
          (let ((n (1+ (* 2 r))))
            (nl-canvas-native--pass 'convolve plane other w h 4 (* 4 w)
                                    weights n (/ n 2))
            (nl-canvas-native--pass 'convolve other plane h w (* 4 w) 4
                                    weights n (/ n 2))))
      (let* ((d (floor (+ (* sigma 1.8799712059732503) 0.5)))
             (r (/ d 2))
             (sizes (if (= (% d 2) 1)
                        (list (cons r r) (cons r r) (cons r r))
                      (list (cons r (1- r)) (cons (1- r) r) (cons r r))))
             (from plane)
             (to other))
        (dolist (rows '(t nil))
          (dolist (size sizes)
            (let ((n (+ (car size) (cdr size) 1)))
              (nl-canvas-native--pass
               'box from to (if rows w h) (if rows h w)
               (if rows 4 (* 4 w)) (if rows (* 4 w) 4)
               (car size) (cdr size) n (ash n -1)))
            (let ((next from))
              (setq from to
                    to next))))))))

(defun nl-canvas-native--blur (layer sigma)
  "Blur LAYER as `nl-canvas--blur-layer-cpu' does, or return nil for Lisp."
  (when (and (< sigma 1e6) (nl-canvas-native--blur-ready-p))
    (nl-canvas-native--with-state layer state
      (let* ((w (nl-canvas--canvas-width layer))
             (h (nl-canvas--canvas-height layer))
             (n (* w h))
             (pixels (nl-canvas-native--upload layer state))
             ;; Four planes, one more for the passes, and the weights.
             (base (nl-canvas-native--scratch (+ (* 20 n) 256)))
             (planes (mapcar (lambda (k) (+ base (* 4 n k))) '(0 1 2 3)))
             (other (+ base (* 16 n)))
             (weights (+ base (* 20 n))))
        (setf (nl-canvas-native--state-where state) 'native)
        (apply #'nl-canvas-native--pass 'planes pixels (append planes (list n)))
        (dolist (plane planes)
          (nl-canvas-native--blur-plane plane other weights w h sigma))
        (apply #'nl-canvas-native--pass 'unplanes pixels
               (append planes (list n)))
        t))))

(defun nl-canvas-native--shadow (layer color dx dy sigma)
  "Make the shadow of LAYER as `nl-canvas--shadow-layer-cpu' does.
Return nil when Lisp has to do it."
  (when (and (< sigma 1e6) (< (abs dx) 1e12) (< (abs dy) 1e12)
             (nl-canvas-native--blur-ready-p))
    (nl-canvas-native--with-state layer state
      (let* ((w (nl-canvas--canvas-width layer))
             (h (nl-canvas--canvas-height layer))
             (margin (nl-canvas--blur-margin sigma))
             (ix (floor dx))
             (iy (floor dy))
             (tx (round (* 256 (- dx ix))))
             (ty (round (* 256 (- dy iy))))
             (sw (+ w (* 2 margin) 1))
             (sh (+ h (* 2 margin) 1))
             (out (progn (nl-canvas--check-size sw sh)
                         (nl-canvas-native--create sw sh 0)))
             (to (nl-canvas--backend-data (nl-canvas--canvas-backend out)))
             (source (nl-canvas-native--source-of layer))
             (n (* sw sh))
             (plane (nl-canvas-native--scratch (+ (* 8 n) 256)))
             (other (+ plane (* 4 n)))
             (weights (+ plane (* 8 n))))
        (nl-canvas-native--pass 'fill plane (* 4 n) n 1 0)
        (nl-canvas-native--pass
         'spread source (+ plane (* 4 (+ (* margin sw) margin))) w h (* 4 sw)
         (logand color 255)
         (* (- 256 tx) (- 256 ty)) (* tx (- 256 ty))
         (* (- 256 tx) ty) (* tx ty))
        (nl-canvas-native--blur-plane plane other weights sw sh sigma)
        (setf (nl-canvas-native--state-where to) 'native)
        (nl-canvas-native--pass 'tint plane (nl-canvas-native--addr to) n
                                (logand (ash color -8) #xffffff))
        (list out (- ix margin) (- iy margin))))))

(defun nl-canvas-native--image-data (_canvas _sx _sy _width _height) nil)

(defun nl-canvas-native--bytes (canvas)
  "(BYTES . OPAQUE) when the mapping holds the picture, else nil."
  (nl-canvas-native--with-state canvas state
    (unless (eq (nl-canvas-native--state-where state) 'lisp)
      (let ((addr (nl-canvas-native--addr state))
            (n (* (nl-canvas--canvas-width canvas)
                  (nl-canvas--canvas-height canvas))))
        (cons (ptr-read-bytes addr (* 4 n))
              (= 255 (nl-canvas-native--call 'opaque addr n)))))))

(defun nl-canvas-native--over (canvas background)
  "CANVAS over BACKGROUND, #xRRGGBB, as opaque B G R A bytes, else nil."
  (nl-canvas-native--with-state canvas state
    (unless (eq (nl-canvas-native--state-where state) 'lisp)
      (let* ((n (* (nl-canvas--canvas-width canvas)
                   (nl-canvas--canvas-height canvas)))
             (to (nl-canvas-native--scratch (* 4 n)))
             (params (nl-canvas-native--params)))
        (nl-canvas-native--set params to (nl-canvas-native--addr state)
                               n background)
        (nl-canvas-native--call 'show params)
        (ptr-read-bytes to (* 4 n))))))

(defun nl-canvas-native--layer (_canvas width height)
  (nl-canvas-native--create width height 0))

(defun nl-canvas-native-release (canvas)
  "Free the mapping of CANVAS, which must not be used afterwards.
Calling it again, or on an ordinary canvas, does nothing."
  (let* ((backend (nl-canvas--canvas-backend canvas))
         (state (and backend
                     (eq (nl-canvas--backend-sync backend) #'nl-canvas-native--sync)
                     (nl-canvas--backend-data backend)))
         (addr (and state (nl-canvas-native--state-addr state))))
    (when addr
      (setf (nl-canvas-native--state-addr state) nil)
      (setq nl-canvas-native--registry
            (cl-delete addr nl-canvas-native--registry :key #'cadr))
      (nl-canvas-native--free addr (nl-canvas-native--state-bytes state)))))

;;;; Public functions

(defun nl-canvas-native-p (canvas)
  "Non-nil when CANVAS is drawn by machine code and not released."
  (let ((backend (nl-canvas--canvas-backend canvas)))
    (and backend
         (eq (nl-canvas--backend-sync backend) #'nl-canvas-native--sync)
         (nl-canvas-native--state-addr (nl-canvas--backend-data backend))
         t)))

(defvar nl-canvas-native--available 'unknown)

(defun nl-canvas-native-available-p ()
  "Non-nil when machine code can be used on this system.
It needs nl-ndarray 0.2.3 or later; older assemblers lack instructions."
  (when (eq nl-canvas-native--available 'unknown)
    (setq nl-canvas-native--available
          (and (fboundp 'nl-ndarray-packed-available-p)
               (nl-ndarray-packed-available-p)
               (condition-case nil
                   (progn (mapc #'nl-canvas-native--kernel
                                '(paint copy fill opaque show alpha))
                          t)
                 (error nil)))))
  nl-canvas-native--available)

(defun nl-canvas-native--attach (canvas where limit &optional leave)
  "Give CANVAS a mapping; WHERE says whether its picture is `lisp' or `both'."
  (let* ((width (nl-canvas--canvas-width canvas))
         (height (nl-canvas--canvas-height canvas))
         (bytes (* 4096 (/ (+ (* 4 width height) 4095) 4096))))
    (let* ((addr (or (nl-canvas-native--take bytes (* 4 width height))
                     (progn
                       (when (> (setq nl-canvas-native--since-reclaim
                                      (+ nl-canvas-native--since-reclaim bytes))
                                nl-canvas-native-reclaim-bytes)
                         (nl-canvas-native-reclaim))
                       (nl-canvas-native--map bytes))))
           (state (nl-canvas-native--state-make
                   :addr addr :bytes bytes :where where :limit limit
                   :leave leave :width width :height height))
           (table (make-hash-table :test 'eq :weakness 'key)))
      (puthash state t table)
      (push (cons table (cons (nl-canvas-native--state-addr state) bytes))
            nl-canvas-native--registry)
      (setf (nl-canvas--canvas-backend canvas)
            (nl-canvas--backend-make
             :sync #'nl-canvas-native--sync
             :discard #'nl-canvas-native--discard
             :fill #'nl-canvas-native--fill
             :paint #'nl-canvas-native--paint
             :picture #'nl-canvas-native--picture
             :composite #'nl-canvas-native--composite
             :blur #'nl-canvas-native--blur
             :shadow #'nl-canvas-native--shadow
             :layer #'nl-canvas-native--layer
             :release #'nl-canvas-native-release
             :image-data #'nl-canvas-native--image-data
             :bytes #'nl-canvas-native--bytes
             :over #'nl-canvas-native--over
             :data state))
      canvas)))

(defun nl-canvas-native--create (width height color)
  (let ((canvas (nl-canvas-native--attach (nl-canvas-create width height)
                                          'both nil)))
    (unless (= color 0)
      (fillarray (nl-canvas--canvas-pixels canvas) color)
      (nl-canvas-native--fill-rect
       (nl-canvas-native--addr
        (nl-canvas--backend-data (nl-canvas--canvas-backend canvas)))
       width 0 0 width height (nl-canvas-native--argb color)))
    canvas))

(defun nl-canvas-native-attach (canvas &optional blank max-reads leave)
  "Let machine code draw CANVAS, an ordinary one, keeping its picture.
BLANK non-nil says that the picture is transparent, which saves moving it.
After MAX-READS times of Lisp taking the picture back, CANVAS is an ordinary
one again.  The function LEAVE is then called with CANVAS and `style', when
mostly gradients, patterns and pictures were the reason, else `read'; it must
not draw.  Return non-nil when machine code draws CANVAS now."
  (cond ((nl-canvas-native-p canvas) t)
        ((or (nl-canvas--canvas-backend canvas)
             (not (nl-canvas-native-available-p)))
         nil)
        (t (nl-canvas-native--attach canvas (if blank 'both 'lisp) max-reads leave)
           t)))

(defun nl-canvas-native-detach (canvas &optional discard)
  "Make CANVAS an ordinary canvas again and free its mapping.
The picture is kept, unless DISCARD is non-nil: then it is unspecified."
  (when (nl-canvas-native-p canvas)
    (unless discard (nl-canvas-native--sync canvas nil))
    (nl-canvas-native-release canvas)
    (setf (nl-canvas--canvas-backend canvas) nil)))

(defun nl-canvas-native-create (width height &optional color)
  "Return a WIDTH by HEIGHT canvas, transparent or filled with COLOR.
Where machine code is not available it is an ordinary canvas."
  (if (nl-canvas-native-available-p)
      (progn
        (nl-canvas--check-size width height)
        (nl-canvas-native--create
         width height (if color (nl-canvas-parse-color color) 0)))
    (nl-canvas-create width height color)))

(provide 'nl-canvas-native)
;;; nl-canvas-native.el ends here
