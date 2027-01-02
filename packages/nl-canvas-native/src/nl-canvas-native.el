;;; nl-canvas-native.el --- Solid nl-canvas drawing in machine code -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `nl-canvas-native-create' makes a canvas whose pixels are 32-bit words
;; #xAARRGGBB (not premultiplied) in a private memory mapping.  Solid-colour
;; paths, rectangles, unscaled copies of another native canvas and the frame
;; string for a window are then done by small x86-64 routines with the same
;; integer arithmetic as nl-canvas.  Everything else (gradients, patterns,
;; clip masks, effects) is drawn by nl-canvas in Lisp: the pixels are brought
;; back to the Lisp vector first, and sent to the mapping again by the next
;; native operation.  Where machine code cannot be used the function returns an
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
    delta area row nact edgep k weight first last nc to opaque low high mask))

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

(defun nl-canvas-native--paint-program ()
  "Sweep all rows of the edges and paint them, as `nl-canvas--raster' does."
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
      (cmp rax 255) (jnz :partial)
      (mov rdx ,(p 'sa)) (cmp rdx 255) (jnz :partial)
      (mov rdx ,(p 'opaque)) (mov32 (m rsi) rdx) (jmp :no-paint)
      :partial
      (imul rax ,(p 'sa)) (add rax ,nl-canvas-native--rounding)
      ,@(nl-canvas-native--div255)
      (test rax rax) (jz :no-paint)
      (mov r10 rax) (mov r9 ,(p 'color))
      ,@(nl-canvas-native--blend 'paint)
      :no-paint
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

(defvar nl-canvas-native--code nil "Alist of kernel name and address.")

(defun nl-canvas-native--kernel (name)
  (or (cdr (assq name nl-canvas-native--code))
      (let ((p (nl-ndarray-packed--load
                (nl-ndarray-packed--assemble
                 (funcall (intern (format "nl-canvas-native--%s-program" name)))))))
        (push (cons name p) nl-canvas-native--code)
        p)))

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
    (let ((st (nl-canvas--st canvas)))
      (setf (nl-canvas-native--state-refused state) (not (integerp style)))
      (when (integerp style)
        (nl-canvas-native--solid canvas state polygons evenodd style
                                 (nl-canvas--state-alpha st)
                                 (nl-canvas--clip-bounds canvas)
                                 (nl-canvas--state-mask st))))))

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
                                        &optional mask)
  "Paint POLYGONS in COLOR, #xRRGGBB, with the alpha SA inside a rectangle.
SURFACE is called when there is something to paint and returns the address of
the pixel 0, 0 of a picture WIDTH pixels wide.  MASK is its clip mask or nil.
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
            (nl-canvas-native--call 'paint params)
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

(defun nl-canvas-native--picture (canvas image sx sy sw sh dx dy dw dh)
  "Draw IMAGE unscaled on whole pixels; return nil for anything else."
  (nl-canvas-native--with-state canvas state
    (let* ((st (nl-canvas--st canvas))
           (m (nl-canvas--state-matrix st))
           (backend (nl-canvas--canvas-backend image))
           (source (and backend (not (eq image canvas))
                        (eq (nl-canvas--backend-sync backend)
                            #'nl-canvas-native--sync)
                        (nl-canvas--backend-data backend))))
      (setf (nl-canvas-native--state-refused state) t)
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
            (setf (nl-canvas-native--state-refused state) nil)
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
              t)))))))

(defun nl-canvas-native--composite (_canvas _layer _lx _ly _mode) nil)
(defun nl-canvas-native--blur (_layer _sigma) nil)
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
      (nl-canvas-native--unmap addr (nl-canvas-native--state-bytes state)))))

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
    (when (> (setq nl-canvas-native--since-reclaim
                   (+ nl-canvas-native--since-reclaim bytes))
             nl-canvas-native-reclaim-bytes)
      (nl-canvas-native-reclaim))
    (let ((state (nl-canvas-native--state-make
                  :addr (nl-canvas-native--map bytes) :bytes bytes
                  :where where :limit limit :leave leave
                  :width width :height height))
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
