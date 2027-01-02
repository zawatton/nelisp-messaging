;;; nl-canvas-native-sample.el --- Patterns, cubic pictures, conic gradients  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Kernels for what `nl-canvas-native' left to Lisp: patterns, pictures
;; enlarged with the cubic filter, a canvas drawn onto itself and conic
;; gradients.  They use the paint kernel of `nl-canvas-native' and give the
;; pixels of nl-canvas-style.  Loaded by `nl-canvas-native'.

;;; Code:

(require 'nl-canvas-native)

(declare-function nl-ndarray-packed--poke "nl-ndarray-packed")
(declare-function ptr-read-u64 "ext:nelisp")
(declare-function ptr-write-u32 "ext:nelisp")
(declare-function ptr-write-u64 "ext:nelisp")

;;;; Splicing into the paint kernel

(defun nl-canvas-native--temp (i)
  "The memory operand of temporary I of a kernel in the parameter block."
  (list 'm 'rbp nil 1 (+ 2048 (* 8 i))))

(defun nl-canvas-native--splice (kind row-start colour)
  "The paint program whose columns get their colour from COLOUR.
ROW-START runs at the start of a row.  COLOUR leaves #xAARRGGBB in rax or
jumps to :no-paint.  KIND must be a name the paint program does not know."
  (let ((cov (list 'mov (nl-canvas-native--p 'cov) 'rax))
        (found 0)
        out)
    (dolist (ins (nl-canvas-native--paint-program kind))
      (when (eq ins :column)
        (setq found (1+ found))
        (dolist (x row-start) (push x out)))
      (push ins out)
      (when (equal ins cov)
        (setq found (1+ found))
        (dolist (x colour) (push x out))))
    (unless (= found 2) (error "nl-canvas-native: paint program changed"))
    (nreverse out)))

;;;; Patterns

;; `src' holds the picture, `stride' its width, `sbottom' its height, `sleft'
;; and `stop' are 1 when it repeats across and down.

(defun nl-canvas-native--wrap (size repeat tag outside)
  "Bring the coordinate in rax into [0, SIZE), or jump to OUTSIDE.
SIZE and REPEAT are parameters.  Clobbers rcx and rdx."
  (let ((ok (intern (format ":%s-in" tag))))
    `((cmp rax ,(nl-canvas-native--p size)) (jb ,ok)
      (mov rdx ,(nl-canvas-native--p repeat)) (test rdx rdx) (jz ,outside)
      (mov rcx ,(nl-canvas-native--p size))
      (cqo) (idiv rcx) (mov rax rdx)
      (test rax rax) (jns ,ok) (add rax rcx)
      ,ok)))

(defun nl-canvas-native--neighbour (size repeat tag)
  "Put into rax the coordinate after the one in r8, or -1 when outside.
r9 is the wrapped r8, or -1.  SIZE and REPEAT are parameters."
  (let ((plain (intern (format ":%s-plain" tag)))
        (none (intern (format ":%s-none" tag)))
        (done (intern (format ":%s-done" tag))))
    `((mov rdx ,(nl-canvas-native--p repeat)) (test rdx rdx) (jz ,plain)
      (mov rax r9) (add rax 1) (cmp rax ,(nl-canvas-native--p size)) (jl ,done)
      (xor32 rax rax) (jmp ,done)
      ,plain
      (mov rax r8) (add rax 1) (cmp rax ,(nl-canvas-native--p size)) (jb ,done)
      ,none
      (movabs rax -1)
      ,done)))

(defun nl-canvas-native--first (size repeat tag)
  "Wrap the coordinate in rax; -1 when outside.  r8 keeps it, r9 the result."
  (let ((out (intern (format ":%s-out" tag)))
        (done (intern (format ":%s-end" tag))))
    `((mov r8 rax)
      ,@(nl-canvas-native--wrap size repeat tag out)
      (jmp ,done)
      ,out
      (movabs rax -1)
      ,done
      (mov r9 rax))))

(defun nl-canvas-native--line-address (slot tag)
  "Store into SLOT the address of the source row in rax, or 0 for row -1."
  (let ((none (intern (format ":%s-norow" tag)))
        (done (intern (format ":%s-row" tag))))
    `((test rax rax) (js ,none)
      (imul rax ,(nl-canvas-native--p 'stride)) (shl rax 2)
      (add rax ,(nl-canvas-native--p 'src)) (jmp ,done)
      ,none (xor32 rax rax)
      ,done (mov ,(nl-canvas-native--p slot) rax))))

(defun nl-canvas-native--pattern-program (smooth)
  "The paint kernel of a pattern, bilinear when SMOOTH."
  (cl-flet ((p (name) (nl-canvas-native--p name))
            (op (o x name) (nl-canvas-native--apply o x name)))
    (nl-canvas-native--splice
     'pattern (nl-canvas-native--row-start 'radial)
     (if (not smooth)
         `(,@(nl-canvas-native--position)
           (vmaxpd (x 0) (x 3) (x 3))
           ,@(nl-canvas-native--floor)
           ,@(nl-canvas-native--wrap 'stride 'sleft 'nx :no-paint)
           (mov ,(p 'ua) rax)
           (vmaxpd (x 0) (x 4) (x 4))
           ,@(nl-canvas-native--floor)
           ,@(nl-canvas-native--wrap 'sbottom 'stop 'ny :no-paint)
           (imul rax ,(p 'stride)) (add rax ,(p 'ua))
           (mov rdx ,(p 'src))
           (mov32 rax (m rdx rax 4)))
       `(,@(nl-canvas-native--position)
         ,@(op 'vsubpd 3 'half) ,@(op 'vmulpd 3 'scale)
         ,@(op 'vsubpd 4 'half) ,@(op 'vmulpd 4 'scale)
         (vmaxpd (x 0) (x 3) (x 3))
         ,@(nl-canvas-native--floor)
         (mov rdx rax) (and rdx 255) (mov ,(p 'wx1) rdx)
         (mov r8 rdx) (neg r8) (add r8 256) (mov ,(p 'wx0) r8)
         (sar rax 8)
         ,@(nl-canvas-native--first 'stride 'sleft 'x0)
         (mov ,(p 'ua) rax)
         ,@(nl-canvas-native--neighbour 'stride 'sleft 'x1)
         (mov ,(p 'ub) rax)
         (vmaxpd (x 0) (x 4) (x 4))
         ,@(nl-canvas-native--floor)
         (mov rdx rax) (and rdx 255) (mov ,(p 'wy1) rdx)
         (mov r8 rdx) (neg r8) (add r8 256) (mov ,(p 'wy0) r8)
         (sar rax 8)
         ,@(nl-canvas-native--first 'sbottom 'stop 'y0)
         ,@(nl-canvas-native--line-address 'rowa 'a)
         ,@(nl-canvas-native--neighbour 'sbottom 'stop 'y1)
         ,@(nl-canvas-native--line-address 'rowb 'b)
         (xor32 r8 r8) (xor32 r9 r9) (xor32 r10 r10) (xor32 r11 r11)
         ,@(cl-loop
            for (tag row column wx wy) in '((p0 rowa ua wx0 wy0)
                                            (p1 rowa ub wx1 wy0)
                                            (p2 rowb ua wx0 wy1)
                                            (p3 rowb ub wx1 wy1))
            for skip = (intern (format ":%s-skip" tag))
            append `((mov rdi ,(p row)) (test rdi rdi) (jz ,skip)
                     (mov rdx ,(p column)) (test rdx rdx) (js ,skip)
                     (mov32 rcx (m rdi rdx 4))
                     ,@(nl-canvas-native--sum tag wx wy)
                     ,skip))
         (test r11 r11) (jz :no-paint)
         ,@(nl-canvas-native--mean 32768 16))))))

(defun nl-canvas-native--pattern (canvas state polygons evenodd pattern)
  "Paint POLYGONS with PATTERN.  Return nil when Lisp has to do it."
  (let* ((st (nl-canvas--st canvas))
         (pm (nl-canvas--pattern-matrix pattern))
         (pixels (nl-canvas--pattern-pixels pattern))
         (sw (nl-canvas--pattern-width pattern))
         (sh (nl-canvas--pattern-height pattern))
         (smooth (and (nl-canvas--state-smoothing st) t)))
    (when (and (vectorp pm) (= (length pm) 6) (vectorp pixels)
               (integerp sw) (integerp sh) (< 0 sw 32768) (< 0 sh 32768)
               (= (length pixels) (* sw sh)))
      (let ((inv (nl-canvas--invert
                  (nl-canvas--multiply (nl-canvas--state-matrix st)
                                       (aref pm 0) (aref pm 1) (aref pm 2)
                                       (aref pm 3) (aref pm 4) (aref pm 5)))))
        (cond
         ;; Lisp draws nothing then.
         ((not inv) t)
         ((not (and (nl-canvas-native--matrix-p inv)
                    (nl-canvas-native--ready-p (list 'pattern smooth))))
          nil)
         (t
          (let ((from (nl-canvas-native--source pixels)))
            (when from
              (nl-canvas-native--shaded
               canvas state polygons evenodd (list 'pattern smooth)
               (lambda (params)
                 (nl-canvas-native--constants params inv)
                 (nl-canvas-native--integers
                  params 'src from 'stride sw 'sbottom sh
                  'sleft (if (nl-canvas--pattern-repeat-x pattern) 1 0)
                  'stop (if (nl-canvas--pattern-repeat-y pattern) 1 0))))))))))))

;;;; The cubic filter

;; Temporaries 0 to 3 are the columns, 4 to 7 their weights, 8 to 11 the row
;; addresses and 12 to 15 their weights.  `table' holds the weights.

(defvar nl-canvas-native--cubic-memory nil
  "Address of a copy of the weights of `nl-canvas--cubic-table'.")

(defun nl-canvas-native--cubic-memory ()
  (or nl-canvas-native--cubic-memory
      (let ((table (nl-canvas--cubic-table))
            (addr (nl-canvas-native--map 8192)))
        (dotimes (i 1024)
          (ptr-write-u64 addr (* 8 i) (aref table i)))
        (setq nl-canvas-native--cubic-memory addr))))

(defun nl-canvas-native--cubic-program ()
  "The paint kernel of a picture with the cubic filter."
  (cl-flet ((p (name) (nl-canvas-native--p name))
            (tm (i) (nl-canvas-native--temp i))
            (op (o x name) (nl-canvas-native--apply o x name)))
    (cl-flet ((axis (x low high base weights tag)
                `((vmaxpd (x 0) (x ,x) (x ,x))
                  ,@(nl-canvas-native--floor)
                  (mov r9 rax) (and r9 255) (shl r9 2)
                  (mov rdx ,(p 'table))
                  ,@(cl-loop
                     for k below 4 append
                     `((mov rdi (m rdx r9 8 ,(* 8 k))) (mov ,(tm (+ weights k)) rdi)))
                  (sar rax 8) (sub rax 1) (mov r8 rax)
                  ,@(cl-loop
                     for k below 4 append
                     `((mov rax r8) (add rax ,k)
                       ,@(nl-canvas-native--clamp
                          low high (intern (format "%s%d" tag k)))
                       ,@(and (eq tag 'row)
                              `((imul rax ,(p 'stride)) (shl rax 2)
                                (add rax ,(p 'src))))
                       (mov ,(tm (+ base k)) rax))))))
      (nl-canvas-native--splice
       'cubic (nl-canvas-native--row-start 'radial)
       `(,@(nl-canvas-native--position)
         ,@(op 'vsubpd 3 'half) ,@(op 'vmulpd 3 'scale)
         ,@(op 'vsubpd 4 'half) ,@(op 'vmulpd 4 'scale)
         ,@(axis 3 'sleft 'sright 0 4 'column)
         ,@(axis 4 'stop 'sbottom 8 12 'row)
         (xor32 r8 r8) (xor32 r9 r9) (xor32 r10 r10) (xor32 r11 r11)
         ,@(cl-loop
            for j below 4 append
            (cl-loop
             for k below 4
             for skip = (intern (format ":q%d-%d" j k))
             append `((mov rdi ,(tm (+ 8 j))) (mov rdx ,(tm k))
                      (mov32 rcx (m rdi rdx 4))
                      (mov rax rcx) (shr rax 24) (jz ,skip)
                      (imul rax ,(tm (+ 4 k))) (imul rax ,(tm (+ 12 j)))
                      (add r11 rax)
                      (mov rdx rcx) (shr rdx 16) (and rdx 255) (imul rdx rax)
                      (add r8 rdx)
                      (mov rdx rcx) (shr rdx 8) (and rdx 255) (imul rdx rax)
                      (add r9 rdx)
                      (and rcx 255) (imul rcx rax) (add r10 rcx)
                      ,skip)))
         (cmp r11 0) (jle :no-paint)
         ;; Each channel is its sum over the alpha, kept from 0 to 255.  A
         ;; negative sum gives 0 either way.
         (xor32 rcx rcx)
         ,@(cl-loop
            for (sum shift) in '((r8 16) (r9 8) (r10 0))
            for zero = (intern (format ":z%d" shift))
            for ok = (intern (format ":o%d" shift))
            append `((mov rax ,sum) (cmp rax 0) (jle ,zero)
                     (cqo) (idiv r11)
                     (cmp rax 255) (jle ,ok) (movabs rax 255)
                     ,ok
                     ,@(and (> shift 0) `((shl rax ,shift))) (or rcx rax)
                     ,zero))
         (mov rax r11) (add rax 524288) (shr rax 20)
         (cmp rax 255) (jle :alpha-ok) (movabs rax 255)
         :alpha-ok
         (shl rax 24) (or rax rcx))))))

(defun nl-canvas-native--sampling (st full smooth)
  "The kernel of a picture drawn by the matrix FULL, as Lisp chooses it."
  (cond
   ((not smooth) 'nearest)
   ((and (eq (nl-canvas--state-smoothing-quality st) 'high)
         (>= (+ (expt (aref full 0) 2) (expt (aref full 1) 2)) 1.0001)
         (>= (+ (expt (aref full 2) 2) (expt (aref full 3) 2)) 1.0001))
    'cubic)
   (t 'smooth)))

(defun nl-canvas-native--sampling-params (params kind)
  (when (eq kind 'cubic)
    (nl-canvas-native--integers params 'table (nl-canvas-native--cubic-memory))))

;;;; Drawing a canvas onto itself

(defvar nl-canvas-native--old nil
  "(ADDRESS . BYTES) for the pixels a canvas had before drawing onto itself.")

;; Parameters: destination, source, count of pixels (above 0).
(defun nl-canvas-native--move-program ()
  "Copy pixels."
  '((mov r8 (m rdi)) (mov rsi (m rdi nil 1 8)) (mov rcx (m rdi nil 1 16))
    :two
    (cmp rcx 2) (jl :one)
    (mov rax (m rsi)) (mov (m r8) rax)
    (add rsi 8) (add r8 8) (sub rcx 2) (jmp :two)
    :one
    (test rcx rcx) (jz :done)
    (mov32 rax (m rsi)) (mov32 (m r8) rax)
    :done
    (xor32 rax rax) (ret)))

(defun nl-canvas-native--self (canvas state top bottom all)
  "Copy the rows TOP to BOTTOM of CANVAS, or ALL, and return the copy's address.
The copy has the shape of the canvas; only these rows are current.  Return
nil without the copying kernel."
  (when (nl-canvas-native--ready-p 'move)
    (let* ((width (nl-canvas--canvas-width canvas))
           (height (nl-canvas--canvas-height canvas))
           (first (if all 0 (max 0 (min top (1- height)))))
           (end (if all height (max (1+ first) (min height (1+ bottom)))))
           (bytes (* 4 width height))
           (addr (nl-canvas-native--upload canvas state))
           (params (nl-canvas-native--params)))
      (when (eq (nl-canvas-native--state-where state) 'lisp)
        (setf (nl-canvas-native--state-where state) 'both))
      (unless (and nl-canvas-native--old (>= (cdr nl-canvas-native--old) bytes))
        (when nl-canvas-native--old
          (nl-canvas-native--unmap (car nl-canvas-native--old)
                                   (cdr nl-canvas-native--old))
          (setq nl-canvas-native--old nil))
        (let ((size (* 4096 (/ (+ bytes 4095) 4096))))
          (setq nl-canvas-native--old
                (cons (nl-canvas-native--map size) size))))
      (nl-canvas-native--set params
                             (+ (car nl-canvas-native--old) (* 4 first width))
                             (+ addr (* 4 first width))
                             (* width (- end first)))
      (nl-canvas-native--call 'move params)
      (car nl-canvas-native--old))))

;;;; Conic gradients

;; Lisp's table index is truncate(q * 1023 + 0.5), q the fraction of the turn
;; atan2(uy, ux) - start.  The `angle' kernel computes the same with its own
;; arctangent (error below 1e-14).  Where q * 1023 + 0.5 is within 1e-6 of a
;; whole number, or q within 1e-9 of 0 or 1, another arctangent could give
;; another index: the kernel stops there and Lisp computes that pixel.  The
;; indices go into a plane which the paint kernel reads.

(defvar nl-canvas-native--angle-block nil "Parameters of the `angle' kernel.")
(defvar nl-canvas-native--plane nil "(ADDRESS . BYTES) for the indices.")
(defvar nl-canvas-native-angle-fallbacks 0
  "How many table indices of conic gradients Lisp computed.")

(defconst nl-canvas-native--angle-constants
  '(absm sixty-four per-64 third fifth pio2 pi two-pi s-max low high qlow qhigh))

(defun nl-canvas-native--c (name)
  "The memory operand of the constant NAME of the `angle' kernel."
  (list 'm 'rbp nil 1
        (+ 2048 (* 8 (cl-position name nl-canvas-native--angle-constants)))))

(defconst nl-canvas-native--atan-offset 3072
  "Where the arctangents of 0/64 to 64/64 are in the block.")

(defun nl-canvas-native--angle-memory ()
  (or nl-canvas-native--angle-block
      (let ((block (nl-canvas-native--map 4096))
            (i 0))
        (dolist (v (list 0.0 64.0 0.015625 (/ 1.0 3.0) 0.2 1.5707963267948966
                         3.141592653589793 6.283185307179586 1023.0
                         1e-6 (- 1.0 1e-6) 1e-9 (- 1.0 1e-9)))
          (nl-ndarray-packed--poke block (+ 256 i) v)
          (setq i (1+ i)))
        ;; A mask without the sign; the runtime has no integer this large.
        (ptr-write-u32 block 2048 #xffffffff)
        (ptr-write-u32 block 2052 #x7fffffff)
        (dotimes (k 65)
          (nl-ndarray-packed--poke
           block (+ (/ nl-canvas-native--atan-offset 8) k)
           (float (nl-canvas--atan2 (/ k 64.0) 1.0))))
        (setq nl-canvas-native--angle-block block))))

(defun nl-canvas-native--floor-double (to from)
  "Put the floor of register FROM into register TO.  Clobbers xmm6 and xmm7."
  `(,(nl-canvas-native--load 7 'magic)
    (vaddpd (x ,to) (x ,from) (x 7)) (vsubpd (x ,to) (x ,to) (x 7))
    (vcmppd (x 6) (x ,from) (x ,to) 1)
    ,(nl-canvas-native--load 7 'one)
    (vandpd (x 6) (x 6) (x 7)) (vsubpd (x ,to) (x ,to) (x 6))))

(defun nl-canvas-native--jump-if (a b predicate label)
  "Jump to LABEL when register A stands in PREDICATE to register B."
  `((vcmppd (x 7) (x ,a) (x ,b) ,predicate)
    (vmovsd ,(nl-canvas-native--p 'tmp) (x 7))
    (mov rax ,(nl-canvas-native--p 'tmp))
    (test rax rax) (jnz ,label)))

;; Slots: `pix' the plane from row `top', `width', `left', `right', `bottom',
;; `row' and `k' where to start, `gx' `gy' the centre, `gdx' the start angle.
;; Returns 0 when all is done and 1 with `row' and `k' at a pixel for Lisp.
(defun nl-canvas-native--angle-program ()
  "Write the table indices of a conic gradient."
  (cl-flet ((p (name) (nl-canvas-native--p name))
            (c (name) (nl-canvas-native--c name))
            (op (o x name) (nl-canvas-native--apply o x name)))
    (cl-flet ((lc (x name) (list 'vmovsd (list 'x x) (nl-canvas-native--c name)))
              (sign (x label)
                `((vmovsd ,(p 'tmp) (x ,x)) (mov rax ,(p 'tmp))
                  (test rax rax) (jns ,label))))
      `((push rbp) (push rbx)
        (mov rbp rdi)
        :row
        (mov rax ,(p 'row)) (cmp rax ,(p 'bottom)) (jge :done)
        ,@(nl-canvas-native--row-start 'radial)
        (mov rbx ,(p 'k))
        :column
        (cmp rbx ,(p 'right)) (jge :next-row)
        ,@(nl-canvas-native--position)
        ,@(op 'vsubpd 3 'gx) ,@(op 'vsubpd 4 'gy)
        ;; xmm0 and xmm1 are the sizes of ux and uy, xmm2 the larger.
        ,(lc 5 'absm)
        (vandpd (x 0) (x 3) (x 5)) (vandpd (x 1) (x 4) (x 5))
        (vmaxpd (x 2) (x 0) (x 1))
        ,(nl-canvas-native--load 5 'zero)
        ,@(nl-canvas-native--jump-if 2 5 0 :lisp)
        (vminpd (x 5) (x 0) (x 1))
        (vdivpd (x 5) (x 5) (x 2))       ; t
        ,(lc 2 'sixty-four) (vmulpd (x 2) (x 5) (x 2))
        ,(nl-canvas-native--load 7 'magic)
        (vaddpd (x 2) (x 2) (x 7))
        (vmovsd ,(p 'tmp) (x 2))
        (vsubpd (x 2) (x 2) (x 7))
        ,(lc 7 'per-64) (vmulpd (x 2) (x 2) (x 7)) ; t0
        (vmulpd (x 6) (x 5) (x 2))
        ,(nl-canvas-native--load 7 'one) (vaddpd (x 6) (x 6) (x 7))
        (vsubpd (x 5) (x 5) (x 2))
        (vdivpd (x 5) (x 5) (x 6))       ; r
        (vmulpd (x 6) (x 5) (x 5))       ; r2
        ,(lc 2 'fifth) (vmulpd (x 2) (x 2) (x 6))
        ,(lc 7 'third) (vsubpd (x 2) (x 7) (x 2))
        (vmulpd (x 2) (x 2) (x 6))
        ,(nl-canvas-native--load 7 'one) (vsubpd (x 2) (x 7) (x 2))
        (vmulpd (x 5) (x 5) (x 2))
        (mov rax ,(p 'tmp)) (movabs rdx #x4338000000000000) (sub rax rdx)
        (and rax 127)
        (vmovsd (x 2) (m rbp rax 8 ,nl-canvas-native--atan-offset))
        (vaddpd (x 5) (x 5) (x 2))       ; the angle in the first octant
        ,@(nl-canvas-native--jump-if 1 0 2 :flat)
        ,(lc 2 'pio2) (vsubpd (x 5) (x 2) (x 5))
        :flat
        ,@(sign 3 :right)
        ,(lc 2 'pi) (vsubpd (x 5) (x 2) (x 5))
        :right
        ,@(sign 4 :upper)
        ,(nl-canvas-native--load 2 'zero) (vsubpd (x 5) (x 2) (x 5))
        :upper
        ,@(op 'vsubpd 5 'gdx)
        ,(lc 2 'two-pi) (vdivpd (x 0) (x 5) (x 2)) ; turn
        ,@(nl-canvas-native--floor-double 1 0)
        (vsubpd (x 0) (x 0) (x 1))       ; q
        ,(lc 2 'qlow) ,@(nl-canvas-native--jump-if 0 2 1 :lisp)
        ,(lc 2 'qhigh) ,@(nl-canvas-native--jump-if 2 0 1 :lisp)
        ,(lc 2 's-max) (vmulpd (x 0) (x 0) (x 2))
        ,@(op 'vaddpd 0 'half)           ; s
        ,@(nl-canvas-native--floor-double 1 0)
        (vsubpd (x 0) (x 0) (x 1))
        ,(lc 2 'low) ,@(nl-canvas-native--jump-if 0 2 1 :lisp)
        ,(lc 2 'high) ,@(nl-canvas-native--jump-if 2 0 1 :lisp)
        ,@(op 'vaddpd 1 'magic)
        (vmovsd ,(p 'tmp) (x 1))
        (mov rax ,(p 'tmp)) (movabs rdx #x4338000000000000) (sub rax rdx)
        (mov rdx ,(p 'row)) (sub rdx ,(p 'top)) (imul rdx ,(p 'width))
        (add rdx rbx)
        (mov rdi ,(p 'pix)) (mov32 (m rdi rdx 4) rax)
        (add rbx 1) (jmp :column)
        :next-row
        (mov rax ,(p 'row)) (add rax 1) (mov ,(p 'row) rax)
        (mov rax ,(p 'left)) (mov ,(p 'k) rax)
        (jmp :row)
        :lisp
        (mov ,(p 'k) rbx)
        (movabs rax 1) (jmp :out)
        :done
        (xor32 rax rax)
        :out
        (pop rbx) (pop rbp) (ret)))))

(defun nl-canvas-native--angle-index (inv coords x row)
  "The table index of the pixel X, ROW as `nl-canvas--conic-row' finds it."
  (let* ((start (nth 0 coords))
         (x0 (nth 1 coords))
         (y0 (nth 2 coords))
         (py (+ row 0.5))
         (px (+ x 0.5))
         (ux (- (+ (* (aref inv 0) px) (* (aref inv 2) py) (aref inv 4)) x0))
         (uy (- (+ (* (aref inv 1) px) (* (aref inv 3) py) (aref inv 5)) y0))
         (turn (/ (- (nl-canvas--atan2 uy ux) start) 6.283185307179586))
         (q (- turn (floor turn))))
    (max 0 (min 1023 (truncate (+ (* q 1023.0) 0.5))))))

(defun nl-canvas-native--angles (inv coords width left top right bottom)
  "Fill the plane with the indices of a rectangle and return its address.
The plane starts at the row TOP and its rows are WIDTH indices."
  (let ((bytes (* 4 width (- bottom top)))
        (block (nl-canvas-native--angle-memory)))
    (unless (and nl-canvas-native--plane
                 (>= (cdr nl-canvas-native--plane) bytes))
      (when nl-canvas-native--plane
        (nl-canvas-native--unmap (car nl-canvas-native--plane)
                                 (cdr nl-canvas-native--plane))
        (setq nl-canvas-native--plane nil))
      (let ((size (* 4096 (/ (+ bytes 4095) 4096))))
        (setq nl-canvas-native--plane (cons (nl-canvas-native--map size) size))))
    (let ((plane (car nl-canvas-native--plane)))
      (nl-canvas-native--constants block inv)
      (nl-canvas-native--integers
       block 'pix plane 'width width 'left left 'top top 'right right
       'bottom bottom 'row top 'k left)
      (nl-canvas-native--doubles
       block 'gdx (nth 0 coords) 'gx (nth 1 coords) 'gy (nth 2 coords))
      (while (= (nl-canvas-native--call 'angle block) 1)
        (let ((row (ptr-read-u64 block (* 8 (nl-canvas-native--slot 'row))))
              (x (ptr-read-u64 block (* 8 (nl-canvas-native--slot 'k)))))
          (setq nl-canvas-native-angle-fallbacks
                (1+ nl-canvas-native-angle-fallbacks))
          (ptr-write-u32 plane (* 4 (+ (* (- row top) width) x))
                         (nl-canvas-native--angle-index inv coords x row))
          (nl-canvas-native--integers block 'k (1+ x))))
      plane)))

;; `src' holds the plane, `flat' the pixels above it.
(defun nl-canvas-native--conic-program ()
  "The paint kernel of a conic gradient."
  (cl-flet ((p (name) (nl-canvas-native--p name)))
    (nl-canvas-native--splice
     'conic nil
     `((mov rax rsi) (sub rax ,(p 'pix)) (shr rax 2) (sub rax ,(p 'flat))
       (mov rdx ,(p 'src)) (mov32 rax (m rdx rax 4)) (and rax 1023)
       (mov rdx ,(p 'table)) (mov32 rax (m rdx rax 4))))))

(defun nl-canvas-native--conic (canvas state polygons evenodd inv lut coords)
  "Paint POLYGONS with a conic gradient.  Return nil when Lisp has to do it."
  (when (and (<= (abs (nth 0 coords)) 1e4)
             (nl-canvas-native--ready-p 'angle)
             (nl-canvas-native--ready-p 'conic))
    (let ((table (nl-canvas-native--table lut))
          (width (nl-canvas--canvas-width canvas)))
      (nl-canvas-native--shaded
       canvas state polygons evenodd 'conic
       (lambda (params)
         (cl-flet ((slot (name)
                     (ptr-read-u64 params
                                   (* 8 (nl-canvas-native--slot name)))))
           (let* ((top (slot 'top))
                  (plane (nl-canvas-native--angles
                          inv coords width (slot 'left) top (slot 'right)
                          (slot 'bottom))))
             (nl-canvas-native--integers
              params 'table table 'src plane 'flat (* top width)))))))))

(provide 'nl-canvas-native-sample)
;;; nl-canvas-native-sample.el ends here
