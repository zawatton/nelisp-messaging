;;; nl-canvas-native-path.el --- Curves, round joins and dashes  -*- lexical-binding: t; -*-

;;; Commentary:

;; The fill and the stroke of paths whose curves are still unevaluated.  Kernels
;; evaluate the curves in memory, make the pieces of round joins and caps and
;; cut dashes, with the double operations of nl-canvas in the same order, so no
;; cons is made.  The sines and cosines are those of the runtime: Lisp writes
;; the ones which are needed.

;;; Code:

(require 'nl-canvas-native)

(declare-function nl-ndarray-packed--kernel "nl-ndarray-packed")
(declare-function nl-ndarray-packed--peek "nl-ndarray-packed")
(declare-function nl-ndarray-packed--poke "nl-ndarray-packed")
(declare-function ptr-call-typed "ext:nelisp")
(declare-function ptr-read-u64 "ext:nelisp")
(declare-function ptr-write-u64 "ext:nelisp")
(declare-function ptr-write-u32 "ext:nelisp")
(declare-function ptr-call "ext:nelisp")

;;;; Parameters

(eval-and-compile
(defconst nl-canvas-native-path--slots
  '(one two three magic absm eps negone
    ;; path-curve
    x0 y0 x1 y1 x2 y2 x3 y3 n dst step
    ;; path-join, path-arcs, path-dedupe, path-cut
    i0 i1 i2 i3 i4 i5 m0 m1 m2 m3 m4 m5 hw src idx count raw first last out
    records nrec limit npieces npoints status closed kept length pattern npat
    left index cap dir dircap dx dy len done px py qx qy tmp on)))

(defmacro nl-canvas-native-path--at (name)
  "The byte offset of the parameter NAME."
  (let ((i (cl-position name nl-canvas-native-path--slots)))
    (unless i (error "nl-canvas-native-path: no parameter %S" name))
    (* 8 i)))

(defvar nl-canvas-native-path--params nil "Address of the parameters.")
(defvar nl-canvas-native-path--three 3.0
  "The factor of the inner terms of a cubic; a test breaks it.")

(defun nl-canvas-native-path--block ()
  (or nl-canvas-native-path--params
      (let ((p (nl-canvas-native--map 4096)))
        (nl-ndarray-packed--poke p (/ (nl-canvas-native-path--at one) 8) 1.0)
        (nl-ndarray-packed--poke p (/ (nl-canvas-native-path--at two) 8) 2.0)
        (nl-ndarray-packed--poke p (/ (nl-canvas-native-path--at magic) 8)
                                 6755399441055744.0)
        (nl-ndarray-packed--poke p (/ (nl-canvas-native-path--at eps) 8) 1e-7)
        (nl-ndarray-packed--poke p (/ (nl-canvas-native-path--at negone) 8) -1.0)
        ;; All bits but the sign; too large for one integer of Lisp.
        (ptr-write-u32 p (nl-canvas-native-path--at absm) #xffffffff)
        (ptr-write-u32 p (+ (nl-canvas-native-path--at absm) 4) #x7fffffff)
        (setq nl-canvas-native-path--params p))))

(defmacro nl-canvas-native-path--put (params name value)
  `(ptr-write-u64 ,params (nl-canvas-native-path--at ,name) ,value))

(defmacro nl-canvas-native-path--get (params name)
  `(ptr-read-u64 ,params (nl-canvas-native-path--at ,name)))

(defmacro nl-canvas-native-path--putf (params name value)
  `(nl-ndarray-packed--poke ,params (/ (nl-canvas-native-path--at ,name) 8)
                            (float ,value)))

(defun nl-canvas-native-path--putm (params first m)
  "Write the six numbers of the matrix M at the slot number FIRST."
  (dotimes (i 6)
    (nl-ndarray-packed--poke params (+ first i) (float (aref m i)))))

;;;; Kernels

(defun nl-canvas-native-path--q (name)
  (let ((i (cl-position name nl-canvas-native-path--slots)))
    (unless i (error "nl-canvas-native-path: no parameter %S" name))
    (list 'm 'rbp nil 1 (* 8 i))))

(defun nl-canvas-native-path--ld (x name)
  (list 'vmovsd (list 'x x) (nl-canvas-native-path--q name)))

(defun nl-canvas-native-path--st (name x)
  (list 'vmovsd (nl-canvas-native-path--q name) (list 'x x)))

(defun nl-canvas-native-path--op (op d a b)
  (list op (list 'x d) (list 'x a) (list 'x b)))

(defun nl-canvas-native-path--par (op d a name)
  "OP on register A and the parameter NAME into D; clobbers xmm7."
  (list (nl-canvas-native-path--ld 7 name)
        (nl-canvas-native-path--op op d a 7)))

(defun nl-canvas-native-path--less (a b)
  "Set the flags: not zero when register A < register B.  Clobbers rax, xmm7."
  `((vcmppd (x 7) (x ,a) (x ,b) 1)
    ,(nl-canvas-native-path--st 'tmp 7)
    (mov rax ,(nl-canvas-native-path--q 'tmp))
    (test rax rax)))

(defun nl-canvas-native-path--int (x)
  "Make register X the double of the integer rax.  Clobbers rdx, xmm7."
  `((movabs rdx #x4338000000000000) (add rax rdx)
    (mov ,(nl-canvas-native-path--q 'tmp) rax)
    ,(nl-canvas-native-path--ld x 'tmp)
    ,@(nl-canvas-native-path--par 'vsubpd x x 'magic)))

(defun nl-canvas-native-path--affine (m0 m1 m2 m3 m4 m5)
  "Transform the point xmm0, xmm1 into xmm2, xmm3.  Clobbers xmm4, xmm7."
  (let ((par #'nl-canvas-native-path--par)
        (op #'nl-canvas-native-path--op))
    `(,@(funcall par 'vmulpd 2 0 m0) ,@(funcall par 'vmulpd 4 1 m2)
      ,(funcall op 'vaddpd 2 2 4) ,@(funcall par 'vaddpd 2 2 m4)
      ,@(funcall par 'vmulpd 3 0 m1) ,@(funcall par 'vmulpd 4 1 m3)
      ,(funcall op 'vaddpd 3 3 4) ,@(funcall par 'vaddpd 3 3 m5))))

(defun nl-canvas-native--path-curve-program ()
  "The points 1 to n of a cubic, written at dst, dst + step and so on."
  (cl-flet ((q (name) (nl-canvas-native-path--q name))
            (ld (x name) (nl-canvas-native-path--ld x name))
            (par (o d a name) (nl-canvas-native-path--par o d a name))
            (op (o d a b) (nl-canvas-native-path--op o d a b)))
    (cl-flet ((row (p0 p1 p2 p3 offset)
                `(,@(par 'vmulpd 6 2 p0)
                  ,@(par 'vmulpd 5 3 p1) ,(op 'vaddpd 6 6 5)
                  ,@(par 'vmulpd 5 4 p2) ,(op 'vaddpd 6 6 5)
                  ,@(par 'vmulpd 5 1 p3) ,(op 'vaddpd 6 6 5)
                  (vmovsd (m rsi nil 1 ,offset) (x 6)))))
      `((push rbp) (mov rbp rdi)
        (mov r8 ,(q 'n)) (mov rsi ,(q 'dst)) (mov r9 ,(q 'step))
        (mov rax r8) ,@(nl-canvas-native-path--int 0) ,(nl-canvas-native-path--st 'len 0)
        (xor32 rcx rcx)
        :p (cmp rcx r8) (jge :end)
        (add rcx 1)
        (mov rax rcx) ,@(nl-canvas-native-path--int 0)
        ,@(par 'vdivpd 0 0 'len)                   ; xmm0 = s
        ,(ld 1 'one) ,(op 'vsubpd 1 1 0)           ; xmm1 = r
        ,(op 'vmulpd 2 1 1) ,(op 'vmulpd 2 2 1)    ; xmm2 = a
        ,@(par 'vmulpd 5 1 'three)                 ; 3 r
        ,(op 'vmulpd 3 5 1) ,(op 'vmulpd 3 3 0)    ; xmm3 = b
        ,(op 'vmulpd 4 5 0) ,(op 'vmulpd 4 4 0)    ; xmm4 = c
        ,(op 'vmulpd 1 0 0) ,(op 'vmulpd 1 1 0)    ; xmm1 = d
        ,@(row 'x0 'x1 'x2 'x3 0)
        ,@(row 'y0 'y1 'y2 'y3 8)
        (add rsi r9) (jmp :p)
        :end (pop rbp) (xor32 rax rax) (ret)))))

(defun nl-canvas-native--path-join-program ()
  "For the joins of a polyline: the point, o1 less it, the cross and the dot.
Six doubles a join; then the user points of the indices first and last."
  (cl-flet ((q (name) (nl-canvas-native-path--q name))
            (ld (x name) (nl-canvas-native-path--ld x name))
            (st (name x) (nl-canvas-native-path--st name x))
            (par (o d a name) (nl-canvas-native-path--par o d a name))
            (op (o d a b) (nl-canvas-native-path--op o d a b)))
    (cl-flet ((point (tag)
                ;; The user point of the index rax into xmm2, xmm3.
                `((cmp rax ,(q 'count)) (jae :bad)
                  (shl rax 4) (add rax ,(q 'src))
                  (vmovsd (x 0) (m rax)) (vmovsd (x 1) (m rax nil 1 8))
                  (mov rax ,(q 'raw)) (test rax rax) (jz ,tag)
                  ,@(nl-canvas-native-path--affine 'i0 'i1 'i2 'i3 'i4 'i5)
                  (vorpd (x 0) (x 2) (x 2)) (vorpd (x 1) (x 3) (x 3))
                  ,tag
                  (vorpd (x 2) (x 0) (x 0)) (vorpd (x 3) (x 1) (x 1))))
              (unit (a b)
                `(,(op 'vmulpd 4 a a) ,(op 'vmulpd 5 b b) ,(op 'vaddpd 4 4 5)
                  (vsqrtpd (x 4) (x 4))
                  ,(op 'vdivpd a a 4) ,(op 'vdivpd b b 4))))
      `((push rbp) (mov rbp rdi)
        (xor32 rax rax) (mov ,(q 'status) rax)
        (mov r8 ,(q 'idx)) (mov r9 ,(q 'out)) (xor32 r10 r10)
        :j (cmp r10 ,(q 'nrec)) (jge :caps)
        (mov rax (m r8 nil 1 8)) ,@(point :a)
        ,(st 'px 2) ,(st 'py 3)
        (mov rax (m r8)) ,@(point :b)
        ,(ld 5 'px) ,(ld 6 'py)
        ,(op 'vsubpd 5 5 2) ,(op 'vsubpd 6 6 3)      ; ax, ay
        ,(st 'dx 5) ,(st 'dy 6)
        (mov rax (m r8 nil 1 16)) ,@(point :c)
        ,@(par 'vsubpd 2 2 'px) ,@(par 'vsubpd 3 3 'py) ; bx, by
        ,(ld 5 'dx) ,(ld 6 'dy)
        (vorpd (x 0) (x 5) (x 5)) (vorpd (x 1) (x 6) (x 6))
        ,@(unit 0 1)                                 ; ax, ay in 0, 1
        ,@(unit 2 3)                                 ; bx, by in 2, 3
        ,(op 'vmulpd 4 0 3) ,(op 'vmulpd 5 1 2) ,(op 'vsubpd 4 4 5) ; cross
        (vmovsd (m r9 nil 1 32) (x 4))
        ,(op 'vmulpd 5 0 2) ,(op 'vmulpd 6 1 3) ,(op 'vaddpd 5 5 6) ; dot
        (vmovsd (m r9 nil 1 40) (x 5))
        ;; side = 1 - (cross > 0 ? 2 : 0)
        ,(op 'vxorpd 5 5 5) (vcmppd (x 6) (x 5) (x 4) 1)
        ,@(par 'vandpd 6 6 'two) ,(ld 5 'one) ,(op 'vsubpd 5 5 6)
        ,@(par 'vmulpd 5 5 'hw)                      ; side hw
        ,@(par 'vmulpd 1 1 'negone)
        ,(op 'vmulpd 2 5 1) ,(op 'vmulpd 3 5 0)
        ,(ld 6 'px) (vmovsd (m r9) (x 6))
        ,(op 'vaddpd 2 6 2) ,(op 'vsubpd 2 2 6) (vmovsd (m r9 nil 1 16) (x 2))
        ,(ld 6 'py) (vmovsd (m r9 nil 1 8) (x 6))
        ,(op 'vaddpd 3 6 3) ,(op 'vsubpd 3 3 6) (vmovsd (m r9 nil 1 24) (x 3))
        (add r8 24) (add r9 48) (add r10 1) (jmp :j)
        :caps
        (mov rax ,(q 'first)) ,@(point :d)
        (vmovsd (m r9) (x 2)) (vmovsd (m r9 nil 1 8) (x 3))
        (mov rax ,(q 'last)) ,@(point :e)
        (vmovsd (m r9 nil 1 16) (x 2)) (vmovsd (m r9 nil 1 24) (x 3))
        (jmp :end)
        :bad (movabs rax 1) (mov ,(q 'status) rax)
        :end (pop rbp) (xor32 rax rax) (ret)))))

(defun nl-canvas-native--path-arcs-program ()
  "The pieces of arcs, as `nl-canvas--arc-points' and `nl-canvas--piece' do.
A record is four words: the address of the centre, 1 when the centre is a
point of the piece, n, and the address of n + 1 pairs of cosine and sine."
  (cl-flet ((q (name) (nl-canvas-native-path--q name))
            (ld (x name) (nl-canvas-native-path--ld x name))
            (st (name x) (nl-canvas-native-path--st name x))
            (par (o d a name) (nl-canvas-native-path--par o d a name))
            (op (o d a b) (nl-canvas-native-path--op o d a b)))
    (let ((transform
           `(,@(nl-canvas-native-path--affine 'm0 'm1 'm2 'm3 'm4 'm5)
             (vmovsd (m rdi) (x 2)) (vmovsd (m rdi nil 1 8) (x 3))
             (add rdi 16))))
      `((push rbp) (push rbx) (push r12) (push r13)
        (mov rbp rdi)
        (xor32 rax rax) (mov ,(q 'status) rax)
        (mov r12 ,(q 'records)) (mov r13 ,(q 'nrec))
        :rec (test r13 r13) (jz :end)
        (mov rbx (m r12 nil 1 16))                   ; n
        (cmp rbx 200) (ja :bad)
        (mov r8 (m r12 nil 1 8))                     ; flag
        (cmp r8 1) (ja :bad)
        (mov r9 rbx) (add r9 r8) (add r9 1)          ; points
        (mov rax r9) (shl rax 4) (add rax 8) (add rax ,(q 'out))
        (cmp rax ,(q 'limit)) (ja :bad)
        (mov r10 ,(q 'out)) (mov (m r10) r9)
        (mov rdi r10) (add rdi 8)
        (mov rsi (m r12))
        (vmovsd (x 0) (m rsi)) (vmovsd (x 1) (m rsi nil 1 8))
        ,(st 'px 0) ,(st 'py 1)
        (test r8 r8) (jz :arc)
        ,@transform
        :arc
        (mov rsi rbx) (shl rsi 4) (add rsi (m r12 nil 1 24))
        :pt
        (vmovsd (x 0) (m rsi)) (vmovsd (x 1) (m rsi nil 1 8))
        ,@(par 'vmulpd 0 0 'hw) ,@(par 'vmulpd 1 1 'hw)
        ,(ld 5 'px) ,(op 'vaddpd 0 5 0) ,(ld 5 'py) ,(op 'vaddpd 1 5 1)
        ,@transform
        (sub rsi 16) (sub rbx 1) (jns :pt)
        ;; The area, and the other way round when it is negative.
        (mov r10 ,(q 'out)) (add r10 8)
        ,(op 'vxorpd 6 6 6) (xor32 rcx rcx)
        :ar (cmp rcx r9) (jge :ardone)
        (mov rax rcx) (add rax 1) (cmp rax r9) (jl :noz) (xor32 rax rax)
        :noz (shl rax 4) (add rax r10)
        (mov rdx rcx) (shl rdx 4) (add rdx r10)
        (vmovsd (x 0) (m rdx)) (vmovsd (x 1) (m rax nil 1 8))
        ,(op 'vmulpd 0 0 1)
        (vmovsd (x 2) (m rax)) (vmovsd (x 3) (m rdx nil 1 8))
        ,(op 'vmulpd 2 2 3) ,(op 'vsubpd 0 0 2) ,(op 'vaddpd 6 6 0)
        (add rcx 1) (jmp :ar)
        :ardone
        ,(op 'vxorpd 5 5 5)
        ,@(nl-canvas-native-path--less 6 5) (jz :forward)
        (mov rdx r10)
        (mov rax r9) (sub rax 1) (shl rax 4) (add rax r10)
        :rv (cmp rdx rax) (jae :forward)
        (mov rcx (m rdx)) (mov rsi (m rax)) (mov (m rdx) rsi) (mov (m rax) rcx)
        (mov rcx (m rdx nil 1 8)) (mov rsi (m rax nil 1 8))
        (mov (m rdx nil 1 8) rsi) (mov (m rax nil 1 8) rcx)
        (add rdx 16) (sub rax 16) (jmp :rv)
        :forward
        (mov rax r9) (shl rax 4) (add rax 8) (add rax ,(q 'out))
        (mov ,(q 'out) rax)
        (mov rax ,(q 'npieces)) (add rax 1) (mov ,(q 'npieces) rax)
        (mov rax ,(q 'npoints)) (add rax r9) (mov ,(q 'npoints) rax)
        (add r12 32) (sub r13 1) (jmp :rec)
        :bad (movabs rax 1) (mov ,(q 'status) rax)
        :end
        (pop r13) (pop r12) (pop rbx) (pop rbp)
        (xor32 rax rax) (ret)))))

(defun nl-canvas-native-path--near (tag)
  "Jump to TAG unless the point xmm2, xmm3 is within 1e-7 of the one at r8."
  (cl-flet ((par (o d a name) (nl-canvas-native-path--par o d a name))
            (op (o d a b) (nl-canvas-native-path--op o d a b)))
    `((vmovsd (x 0) (m r8)) ,(op 'vsubpd 0 2 0) ,@(par 'vandpd 0 0 'absm)
      ,(nl-canvas-native-path--ld 5 'eps)
      ,@(nl-canvas-native-path--less 0 5) (jz ,tag)
      (vmovsd (x 0) (m r8 nil 1 8)) ,(op 'vsubpd 0 3 0)
      ,@(par 'vandpd 0 0 'absm)
      ,(nl-canvas-native-path--ld 5 'eps)
      ,@(nl-canvas-native-path--less 0 5) (jz ,tag))))

(defun nl-canvas-native--path-dedupe-program ()
  "User points of the device points at src, without repetitions; their length."
  (cl-flet ((q (name) (nl-canvas-native-path--q name))
            (ld (x name) (nl-canvas-native-path--ld x name))
            (st (name x) (nl-canvas-native-path--st name x))
            (op (o d a b) (nl-canvas-native-path--op o d a b)))
    `((push rbp) (mov rbp rdi)
      (mov rsi ,(q 'src)) (mov r9 ,(q 'out)) (xor32 r10 r10) (xor32 rcx rcx)
      :d (cmp rcx ,(q 'count)) (jge :ddone)
      (vmovsd (x 0) (m rsi)) (vmovsd (x 1) (m rsi nil 1 8))
      ,@(nl-canvas-native-path--affine 'i0 'i1 'i2 'i3 'i4 'i5)
      (test r10 r10) (jz :keep)
      (mov r8 r10) (sub r8 1) (shl r8 4) (add r8 r9)
      ,@(nl-canvas-native-path--near :keep)
      (jmp :next)
      :keep
      (mov r8 r10) (shl r8 4) (add r8 r9)
      (vmovsd (m r8) (x 2)) (vmovsd (m r8 nil 1 8) (x 3))
      (add r10 1)
      :next (add rsi 16) (add rcx 1) (jmp :d)
      :ddone
      (mov rax ,(q 'closed)) (test rax rax) (jz :counted)
      (cmp r10 1) (jle :counted)
      (mov r8 r10) (sub r8 1) (shl r8 4) (add r8 r9)
      (vmovsd (x 2) (m r8)) (vmovsd (x 3) (m r8 nil 1 8))
      (mov r8 r9)
      ,@(nl-canvas-native-path--near :counted)
      (sub r10 1)
      :counted
      (mov ,(q 'kept) r10)
      ,(op 'vxorpd 6 6 6) ,(st 'length 6)
      (cmp r10 2) (jl :end)
      (mov r11 r10) (mov rax ,(q 'closed)) (test rax rax) (jnz :len)
      (sub r11 1)
      :len (xor32 rcx rcx)
      :l (cmp rcx r11) (jge :end)
      (mov r8 rcx) (shl r8 4) (add r8 r9)
      (mov rax rcx) (add rax 1) (cmp rax r10) (jl :q) (xor32 rax rax)
      :q (shl rax 4) (add rax r9)
      (vmovsd (x 0) (m rax)) (vmovsd (x 1) (m r8)) ,(op 'vsubpd 0 0 1)
      ,(op 'vmulpd 0 0 0)
      (vmovsd (x 2) (m rax nil 1 8)) (vmovsd (x 1) (m r8 nil 1 8))
      ,(op 'vsubpd 2 2 1) ,(op 'vmulpd 2 2 2) ,(op 'vaddpd 0 0 2)
      (vsqrtpd (x 0) (x 0))
      ,(ld 6 'length) ,(op 'vaddpd 6 6 0) ,(st 'length 6)
      (add rcx 1) (jmp :l)
      :end (pop rbp) (xor32 rax rax) (ret))))

(defun nl-canvas-native--path-cut-program ()
  "The dashes of a polyline, as `nl-canvas--dashes' cuts them.
The points of the pieces go to out, CAP at most; dir gets the first point and
the number of points of each piece, DIRCAP at most.  The last dir entry is the
first piece of the Lisp list."
  (cl-flet ((q (name) (nl-canvas-native-path--q name))
            (ld (x name) (nl-canvas-native-path--ld x name))
            (st (name x) (nl-canvas-native-path--st name x))
            (par (o d a name) (nl-canvas-native-path--par o d a name))
            (op (o d a b) (nl-canvas-native-path--op o d a b)))
    (cl-flet ((append-point ()
                ;; Append xmm2, xmm3; r12 is the number of points.
                `((cmp r12 ,(q 'cap)) (jae :bad)
                  (mov rax r12) (shl rax 4) (add rax ,(q 'out))
                  (vmovsd (m rax) (x 2)) (vmovsd (m rax nil 1 8) (x 3))
                  (add r12 1)))
              (emit ()
                ;; The piece from r13 to r12; r15 is the number of pieces.
                `((cmp r15 ,(q 'dircap)) (jae :bad)
                  (mov rax r15) (shl rax 4) (add rax ,(q 'dir))
                  (mov (m rax) r13)
                  (mov rdx r12) (sub rdx r13) (mov (m rax nil 1 8) rdx)
                  (add r15 1))))
      `((push rbp) (push rbx) (push r12) (push r13) (push r14) (push r15)
        (mov rbp rdi)
        (xor32 rax rax) (mov ,(q 'status) rax) (mov ,(q 'npieces) rax)
        (xor32 r12 r12) (xor32 r13 r13) (xor32 r15 r15) (xor32 rbx rbx)
        (mov r14 ,(q 'index)) (cmp r14 ,(q 'npat)) (jae :bad)
        (mov rax r14) (and rax 1) (xor32 rdx rdx)
        (test rax rax) (jnz :odd) (movabs rdx 1)
        :odd (mov ,(q 'on) rdx)                      ; starts on
        (mov r10 ,(q 'count))
        (test rdx rdx) (jz :segs)
        (mov rsi ,(q 'src))
        (vmovsd (x 2) (m rsi)) (vmovsd (x 3) (m rsi nil 1 8))
        ,@(append-point)
        :segs
        (mov r11 r10) (mov rax ,(q 'closed)) (test rax rax) (jnz :loop0)
        (sub r11 1)
        :loop0 (xor32 rcx rcx)
        :seg (cmp rcx r11) (jge :last)
        (mov r8 rcx) (shl r8 4) (add r8 ,(q 'src))
        (mov rax rcx) (add rax 1) (cmp rax r10) (jl :q) (xor32 rax rax)
        :q (shl rax 4) (add rax ,(q 'src))
        (vmovsd (x 0) (m r8)) (vmovsd (x 1) (m r8 nil 1 8))
        (vmovsd (x 2) (m rax)) (vmovsd (x 3) (m rax nil 1 8))
        ,(st 'px 0) ,(st 'py 1) ,(st 'qx 2) ,(st 'qy 3)
        ,(op 'vsubpd 2 2 0) ,(op 'vsubpd 3 3 1) ,(st 'dx 2) ,(st 'dy 3)
        ,(op 'vmulpd 2 2 2) ,(op 'vmulpd 3 3 3) ,(op 'vaddpd 2 2 3)
        (vsqrtpd (x 2) (x 2)) ,(st 'len 2)
        ,(op 'vxorpd 6 6 6) ,(st 'done 6)
        :tog
        ,(ld 1 'done) ,@(par 'vaddpd 1 1 'left) ,(ld 2 'len)
        ,@(nl-canvas-native-path--less 1 2) (jz :segend)
        ,(st 'done 1)
        ,@(par 'vdivpd 1 1 'len)                     ; done / len
        ,(ld 2 'dx) ,(op 'vmulpd 2 2 1) ,(ld 4 'px) ,(op 'vaddpd 2 4 2)
        ,(ld 3 'dy) ,(op 'vmulpd 3 3 1) ,(ld 4 'py) ,(op 'vaddpd 3 4 3)
        (mov rax r14) (and rax 1) (test rax rax) (jnz :begin)
        ,@(append-point)
        ,@(emit)
        (jmp :step)
        :begin (mov r13 r12)
        ,@(append-point)
        :step
        (add r14 1) (cmp r14 ,(q 'npat)) (jl :idx) (xor32 r14 r14)
        :idx (mov rax r14) (shl rax 3) (add rax ,(q 'pattern))
        (vmovsd (x 0) (m rax)) ,(st 'left 0)
        ;; Bounds the work when the pattern has zeros only for a while.
        (add rbx 1) (cmp rbx ,(q 'limit)) (ja :bad)
        (jmp :tog)
        :segend
        ,(ld 1 'len) ,@(par 'vsubpd 1 1 'done)
        ,(ld 2 'left) ,(op 'vsubpd 2 2 1) ,(st 'left 2)
        (mov rax r14) (and rax 1) (test rax rax) (jnz :nextseg)
        ,(ld 2 'qx) ,(ld 3 'qy)
        ,@(append-point)
        :nextseg (add rcx 1) (jmp :seg)
        :last
        (mov rax r14) (and rax 1) (test rax rax) (jnz :dedupe)
        (mov rax ,(q 'closed)) (test rax rax) (jz :own)
        (mov rax ,(q 'on)) (test rax rax) (jz :own)
        (test r15 r15) (jz :own)
        ;; The last dash runs into the first one.
        (mov rsi ,(q 'dir)) (mov r8 (m rsi)) (mov r9 (m rsi nil 1 8))
        (mov rcx r8) (add rcx 1) (add r9 r8)
        :copy (cmp rcx r9) (jge :copied)
        (mov rax rcx) (shl rax 4) (add rax ,(q 'out))
        (vmovsd (x 2) (m rax)) (vmovsd (x 3) (m rax nil 1 8))
        ,@(append-point)
        (add rcx 1) (jmp :copy)
        :copied
        (mov (m rsi) r13) (mov rdx r12) (sub rdx r13) (mov (m rsi nil 1 8) rdx)
        (jmp :dedupe)
        :own ,@(emit)
        :dedupe
        (mov ,(q 'npieces) r15)
        (xor32 r14 r14)
        :piece (cmp r14 r15) (jge :end)
        (mov rbx r14) (shl rbx 4) (add rbx ,(q 'dir))
        (mov r9 (m rbx)) (shl r9 4) (add r9 ,(q 'out))   ; start
        (mov r10 (m rbx nil 1 8))                        ; points
        (xor32 rcx rcx) (xor32 r11 r11)
        :pp (cmp rcx r10) (jge :pdone)
        (mov rsi rcx) (shl rsi 4) (add rsi r9)
        (vmovsd (x 2) (m rsi)) (vmovsd (x 3) (m rsi nil 1 8))
        (test r11 r11) (jz :pkeep)
        (mov r8 r11) (sub r8 1) (shl r8 4) (add r8 r9)
        ,@(nl-canvas-native-path--near :pkeep)
        (jmp :pnext)
        :pkeep
        (mov r8 r11) (shl r8 4) (add r8 r9)
        (vmovsd (m r8) (x 2)) (vmovsd (m r8 nil 1 8) (x 3))
        (add r11 1)
        :pnext (add rcx 1) (jmp :pp)
        :pdone (mov (m rbx nil 1 8) r11)
        (add r14 1) (jmp :piece)
        :bad (movabs rax 1) (mov ,(q 'status) rax)
        :end
        (pop r15) (pop r14) (pop r13) (pop r12) (pop rbx) (pop rbp)
        (xor32 rax rax) (ret)))))

(defvar nl-canvas-native-path--ready 'unknown)

(defun nl-canvas-native-path--ready-p ()
  "Non-nil when the kernels of this file and the line kernels are there."
  (when (eq nl-canvas-native-path--ready 'unknown)
    (setq nl-canvas-native-path--ready
          (and (nl-canvas-native-available-p)
               (cl-every #'nl-canvas-native--ready-p
                         '(edges stroke path-curve path-join path-arcs
                                 path-dedupe path-cut)))))
  nl-canvas-native-path--ready)

;;;; Points into memory

(defun nl-canvas-native-path--write (data count addr newest-first)
  "Write the COUNT points of DATA, the elements of a subpath, at ADDR.
The newest point goes first when NEWEST-FIRST, else last.  Return nil when
DATA does not have COUNT points."
  (let ((put (nl-ndarray-packed--kernel 'put4))
        (params (nl-canvas-native-path--block))
        (curve (nl-canvas-native--kernel 'path-curve))
        (k 0)                           ; points done, from the newest
        (ok t))
    (nl-canvas-native-path--putf params three nl-canvas-native-path--three)
    (while (and ok data)
      (let ((e (car data))
            (rest (cdr data)))
        (cond
         ((consp e)
          (let ((f (car rest)))
            (cond
             ((and (consp f) (< (1+ k) count))
              (if newest-first
                  (ptr-call-typed put 15 (float (car e)) (float (cdr e))
                                  (float (car f)) (float (cdr f))
                                  addr (* 2 k))
                (ptr-call-typed put 15 (float (car f)) (float (cdr f))
                                (float (car e)) (float (cdr e))
                                addr (* 2 (- count k 2))))
              (setq k (+ k 2) rest (cdr rest)))
             ((< k count)
              (let ((slot (* 2 (if newest-first k (- count k 1)))))
                (nl-ndarray-packed--poke addr slot (float (car e)))
                (nl-ndarray-packed--poke addr (1+ slot) (float (cdr e))))
              (setq k (1+ k)))
             (t (setq ok nil)))))
         (t
          (let ((n (aref e 8)))
            (if (not (and (integerp n) (> n 0) (<= n 500) (<= (+ k n) count)))
                (setq ok nil)
              (ptr-call-typed put 15 (float (aref e 6)) (float (aref e 7))
                              (float (aref e 0)) (float (aref e 1))
                              params (/ (nl-canvas-native-path--at x0) 8))
              (ptr-call-typed put 15 (float (aref e 2)) (float (aref e 3))
                              (float (aref e 4)) (float (aref e 5))
                              params (/ (nl-canvas-native-path--at x2) 8))
              (nl-canvas-native-path--put params n n)
              ;; The point 1 is the oldest.
              (if newest-first
                  (progn
                    (nl-canvas-native-path--put
                     params dst (+ addr (* 16 (+ k n -1))))
                    (nl-canvas-native-path--put params step -16))
                (nl-canvas-native-path--put
                 params dst (+ addr (* 16 (- count k n))))
                (nl-canvas-native-path--put params step 16))
              (ptr-call curve params 0 0 0 0 0)
              (setq k (+ k n))))))
        (setq data rest)))
    (and ok (= k count))))

;;;; Fill

(defun nl-canvas-native-path--polygons (subpaths)
  "Write the polygons of SUBPATHS, as `nl-canvas--path-polygons' makes them.
Return nil when a subpath is not as expected."
  (nl-canvas-native--outline-reset)
  (let ((ok t))
    (dolist (sub (reverse subpaths))
      (let* ((data (nl-canvas--sub-data sub))
             (count (or (nl-canvas--sub-count sub) (length data))))
        (when (and ok (>= count 3))
          (nl-canvas-native--outline-room (+ 1 (* 2 count)))
          (let ((addr (car nl-canvas-native--outline))
                (used nl-canvas-native--outline-used))
            (ptr-write-u64 addr (* 8 used) count)
            (if (nl-canvas-native-path--write data count
                                              (+ addr (* 8 (1+ used))) t)
                (setq nl-canvas-native--outline-used (+ used 1 (* 2 count))
                      nl-canvas-native--outline-polys
                      (1+ nl-canvas-native--outline-polys)
                      nl-canvas-native--outline-points
                      (+ nl-canvas-native--outline-points count))
              (setq ok nil))))))
    ok))

(defun nl-canvas-native-path--fill (canvas subpaths evenodd style)
  "Fill SUBPATHS of CANVAS.  Return nil when polygons have to be made."
  (and (eq (nl-canvas--backend-paint (nl-canvas--canvas-backend canvas))
           #'nl-canvas-native--paint)
       (or (integerp style)
           (and (not (nl-canvas--pattern-p style))
                (memq (nl-canvas--gradient-kind style) '(linear radial))))
       (nl-canvas-native-path--ready-p)
       (nl-canvas-native-path--polygons subpaths)
       (nl-canvas-native--paint canvas 'outlines evenodd style)))

;;;; Stroke

(defvar nl-canvas-native-path--buffers (make-vector 7 nil)
  "Grown buffers: raw points, user points, pieces, dir, pattern, geometry, arcs.")
(defvar nl-canvas-native-path--circles nil
  "(ADDRESS . TABLE): the full circles of round caps, and which are written.")

(defun nl-canvas-native-path--buffer (i bytes)
  "The address of the buffer number I with at least BYTES."
  (car (aset nl-canvas-native-path--buffers i
             (nl-canvas-native--grow
              (aref nl-canvas-native-path--buffers i) bytes))))

(defun nl-canvas-native-path--circle (n)
  "The address of the cosines and sines of a full circle in N steps."
  (unless nl-canvas-native-path--circles
    (setq nl-canvas-native-path--circles
          (cons (nl-canvas-native--map (* 8 (+ (* 200 201) 402)))
                (make-vector 201 nil))))
  (let ((addr (+ (car nl-canvas-native-path--circles) (* 8 n (1+ n)))))
    (unless (aref (cdr nl-canvas-native-path--circles) n)
      (let ((sweep (* 2 nl-canvas--pi)))
        (dotimes (i (1+ n))
          (let ((a (+ 0.0 (* sweep (/ (float i) n)))))
            (nl-ndarray-packed--poke addr (* 2 i) (cos a))
            (nl-ndarray-packed--poke addr (1+ (* 2 i)) (sin a)))))
      (aset (cdr nl-canvas-native-path--circles) n t))
    addr))

(defconst nl-canvas-native-path--records 512 "Records of one call of path-arcs.")

(defun nl-canvas-native-path--arcs (records nrec slots)
  "Append the pieces of the NREC records at RECORDS, which need SLOTS words."
  (when (> nrec 0)
    (nl-canvas-native--outline-room (+ slots 8))
    (let* ((params (nl-canvas-native-path--block))
           (base (car nl-canvas-native--outline))
           (out (+ base (* 8 nl-canvas-native--outline-used))))
      (nl-canvas-native-path--put params records records)
      (nl-canvas-native-path--put params nrec nrec)
      (nl-canvas-native-path--put params out out)
      (nl-canvas-native-path--put params limit
                                  (+ base (cdr nl-canvas-native--outline)))
      (nl-canvas-native-path--put params npieces nl-canvas-native--outline-polys)
      (nl-canvas-native-path--put params npoints
                                  nl-canvas-native--outline-points)
      (nl-canvas-native--call 'path-arcs params)
      (unless (= (nl-canvas-native-path--get params status) 0)
        (error "nl-canvas-native: arcs out of bounds"))
      (setq nl-canvas-native--outline-used
            (/ (- (nl-canvas-native-path--get params out) base) 8)
            nl-canvas-native--outline-polys
            (nl-canvas-native-path--get params npieces)
            nl-canvas-native--outline-points
            (nl-canvas-native-path--get params npoints)))))

(defun nl-canvas-native-path--round (src count raw nidx idx centres dots two
                                         hw scale k)
  "Append the round joins and caps of one polyline.
SRC holds its COUNT points, device points when RAW, and IDX the NIDX triples of
the joins.  DOTS asks for the cap at the user point at CENTRES, TWO also for
the one 24 * (TWO) bytes further.  K is the square root of HW times SCALE."
  (let* ((params (nl-canvas-native-path--block))
         (geo (nl-canvas-native-path--buffer 5 (+ (* 48 nidx) 32)))
         (records (nl-canvas-native-path--buffer
                   6 (+ (* 32 nl-canvas-native-path--records)
                        (* 8 (+ 16384 402)))))
         (angles (+ records (* 32 nl-canvas-native-path--records)))
         (put (nl-ndarray-packed--kernel 'put4))
         (nrec 0)
         (used 0)                       ; words of angles
         (slots 0)                      ; words of outlines
         (pi nl-canvas--pi)
         (j (1- nidx)))
    (when (> nidx 0)
      (nl-canvas-native-path--put params src src)
      (nl-canvas-native-path--put params idx idx)
      (nl-canvas-native-path--put params count count)
      (nl-canvas-native-path--put params raw (if raw 1 0))
      (nl-canvas-native-path--put params nrec nidx)
      (nl-canvas-native-path--put params out geo)
      (nl-canvas-native-path--put params first 0)
      (nl-canvas-native-path--put params last 0)
      (nl-canvas-native--call 'path-join params)
      (unless (= (nl-canvas-native-path--get params status) 0)
        (error "nl-canvas-native: join out of bounds")))
    (when dots
      (let* ((n (max 2 (min 200 (ceiling (* (abs (* 2 pi)) k 0.9)))))
             (table (nl-canvas-native-path--circle n))
             (at (if two (+ centres two) centres)))
        (while at
          (let ((r (+ records (* 32 nrec))))
            (ptr-write-u64 r 0 at)
            (ptr-write-u64 r 8 0)
            (ptr-write-u64 r 16 n)
            (ptr-write-u64 r 24 table))
          (setq nrec (1+ nrec)
                slots (+ slots 1 (* 2 (1+ n)))
                at (and (> at centres) centres)))))
    (while (>= j 0)
      (let ((cross (nl-ndarray-packed--peek geo (+ (* 6 j) 4)))
            (dot (nl-ndarray-packed--peek geo (+ (* 6 j) 5))))
        (unless (and (> dot 0) (< (* (abs cross) hw scale) 0.2))
            (let* ((from (nl-canvas--atan2
                          (nl-ndarray-packed--peek geo (+ (* 6 j) 3))
                          (nl-ndarray-packed--peek geo (+ (* 6 j) 2))))
                   (sweep (if (< (abs cross) 1e-9)
                              (* (if (> cross 0) -1.0 1.0) -1 pi)
                            (nl-canvas--atan2 cross dot)))
                   (n (max 2 (min 200 (ceiling (* (abs sweep) k 0.9)))))
                   (table (+ angles (* 8 used)))
                   (r (+ records (* 32 nrec)))
                   (i 0))
              (while (< i n)
                (let ((a (+ from (* sweep (/ (float i) n))))
                      (b (+ from (* sweep (/ (float (1+ i)) n)))))
                  (ptr-call-typed put 15 (cos a) (sin a) (cos b) (sin b)
                                  table (* 2 i))
                  (setq i (+ i 2))))
              (when (= i n)
                (let ((a (+ from (* sweep (/ (float i) n)))))
                  (nl-ndarray-packed--poke table (* 2 i) (cos a))
                  (nl-ndarray-packed--poke table (1+ (* 2 i)) (sin a))))
              (ptr-write-u64 r 0 (+ geo (* 48 j)))
              (ptr-write-u64 r 8 1)
              (ptr-write-u64 r 16 n)
              (ptr-write-u64 r 24 table)
              (setq nrec (1+ nrec)
                    used (+ used (* 2 (1+ n)))
                    slots (+ slots 1 (* 2 (+ n 2)))))))
      (setq j (1- j))
      (when (or (>= nrec nl-canvas-native-path--records) (>= used 16384))
        (nl-canvas-native-path--arcs records nrec slots)
        (setq nrec 0 used 0 slots 0)))
    (nl-canvas-native-path--arcs records nrec slots)))

(defun nl-canvas-native-path--setup (st inv m scale)
  "Write what all polylines of one stroke share.
Return (PARAMS ROUND CAPS HALF-WIDTH SCALE ROOT)."
  (let* ((params (nl-canvas-native--line-params))
         (path (nl-canvas-native-path--block))
         (hw (/ (nl-canvas--state-line-width st) 2.0))
         (cap (nl-canvas--state-line-cap st))
         (join (nl-canvas--state-line-join st))
         (round (or (eq cap 'round) (eq join 'round))))
    (nl-canvas-native-path--putm
     params (/ (nl-canvas-native--at-slot i0) 8) inv)
    (nl-canvas-native-path--putm params (/ (nl-canvas-native--at-slot m0) 8) m)
    (nl-canvas-native--putf params hw hw)
    (nl-canvas-native--putf params scaling scale)
    (nl-canvas-native--putf params miter (nl-canvas--state-miter-limit st))
    (nl-canvas-native--put params square (if (eq cap 'square) 1 0))
    (nl-canvas-native--put params join (cond ((eq join 'round) 2)
                                             ((eq join 'miter) 0)
                                             (t 1)))
    (when round
      (nl-canvas-native-path--putm path (/ (nl-canvas-native-path--at i0) 8) inv)
      (nl-canvas-native-path--putm path (/ (nl-canvas-native-path--at m0) 8) m)
      (nl-canvas-native-path--putf path hw hw))
    (list params round (eq cap 'round) hw scale
          (and round (sqrt (* hw scale))))))

(defun nl-canvas-native-path--line (data count src closed raw job)
  "Add the pieces of one polyline of COUNT points to the outlines.
The points are the elements DATA of a subpath, or when DATA is nil those at
SRC.  RAW says they are device points.  JOB is what `nl-canvas-native-path--setup'
returned.  Return nil when DATA is not as expected."
  (let* ((params (car job))
         (work (car (setq nl-canvas-native--work
                          (nl-canvas-native--grow nl-canvas-native--work
                                                  (* 64 (1+ count))))))
         (ok t))
    (when data
      (setq src work
            ok (nl-canvas-native-path--write data count work nil)))
    (when ok
      (nl-canvas-native--outline-room (+ (* 18 count) 8))
      (let* ((base (car nl-canvas-native--outline))
             (ubuf (+ work (* 16 count)))
             (idx (+ work (* 40 count))))
        (nl-canvas-native--put params src src)
        (nl-canvas-native--put params ubuf ubuf)
        (nl-canvas-native--put params idx idx)
        (nl-canvas-native--put params n count)
        (nl-canvas-native--put params closed (if closed 1 0))
        (nl-canvas-native--put params raw (if raw 1 0))
        (nl-canvas-native--put params out
                               (+ base (* 8 nl-canvas-native--outline-used)))
        (nl-canvas-native--put params npieces nl-canvas-native--outline-polys)
        (nl-canvas-native--put params npoints nl-canvas-native--outline-points)
        (nl-canvas-native--call 'stroke params)
        (setq nl-canvas-native--outline-used
              (/ (- (nl-canvas-native--get params out) base) 8)
              nl-canvas-native--outline-polys
              (nl-canvas-native--get params npieces)
              nl-canvas-native--outline-points
              (nl-canvas-native--get params npoints))
        (when (nth 1 job)               ; round joins or caps
          (let* ((nidx (nl-canvas-native--get params nidx))
                 (kept (nl-canvas-native--get params kept))
                 (dots (and (nth 2 job)
                            (or (< kept 2)
                                (= (nl-canvas-native--get params closed) 0)))))
            (when (or dots (> nidx 0))
              (nl-canvas-native-path--round
               src count raw nidx idx ubuf dots (and (> kept 1) (* 24 (1- kept)))
               (nth 3 job) (nth 4 job) (nth 5 job)))))))
    ok))

(defun nl-canvas-native-path--dashed (data count closed inv job dash)
  "Add the pieces of one dashed subpath to the outlines.
DASH is (PATTERN INDEX LEFT TOTAL).  Return `whole' when less than two points
remain of it, and nil when Lisp has to do it."
  (let* ((raw (nl-canvas-native-path--buffer 0 (* 16 count)))
         (user (nl-canvas-native-path--buffer 1 (* 16 count)))
         (params (nl-canvas-native-path--block))
         (pattern (nth 0 dash))
         (npat (length pattern))
         (total (nth 3 dash)))
    (when (nl-canvas-native-path--write data count raw nil)
      (nl-canvas-native-path--put params src raw)
      (nl-canvas-native-path--put params out user)
      (nl-canvas-native-path--put params count count)
      (nl-canvas-native-path--put params closed (if closed 1 0))
      (nl-canvas-native-path--putm params (/ (nl-canvas-native-path--at i0) 8)
                                   inv)
      (nl-canvas-native--call 'path-dedupe params)
      (let ((kept (nl-canvas-native-path--get params kept)))
        (if (< kept 2)
            'whole
          (let ((length (nl-ndarray-packed--peek
                         params (/ (nl-canvas-native-path--at length) 8))))
            (when (> (* (/ length total) npat) 100000)
              (nl-canvas--error 'limit "too many dashes"))
            ;; Infinite or not a number: Lisp says what happens.
            (when (< (/ length total) 1e9)
              (let* ((toggles (+ (* (+ (floor (/ length total)) 2) npat)
                                 kept))
                     (cap (+ (* 4 toggles) (* 4 kept) 64))
                     (dircap (+ toggles 8))
                     (out (nl-canvas-native-path--buffer 2 (* 16 cap)))
                     (dir (nl-canvas-native-path--buffer 3 (* 16 dircap)))
                     (table (nl-canvas-native-path--buffer 4 (* 8 npat))))
                (dotimes (i npat)
                  (nl-ndarray-packed--poke table i (float (aref pattern i))))
                (nl-canvas-native-path--put params src user)
                (nl-canvas-native-path--put params out out)
                (nl-canvas-native-path--put params count kept)
                (nl-canvas-native-path--put params pattern table)
                (nl-canvas-native-path--put params npat npat)
                (nl-canvas-native-path--put params index (nth 1 dash))
                (nl-canvas-native-path--putf params left (nth 2 dash))
                (nl-canvas-native-path--put params cap cap)
                (nl-canvas-native-path--put params dir dir)
                (nl-canvas-native-path--put params dircap dircap)
                (nl-canvas-native-path--put params limit (* 2 toggles))
                (nl-canvas-native--call 'path-cut params)
                (when (= (nl-canvas-native-path--get params status) 0)
                  (let ((k (1- (nl-canvas-native-path--get params npieces))))
                    (while (>= k 0)
                      (let ((start (ptr-read-u64 dir (* 16 k)))
                            (points (ptr-read-u64 dir (+ (* 16 k) 8))))
                        (nl-canvas-native-path--line
                         nil points (+ out (* 16 start)) nil nil job))
                      (setq k (1- k))))
                  t)))))))))

(defun nl-canvas-native-path--dash (st)
  "(PATTERN INDEX LEFT TOTAL) where the dashes of the state ST begin."
  (let* ((dash (nl-canvas--state-dash st))
         (pattern (vconcat dash))
         (total (apply #'+ 0.0 dash))
         (position (mod (nl-canvas--state-dash-offset st) total))
         (index 0))
    (while (>= position (aref pattern index))
      (setq position (- position (aref pattern index))
            index (% (1+ index) (length pattern))))
    (list pattern index (- (aref pattern index) position) total)))

(defun nl-canvas-native-path--strokes (subpaths st m inv)
  "As `nl-canvas-native--outlines'; return nil when that has to do it."
  (let ((dash nil)
        (job (nl-canvas-native-path--setup st inv m
                                           (sqrt (max (+ (expt (aref m 0) 2)
                                                         (expt (aref m 1) 2))
                                                      (+ (expt (aref m 2) 2)
                                                         (expt (aref m 3) 2))))))
        (ok t))
    (nl-canvas-native--outline-reset)
    (while (and ok subpaths)
      (let* ((sub (car subpaths))
             (data (nl-canvas--sub-data sub))
             (count (or (nl-canvas--sub-count sub) (length data)))
             (closed (nl-canvas--sub-closed sub)))
        (when (cdr data)
          (if (nl-canvas--state-dash st)
              (progn
                (unless dash (setq dash (nl-canvas-native-path--dash st)))
                (setq ok (nl-canvas-native-path--dashed
                          data count closed inv job dash))
                (when (eq ok 'whole)
                  (setq ok (nl-canvas-native-path--line
                            data count nil closed t job))))
            (setq ok (nl-canvas-native-path--line
                      data count nil closed t job)))))
      (setq subpaths (cdr subpaths)))
    ok))

(defun nl-canvas-native-path--outlines (subpaths st m inv)
  "Put the outlines of the stroke of SUBPATHS into memory."
  (unless (and (nl-canvas-native-path--ready-p)
               (nl-canvas-native-path--strokes subpaths st m inv))
    (nl-canvas-native--outlines subpaths st m inv)))

(setq nl-canvas--path-fill-function #'nl-canvas-native-path--fill)

(defvar nl-canvas--hot-functions)
(dolist (f '(nl-canvas-native-path--write nl-canvas-native-path--polygons
             nl-canvas-native-path--fill nl-canvas-native-path--circle
             nl-canvas-native-path--arcs nl-canvas-native-path--round
             nl-canvas-native-path--setup nl-canvas-native-path--line
             nl-canvas-native-path--dashed
             nl-canvas-native-path--dash nl-canvas-native-path--strokes
             nl-canvas-native-path--outlines))
  (add-to-list 'nl-canvas--hot-functions f t))

(provide 'nl-canvas-native-path)
;;; nl-canvas-native-path.el ends here
