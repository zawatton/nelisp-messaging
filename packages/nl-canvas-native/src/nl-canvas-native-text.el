;;; nl-canvas-native-text.el --- Text outlines by machine code  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The `text' hook of the back end of nl-canvas-native.  The outline of every
;; glyph is kept once in memory, in font units.  The `glyphs' kernel applies
;; the matrix with the double operations of `nl-canvas--glyph-subpaths' in the
;; same order, flattens curves at the same steps and writes the points as
;; `nl-canvas--polygon' orders them, in the form of
;; `nl-canvas-native--outline-add'; the `edges' and paint kernels follow.
;; Numbers of 1e15 and more, and outlines which do not fit, are left to Lisp.
;;
;; The memory (the arena) holds glyphs and the glyph lists of laid out texts.
;; When it is full, all of it is forgotten.
;;
;; A glyph: the number of contours, the offset of each in the arena, then for
;; each the number of segments, the start point and for each segment its
;; length (2, 4 or 6) and that many numbers.  A list: for each glyph the
;; offset of the glyph, its x in pixels and its scale.

;;; Code:

(require 'cl-lib)
(require 'nl-canvas-native)

(declare-function nl-canvas--multiply "nl-canvas" (m a b c d e f))

(defconst nl-canvas-native-text--limit (* 8 1024 1024)
  "Most bytes of the arena.")

(defconst nl-canvas-native-text--words-limit (* 4 1024 1024)
  "Most words of outlines one text may need.")

(defvar nl-canvas-native-text--cubic-third 0.6666667
  "As `nl-canvas--glyph-subpaths' has it; a test breaks it.")

(defvar nl-canvas-native-text--arena nil "(ADDRESS . BYTES) of the arena.")
(defvar nl-canvas-native-text--used 0 "Bytes of the arena in use.")
(defvar nl-canvas-native-text--generation 0
  "How often the arena was emptied.")
(defvar nl-canvas-native-text--glyphs (make-hash-table :test 'eq :weakness 'key)
  "Per font: [GENERATION EPOCH TABLE], TABLE from glyph numbers to entries.
An entry is (OFFSET WORDS . POINTS): the room the outlines need in words, and
the most points of one contour.")
(defvar nl-canvas-native-text--params nil "Parameters of the `glyphs' kernel.")
(defvar nl-canvas-native-text--temp nil "(ADDRESS . BYTES) for one contour.")

;;;; The kernel

(eval-and-compile
  (defconst nl-canvas-native-text--slots
    '(zero one three forty two52 huge third minus2 neg0 absm sign
      m0 m1 m2 m3 m4 m5 recs nrecs arena used aend temp tend out oend
      npolys npoints status
      a b c d e f px py x1 y1 x2 y2 x3 y3 qx qy nd j len next tmp)))

(defun nl-canvas-native-text--q (name)
  (list 'm 'rbp nil 1 (* 8 (cl-position name nl-canvas-native-text--slots))))

(defun nl-canvas-native-text--ld (x name)
  (list 'vmovsd (list 'x x) (nl-canvas-native-text--q name)))

(defun nl-canvas-native-text--st (name x)
  (list 'vmovsd (nl-canvas-native-text--q name) (list 'x x)))

(defun nl-canvas-native-text--op (op d a b)
  (list op (list 'x d) (list 'x a) (list 'x b)))

(defun nl-canvas-native-text--test (a b predicate)
  "Set the flags: not zero when register A PREDICATE register B."
  (list (list 'vcmppd '(x 7) (list 'x a) (list 'x b) predicate)
        (nl-canvas-native-text--st 'tmp 7)
        (list 'mov 'rax (nl-canvas-native-text--q 'tmp))
        '(test rax rax)))

(defun nl-canvas-native-text--finite (x)
  "Fail unless register X is below `huge' in size.  Clobbers xmm6, xmm7."
  `(,(nl-canvas-native-text--ld 6 'absm)
    ,(nl-canvas-native-text--op 'vandpd 6 x 6)
    ,(nl-canvas-native-text--ld 7 'huge)
    ,@(nl-canvas-native-text--test 6 7 1)
    (jz :fail)))

(defun nl-canvas-native-text--point (vx vy outx outy)
  "Transform the point at the memory operands VX, VY into OUTX, OUTY."
  (let (result)
    (dolist (part (list (list outx 'a 'c 'e) (list outy 'b 'd 'f)))
      (cl-destructuring-bind (out ka kc ke) part
        (setq result
              (append
               result
               `((vmovsd (x 0) ,vx) (vmovsd (x 1) ,vy)
                 ,(nl-canvas-native-text--ld out ka)
                 ,(nl-canvas-native-text--op 'vmulpd out out 0)
                 ,(nl-canvas-native-text--ld 7 kc)
                 ,(nl-canvas-native-text--op 'vmulpd 7 7 1)
                 ,(nl-canvas-native-text--op 'vaddpd out out 7)
                 ,(nl-canvas-native-text--ld 7 ke)
                 ,(nl-canvas-native-text--op 'vaddpd out out 7)
                 ,@(nl-canvas-native-text--finite out))))))
    result))

(defun nl-canvas-native-text--push (x y)
  "Append the point in registers X, Y to the contour."
  `((mov rax r9) (add rax 16) (cmp rax ,(nl-canvas-native-text--q 'tend))
    (ja :fail)
    (vmovsd (m r9) (x ,x)) (vmovsd (m r9 nil 1 8) (x ,y))
    (add r9 16)))

(defun nl-canvas-native-text--second (out p q r)
  "Put |(P + -2 Q) + R|, names of parameters, into register OUT."
  `(,(nl-canvas-native-text--ld 0 'minus2)
    ,(nl-canvas-native-text--ld 1 q)
    ,(nl-canvas-native-text--op 'vmulpd 0 0 1)
    ,(nl-canvas-native-text--ld 1 p)
    ,(nl-canvas-native-text--op 'vaddpd 0 1 0)
    ,(nl-canvas-native-text--ld 1 r)
    ,(nl-canvas-native-text--op 'vaddpd 0 0 1)
    ,(nl-canvas-native-text--ld 1 'absm)
    ,(nl-canvas-native-text--op 'vandpd out 0 1)))

(defun nl-canvas-native-text--third (out from)
  "Set parameter OUT to FROM + third * (q - FROM), in x or y."
  (let ((q (if (memq from '(px x3)) 'qx 'qy)))
    `(,(nl-canvas-native-text--ld 0 q)
      ,(nl-canvas-native-text--ld 1 from)
      ,(nl-canvas-native-text--op 'vsubpd 0 0 1)
      ,(nl-canvas-native-text--ld 2 'third)
      ,(nl-canvas-native-text--op 'vmulpd 0 2 0)
      ,(nl-canvas-native-text--op 'vaddpd 0 1 0)
      ,(nl-canvas-native-text--st out 0))))

(defun nl-canvas-native-text--bezier (out p0 p1 p2 p3)
  "Into OUT: wa P0 + wb P1 + wc P2 + wd P3, the weights in xmm2..xmm5."
  `(,(nl-canvas-native-text--ld out p0)
    ,(nl-canvas-native-text--op 'vmulpd out 2 out)
    ,(nl-canvas-native-text--ld 7 p1)
    ,(nl-canvas-native-text--op 'vmulpd 7 3 7)
    ,(nl-canvas-native-text--op 'vaddpd out out 7)
    ,(nl-canvas-native-text--ld 7 p2)
    ,(nl-canvas-native-text--op 'vmulpd 7 4 7)
    ,(nl-canvas-native-text--op 'vaddpd out out 7)
    ,(nl-canvas-native-text--ld 7 p3)
    ,(nl-canvas-native-text--op 'vmulpd 7 5 7)
    ,(nl-canvas-native-text--op 'vaddpd out out 7)))

(defun nl-canvas-native--glyphs-program ()
  "The outlines of a list of glyphs: last glyph, contour and point first.
rsi glyph, rbx contour, r8 segments left, r9 end of the contour in the
temporary memory, r10 output, r12 record, r13 records left, r14 arena,
r15 segment."
  (cl-flet ((q (name) (nl-canvas-native-text--q name))
            (ld (x name) (nl-canvas-native-text--ld x name))
            (st (name x) (nl-canvas-native-text--st name x))
            (op (o d a b) (nl-canvas-native-text--op o d a b)))
    `((push rbx) (push rbp) (push r12) (push r13) (push r14) (push r15)
      (mov rbp rdi)
      (mov r14 ,(q 'arena)) (mov r10 ,(q 'out))
      (mov r13 ,(q 'nrecs))
      (mov rax r13) (shl rax 3) (mov rcx rax) (add rax rax) (add rax rcx)
      (add rax ,(q 'recs)) (sub rax 24) (mov r12 rax)
      :glyph
      (test r13 r13) (jz :done)
      (mov rax (m r12)) (cmp rax ,(q 'used)) (jae :fail)
      (mov rsi rax) (add rsi r14)
      ;; The matrix of this glyph.
      (vmovsd (x 3) (m r12 nil 1 8))    ; x
      (vmovsd (x 4) (m r12 nil 1 16))   ; scale
      ,(ld 0 'm0) ,(op 'vmulpd 0 0 4) ,(st 'a 0)
      ,(ld 0 'm1) ,(op 'vmulpd 0 0 4) ,(st 'b 0)
      ,(ld 5 'neg0) ,(op 'vxorpd 4 4 5)
      ,(ld 0 'm2) ,(op 'vmulpd 0 0 4) ,(st 'c 0)
      ,(ld 0 'm3) ,(op 'vmulpd 0 0 4) ,(st 'd 0)
      ,(ld 0 'm0) ,(op 'vmulpd 0 0 3) ,(ld 1 'm2) ,(ld 2 'zero)
      ,(op 'vmulpd 1 1 2) ,(op 'vaddpd 0 0 1) ,(ld 1 'm4)
      ,(op 'vaddpd 0 0 1) ,(st 'e 0)
      ,(ld 0 'm1) ,(op 'vmulpd 0 0 3) ,(ld 1 'm3)
      ,(op 'vmulpd 1 1 2) ,(op 'vaddpd 0 0 1) ,(ld 1 'm5)
      ,(op 'vaddpd 0 0 1) ,(st 'f 0)
      ;; The contours.
      (mov rax rsi) (add rax 8) (cmp rax ,(q 'aend)) (ja :fail)
      (mov rbx (m rsi)) (cmp rbx ,(q 'used)) (jae :fail)
      (mov rax rbx) (shl rax 3) (add rax rsi) (add rax 8)
      (cmp rax ,(q 'aend)) (ja :fail)
      :contour
      (test rbx rbx) (jz :glyph-next)
      (sub rbx 1)
      (mov rax (m rsi rbx 8 8)) (cmp rax ,(q 'used)) (jae :fail)
      (mov r15 rax) (add r15 r14)
      (mov rax r15) (add rax 24) (cmp rax ,(q 'aend)) (ja :fail)
      (mov r8 (m r15))
      (mov r9 ,(q 'temp))
      ,@(nl-canvas-native-text--point '(m r15 nil 1 8) '(m r15 nil 1 16) 2 3)
      ,(st 'px 2) ,(st 'py 3)
      ,@(nl-canvas-native-text--push 2 3)
      (add r15 24)
      :seg
      (test r8 r8) (jz :contour-done)
      (sub r8 1)
      (mov rax r15) (add rax 8) (cmp rax ,(q 'aend)) (ja :fail)
      (mov rax (m r15))
      (cmp rax 2) (jz :sized) (cmp rax 4) (jz :sized) (cmp rax 6) (jnz :fail)
      :sized
      (mov ,(q 'len) rax)
      (mov rcx rax) (shl rcx 3) (add rcx 8) (add rcx r15)
      (cmp rcx ,(q 'aend)) (ja :fail)
      (mov ,(q 'next) rcx)
      (cmp rax 2) (jnz :curve)
      ,@(nl-canvas-native-text--point '(m r15 nil 1 8) '(m r15 nil 1 16) 2 3)
      ,(st 'px 2) ,(st 'py 3)
      ,@(nl-canvas-native-text--push 2 3)
      (mov r15 ,(q 'next))
      (jmp :seg)
      :curve
      (mov rcx rax) (shl rcx 3) (add rcx r15)
      ,@(nl-canvas-native-text--point '(m rcx nil 1 -8) '(m rcx) 2 3)
      ,(st 'x3 2) ,(st 'y3 3)
      ,@(nl-canvas-native-text--point '(m r15 nil 1 8) '(m r15 nil 1 16) 2 3)
      ,(st 'qx 2) ,(st 'qy 3)
      (mov rax ,(q 'len)) (cmp rax 4) (jnz :cubic)
      ,@(nl-canvas-native-text--third 'x1 'px)
      ,@(nl-canvas-native-text--third 'y1 'py)
      ,@(nl-canvas-native-text--third 'x2 'x3)
      ,@(nl-canvas-native-text--third 'y2 'y3)
      (jmp :steps)
      :cubic
      ,(st 'x1 2) ,(st 'y1 3)
      ,@(nl-canvas-native-text--point '(m r15 nil 1 24) '(m r15 nil 1 32) 2 3)
      ,(st 'x2 2) ,(st 'y2 3)
      :steps
      ,@(nl-canvas-native-text--second 2 'px 'x1 'x2)
      ,@(nl-canvas-native-text--second 3 'py 'y1 'y2)
      ,(op 'vmaxpd 2 2 3)
      ,@(nl-canvas-native-text--second 3 'x1 'x2 'x3)
      ,(op 'vmaxpd 2 2 3)
      ,@(nl-canvas-native-text--second 3 'y1 'y2 'y3)
      ,(op 'vmaxpd 2 2 3)
      ,(ld 0 'three) ,(op 'vmulpd 2 0 2) (vsqrtpd (x 2) (x 2))
      ;; The number of steps: the ceiling, 1 to 40.
      ,(ld 3 'forty)
      ,@(nl-canvas-native-text--test 2 3 1)
      (jnz :small)
      ,(st 'nd 3)
      (jmp :mids)
      :small
      ,(ld 0 'two52) ,(op 'vaddpd 3 2 0) ,(op 'vsubpd 3 3 0)
      (vcmppd (x 4) (x 3) (x 2) 1) ,(ld 0 'one) ,(op 'vandpd 4 4 0)
      ,(op 'vaddpd 3 3 4)
      ,(op 'vmaxpd 3 3 0)
      ,(st 'nd 3)
      :mids
      ,(ld 0 'one) ,(st 'j 0)
      :mid
      ,(ld 0 'j) ,(ld 1 'nd)
      ,@(nl-canvas-native-text--test 0 1 1)
      (jz :last)
      ,(op 'vdivpd 0 0 1)               ; s
      ,(ld 1 'one) ,(op 'vsubpd 1 1 0)  ; r
      ,(op 'vmulpd 2 1 1) ,(op 'vmulpd 2 2 1)
      ,(ld 6 'three) ,(op 'vmulpd 6 6 1) ; 3 r
      ,(op 'vmulpd 3 6 1) ,(op 'vmulpd 3 3 0)
      ,(op 'vmulpd 4 6 0) ,(op 'vmulpd 4 4 0)
      ,(op 'vmulpd 5 0 0) ,(op 'vmulpd 5 5 0)
      ,@(nl-canvas-native-text--bezier 0 'px 'x1 'x2 'x3)
      ,@(nl-canvas-native-text--bezier 1 'py 'y1 'y2 'y3)
      ,@(nl-canvas-native-text--push 0 1)
      ,(ld 0 'j) ,(ld 1 'one) ,(op 'vaddpd 0 0 1) ,(st 'j 0)
      (jmp :mid)
      :last
      ,(ld 2 'x3) ,(ld 3 'y3) ,(st 'px 2) ,(st 'py 3)
      ,@(nl-canvas-native-text--push 2 3)
      (mov r15 ,(q 'next))
      (jmp :seg)
      :contour-done
      ;; The points of the contour, the last one first.
      (mov rax r9) (sub rax ,(q 'temp)) (mov rcx rax) (add rcx r10) (add rcx 8)
      (cmp rcx ,(q 'oend)) (ja :fail)
      (shr rax 4) (mov (m r10) rax) (add r10 8)
      (add rax ,(q 'npoints)) (mov ,(q 'npoints) rax)
      (mov rax ,(q 'npolys)) (add rax 1) (mov ,(q 'npolys) rax)
      :copy
      (cmp r9 ,(q 'temp)) (jbe :contour)
      (sub r9 16)
      (vmovsd (x 0) (m r9)) (vmovsd (x 1) (m r9 nil 1 8))
      (vmovsd (m r10) (x 0)) (vmovsd (m r10 nil 1 8) (x 1))
      (add r10 16)
      (jmp :copy)
      :glyph-next
      (sub r12 24) (sub r13 1) (jmp :glyph)
      :done
      (xor32 rax rax) (mov ,(q 'status) rax)
      (jmp :end)
      :fail
      (movabs rax 1) (mov ,(q 'status) rax)
      :end
      (mov ,(q 'out) r10)
      (pop r15) (pop r14) (pop r13) (pop r12) (pop rbp) (pop rbx)
      (xor32 rax rax) (ret))))

(defun nl-canvas-native-text--params ()
  "Return the parameter block, with its constants."
  (or nl-canvas-native-text--params
      (let ((params (nl-canvas-native--map 4096)))
        (cl-loop for (name value) on
                 (list 'zero 0.0 'one 1.0 'three 3.0 'forty 40.0
                       'two52 4503599627370496.0 'huge 1e15
                       'third nl-canvas-native-text--cubic-third
                       'minus2 -2.0 'neg0 -0.0)
                 by #'cddr
                 do (nl-ndarray-packed--poke
                     params (cl-position name nl-canvas-native-text--slots) value))
        ;; All bits but the sign; too large for one integer of Lisp.
        (let ((at (* 8 (cl-position 'absm nl-canvas-native-text--slots))))
          (ptr-write-u32 params at #xffffffff)
          (ptr-write-u32 params (+ at 4) #x7fffffff))
        ;; -0.0 bit by bit, whatever the reader makes of it.
        (let ((at (* 8 (cl-position 'neg0 nl-canvas-native-text--slots))))
          (ptr-write-u32 params at 0)
          (ptr-write-u32 params (+ at 4) #x80000000))
        (setq nl-canvas-native-text--params params))))

(defmacro nl-canvas-native-text--put (params name value)
  (let ((i (cl-position name nl-canvas-native-text--slots)))
    `(ptr-write-u64 ,params ,(* 8 i) ,value)))

(defmacro nl-canvas-native-text--get (params name)
  (let ((i (cl-position name nl-canvas-native-text--slots)))
    `(ptr-read-u64 ,params ,(* 8 i))))

;;;; The arena

(defun nl-canvas-native-text--alloc (bytes)
  "Return the offset of BYTES new bytes of the arena, emptying it when full.
BYTES must not exceed the limit."
  (when (> (+ nl-canvas-native-text--used bytes) nl-canvas-native-text--limit)
    (setq nl-canvas-native-text--used 0
          nl-canvas-native-text--generation
          (1+ nl-canvas-native-text--generation)))
  (let ((at nl-canvas-native-text--used))
    (setq nl-canvas-native-text--arena
          (nl-canvas-native--grow nl-canvas-native-text--arena (+ at bytes)))
    (setq nl-canvas-native-text--used (+ at bytes))
    at))

(defun nl-canvas-native-text--store (outline)
  "Write OUTLINE into the arena; return (OFFSET WORDS . POINTS), or nil."
  (let ((size (1+ (length outline)))    ; words
        (ok t))
    (dolist (contour outline)
      (setq size (+ size 3))
      (dolist (seg (cdr contour))
        (if (memq (length seg) '(2 4 6))
            (setq size (+ size 1 (length seg)))
          (setq ok nil))))
    (when (and ok (<= (* 8 size) nl-canvas-native-text--limit))
      (let* ((at (nl-canvas-native-text--alloc (* 8 size)))
             (addr (car nl-canvas-native-text--arena))
             (table (/ at 8))           ; in words, as `poke' wants it
             (k (+ table 1 (length outline)))
             (words 0)
             (most 0))
        (ptr-write-u64 addr (* 8 table) (length outline))
        (dolist (contour outline)
          (let ((start (car contour))
                (points 1))
            (setq table (1+ table))
            (ptr-write-u64 addr (* 8 table) (* 8 k))
            (ptr-write-u64 addr (* 8 k) (length (cdr contour)))
            (nl-ndarray-packed--poke addr (+ k 1) (float (aref start 0)))
            (nl-ndarray-packed--poke addr (+ k 2) (float (aref start 1)))
            (setq k (+ k 3))
            (dolist (seg (cdr contour))
              (let ((len (length seg)))
                (setq points (+ points (if (= len 2) 1 40)))
                (ptr-write-u64 addr (* 8 k) len)
                (dotimes (i len)
                  (nl-ndarray-packed--poke addr (+ k 1 i) (float (aref seg i))))
                (setq k (+ k 1 len))))
            (setq words (+ words 1 (* 2 points))
                  most (max most points))))
        (cons at (cons words most))))))

(defun nl-canvas-native-text--glyph (font gid)
  "Return the entry of glyph GID of FONT, storing it when needed; or nil."
  (let ((kept (gethash font nl-canvas-native-text--glyphs)))
    (unless (and kept
                 (= (aref kept 0) nl-canvas-native-text--generation)
                 (= (aref kept 1) (nl-canvas--font-epoch font)))
      (setq kept (vector nl-canvas-native-text--generation
                         (nl-canvas--font-epoch font)
                         (make-hash-table :test 'eql)))
      (puthash font kept nl-canvas-native-text--glyphs))
    (or (gethash gid (aref kept 2))
        (let ((entry (nl-canvas-native-text--store
                      (nl-canvas-font-outline font gid))))
          (when entry
            ;; Storing may have emptied the arena, reading the outline the
            ;; cache of the font.
            (if (and (= (aref kept 0) nl-canvas-native-text--generation)
                     (= (aref kept 1) (nl-canvas--font-epoch font)))
                (puthash gid entry (aref kept 2))
              (let ((table (make-hash-table :test 'eql)))
                (aset kept 0 nl-canvas-native-text--generation)
                (aset kept 1 (nl-canvas--font-epoch font))
                (aset kept 2 table)
                (puthash gid entry table))))
          entry))))

(defun nl-canvas-native-text--epochs (fonts)
  (let ((sum 0))
    (dolist (f fonts)
      (setq sum (+ sum (nl-canvas--font-epoch f))))
    sum))

(defun nl-canvas-native-text--build (run)
  "Write the glyph list of RUN into the arena.
Return [GENERATION EPOCHS OFFSET COUNT WORDS POINTS], or nil."
  (let* ((glyphs (aref run 1))
         (size (aref run 2))
         (count (length glyphs))
         (bytes (* 24 count))
         (tries 0)
         (result nil))
    (while (and (not result) (< tries 2))
      (setq tries (1+ tries))
      (let ((at (and (<= bytes nl-canvas-native-text--limit)
                     (nl-canvas-native-text--alloc bytes)))
            (generation nl-canvas-native-text--generation)
            (epochs (nl-canvas-native-text--epochs (aref run 4)))
            (entries nil)
            (words 0)
            (most 0)
            (ok t))
        (when at
          (dolist (g glyphs)
            (when ok
              (let ((entry (nl-canvas-native-text--glyph (nth 0 g) (nth 1 g))))
                (if (not entry)
                    (setq ok nil)
                  (push entry entries)
                  (setq words (+ words (cadr entry))
                        most (max most (cddr entry)))))))
          ;; Nothing may have been forgotten while the glyphs came in.
          (when (and ok (= generation nl-canvas-native-text--generation)
                     (= epochs (nl-canvas-native-text--epochs (aref run 4))))
            (let ((addr (car nl-canvas-native-text--arena))
                  (k (/ at 8)))
              (setq entries (nreverse entries))
              (dolist (g glyphs)
                (ptr-write-u64 addr (* 8 k) (car (car entries)))
                (nl-ndarray-packed--poke addr (+ k 1) (float (nth 2 g)))
                (nl-ndarray-packed--poke
                 addr (+ k 2)
                 (float (/ size (nl-canvas--font-units (nth 0 g)))))
                (setq entries (cdr entries)
                      k (+ k 3))))
            (setq result (vector generation epochs at count words most))))))
    result))

(defun nl-canvas-native-text--outlines (run m)
  "Put the outlines of the glyphs of RUN under the matrix M into memory.
Return nil when Lisp has to do it."
  (let ((data (aref run 3)))
    (unless (and data
                 (= (aref data 0) nl-canvas-native-text--generation)
                 (= (aref data 1) (nl-canvas-native-text--epochs (aref run 4))))
      (setq data (nl-canvas-native-text--build run))
      (aset run 3 data))
    (and data
         (<= (aref data 4) nl-canvas-native-text--words-limit)
         (let ((params (nl-canvas-native-text--params))
               (addr (car nl-canvas-native-text--arena))
               (words (aref data 4)))
           (nl-canvas-native--outline-reset)
           (nl-canvas-native--outline-room (1+ words))
           (setq nl-canvas-native-text--temp
                 (nl-canvas-native--grow nl-canvas-native-text--temp
                                         (+ 16 (* 16 (aref data 5)))))
           (let ((base (/ (cl-position 'm0 nl-canvas-native-text--slots) 1)))
             (dotimes (i 6)
               (nl-ndarray-packed--poke params (+ base i) (float (aref m i)))))
           (nl-canvas-native-text--put params recs (+ addr (aref data 2)))
           (nl-canvas-native-text--put params nrecs (aref data 3))
           (nl-canvas-native-text--put params arena addr)
           (nl-canvas-native-text--put params used nl-canvas-native-text--used)
           (nl-canvas-native-text--put params aend (+ addr nl-canvas-native-text--used))
           (nl-canvas-native-text--put params temp (car nl-canvas-native-text--temp))
           (nl-canvas-native-text--put params tend
                                       (+ (car nl-canvas-native-text--temp)
                                          (cdr nl-canvas-native-text--temp)))
           (nl-canvas-native-text--put params out (car nl-canvas-native--outline))
           (nl-canvas-native-text--put params oend
                                       (+ (car nl-canvas-native--outline)
                                          (cdr nl-canvas-native--outline)))
           (nl-canvas-native-text--put params npolys 0)
           (nl-canvas-native-text--put params npoints 0)
           (nl-canvas-native--call 'glyphs params)
           (when (= (nl-canvas-native-text--get params status) 0)
             (setq nl-canvas-native--outline-used
                   (/ (- (nl-canvas-native-text--get params out)
                         (car nl-canvas-native--outline))
                      8)
                   nl-canvas-native--outline-polys
                   (nl-canvas-native-text--get params npolys)
                   nl-canvas-native--outline-points
                   (nl-canvas-native-text--get params npoints))
             t)))))

(defun nl-canvas-native--text (canvas run m style)
  "The `text' hook: fill the glyphs of RUN under the matrix M with STYLE."
  (nl-canvas-native--with-state canvas state
    (and (nl-canvas-native--ready-p 'glyphs)
         (nl-canvas-native--ready-p 'edges)
         (nl-canvas-native-text--outlines run m)
         (let* ((st (nl-canvas--st canvas))
                (drawn (if (integerp style)
                           (nl-canvas-native--solid
                            canvas state 'outlines nil style
                            (nl-canvas--state-alpha st)
                            (nl-canvas--clip-bounds canvas)
                            (nl-canvas--state-mask st))
                         (nl-canvas-native--gradient canvas state 'outlines nil
                                                     style))))
           (setf (nl-canvas-native--state-refused state) (not drawn))
           drawn))))

;; Worth compiling with the other functions which decide the speed.
(defvar nl-canvas--hot-functions)
(when (boundp 'nl-canvas--hot-functions)
  (dolist (f '(nl-canvas--text-run nl-canvas--text-by-backend
               nl-canvas-native--text nl-canvas-native-text--outlines
               nl-canvas-native-text--build nl-canvas-native-text--glyph
               nl-canvas-native-text--store nl-canvas-native-text--alloc
               nl-canvas-native-text--epochs))
    (add-to-list 'nl-canvas--hot-functions f t)))

(provide 'nl-canvas-native-text)
;;; nl-canvas-native-text.el ends here
