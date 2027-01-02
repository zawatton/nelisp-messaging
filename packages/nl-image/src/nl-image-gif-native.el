;;; nl-image-gif-native.el --- Machine code for the GIF decoder -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The LZW decompression and the composing of frames of nl-image-gif.el in
;; x86-64 machine code.  The blocks of the file are still walked by the Lisp
;; code, which is also the reference and the way for GNU Emacs.
;;
;; nl-image-gif.el calls `nl-image-gif-native-frames', which returns nil when
;; machine code can't be used.  The canvas is kept in memory of the kernels;
;; each frame becomes a vector of its own, made from the whole canvas or,
;; when little changed, from the vector of the frame before.
;;
;; The functions named nl-image-native--gif-*-program make the kernels for
;; `nl-image-native--kernel'.

;;; Code:

(require 'nl-image-common)
(require 'nl-image-native)
(eval-when-compile (require 'nl-image-gif))

(declare-function nl-image-gif--walk "nl-image-gif")
(declare-function nl-image-gif--screen "nl-image-gif")
(declare-function ptr-call "ext:nelisp")
(declare-function ptr-read-bytes "ext:nelisp")
(declare-function ptr-read-u64 "ext:nelisp")
(declare-function ptr-write-bytes "ext:nelisp")
(declare-function ptr-write-u64 "ext:nelisp")

(defconst nl-image-gif-native--save
  '((push rbx) (push rbp) (push r12) (push r13) (push r14) (push r15)
    (mov rbp rdi)))

(defconst nl-image-gif-native--restore
  '((pop r15) (pop r14) (pop r13) (pop r12) (pop rbp) (pop rbx) (ret)))

;;;; LZW

;; 0 data, 8 length, 16 position, 24 output (16 bit), 32 pixels, 40 minimum
;; code size, 48 work allowed, 56 tables, 64 clear code, 72 end code,
;; 80 work used, 88 pixels written.  The tables are four of 4096 32 bit
;; numbers: prefix, suffix, head and length.
;; r15 = data, rbx = length, r14 = position, r13 = cnt, r12 = buf,
;; r11 = left, r10 = prev, r9 = next, r8 = size, rsi = written, rdi = tables.
;; Returns 0, 1 for a bad code, or 2 when the work runs out.

(defun nl-image-native--gif-lzw-program ()
  `(,@nl-image-gif-native--save
    (mov r15 (m rbp)) (mov rbx (m rbp nil 1 8)) (mov r14 (m rbp nil 1 16))
    (mov rdi (m rbp nil 1 56))
    (mov rcx (m rbp nil 1 40))
    (cmp rcx 1) (jl :bad) (cmp rcx 11) (jg :bad)
    (xor32 rax rax) (add rax 1) (shl rax rcx)
    (mov (m rbp nil 1 64) rax)
    (lea rdx (m rax nil 1 1)) (mov (m rbp nil 1 72) rdx)
    (lea r9 (m rax nil 1 2))
    (lea r8 (m rcx nil 1 1))
    (xor32 rcx rcx) (xor32 rdx rdx)
    :init
    (mov32 (m rdi rcx 4) rdx)
    (xor32 rsi rsi) (cmp rcx (m rbp nil 1 64)) (cmovl rsi rcx)
    (mov32 (m rdi rcx 4 16384) rsi) (mov32 (m rdi rcx 4 32768) rsi)
    (xor32 rsi rsi) (add rsi 1) (mov32 (m rdi rcx 4 49152) rsi)
    (add rcx 1) (cmp rcx 4096) (jl :init)
    (xor32 r12 r12) (xor32 r13 r13) (xor32 r11 r11) (xor32 rsi rsi)
    (xor32 r10 r10) (sub r10 1)
    :code
    (cmp r13 r8) (jge :have)
    (cmp r11 0) (jle :length)
    (cmp r14 rbx) (jge :done)
    (movzx8 rax (m r15 r14)) (mov rcx r13) (shl rax rcx) (or r12 rax)
    (add r13 8) (add r14 1) (sub r11 1) (jmp :code)
    :length
    (cmp r14 rbx) (jge :done)
    (movzx8 rax (m r15 r14)) (test rax rax) (jz :done)
    (mov r11 rax) (add r14 1) (jmp :code)
    :have
    (mov rcx r8) (xor32 rdx rdx) (add rdx 1) (shl rdx rcx) (sub rdx 1)
    (mov rax r12) (and rax rdx) (shr r12 rcx) (sub r13 r8)
    (cmp rax (m rbp nil 1 64)) (jnz :not-clear)
    (mov r8 (m rbp nil 1 40)) (add r8 1)
    (mov r9 (m rbp nil 1 64)) (add r9 2)
    (xor32 r10 r10) (sub r10 1)
    (jmp :code)
    :not-clear
    (cmp rax (m rbp nil 1 72)) (jz :done)
    (test r10 r10) (jns :known)
    (cmp rax (m rbp nil 1 64)) (jge :bad)
    (jmp :write)
    :known
    (cmp rax r9) (jg :bad)
    (cmp rax 4096) (jae :bad)
    (cmp r9 4096) (jge :write)
    (mov32 (m rdi r9 4) r10)
    (mov32 rdx (m rdi r10 4 32768)) (mov32 (m rdi r9 4 32768) rdx)
    (mov32 rdx (m rdi r10 4 49152)) (add rdx 1) (mov32 (m rdi r9 4 49152) rdx)
    (mov rcx rax) (cmp rax r9) (cmovz rcx r10)
    (mov32 rdx (m rdi rcx 4 32768)) (mov32 (m rdi r9 4 16384) rdx)
    (add r9 1)
    (mov rcx r8) (xor32 rdx rdx) (add rdx 1) (shl rdx rcx)
    (cmp r9 rdx) (jnz :write)
    (cmp r8 12) (jge :write)
    (add r8 1)
    :write
    ;; The string of the code rax, backwards, clipped to the output.
    (mov32 rcx (m rdi rax 4 49152))
    (mov rdx (m rbp nil 1 80)) (add rdx rcx) (mov (m rbp nil 1 80) rdx)
    (cmp rdx (m rbp nil 1 48)) (jg :over)
    (mov r10 rax)
    (lea rdx (m rsi rcx 1 -1))
    (add rsi rcx)
    :chain
    (cmp rcx 0) (jle :written)
    (cmp rdx (m rbp nil 1 32)) (jae :skip)
    (push rcx)
    (mov32 rcx (m rdi rax 4 16384))
    (push rax)
    (mov rax (m rbp nil 1 24))
    (mov16 (m rax rdx 2) rcx)
    (pop rax)
    (pop rcx)
    :skip
    (mov32 rax (m rdi rax 4)) (sub rdx 1) (sub rcx 1) (jmp :chain)
    :written
    (cmp rsi (m rbp nil 1 32)) (jl :code)
    (mov rsi (m rbp nil 1 32))
    :done (mov (m rbp nil 1 88) rsi) (xor32 rax rax) (jmp :return)
    :bad (xor32 rax rax) (add rax 1) (jmp :return)
    :over (xor32 rax rax) (add rax 2)
    :return
    ,@nl-image-gif-native--restore))

;;;; Composing

;; 0 data, 8 length, 16 palette, 24 colours, 32 transparent index or 65536,
;; 40 indices, 48 their number, 56 canvas, 64 width, 72 height, 80 x, 88 y,
;; 96 frame width, 104 frame height, 112 interlaced, 120 bytes of the
;; indices, 128 bytes of the canvas, 136 pass, 144 row, 152 line, 160 source,
;; 168 width drawn.  Returns 0, or 1 when a size does not fit its buffer.

(defun nl-image-native--gif-draw-program ()
  `(,@nl-image-gif-native--save
    (mov rax (m rbp nil 1 24)) (lea rax (m rax rax 2)) (add rax (m rbp nil 1 16))
    (cmp rax (m rbp nil 1 8)) (jg :bad)
    (mov rax (m rbp nil 1 96)) (imul rax (m rbp nil 1 104))
    (cmp (m rbp nil 1 48) rax) (jg :bad)
    (mov rax (m rbp nil 1 48)) (shl rax 1) (cmp rax (m rbp nil 1 120)) (jg :bad)
    (mov rax (m rbp nil 1 64)) (imul rax (m rbp nil 1 72)) (shl rax 2)
    (cmp rax (m rbp nil 1 128)) (jg :bad)
    ;; The width drawn, negative when the frame is beyond the right edge.
    (mov rax (m rbp nil 1 64)) (sub rax (m rbp nil 1 80))
    (mov rcx (m rbp nil 1 96)) (cmp rax rcx) (cmovg rax rcx)
    (mov (m rbp nil 1 168) rax)
    (xor32 rax rax) (mov (m rbp nil 1 136) rax) (mov (m rbp nil 1 144) rax)
    (mov (m rbp nil 1 152) rax) (mov (m rbp nil 1 160) rax)
    (mov r15 (m rbp)) (add r15 (m rbp nil 1 16))
    (mov r14 (m rbp nil 1 40)) (mov r13 (m rbp nil 1 24))
    (mov r12 (m rbp nil 1 32)) (mov r11 (m rbp nil 1 48))
    :line
    (mov rax (m rbp nil 1 152)) (cmp rax (m rbp nil 1 104)) (jge :finished)
    (mov rcx (m rbp nil 1 112)) (test rcx rcx) (jz :y)
    (mov rax (m rbp nil 1 144))
    :y
    (add rax (m rbp nil 1 88)) (cmp rax (m rbp nil 1 72)) (jge :next)
    (imul rax (m rbp nil 1 64)) (add rax (m rbp nil 1 80)) (shl rax 2)
    (mov rdi (m rbp nil 1 56)) (add rdi rax)
    (xor32 rsi rsi)                     ; x
    (mov r8 (m rbp nil 1 160))          ; src + x
    :pixel
    (cmp rsi (m rbp nil 1 168)) (jge :next)
    (cmp r8 r11) (jge :skip)
    (movzx16 rax (m r14 r8 2))
    (cmp rax r12) (jz :skip)
    (cmp rax r13) (jge :skip)
    (lea rax (m rax rax 2))
    (movzx8 rcx (m r15 rax)) (mov8 (m rdi) rcx)
    (movzx8 rcx (m r15 rax 1 1)) (mov8 (m rdi nil 1 1) rcx)
    (movzx8 rcx (m r15 rax 1 2)) (mov8 (m rdi nil 1 2) rcx)
    (mov8 (m rdi nil 1 3) 255)
    :skip
    (add rsi 1) (add r8 1) (add rdi 4) (jmp :pixel)
    :next
    (mov rax (m rbp nil 1 160)) (add rax (m rbp nil 1 96))
    (mov (m rbp nil 1 160) rax)
    (mov rax (m rbp nil 1 152)) (add rax 1) (mov (m rbp nil 1 152) rax)
    (mov rax (m rbp nil 1 112)) (test rax rax) (jz :line)
    (mov rcx (m rbp nil 1 136)) (mov rax (m rbp nil 1 144))
    (cmp rcx 2) (jl :eight) (jz :four)
    (add rax 2) (jmp :stepped)
    :eight (add rax 8) (jmp :stepped)
    :four (add rax 4)
    :stepped
    (cmp rax (m rbp nil 1 104)) (jl :row)
    (cmp rcx 3) (jge :row)
    (add rcx 1)
    (cmp rcx 2) (jl :from-four) (jz :from-two)
    (xor32 rax rax) (add rax 1) (jmp :stepped)
    :from-four (xor32 rax rax) (add rax 4) (jmp :stepped)
    :from-two (xor32 rax rax) (add rax 2) (jmp :stepped)
    :row
    (mov (m rbp nil 1 136) rcx) (mov (m rbp nil 1 144) rax) (jmp :line)
    :finished (xor32 rax rax) (jmp :return)
    :bad (xor32 rax rax) (add rax 1)
    :return
    ,@nl-image-gif-native--restore))

;; 0 destination, 8 source or 0 to clear, 16 pixels of a row, 24 rows,
;; 32 bytes from row to row, 40 bytes left of the destination.
;; Returns 0, or 1 when the rows do not fit.

(defun nl-image-native--gif-rows-program ()
  '((mov rax (m rdi nil 1 24)) (cmp rax 0) (jle :done)
    (sub rax 1) (imul rax (m rdi nil 1 32))
    (mov rcx (m rdi nil 1 16)) (shl rcx 2) (add rax rcx)
    (cmp rax (m rdi nil 1 40)) (jg :bad)
    (mov r8 (m rdi)) (mov r9 (m rdi nil 1 8)) (mov r10 (m rdi nil 1 24))
    :row
    (xor32 rcx rcx) (xor32 rax rax)
    :pixel
    (cmp rcx (m rdi nil 1 16)) (jge :next)
    (test r9 r9) (jz :store)
    (mov32 rax (m r9 rcx 4))
    :store
    (mov32 (m r8 rcx 4) rax) (add rcx 1) (jmp :pixel)
    :next
    (add r8 (m rdi nil 1 32))
    (test r9 r9) (jz :count)
    (add r9 (m rdi nil 1 32))
    :count
    (sub r10 1) (cmp r10 0) (jg :row)
    :done (xor32 rax rax) (ret)
    :bad (xor32 rax rax) (add rax 1) (ret)))

;;;; Lisp side

(defconst nl-image-gif-native--kernels '(gif-lzw gif-draw gif-rows))

(defvar nl-image-gif-native--failed nil "Non-nil when a kernel can't be assembled.")

(defun nl-image-gif-native--ready-p ()
  "Non-nil when all the kernels can be used."
  (and (nl-image-native-p)
       (not nl-image-gif-native--failed)
       (condition-case nil
           (progn (mapc #'nl-image-native--kernel nl-image-gif-native--kernels)
                  t)
         (error (setq nl-image-gif-native--failed t) nil))))

(defun nl-image-gif-native--call (name &rest values)
  "Call the kernel NAME with VALUES in the parameter block and return rax."
  (let ((p (nl-image-native--buffer 'gif-params 4096))
        (o 0))
    (dolist (v values)
      (ptr-write-u64 p o v)
      (setq o (+ o 8)))
    (ptr-call (nl-image-native--kernel name) p 0 0 0 0 0)))

(defun nl-image-gif-native--rows (to from pixels rows stride room)
  "Copy ROWS of PIXELS from FROM to TO, or clear them when FROM is 0.
STRIDE is the distance of the rows and ROOM the bytes left at TO."
  (unless (= (nl-image-gif-native--call 'gif-rows to from pixels rows stride room) 0)
    (nl-image--error 'bad-data "bad rectangle")))

(defun nl-image-gif-native--draw (data source image canvas width height)
  "As `nl-image-gif--draw' of IMAGE on the CANVAS at an address.
DATA is the file and SOURCE the address of a copy of it."
  (let* ((fw (nl-image-gif--image-width image))
         (fh (nl-image-gif--image-height image))
         (palette (nl-image-gif--image-palette image))
         (colors (nl-image-gif--image-colors image))
         (transparent (or (nl-image-gif--image-transparent image) 65536)))
    (when (and (> fw 0) (> fh 0))
      (nl-image--check-size fw fh)
      (unless palette
        (nl-image--error 'bad-data "no colour table"))
      (nl-image--need data (+ palette (* 3 colors)))
      (nl-image--spend (* fw fh))
      (let* ((pos (nl-image-gif--image-code image))
             (mcs (aref data pos))
             (pixels (* fw fh))
             (out (nl-image-native--buffer 'gif-indices (* 2 pixels)))
             (tables (nl-image-native--buffer 'gif-tables 65536)))
        (unless (and (>= mcs 1) (<= mcs 11))
          (nl-image--error 'bad-data "bad code size"))
        (let* ((status (nl-image-gif-native--call
                        'gif-lzw source (length data) (1+ pos) out pixels mcs
                        (max 0 (min nl-image--work (ash 1 60))) tables 0 0 0 0))
               (p (nl-image-native--buffer 'gif-params 4096))
               (used (ptr-read-u64 p 80))
               (got (ptr-read-u64 p 88)))
          ;; Signals when the work ran out.
          (nl-image--spend used)
          (unless (= status 0)
            (nl-image--error 'bad-data "bad code"))
          (unless (= (nl-image-gif-native--call
                      'gif-draw source (length data) palette colors transparent
                      out got canvas width height
                      (nl-image-gif--image-x image) (nl-image-gif--image-y image)
                      fw fh (if (nl-image-gif--image-interlace image) 1 0)
                      (* 2 pixels) (* 4 width height))
                     0)
            (nl-image--error 'bad-data "bad frame")))))))

(defun nl-image-gif-native--rectangle (image width height)
  "Return (X Y COLUMNS ROWS) of IMAGE clipped to WIDTH by HEIGHT."
  (let* ((x (min width (nl-image-gif--image-x image)))
         (y (min height (nl-image-gif--image-y image))))
    (list x y
          (- (min width (+ x (nl-image-gif--image-width image))) x)
          (- (min height (+ y (nl-image-gif--image-height image))) y))))

(defun nl-image-gif-native--vector (canvas width height previous rectangles)
  "Return the vector of the CANVAS of WIDTH by HEIGHT.
PREVIOUS is nil or a vector which differs from it only in RECTANGLES."
  (let ((area 0))
    (dolist (r rectangles)
      (setq area (+ area (* (nth 2 r) (nth 3 r)))))
    (if (not (and previous (< (* 4 area) (* width height))))
        (vconcat (ptr-read-bytes canvas (* 4 width height)))
      (let ((v (copy-sequence previous)))
        (dolist (r rectangles)
          (let ((y (nth 1 r))
                (end (+ (nth 1 r) (nth 3 r)))
                (n (* 4 (nth 2 r))))
            (while (< y end)
              (let* ((at (* 4 (+ (* y width) (nth 0 r))))
                     (row (ptr-read-bytes (+ canvas at) n))
                     (i 0))
                (while (< i n)
                  (aset v (+ at i) (aref row i))
                  (setq i (1+ i))))
              (setq y (1+ y)))))
        v))))

(defun nl-image-gif-native--compose (data first)
  "As `nl-image-gif-frames', in machine code."
  (let ((width nil) (height nil) (canvas nil) (saved nil)
        (source (nl-image-native--buffer 'gif-data (length data)))
        (previous nil) (disposed nil)
        (frames nil) (count 0))
    (ptr-write-bytes source data)
    (nl-image-gif--walk
     data
     (lambda (image)
       (unless canvas
         (let ((screen (nl-image-gif--screen data image)))
           (setq width (car screen) height (cdr screen))
           (nl-image--check-size width height)
           (nl-image--spend (* width height))
           (setq canvas (nl-image-native--buffer 'gif-canvas (* 4 width height)))
           (nl-image-gif-native--rows canvas 0 (* width height) 1 0 (* 4 width height))))
       (setq count (1+ count))
       (when (> count nl-image--max-frames)
         (nl-image--error 'limit "too many frames"))
       (when (> (* count width height) nl-image--max-total-pixels)
         (nl-image--error 'limit "animation too large"))
       (let* ((disposal (nl-image-gif--image-disposal image))
              (save (and (= disposal 3) (not first)))
              (bytes (* 4 width height))
              (rectangle (nl-image-gif-native--rectangle image width height)))
         (when save
           (setq saved (nl-image-native--buffer 'gif-saved bytes))
           (nl-image-gif-native--rows saved canvas (* width height) 1 0 bytes))
         (nl-image-gif-native--draw data source image canvas width height)
         (nl-image--spend (* width height))
         (setq previous (nl-image-gif-native--vector
                         canvas width height previous
                         (if disposed (list disposed rectangle) (list rectangle)))
               disposed nil)
         (push (nl-image--make-frame
                (nl-image--make-picture width height previous)
                (nl-image-gif--image-delay image))
               frames)
         (unless first
           (cond ((= disposal 2)
                  (pcase-let ((`(,x ,y ,columns ,rows) rectangle))
                    (nl-image--spend (* columns rows))
                    (let ((at (* 4 (+ (* y width) x))))
                      (nl-image-gif-native--rows (+ canvas at) 0 columns rows
                                                 (* 4 width) (- bytes at))))
                  (setq disposed rectangle))
                 ((= disposal 3)
                  (nl-image-gif-native--rows canvas saved (* width height) 1 0 bytes)
                  (setq disposed rectangle)))))
       (not first)))
    (unless frames
      (nl-image--error 'bad-data "no image"))
    (nreverse frames)))

(defun nl-image-gif-native-frames (data first)
  "Return the frames of the GIF DATA, only one when FIRST is non-nil.
Return nil when machine code can't be used."
  (and (stringp data)
       (not (multibyte-string-p data))
       (nl-image-gif-native--ready-p)
       (nl-image-gif-native--compose data first)))

(provide 'nl-image-gif-native)
;;; nl-image-gif-native.el ends here
