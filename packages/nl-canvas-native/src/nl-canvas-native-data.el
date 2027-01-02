;;; nl-canvas-native-data.el --- Image data and clip masks in machine code -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; getImageData, putImageData and the clip masks of paths for the canvases
;; of `nl-canvas-native'.  The Lisp code of nl-canvas is the reference: each
;; function here gives the same pixels and numbers, or returns nil and lets
;; Lisp do the work.  Nothing here copies a picture back to Lisp.
;;
;; Image data is a vector, as in Lisp, unless `nl-canvas-image-data-type' is
;; `string': then it is a unibyte string of the same numbers, made many times
;; faster.  A clip mask made here is a unibyte string, one byte a pixel,
;; which Lisp reads with `aref' like the vector.

;;; Code:

(require 'cl-lib)
(require 'nl-canvas)
(require 'nl-canvas-native)

(defvar nl-canvas-image-data-type)
(declare-function nl-canvas--image-data-make "nl-canvas-data")
(declare-function nl-ndarray-packed--assemble "nl-ndarray-packed")
(declare-function nl-ndarray-packed--load "nl-ndarray-packed")
(declare-function ptr-call "ext:nelisp")
(declare-function ptr-read-bytes "ext:nelisp")
(declare-function ptr-write-bytes "ext:nelisp")
(declare-function ptr-read-u64 "ext:nelisp")
(declare-function ptr-write-u64 "ext:nelisp")

;;;; Kernels

(defconst nl-canvas-native-data--slots
  ;; Of the rectangle and UTF-8 kernels.
  '(src srclen srcstride srcoff dst dstlen dststride dstoff cols rows
    ;; Of the mask kernel.
    width left top right bottom evenodd counts edgep active cross delta area
    row nact weight first last k nc to low high old out n
    minx miny maxx maxy))

(defun nl-canvas-native-data--p (name)
  "The memory operand of the parameter NAME."
  (list 'm 'rbp nil 1 (* 8 (or (cl-position name nl-canvas-native-data--slots)
                               (error "nl-canvas-native-data: no %S" name)))))

(defun nl-canvas-native-data--swizzle-program ()
  "Exchange red and blue of a rectangle of pixels; no alpha, no colour.
This turns the ARGB words of a mapping into R G B A bytes and back.
Return 1 in rax, having done nothing, when a rectangle leaves its buffer."
  (cl-flet ((p (name) (nl-canvas-native-data--p name)))
    (let (code)
      (setq code
            (list '(push rbp) '(push rbx) '(mov rbp rdi)
                  `(mov rax ,(p 'cols)) '(cmp rax 0) '(jle :bad)
                  `(mov rax ,(p 'rows)) '(cmp rax 0) '(jle :bad)))
      (dolist (side '((srcoff srcstride srclen) (dstoff dststride dstlen)))
        (setq code
              (append code
                      `((mov rax ,(p (nth 0 side))) (cmp rax 0) (jl :bad)
                        (mov rax ,(p (nth 1 side))) (cmp rax 0) (jl :bad)
                        (mov rax ,(p 'rows)) (sub rax 1)
                        (imul rax ,(p (nth 1 side)))
                        (add rax ,(p (nth 0 side)))
                        (mov rdx ,(p 'cols)) (shl rdx 2) (add rax rdx)
                        (cmp rax ,(p (nth 2 side))) (jg :bad)))))
      (append
       code
       `((mov rsi ,(p 'src)) (add rsi ,(p 'srcoff))
         (mov rdi ,(p 'dst)) (add rdi ,(p 'dstoff))
         (mov r9 ,(p 'rows))
         (movabs r8 #xff00ff00)
         :row
         (xor32 rcx rcx)
         :pixel
         (mov32 rax (m rsi rcx 4))
         (mov rdx rax) (shr rdx 24) (jz :clear)
         (mov rdx rax) (shr rdx 16) (and rdx 255)
         (mov rbx rax) (and rbx 255) (shl rbx 16)
         (and rax r8) (or rax rdx) (or rax rbx)
         (jmp :store)
         :clear
         (xor32 rax rax)
         :store
         (mov32 (m rdi rcx 4) rax)
         (add rcx 1) (cmp rcx ,(p 'cols)) (jl :pixel)
         (add rsi ,(p 'srcstride)) (add rdi ,(p 'dststride))
         (sub r9 1) (jnz :row)
         (xor32 rax rax) (pop rbx) (pop rbp) (ret)
         :bad
         (movabs rax 1) (pop rbx) (pop rbp) (ret))))))

(defun nl-canvas-native-data--utf8-program ()
  "Turn the UTF-8 of N characters below 256 into N bytes.
Return 1 in rax when the source is anything else."
  (cl-flet ((p (name) (nl-canvas-native-data--p name)))
    `((push rbp) (mov rbp rdi)
      (mov rsi ,(p 'src)) (mov rdi ,(p 'dst))
      (mov r8 ,(p 'srclen)) (mov r9 ,(p 'n))
      (cmp r9 ,(p 'dstlen)) (jg :bad)
      (xor32 rcx rcx) (xor32 r10 r10)
      :char
      (cmp r10 r9) (jge :end)
      (cmp rcx r8) (jge :bad)
      (movzx8 rax (m rsi rcx 1)) (add rcx 1)
      (cmp rax 128) (jl :store)
      (cmp rax 194) (jl :bad)
      (cmp rax 195) (jg :bad)
      (cmp rcx r8) (jge :bad)
      (movzx8 rdx (m rsi rcx 1)) (add rcx 1)
      (cmp rdx 128) (jl :bad)
      (cmp rdx 191) (jg :bad)
      (and rax 3) (shl rax 6) (and rdx 63) (or rax rdx)
      :store
      (mov8 (m rdi r10 1) rax) (add r10 1) (jmp :char)
      :end
      (cmp rcx r8) (jnz :bad)
      (xor32 rax rax) (pop rbp) (ret)
      :bad
      (movabs rax 1) (pop rbp) (ret))))

(defun nl-canvas-native-data--mask-program ()
  "Write the coverage of the sorted edges into a mask of one byte a pixel.
The sweep is that of the paint kernel of `nl-canvas-native'; the columns are
kept within the old mask, and the bounds of the rows emitted are noted."
  (cl-flet ((p (name) (nl-canvas-native-data--p name)))
    `((push rbp) (push rbx) (push r12) (push r13)
      (mov rbp rdi)
      (mov rax ,(p 'top)) (mov ,(p 'row) rax)
      (xor32 rax rax) (mov ,(p 'nact) rax)
      :row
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
      ;; Coverage of the touched columns.
      (mov rax ,(p 'first)) (cmp rax ,(p 'right)) (jge :drop)
      (mov rbx rax)
      (mov rax ,(p 'last)) (add rax 1) (cmp rax ,(p 'right)) (jle :to-ok)
      (mov rax ,(p 'right))
      :to-ok (mov ,(p 'to) rax)
      ;; The bounds of what is written.
      (cmp rbx rax) (jge :noted)
      (cmp rbx ,(p 'minx)) (jge :minx-ok) (mov ,(p 'minx) rbx) :minx-ok
      (cmp rax ,(p 'maxx)) (jle :maxx-ok) (mov ,(p 'maxx) rax) :maxx-ok
      (mov rax ,(p 'row))
      (cmp rax ,(p 'miny)) (jge :miny-ok) (mov ,(p 'miny) rax) :miny-ok
      (add rax 1)
      (cmp rax ,(p 'maxy)) (jle :noted) (mov ,(p 'maxy) rax)
      :noted
      (xor32 r12 r12)
      (mov rsi ,(p 'row)) (imul rsi ,(p 'width)) (add rsi rbx)
      :column
      (cmp rbx ,(p 'last)) (jg :columns-done)
      (mov rdi ,(p 'delta)) (add r12 (m rdi rbx 8))
      (xor32 rcx rcx) (mov (m rdi rbx 8) rcx)
      (mov rdi ,(p 'area)) (mov rax (m rdi rbx 8)) (mov (m rdi rbx 8) rcx)
      (add rax r12)
      (cmp rbx ,(p 'to)) (jge :no-write)
      (cmp rsi ,(p 'n)) (jae :no-write)
      ;; rax * 255 / 1536
      (mov rdx rax) (shl rax 8) (sub rax rdx)
      (xor32 rdx rdx) (movabs r8 1536) (div r8)
      (mov rdi ,(p 'old)) (test rdi rdi) (jz :whole)
      (movzx8 rcx (m rdi rsi 1))
      (imul rax rcx) (add rax ,nl-canvas-native--rounding)
      ,@(nl-canvas-native--div255)
      :whole
      (mov rdi ,(p 'out)) (mov8 (m rdi rsi 1) rax)
      :no-write
      (add rsi 1) (add rbx 1) (jmp :column)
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

(defvar nl-canvas-native-data--code nil "Alist of kernel name and address.")

(defun nl-canvas-native-data--kernel (name)
  "The address of the kernel NAME, or nil when it cannot be assembled."
  (or (cdr (assq name nl-canvas-native-data--code))
      (condition-case nil
          (let ((address (nl-ndarray-packed--load
                          (nl-ndarray-packed--assemble
                           (funcall (intern (format "nl-canvas-native-data--%s-program"
                                                    name)))))))
            (push (cons name address) nl-canvas-native-data--code)
            address)
        (error nil))))

(defvar nl-canvas-native-data--buffers nil
  "Reused mappings: (NAME ADDRESS . BYTES).  They only grow.")

(defun nl-canvas-native-data--buffer (name bytes)
  "The address of the reused mapping NAME, at least BYTES long."
  (let ((entry (assq name nl-canvas-native-data--buffers)))
    (unless entry
      (setq entry (cons name (cons nil 0)))
      (push entry nl-canvas-native-data--buffers))
    (let ((buffer (cdr entry)))
      (when (> bytes (cdr buffer))
        (let ((size (* 65536 (/ (+ bytes 65535) 65536))))
          (when (car buffer)
            (nl-canvas-native--unmap (car buffer) (cdr buffer))
            (setcar buffer nil)
            (setcdr buffer 0))
          (setcar buffer (nl-canvas-native--map size))
          (setcdr buffer size)))
      (car buffer))))

(defun nl-canvas-native-data--params (&rest plist)
  "Write the named parameters of PLIST and return the parameter block."
  (let ((params (nl-canvas-native-data--buffer 'params 512)))
    (while plist
      (ptr-write-u64 params (* 8 (cl-position (pop plist)
                                              nl-canvas-native-data--slots))
                     (pop plist)))
    params))

(defun nl-canvas-native-data--call (kernel params)
  (setq nl-canvas-native-calls (1+ nl-canvas-native-calls))
  (ptr-call kernel params 0 0 0 0 0))

;;;; getImageData

(defvar nl-canvas-native-data-reads t
  "Non-nil reads image data from the mapping, and the canvas stays native.
Nil copies the picture back to Lisp, which counts towards the limit of an
attached canvas.")

(defun nl-canvas-native-data--read (canvas sx sy width height)
  "Return the image data of a rectangle of CANVAS, or nil for Lisp to do it.
WIDTH and HEIGHT are not negative."
  (let* ((state (nl-canvas--backend-data (nl-canvas--canvas-backend canvas)))
         ;; nl-canvas-image, which defines it, may not be loaded.
         (type (if (boundp 'nl-canvas-image-data-type)
                   nl-canvas-image-data-type
                 'vector))
         (w (nl-canvas--canvas-width canvas))
         (h (nl-canvas--canvas-height canvas)))
    (nl-canvas--check-size width height)
    (let ((addr (nl-canvas-native--addr state))
          (kernel (and nl-canvas-native-data-reads
                       (memq type '(string vector))
                       ;; Pixels only in Lisp are read there, with no copy.
                       (not (eq (nl-canvas-native--state-where state) 'lisp))
                       (<= (* 4 w h) (nl-canvas-native--state-bytes state))
                       (nl-canvas-native-data--kernel 'swizzle))))
      (when kernel
        (let* ((bytes (* 4 width height))
               (out (nl-canvas-native-data--buffer 'out bytes))
               (left (max 0 (- sx)))
               (right (min width (- w sx)))
               (top (max 0 (- sy)))
               (bottom (min height (- h sy)))
               (inside (and (< left right) (< top bottom))))
          (unless (and inside (= left 0) (= top 0)
                       (= right width) (= bottom height))
            (nl-canvas-native--fill-rect out (* width height)
                                         0 0 (* width height) 1 0))
          (when (or (not inside)
                    (= 0 (nl-canvas-native-data--call
                          kernel
                          (nl-canvas-native-data--params
                           'src addr 'srclen (* 4 w h) 'srcstride (* 4 w)
                           'srcoff (* 4 (+ (* (+ sy top) w) sx left))
                           'dst out 'dstlen bytes 'dststride (* 4 width)
                           'dstoff (* 4 (+ (* top width) left))
                           'cols (- right left) 'rows (- bottom top)))))
            (let ((data (ptr-read-bytes out bytes)))
              (nl-canvas--image-data-make
               :width width :height height
               :data (if (eq type 'string) data (vconcat data))))))))))

;;;; putImageData

(defun nl-canvas-native-data--store (string buffer at count)
  "Put the COUNT characters of STRING as bytes at AT of the mapping BUFFER.
Return nil when they are not all below 256."
  (let ((size (string-bytes string)))
    (and (= (length string) count)
         (cond
          ((= size count)
           (ptr-write-bytes (+ (nl-canvas-native-data--buffer
                                buffer (+ at count)) at)
                            string)
           t)
          ((multibyte-string-p string)
           (let ((utf (nl-canvas-native-data--buffer 'utf size))
                 (raw (nl-canvas-native-data--buffer buffer (+ at count)))
                 (kernel (nl-canvas-native-data--kernel 'utf8)))
             (when kernel
               (ptr-write-bytes utf string)
               (= 0 (nl-canvas-native-data--call
                     kernel
                     (nl-canvas-native-data--params
                      'src utf 'srclen size 'dst (+ raw at) 'dstlen count
                      'n count))))))))))

(defun nl-canvas-native-data--source (data width left top right bottom)
  "Put the pixels of DATA, WIDTH wide, needed for a rectangle into memory.
Return (ADDRESS LENGTH STRIDE OFFSET) of the rectangle LEFT TOP RIGHT BOTTOM,
or nil when DATA holds something else than bytes."
  (let ((n (length data))
        (row (* 4 (- right left)))
        (rows (- bottom top)))
    (condition-case nil
        (if (and (not (stringp data)) (< (* 2 row rows) n))
            ;; A small rectangle of a vector: only its rows are turned.
            (let* ((total (* row rows))
                   (raw (nl-canvas-native-data--buffer 'raw total))
                   (y 0))
              (while (and (< y rows)
                          (let ((o (* 4 (+ (* (+ top y) width) left))))
                            (nl-canvas-native-data--store
                             (concat (substring data o (+ o row)))
                             'raw (* y row) row)))
                (setq y (1+ y)))
              ;; The buffer may have moved while it grew.
              (setq raw (nl-canvas-native-data--buffer 'raw total))
              (and (= y rows) (list raw total row 0)))
          (and (nl-canvas-native-data--store
                (if (stringp data) data (concat data)) 'raw 0 n)
               (list (nl-canvas-native-data--buffer 'raw n) n (* 4 width)
                     (* 4 (+ (* top width) left)))))
      ;; A value `concat' refuses: Lisp says what is wrong with it.
      (error nil))))

(defun nl-canvas-native-data--write (canvas data width left top right bottom dx dy)
  "Copy the rectangle LEFT TOP RIGHT BOTTOM of DATA to CANVAS at DX, DY.
DATA is WIDTH pixels wide.  The rectangle is already inside the image and,
moved by DX, DY, inside the canvas.  Return nil for Lisp to do it."
  (let* ((state (nl-canvas--backend-data (nl-canvas--canvas-backend canvas)))
         (w (nl-canvas--canvas-width canvas))
         (h (nl-canvas--canvas-height canvas))
         (cols (- right left))
         (rows (- bottom top)))
    (cond
     ((not (and (nl-canvas-native--state-addr state)
                (or (vectorp data) (stringp data))
                (<= (* 4 w h) (nl-canvas-native--state-bytes state))))
      nil)
     ((not (and (> cols 0) (> rows 0))) t)
     ((not (and (>= left 0) (>= top 0) (<= right width)
                (<= (* 4 width bottom) (length data))
                (>= (+ left dx) 0) (>= (+ top dy) 0)
                (<= (+ right dx) w) (<= (+ bottom dy) h)))
      nil)
     (t
      (let ((kernel (nl-canvas-native-data--kernel 'swizzle))
            (source nil))
        (when (and kernel
                   (setq source (nl-canvas-native-data--source
                                 data width left top right bottom)))
          ;; What is not replaced must be in the mapping.
          (unless (and (= cols w) (= rows h))
            (nl-canvas-native--upload canvas state))
          (setf (nl-canvas-native--state-where state) 'native)
          (= 0 (nl-canvas-native-data--call
                kernel
                (nl-canvas-native-data--params
                 'src (nth 0 source) 'srclen (nth 1 source)
                 'srcstride (nth 2 source) 'srcoff (nth 3 source)
                 'dst (nl-canvas-native--state-addr state) 'dstlen (* 4 w h)
                 'dststride (* 4 w)
                 'dstoff (* 4 (+ (* (+ top dy) w) left dx))
                 'cols cols 'rows rows)))))))))

;;;; Clip masks

(defvar nl-canvas-native-data--spare nil
  "(ADDRESS . BYTES) of a mask mapping nobody uses, or nil.")

(defun nl-canvas-native-data--mask-memory (n)
  "A mapping of zeros for a mask of N bytes: (ADDRESS . BYTES)."
  ;; The paint kernels read four bytes at a time.
  (let ((size (* 4096 (/ (+ n 4 4095) 4096)))
        (spare nl-canvas-native-data--spare))
    (setq nl-canvas-native-data--spare nil)
    (cond
     ((and spare (= (cdr spare) size))
      (nl-canvas-native--fill-rect (car spare) (/ size 4) 0 0 (/ size 4) 1 0)
      spare)
     (t
      (when spare (nl-canvas-native--unmap (car spare) (cdr spare)))
      (cons (nl-canvas-native--map size) size)))))

(defun nl-canvas-native-data--remember (mask memory)
  "Keep MEMORY as the bytes of MASK, as `nl-canvas-native--mask' would."
  (push (cons mask memory) nl-canvas-native--masks)
  (let ((old (nth nl-canvas-native--masks-kept nl-canvas-native--masks)))
    (when old
      (when nl-canvas-native-data--spare
        (nl-canvas-native--unmap (car nl-canvas-native-data--spare)
                                 (cdr nl-canvas-native-data--spare)))
      (setq nl-canvas-native-data--spare (cdr old))
      (setcdr (nthcdr (1- nl-canvas-native--masks-kept) nl-canvas-native--masks)
              nil))))

(defun nl-canvas-native-data--rect-p (bounds width height)
  "Non-nil when BOUNDS is a rectangle of integers inside WIDTH by HEIGHT."
  (and (vectorp bounds) (= (length bounds) 4)
       (integerp (aref bounds 0)) (integerp (aref bounds 1))
       (integerp (aref bounds 2)) (integerp (aref bounds 3))
       (<= 0 (aref bounds 0) width) (<= 0 (aref bounds 2) width)
       (<= 0 (aref bounds 1) height) (<= 0 (aref bounds 3) height)))

(defun nl-canvas-native-data--rect-clip (canvas st old rect bounds)
  "Let `nl-canvas--clip-rect' clip to RECT, then hand its mask over as bytes.
Its rows are mostly the same vector, so this is far quicker than reading the
whole mask when something is drawn through it."
  (let ((width (nl-canvas--canvas-width canvas))
        (height (nl-canvas--canvas-height canvas)))
    (nl-canvas--clip-rect st old rect bounds width height)
    (let* ((mask (nl-canvas--state-mask st))
           (rows (and mask (not (eq mask old))
                      (car (gethash mask nl-canvas--mask-shapes)))))
      (when (and rows (nl-canvas-native-data--mapped-p canvas))
        (let ((memory (nl-canvas-native-data--mask-memory (* width height)))
              (done (make-hash-table :test 'eq))
              (ok t)
              (y 0))
          (while (and ok (< y height))
            (let* ((row (aref rows y))
                   (bytes (gethash row done)))
              (unless bytes
                (when (nl-canvas-native-data--store (concat row) 'raw 0 width)
                  (setq bytes (ptr-read-bytes
                               (nl-canvas-native-data--buffer 'raw width) width))
                  (puthash row bytes done)))
              (if bytes
                  (ptr-write-bytes (+ (car memory) (* y width)) bytes)
                (setq ok nil)))
            (setq y (1+ y)))
          (if ok
              (nl-canvas-native-data--remember mask memory)
            (nl-canvas-native--unmap (car memory) (cdr memory))))))
    t))

(defun nl-canvas-native-data--clip (canvas st old polygons evenodd bounds rect)
  "Set the clip of the state ST to POLYGONS within the mask OLD and BOUNDS.
RECT is the upright rectangle they are, or nil.  Do what
`nl-canvas--clip-rect' or `nl-canvas--clip-raster' does and return non-nil,
or return nil."
  (if rect
      (nl-canvas-native-data--rect-clip canvas st old rect bounds)
    (nl-canvas-native-data--raster-clip canvas st old polygons evenodd bounds)))

(defun nl-canvas-native-data--raster-clip (canvas st old polygons evenodd bounds)
  "Do what `nl-canvas--clip-raster' does in machine code and return non-nil."
  (let* ((width (nl-canvas--canvas-width canvas))
         (height (nl-canvas--canvas-height canvas))
         (n (* width height)))
    (when (and (= nl-canvas--samples 6)
               (< width 32767) (<= n 16777216)
               (nl-canvas-native-data--mapped-p canvas)
               (nl-canvas-native-data--rect-p bounds width height)
               (or (not old) (= (length old) n))
               (nl-canvas-native--ready-p 'edges))
      (let ((kernel (nl-canvas-native-data--kernel 'mask))
            (left (aref bounds 0)) (top (aref bounds 1))
            (right (aref bounds 2)) (bottom (aref bounds 3))
            (sorted t))
        (when kernel
          (when (and (< left right) (< top bottom))
            (nl-canvas-native--outline-reset)
            (nl-canvas-native--outline-add polygons)
            (setq sorted (nl-canvas-native--edges top bottom)))
          (when sorted
            (let* ((memory (nl-canvas-native-data--mask-memory n))
                   (found (vector width height 0 0)))
              (when (and (consp sorted) (> (nth 2 sorted) 0))
                (let* ((edges (nth 2 sorted))
                       (first (nth 4 sorted))
                       (active (+ first (* 40 edges)))
                       (columns (nl-canvas-native--column-memory right))
                       (old-address (if old (nl-canvas-native--mask old) 0))
                       (params (nl-canvas-native-data--params
                                'width width 'left left 'top (nth 0 sorted)
                                'right right 'bottom (nth 1 sorted)
                                'evenodd (if evenodd 1 0)
                                'counts (nth 3 sorted) 'edgep first
                                'active active 'cross (+ active (* 8 edges))
                                'delta (car columns)
                                'area (+ (car columns) (* 8 (cdr columns)))
                                'low (* left 256) 'high (* right 256)
                                'old old-address 'out (car memory) 'n n
                                'minx width 'miny height 'maxx 0 'maxy 0)))
                  (nl-canvas-native-data--call kernel params)
                  (let ((i 0))
                    (dolist (slot '(minx miny maxx maxy))
                      (aset found i (ptr-read-u64
                                     params
                                     (* 8 (cl-position
                                           slot nl-canvas-native-data--slots))))
                      (setq i (1+ i))))))
              (let ((mask (ptr-read-bytes (car memory) n)))
                (nl-canvas-native-data--remember mask memory)
                (setf (nl-canvas--state-mask st) mask)
                (setf (nl-canvas--state-bounds st)
                      (if (< (aref found 0) (aref found 2))
                          found
                        (vector 0 0 0 0)))
                t))))))))

(defun nl-canvas-native-data--mapped-p (canvas)
  "Non-nil when CANVAS still has its mapping."
  (nl-canvas-native--state-addr
   (nl-canvas--backend-data (nl-canvas--canvas-backend canvas))))

(provide 'nl-canvas-native-data)
;;; nl-canvas-native-data.el ends here
