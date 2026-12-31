;;; nl-webgl-gpu.el --- nl-webgl drawing on the GPU -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; (nl-webgl-gpu-attach GL) makes the context GL draw through the Vulkan
;; server of nelisp-gpu.  It returns GL, or nil after one message when there
;; is no server program, no Vulkan or no suitable device; the CPU then draws
;; as before.  Set `nl-webgl-gpu-auto-attach' to attach every new context,
;; which is how pages in JavaScript get the GPU.
;;
;; Draw calls are collected and submitted in one batch when pixels are needed,
;; when the target changes, at a limit, or when a frame is shown.  What the
;; GPU cannot do is left to the CPU after the objects involved have been read
;; back; `nl-webgl-gpu-statistics' counts that by reason.
;;
;; The Lisp vectors stay the CPU's form.  Colour, depth and stencil of each
;; target are each current in Lisp, on the GPU or on both sides.  All images,
;; the drawing buffer too, hold the bottom row first and are drawn with a
;; viewport that is not flipped: ties on pixel centres then fall as in a
;; browser.  The Lisp vectors and pictures of the drawing buffer hold the top
;; row first, so its rows are reversed on the way.
;;
;; A 4-sample depth buffer cannot be copied out of Vulkan, so a later draw on
;; the CPU would miss it.  The drawing buffer of an antialiased context with a
;; depth or stencil buffer therefore stays on the CPU from its first draw.
;; Ask for `:antialias nil' to have it drawn by the GPU.

;;; Code:

(require 'cl-lib)
(require 'nl-webgl)
(require 'nl-webgl-backend)

(defvar nl-webgl-webgl2-gpu-functions)
(require 'nl-glsl)
(require 'nl-glsl-spirv)
(require 'nelisp-gpu-draw)

(defvar nl-webgl-gpu-auto-attach nil
  "Non-nil to attach the GPU back end to every new context.")

(defvar nl-webgl-gpu-draw-limit 1000
  "Draw calls collected before a batch is submitted.")

(defvar nl-webgl-gpu-fallbacks (make-hash-table :test 'equal)
  "Reason to the number of fallbacks in all contexts.")

(defvar nl-webgl-gpu-total-draws 0 "Draw calls given to the GPU in all contexts.")

(defvar nl-webgl-gpu--complained nil "Non-nil after the message of failure.")

(cl-defstruct (nl-webgl-gpu--context (:constructor nl-webgl-gpu--context-make)
                                     (:copier nil))
  gl server
  dead                                  ; the server is gone
  msaa                                  ; non-nil when samples can be moved
  drawing                               ; store of the drawing buffer
  stores                                ; texture or renderbuffer -> store
  buffers                               ; buffer -> alist of (KEY . HANDLE)
  programs                              ; linked program -> entry or `no'
  pipelines samplers constants
  batch                                 ; pending `nl-webgl-gpu--batch'
  garbage                               ; thunks to run after the next flush
  (fallbacks (make-hash-table :test 'equal))
  (batches 0) (draws 0)
  trips                     ; alist of reason to (FRAME . FRAMES-IN-A-ROW)
  (frame 0)                 ; frames ended so far
  )

(cl-defstruct (nl-webgl-gpu--store (:constructor nl-webgl-gpu--store-make)
                                   (:copier nil))
  "The GPU side of one target or texture.
COLOR, DEPTH and STENCIL tell which side is current: `cpu', `gpu' or `both'."
  object image dimage levels format samples
  (color 'cpu) (depth 'cpu) (stencil 'cpu)
  written                               ; list of (FACE . LEVEL) drawn on the GPU
  shadow                                ; depth planes as the GPU holds them
  size                                  ; (WIDTH . HEIGHT) of a depth texture
  dobject)                              ; depth renderbuffer of a 4-sample pair

(cl-defstruct (nl-webgl-gpu--batch (:constructor nl-webgl-gpu--batch-make)
                                   (:copier nil))
  color depth level face clear draws (count 0))

;;;; Failure.

(defun nl-webgl-gpu--complain (why)
  "Say once that the GPU is not used because of WHY."
  (unless nl-webgl-gpu--complained
    (setq nl-webgl-gpu--complained t)
    (message "nl-webgl-gpu: drawing on the CPU (%s)" why)))

(defun nl-webgl-gpu--alive (c)
  "Return non-nil when the server of context C still runs."
  (and (not (nl-webgl-gpu--context-dead c))
       (or (and (eq (nl-webgl-gpu--context-server c) nelisp-gpu--server-proc)
                (nelisp-gpu-server-up-p))
           (progn (nl-webgl-gpu--die c "the server has gone") nil))))

(defun nl-webgl-gpu--die (c why)
  "Give up the GPU for context C because of WHY."
  (unless (nl-webgl-gpu--context-dead c)
    (setf (nl-webgl-gpu--context-dead c) t
          (nl-webgl-gpu--context-batch c) nil
          (nl-webgl-gpu--context-garbage c) nil)
    (nl-webgl-gpu--count c "server lost")
    (message "nl-webgl-gpu: server lost, continuing on the CPU (%s)" why)))

(defmacro nl-webgl-gpu--guard (c &rest body)
  "Run BODY for context C; when the server fails, give it up and return nil."
  (declare (indent 1))
  `(and (nl-webgl-gpu--alive ,c)
        (condition-case err
            (progn ,@body)
          (error (nl-webgl-gpu--die ,c (error-message-string err)) nil))))

(defun nl-webgl-gpu--count (c reason)
  "Count a fallback of context C for REASON."
  (let ((table (nl-webgl-gpu--context-fallbacks c)))
    (puthash reason (1+ (gethash reason table 0)) table)
    (puthash reason (1+ (gethash reason nl-webgl-gpu-fallbacks 0))
             nl-webgl-gpu-fallbacks)))

(defun nl-webgl-gpu-report ()
  "Return a line with the draws and fallbacks of all contexts."
  (let ((out nil))
    (maphash (lambda (k v) (push (format "%s: %d" k v) out)) nl-webgl-gpu-fallbacks)
    (format "nl-webgl-gpu: %d draws; fallbacks: %s" nl-webgl-gpu-total-draws
            (if out (mapconcat #'identity out ", ") "none"))))

;;;; Encoding.

(defvar nl-webgl-gpu--floats (make-hash-table :test 'eql)
  "Float to its 4 bytes.")

(defun nl-webgl-gpu--float-bytes (x)
  "Return the 4 bytes of the float X."
  (or (gethash x nl-webgl-gpu--floats)
      (progn
        (when (> (hash-table-count nl-webgl-gpu--floats) 30000)
          (clrhash nl-webgl-gpu--floats))
        (puthash x (nelisp-gpu--floats-bytes (list (vector x)))
                 nl-webgl-gpu--floats))))

(defun nl-webgl-gpu--bytes (vector)
  "Return the unibyte string of the byte values in VECTOR."
  (let* ((n (length vector))
         (s (make-string n 0))
         (i 0))
    (while (< i n)
      (aset s i (aref vector i))
      (setq i (1+ i)))
    s))

(defun nl-webgl-gpu--rgba (texels)
  "Return the RGBA bytes of the packed TEXELS."
  (let* ((n (length texels))
         (s (make-string (* 4 n) 0))
         (i 0) (j 0))
    (while (< i n)
      (let ((p (aref texels i)))
        (aset s j (logand (ash p -24) 255))
        (aset s (+ j 1) (logand (ash p -16) 255))
        (aset s (+ j 2) (logand (ash p -8) 255))
        (aset s (+ j 3) (logand p 255)))
      (setq i (1+ i) j (+ j 4)))
    s))

(defun nl-webgl-gpu--float-texels (texels)
  "Return the bytes of the float TEXELS, a vector of vectors of 4."
  (mapconcat (lambda (texel)
               (mapconcat #'nl-webgl-gpu--float-bytes texel ""))
             texels ""))

(defun nl-webgl-gpu--word (s i)
  "Return the little-endian word at byte I of S."
  (logior (aref s i) (ash (aref s (+ i 1)) 8)
          (ash (aref s (+ i 2)) 16) (ash (aref s (+ i 3)) 24)))

(defun nl-webgl-gpu--decode-float (bits)
  "Return the float of the 32 BITS."
  (let ((sign (if (= 0 (ash bits -31)) 1.0 -1.0))
        (e (logand (ash bits -23) 255))
        (m (logand bits #x7fffff)))
    (cond ((= e 255) (if (= m 0) (* sign 1.0e+INF) 0.0e+NaN))
          ((= e 0) (* sign (ldexp (float m) -149)))
          (t (* sign (ldexp (float (+ m #x800000)) (- e 150)))))))

(defun nl-webgl-gpu--reverse-rows (s height)
  "Return the string S of HEIGHT rows with the last row first.
Bytes after the rows are dropped."
  (let ((stride (/ (length s) height))
        (rows nil))
    (dotimes (y height)
      (push (substring s (* y stride) (* (1+ y) stride)) rows))
    (apply #'concat rows)))

;;;; Objects on the server.

(defun nl-webgl-gpu--later (c function &rest args)
  "Have context C call FUNCTION with ARGS after the next flush."
  (push (cons function args) (nl-webgl-gpu--context-garbage c)))

(defun nl-webgl-gpu--upload (bytes)
  "Return the handle of a resident buffer holding BYTES."
  (nelisp-gpu-server-upload-bytes-file
   (if (= 0 (% (length bytes) 4)) bytes
     (concat bytes (make-string (- 4 (% (length bytes) 4)) 0)))))

(defun nl-webgl-gpu--sampler (c &rest key)
  "Return the sampler of context C described by KEY."
  (or (gethash key (nl-webgl-gpu--context-samplers c))
      (puthash key (apply #'nelisp-gpu-draw-sampler key)
               (nl-webgl-gpu--context-samplers c))))

;;;; Batches.

(defun nl-webgl-gpu--flush (c)
  "Submit what context C has collected."
  (let ((b (nl-webgl-gpu--context-batch c)))
    (when b
      (setf (nl-webgl-gpu--context-batch c) nil)
      (cl-incf (nl-webgl-gpu--context-batches c))
      (apply #'nelisp-gpu-draw-batch
             (nl-webgl-gpu--batch-color b)
             (nreverse (nl-webgl-gpu--batch-draws b))
             :depth (nl-webgl-gpu--batch-depth b)
             :level (nl-webgl-gpu--batch-level b)
             :face (nl-webgl-gpu--batch-face b)
             :no-flip t
             (nl-webgl-gpu--batch-clear b)))
    (let ((garbage (nl-webgl-gpu--context-garbage c)))
      (setf (nl-webgl-gpu--context-garbage c) nil)
      (dolist (g garbage) (apply (car g) (cdr g))))))

(defun nl-webgl-gpu--batch-for (c place)
  "Return the pending batch of context C for PLACE, starting one if needed.
PLACE is (COLOR-IMAGE DEPTH-IMAGE LEVEL FACE)."
  (let ((b (nl-webgl-gpu--context-batch c)))
    (if (and b
             (eq (nl-webgl-gpu--batch-color b) (nth 0 place))
             (eq (nl-webgl-gpu--batch-depth b) (nth 1 place))
             (= (nl-webgl-gpu--batch-level b) (nth 2 place))
             (= (nl-webgl-gpu--batch-face b) (nth 3 place)))
        b
      (nl-webgl-gpu--flush c)
      (setf (nl-webgl-gpu--context-batch c)
            (nl-webgl-gpu--batch-make
             :color (nth 0 place) :depth (nth 1 place) :level (nth 2 place)
             :face (nth 3 place))))))

(defun nl-webgl-gpu--batch-clearing (c place clear)
  "Add the CLEAR arguments of `nelisp-gpu-draw-batch' for PLACE to context C."
  (let ((b (nl-webgl-gpu--batch-for c place)))
    (when (or (nl-webgl-gpu--batch-draws b)
              (let ((old (nl-webgl-gpu--batch-clear b)))
                (and old (not (and (equal (plist-get old :rect)
                                          (plist-get clear :rect))
                                   (eql (plist-get old :color-mask)
                                        (plist-get clear :color-mask))
                                   (eql (plist-get old :stencil-mask)
                                        (plist-get clear :stencil-mask)))))))
      (nl-webgl-gpu--flush c)
      (setq b (nl-webgl-gpu--batch-for c place)))
    (let ((merged (nl-webgl-gpu--batch-clear b))
          (rest clear))
      (while rest
        (setq merged (plist-put merged (car rest) (cadr rest))
              rest (cddr rest)))
      (setf (nl-webgl-gpu--batch-clear b) merged))))

;;;; Stores and the two directions of copying.

(defun nl-webgl-gpu--level (object face level)
  "Return the [W H FORMAT TYPE TEXELS] of the texture OBJECT, or nil."
  (aref (aref (nl-webgl--texture-faces object) face) level))

(defun nl-webgl-gpu--free-store (c store)
  "Free the images of STORE after the next flush of context C."
  (dolist (image (list (nl-webgl-gpu--store-image store)
                       (nl-webgl-gpu--store-dimage store)))
    (when image (nl-webgl-gpu--later c #'nelisp-gpu-draw-free-image image))))

(defun nl-webgl-gpu--drawing (c)
  "Return the store of the drawing buffer of context C."
  ;; A resized canvas needs new images.
  (let ((old (nl-webgl-gpu--context-drawing c))
        (gl (nl-webgl-gpu--context-gl c)))
    (when (and old
               (let ((image (nl-webgl-gpu--store-image old)))
                 (not (and (= (nelisp-gpu-draw-image-width image)
                              (nl-webgl--context-width gl))
                           (= (nelisp-gpu-draw-image-height image)
                              (nl-webgl--context-height gl))))))
      (nl-webgl-gpu--free-store c old)
      (setf (nl-webgl-gpu--context-drawing c) nil)))
  (or (nl-webgl-gpu--context-drawing c)
      (let* ((gl (nl-webgl-gpu--context-gl c))
             (w (nl-webgl--context-width gl))
             (h (nl-webgl--context-height gl))
             (samples (if (nl-webgl--context-samples gl) 4 1)))
        (setf (nl-webgl-gpu--context-drawing c)
              (nl-webgl-gpu--store-make
               :object 'drawing-buffer :samples samples :levels 1 :format 'rgba8
               :image (nelisp-gpu-draw-image w h :samples samples)
               :dimage (and (or (nl-webgl--context-depth gl)
                                (nl-webgl--context-stencil gl)
                                ;; Samples are moved as colour, depth pairs.
                                (and (= samples 4) (nl-webgl-gpu--context-msaa c)))
                            (nelisp-gpu-draw-image w h :kind 'depth
                                                   :samples samples)))))))

(defun nl-webgl-gpu--uniform-p (vector)
  "Return non-nil when all elements of VECTOR are equal."
  (let ((i (1- (length vector)))
        (first (aref vector 0)))
    (while (and (> i 0) (eql (aref vector i) first))
      (setq i (1- i)))
    (<= i 0)))

(defun nl-webgl-gpu--planes (gl index)
  "Return the list of Lisp planes INDEX (0 colour, 1 depth, 2 stencil) of GL."
  (let ((samples (nl-webgl--context-samples gl)))
    (if samples
        (mapcar (lambda (k) (aref (aref samples k) index)) '(0 1 2 3))
      (list (pcase index
              (0 (nl-webgl--context-color gl))
              (1 (nl-webgl--context-depth gl))
              (_ (nl-webgl--context-stencil gl)))))))

(defun nl-webgl-gpu--uniform-planes (planes)
  "Return the value all elements of all PLANES have, or nil."
  (let ((value (aref (car planes) 0)))
    (and (cl-every (lambda (p) (and (eql (aref p 0) value)
                                    (nl-webgl-gpu--uniform-p p)))
                   planes)
         value)))

(defun nl-webgl-gpu--clear-color (packed)
  "Return the (R G B A) of the PACKED pixel."
  (list (/ (logand (ash packed -24) 255) 255.0)
        (/ (logand (ash packed -16) 255) 255.0)
        (/ (logand (ash packed -8) 255) 255.0)
        (/ (logand packed 255) 255.0)))

(defconst nl-webgl-gpu--restore-vertex
  "attribute vec2 p; varying vec2 v;
void main() { v = p * 0.5 + 0.5; gl_Position = vec4(p, 0.0, 1.0); }")

(defconst nl-webgl-gpu--restore-fragment
  "precision mediump float; uniform sampler2D s; varying vec2 v;
void main() { gl_FragColor = texture2D(s, v); }")

(defun nl-webgl-gpu--restore (c store pixels)
  "Put the packed PIXELS into the multisampled colour image of STORE."
  (let* ((image (nl-webgl-gpu--store-image store))
         (w (nelisp-gpu-draw-image-width image))
         (h (nelisp-gpu-draw-image-height image))
         (texture (nelisp-gpu-draw-image w h :kind 'texture))
         (spirv (nl-glsl-spirv (nl-glsl-compile nl-webgl-gpu--restore-vertex
                                                nl-webgl-gpu--restore-fragment)))
         (triangle (nl-webgl-gpu--upload
                    (mapconcat #'nl-webgl-gpu--float-bytes
                               [-1.0 -1.0 3.0 -1.0 -1.0 3.0] "")))
         (pipeline (nelisp-gpu-draw-pipeline
                    (plist-get spirv :vertex) (plist-get spirv :fragment)
                    :samples 4 :depth-buffer (and (nl-webgl-gpu--store-dimage store) t)
                    :bindings '((8)) :attributes '((0 0 float2 0)))))
    (nl-webgl-gpu--flush c)
    (nelisp-gpu-draw-write
     texture (nl-webgl-gpu--reverse-rows (nl-webgl-gpu--rgba pixels) h) 0 0 w h)
    (nelisp-gpu-draw-batch
     image (list (list :pipeline pipeline :count 3
                       :buffers (list (cons triangle 0))
                       :textures (list (list 0 texture
                                             (nl-webgl-gpu--sampler c)))))
     :depth (nl-webgl-gpu--store-dimage store) :no-flip t)
    (nelisp-gpu-draw-free-image texture)
    (nelisp-gpu-draw-free-pipeline pipeline)
    (nelisp-gpu-server-free triangle)))

(defun nl-webgl-gpu--scale-depth (vector from to)
  "Return the bytes of the depths of VECTOR, with maximum FROM, scaled to TO."
  (let* ((n (length vector))
         (s (make-string (* 4 n) 0))
         (i 0))
    (while (< i n)
      (let ((d (aref vector i))
            (j (* 4 i)))
        (unless (= from to) (setq d (/ (+ (* d to) (/ from 2)) from)))
        (aset s j (logand d 255))
        (aset s (+ j 1) (logand (ash d -8) 255))
        (aset s (+ j 2) (logand (ash d -16) 255)))
      (setq i (1+ i)))
    s))

(defun nl-webgl-gpu--multisampled-p (c store)
  "Return non-nil when STORE holds samples that context C can move."
  (and (= (nl-webgl-gpu--store-samples store) 4)
       (nl-webgl-gpu--context-msaa c)))

(defun nl-webgl-gpu--sample-info (c store)
  "Describe the four samples of STORE of context C.
Return (WIDTH HEIGHT PLANES DEPTH STENCIL TOP-ROW-FIRST), PLANES a vector of
[COLOR DEPTH STENCIL] per sample."
  (let ((object (nl-webgl-gpu--store-object store))
        (gl (nl-webgl-gpu--context-gl c)))
    (if (eq object 'drawing-buffer)
        (list (nl-webgl--context-width gl) (nl-webgl--context-height gl)
              (nl-webgl--context-samples gl)
              (nl-webgl--context-depth gl) (nl-webgl--context-stencil gl) t)
      (let* ((image (nl-webgl-gpu--store-image store))
             (rb (nl-webgl-gpu--store-dobject store))
             (color (plist-get (nl-webgl--renderbuffer-es3 object) :planes))
             (other (and rb (plist-get (nl-webgl--renderbuffer-es3 rb) :planes)))
             (planes (vconcat (mapcar (lambda (k)
                                        (vector (aref (aref color k) 0)
                                                (and other (aref (aref other k) 1))
                                                (and other (aref (aref other k) 2))))
                                      '(0 1 2 3)))))
        (list (nelisp-gpu-draw-image-width image)
              (nelisp-gpu-draw-image-height image) planes
              (aref (aref planes 0) 1) (aref (aref planes 0) 2) nil)))))

(defun nl-webgl-gpu--depth-planes (c store)
  "Return copies of the four depth planes of STORE of context C, or nil."
  (pcase-let ((`(,_ ,_ ,planes ,depth . ,_) (nl-webgl-gpu--sample-info c store)))
    (and depth (mapcar (lambda (k) (copy-sequence (aref (aref planes k) 1)))
                       '(0 1 2 3)))))

(defun nl-webgl-gpu--drop-pair (c key store)
  "Take back and free the 4-sample STORE of context C, filed under KEY."
  (nl-webgl-gpu--take-back c store)
  (nl-webgl-gpu--free-store c store)
  (remhash key (nl-webgl-gpu--context-stores c)))

(defun nl-webgl-gpu--pair (c color depth)
  "Return the store of the 4-sample renderbuffers COLOR and DEPTH, or nil."
  (let ((table (nl-webgl-gpu--context-stores c))
        (w (nl-webgl--renderbuffer-width color))
        (h (nl-webgl--renderbuffer-height color))
        found)
    (maphash (lambda (key s)
               (when (and (nl-webgl--renderbuffer-p key)
                          (= (nl-webgl-gpu--store-samples s) 4)
                          (or (eq key color)
                              (and depth (eq (nl-webgl-gpu--store-dobject s) depth))))
                 (if (and (eq key color) (eq (nl-webgl-gpu--store-dobject s) depth))
                     (setq found s)
                   (nl-webgl-gpu--drop-pair c key s))))
             table)
    (or found
        (puthash color
                 (nl-webgl-gpu--store-make
                  :object color :dobject depth :samples 4
                  :image (nelisp-gpu-draw-image w h :samples 4)
                  :dimage (nelisp-gpu-draw-image w h :kind 'depth :samples 4))
                 table))))

(defun nl-webgl-gpu--discard-pair (c object)
  "Forget what the GPU holds of the replaced renderbuffer OBJECT in context C."
  (maphash (lambda (key s)
             (when (= (nl-webgl-gpu--store-samples s) 4)
               (cond ((eq key object)
                      (setf (nl-webgl-gpu--store-color s) 'cpu)
                      (nl-webgl-gpu--drop-pair c key s))
                     ((eq (nl-webgl-gpu--store-dobject s) object)
                      (setf (nl-webgl-gpu--store-depth s) 'cpu
                            (nl-webgl-gpu--store-stencil s) 'cpu)
                      (nl-webgl-gpu--drop-pair c key s)))))
           (nl-webgl-gpu--context-stores c)))

(defun nl-webgl-gpu--blit (c mask src dst)
  "Resolve on the GPU in context C the blit of MASK from SRC to DST."
  (let* ((gl (nl-webgl-gpu--context-gl c))
         (state (nl-webgl--context-es3 gl))
         (from (nl-webgl2--state-read-framebuffer state))
         (to (nl-webgl--context-framebuffer gl))
         (source (and from (nl-webgl2--color from 0)))
         (store (and source (gethash (aref source 0)
                                     (nl-webgl-gpu--context-stores c)))))
    (when (and store to (= (nl-webgl-gpu--store-samples store) 4)
               (not (eq (nl-webgl-gpu--store-color store) 'cpu))
               (eql (nl-webgl2--state-read-buffer state) nl-webgl-BACK)
               (equal src dst)
               (not (nl-webgl-is-enabled gl nl-webgl-SCISSOR_TEST))
               (equal (nl-webgl2--pass-list gl) '(0))
               (/= 0 (logand mask nl-webgl-COLOR_BUFFER_BIT))
               (or (= mask nl-webgl-COLOR_BUFFER_BIT)
                   (not (or (nl-webgl--framebuffer-depth to)
                            (nl-webgl--framebuffer-stencil to)
                            (nl-webgl--framebuffer-depth-stencil to)))))
      (let* ((color (nl-webgl2--color to 0))
             (object (aref color 0))
             (level (and (nl-webgl--texture-p object)
                         (eql (aref color 1) nl-webgl-TEXTURE_2D)
                         (nl-webgl-gpu--level object 0 (aref color 2))))
             (image (nl-webgl-gpu--store-image store)))
        (pcase-let ((`(,x0 ,y0 ,x1 ,y1) src))
          (when (and level (> (length level) 7)
                     (memql (aref level 7) (list nl-webgl-RGBA nl-webgl-RGBA8))
                     (<= 0 x0) (< x0 x1) (<= 0 y0) (< y0 y1)
                     (<= x1 (min (aref level 0) (nelisp-gpu-draw-image-width image)))
                     (<= y1 (min (aref level 1) (nelisp-gpu-draw-image-height image))))
            (let* ((n (aref color 2))
                   (old (gethash object (nl-webgl-gpu--context-stores c)))
                   (texture (nl-webgl-gpu--texture-store
                             c object (max (1+ n)
                                           (if old (nl-webgl-gpu--store-levels old) 1))
                             'rgba8)))
              (when (eq (nl-webgl-gpu--store-color texture) 'cpu)
                (nl-webgl-gpu--write-texture c texture))
              (nl-webgl-gpu--flush c)
              (nelisp-gpu-draw-resolve image (nl-webgl-gpu--store-image texture)
                                       x0 y0 (- x1 x0) (- y1 y0) n)
              (setf (nl-webgl-gpu--store-color texture) 'gpu)
              (unless (member (cons 0 n) (nl-webgl-gpu--store-written texture))
                (push (cons 0 n) (nl-webgl-gpu--store-written texture)))
              t)))))))

(defun nl-webgl-gpu--read-samples (c store)
  "Bring the Lisp samples of the drawing buffer STORE up to date.
Each of colour, depth and stencil is read only when the GPU wrote it."
  (let ((color (eq (nl-webgl-gpu--store-color store) 'gpu))
        (depth (eq (nl-webgl-gpu--store-depth store) 'gpu))
        (stencil (eq (nl-webgl-gpu--store-stencil store) 'gpu)))
    (when (or color depth stencil)
      (nl-webgl-gpu--flush c)
      (pcase-let* ((gl (nl-webgl-gpu--context-gl c))
             (`(,w ,h ,planes ,has-depth ,has-stencil ,top)
              (nl-webgl-gpu--sample-info c store))
             (words (* w h 12))
             (buffer (nelisp-gpu-server-alloc words))
             (bytes nil))
        (nelisp-gpu-draw-ms-copy (nl-webgl-gpu--store-image store)
                                 (nl-webgl-gpu--store-dimage store) buffer)
        (setq bytes (nelisp-gpu-server-read-file buffer 0 words))
        (nelisp-gpu-server-free buffer)
        (dotimes (s 4)
          (let ((cp (and color (aref (aref planes s) 0)))
                (dp (and depth has-depth (aref (aref planes s) 1)))
                (sp (and stencil has-stencil
                         (aref (aref planes s) 2))))
            ;; Image rows run upwards, as those of depth and stencil planes
            ;; do; the rows of a colour plane run downwards.
            (dotimes (y h)
              (let ((i (* (if top (- h 1 y) y) w))
                    (k (* y w))
                    (j (* 12 (+ s (* 4 y w)))))
                (dotimes (_ w)
                  (when cp
                    (aset cp i (logior (ash (aref bytes j) 24)
                                       (ash (aref bytes (+ j 1)) 16)
                                       (ash (aref bytes (+ j 2)) 8)
                                       (aref bytes (+ j 3)))))
                  (when dp
                    (aset dp k (logior (aref bytes (+ j 4))
                                       (ash (aref bytes (+ j 5)) 8)
                                       (ash (aref bytes (+ j 6)) 16))))
                  (when sp (aset sp k (aref bytes (+ j 8))))
                  (setq i (1+ i) k (1+ k) j (+ j 48)))))))
        (when color
          (when top (setf (nl-webgl--context-unresolved gl) t))
          (setf (nl-webgl-gpu--store-color store) 'both))
        (when (and depth has-depth)
          (setf (nl-webgl-gpu--store-shadow store)
                (nl-webgl-gpu--depth-planes c store)))
        (when depth (setf (nl-webgl-gpu--store-depth store) 'both))
        (when stencil (setf (nl-webgl-gpu--store-stencil store) 'both))))))

(defun nl-webgl-gpu--write-samples (c store)
  "Put the Lisp samples of the drawing buffer STORE on the GPU."
  ;; All three go together, so what only the GPU has comes back first.
  (nl-webgl-gpu--read-samples c store)
  (nl-webgl-gpu--flush c)
  (pcase-let* ((`(,w ,h ,planes ,has-depth ,has-stencil ,top)
                (nl-webgl-gpu--sample-info c store))
         (shadow (nl-webgl-gpu--store-shadow store))
         (bytes (make-string (* w h 48) 0))
         (buffer nil))
    (dotimes (s 4)
      (let ((cp (aref (aref planes s) 0))
            (dp (and has-depth (aref (aref planes s) 1)))
            (sp (and has-stencil (aref (aref planes s) 2)))
            (held (nth s shadow)))
        (dotimes (y h)
          (let ((i (* (if top (- h 1 y) y) w))
                (k (* y w))
                (j (* 12 (+ s (* 4 y w)))))
            (dotimes (_ w)
              (let ((p (aref cp i)))
                (aset bytes j (logand (ash p -24) 255))
                (aset bytes (+ j 1) (logand (ash p -16) 255))
                (aset bytes (+ j 2) (logand (ash p -8) 255))
                (aset bytes (+ j 3) (logand p 255)))
              (when dp
                (let ((d (aref dp k)))
                  (aset bytes (+ j 4) (logand d 255))
                  (aset bytes (+ j 5) (logand (ash d -8) 255))
                  (aset bytes (+ j 6) (logand (ash d -16) 255))
                  ;; What the GPU already holds stays exactly as it is.
                  (unless (and held (= d (aref held k)))
                    (aset bytes (+ j 7) 128))))
              (when sp (aset bytes (+ j 8) (logand (aref sp k) 255)))
              (setq i (1+ i) k (1+ k) j (+ j 48)))))))
    (setq buffer (nl-webgl-gpu--upload bytes))
    (nelisp-gpu-draw-ms-copy (nl-webgl-gpu--store-image store)
                             (nl-webgl-gpu--store-dimage store) buffer
                             :write t)
    (nelisp-gpu-server-free buffer)
    (setf (nl-webgl-gpu--store-shadow store)
          (nl-webgl-gpu--depth-planes c store)
          (nl-webgl-gpu--store-color store) 'both
          (nl-webgl-gpu--store-depth store) 'both
          (nl-webgl-gpu--store-stencil store) 'both)))

(defun nl-webgl-gpu--current-color (c store place)
  "Make the GPU colour of STORE current at PLACE in context C."
  (when (eq (nl-webgl-gpu--store-color store) 'cpu)
    (cond
     ((nl-webgl--renderbuffer-p (nl-webgl-gpu--store-object store))
      (let ((value (nl-webgl-gpu--uniform-planes
                    (let ((planes (nth 2 (nl-webgl-gpu--sample-info c store))))
                      (mapcar (lambda (k) (aref (aref planes k) 0)) '(0 1 2 3))))))
        (if value
            (nl-webgl-gpu--batch-clearing
             c place (list :clear-color (nl-webgl-gpu--clear-color value)))
          (nl-webgl-gpu--write-samples c store)))
      (setf (nl-webgl-gpu--store-color store) 'both))
     (t
    (if (eq (nl-webgl-gpu--store-object store) 'drawing-buffer)
        (let* ((gl (nl-webgl-gpu--context-gl c))
               (planes (progn (nl-webgl--resolve gl) (nl-webgl-gpu--planes gl 0)))
               (value (nl-webgl-gpu--uniform-planes planes)))
          (cond (value
                 (nl-webgl-gpu--batch-clearing
                  c place (list :clear-color (nl-webgl-gpu--clear-color value))))
                ((nl-webgl-gpu--multisampled-p c store)
                 (nl-webgl-gpu--write-samples c store))
                ((= (nl-webgl-gpu--store-samples store) 4)
                 (nl-webgl-gpu--restore c store (nl-webgl--context-color gl)))
                (t (nl-webgl-gpu--flush c)
                   (let ((image (nl-webgl-gpu--store-image store)))
                     (nelisp-gpu-draw-write
                      image (nl-webgl-gpu--reverse-rows
                             (nl-webgl-gpu--rgba (car planes))
                             (nelisp-gpu-draw-image-height image))
                      0 0
                      (nelisp-gpu-draw-image-width image)
                      (nelisp-gpu-draw-image-height image)))))
          (setf (nl-webgl-gpu--store-color store) 'both))
      (nl-webgl-gpu--write-texture c store))))))

(defun nl-webgl-gpu--write-texture (c store)
  "Upload every level of the texture of STORE."
  (nl-webgl-gpu--flush c)
  (let ((object (nl-webgl-gpu--store-object store))
        (image (nl-webgl-gpu--store-image store))
        (float (eq (nl-webgl-gpu--store-format store) 'rgba32f)))
    (dotimes (face (length (nl-webgl--texture-faces object)))
      (dotimes (n (nl-webgl-gpu--store-levels store))
        (let ((level (nl-webgl-gpu--level object face n))
              (w (max 1 (ash (nelisp-gpu-draw-image-width image) (- n))))
              (h (max 1 (ash (nelisp-gpu-draw-image-height image) (- n)))))
          (when (and level (= (aref level 0) w) (= (aref level 1) h))
            (nelisp-gpu-draw-write
             image (if float (nl-webgl-gpu--float-texels (aref level 4))
                     (nl-webgl-gpu--rgba (aref level 4)))
             0 0 w h :level n :face face))))))
  (setf (nl-webgl-gpu--store-color store) 'both
        (nl-webgl-gpu--store-written store) nil))

(defun nl-webgl-gpu--current-depth (c store place which planes scale)
  "Make WHICH (`depth' or `stencil') of STORE current on the GPU.
PLANES are its Lisp vectors and SCALE the largest depth.  Return nil when it
cannot be uploaded."
  (if (not (eq (if (eq which 'depth) (nl-webgl-gpu--store-depth store)
                 (nl-webgl-gpu--store-stencil store))
               'cpu))
      t
    (let ((value (nl-webgl-gpu--uniform-planes planes))
          (done t))
      (cond (value
             (when (eq which 'depth)
               (setf (nl-webgl-gpu--store-shadow store) nil))
             (nl-webgl-gpu--batch-clearing
              c place (if (eq which 'depth)
                          (list :clear-depth (/ value (float scale)))
                        (list :clear-stencil value))))
            ((nl-webgl-gpu--multisampled-p c store)
             (nl-webgl-gpu--write-samples c store))
            ((= (nl-webgl-gpu--store-samples store) 4) (setq done nil))
            (t (nl-webgl-gpu--flush c)
               (let* ((image (nl-webgl-gpu--store-dimage store))
                      (w (nelisp-gpu-draw-image-width image))
                      (h (nelisp-gpu-draw-image-height image)))
                 (let ((bytes (if (eq which 'depth)
                                  (nl-webgl-gpu--scale-depth (car planes) scale #xffffff)
                                (nl-webgl-gpu--bytes (car planes)))))
                   (nelisp-gpu-draw-write
                    image bytes 0 0 w h :face (if (eq which 'depth) 0 1))))))
      (when done
        (if (eq which 'depth) (setf (nl-webgl-gpu--store-depth store) 'both)
          (setf (nl-webgl-gpu--store-stencil store) 'both)))
      done)))

(defun nl-webgl-gpu--read-color (c store &optional resolved)
  "Bring the Lisp colour of STORE up to date when the GPU wrote it.
For a multisampled STORE the samples, depth and stencil come too, unless
RESOLVED says that only the picture is looked at."
  (when (and (not resolved) (nl-webgl-gpu--multisampled-p c store))
    (nl-webgl-gpu--read-samples c store))
  (when (eq (nl-webgl-gpu--store-color store) 'gpu)
    (nl-webgl-gpu--flush c)
    (let ((image (nl-webgl-gpu--store-image store))
          (object (nl-webgl-gpu--store-object store)))
      (if (eq object 'drawing-buffer)
          (let* ((gl (nl-webgl-gpu--context-gl c))
                 (planes (nl-webgl-gpu--planes gl 0))
                 (bytes (nl-webgl-gpu--reverse-rows
                         (nelisp-gpu-draw-read image)
                         (nelisp-gpu-draw-image-height image)))
                 (out (car planes)))
            (if (and resolved (nl-webgl-gpu--multisampled-p c store))
                (progn
                  (nl-webgl-gpu--unpack-rgba bytes (nl-webgl--context-color gl))
                  (setf (nl-webgl--context-unresolved gl) nil))
              (nl-webgl-gpu--unpack-rgba bytes out))
            (if (and (nl-webgl--context-samples gl)
                     (not (nl-webgl-gpu--multisampled-p c store)))
                (let ((color (nl-webgl--context-color gl)))
                  (dolist (p (cdr planes))
                    (dotimes (i (length out)) (aset p i (aref out i))))
                  (dotimes (i (length out)) (aset color i (aref out i)))
                  (setf (nl-webgl--context-unresolved gl) nil))))
        (dolist (at (nl-webgl-gpu--store-written store))
          (let* ((level (nl-webgl-gpu--level object (car at) (cdr at)))
                 (bytes (nelisp-gpu-draw-read image :face (car at) :level (cdr at)))
                 (texels (aref level 4)))
            (if (eq (nl-webgl-gpu--store-format store) 'rgba32f)
                (dotimes (i (length texels))
                  (let ((v (make-vector 4 0.0)))
                    (dotimes (k 4)
                      (aset v k (nl-webgl-gpu--decode-float
                                 (nl-webgl-gpu--word bytes (+ (* 16 i) (* 4 k))))))
                    (aset texels i v)))
              (nl-webgl-gpu--unpack-rgba bytes texels))))
        (setf (nl-webgl-gpu--store-written store) nil)))
    ;; The samples themselves are still only on the GPU.
    (unless (and resolved (nl-webgl-gpu--multisampled-p c store))
      (setf (nl-webgl-gpu--store-color store) 'both))))

(defun nl-webgl-gpu--unpack-rgba (bytes out)
  "Store the RGBA BYTES into the packed pixel vector OUT."
  (let ((n (length out))
        (i 0) (j 0))
    (while (< i n)
      (aset out i (logior (ash (aref bytes j) 24) (ash (aref bytes (+ j 1)) 16)
                          (ash (aref bytes (+ j 2)) 8) (aref bytes (+ j 3))))
      (setq i (1+ i) j (+ j 4)))))

(defun nl-webgl-gpu--read-depth (c store which out scale)
  "Copy WHICH (`depth' or `stencil') of STORE from the GPU into OUT.
SCALE is the largest depth of OUT."
  (when (eq (if (eq which 'depth) (nl-webgl-gpu--store-depth store)
              (nl-webgl-gpu--store-stencil store))
            'gpu)
    (nl-webgl-gpu--flush c)
    (let* ((image (nl-webgl-gpu--store-dimage store))
           (n (length out))
           (words (if (eq which 'depth) n (/ (+ n 3) 4)))
           (buffer (nelisp-gpu-server-alloc words))
           bytes)
      (nelisp-gpu-draw--call
       22 (nelisp-gpu-draw--u (nelisp-gpu-draw-image-handle image) 0 0 0 0
                              (nelisp-gpu-draw-image-width image)
                              (nelisp-gpu-draw-image-height image)
                              buffer 0 (if (eq which 'depth) 2 3)))
      (setq bytes (nelisp-gpu-server-read-file buffer 0 words))
      (nelisp-gpu-server-free buffer)
      (dotimes (i n)
        (aset out i
              (if (eq which 'depth)
                  (let ((d (logand (nl-webgl-gpu--word bytes (* 4 i)) #xffffff)))
                    (if (= scale #xffffff) d
                      (/ (+ (* d scale) #x7fffff) #xffffff)))
                (aref bytes i)))))
    (if (eq which 'depth) (setf (nl-webgl-gpu--store-depth store) 'both)
      (setf (nl-webgl-gpu--store-stencil store) 'both))))

;;;; The target of a draw or a clear.

(defun nl-webgl-gpu--texture-store (c texture levels format)
  "Return the store of TEXTURE with at least LEVELS levels of FORMAT."
  (let* ((table (nl-webgl-gpu--context-stores c))
         (store (gethash texture table))
         (first (nl-webgl-gpu--level texture 0 0))
         (w (aref first 0))
         (h (aref first 1)))
    (unless (and store
                 (let ((image (nl-webgl-gpu--store-image store)))
                   (and (= (nelisp-gpu-draw-image-width image) w)
                        (= (nelisp-gpu-draw-image-height image) h)))
                 (>= (nl-webgl-gpu--store-levels store) levels)
                 (eq (nl-webgl-gpu--store-format store) format))
      (when store
        (nl-webgl-gpu--read-color c store)
        (nl-webgl-gpu--free-store c store))
      (setq store (nl-webgl-gpu--store-make
                   :object texture :levels levels :format format :samples 1
                   :image (nelisp-gpu-draw-image
                           w h :kind 'texture :levels levels :format format
                           :cube (= (length (nl-webgl--texture-faces texture)) 6))))
      (puthash texture store table))
    store))

(defun nl-webgl-gpu--depth-store (c renderbuffer)
  "Return the store of the depth and stencil of RENDERBUFFER."
  (let* ((table (nl-webgl-gpu--context-stores c))
         (store (gethash renderbuffer table)))
    (unless store
      (setq store (nl-webgl-gpu--store-make
                   :object renderbuffer :samples 1
                   :dimage (nelisp-gpu-draw-image
                            (nl-webgl--renderbuffer-width renderbuffer)
                            (nl-webgl--renderbuffer-height renderbuffer)
                            :kind 'depth)))
      (puthash renderbuffer store table))
    store))

(cl-defstruct (nl-webgl-gpu--target (:constructor nl-webgl-gpu--target-make)
                                    (:copier nil))
  store dstore level face
  depth depth-scale stencil             ; Lisp planes, or nil
  alpha width height)

(defun nl-webgl-gpu--depth-max (gl renderbuffer)
  "Return the largest depth integer the CPU keeps in RENDERBUFFER of GL."
  (let ((format (nl-webgl--renderbuffer-format renderbuffer)))
    (cond ((eql format nl-webgl-DEPTH_STENCIL) #xffffff)
          ((eql format nl-webgl-DEPTH_COMPONENT16) #xffff)
          ((nl-webgl--context-es3 gl) #xffffff)
          (t #xffff))))

(defun nl-webgl-gpu--target-of (c plist)
  "Return the target of context C described by PLIST, or a reason string."
  (let* ((gl (nl-webgl-gpu--context-gl c))
         (fb (nl-webgl--context-framebuffer gl))
         (w (plist-get plist :width))
         (h (plist-get plist :height))
         (format (plist-get plist :format)))
    (cond
     ((not (memq format '(rgba8 rgb8 float))) (format "%s colour target" format))
     ((not fb)
      (let ((store (nl-webgl-gpu--drawing c)))
        (nl-webgl-gpu--target-make
         :store store :dstore store :level 0 :face 0 :width w :height h
         :depth (and (nl-webgl--context-depth gl) (nl-webgl-gpu--planes gl 1))
         :depth-scale #xffffff
         :stencil (and (nl-webgl--context-stencil gl) (nl-webgl-gpu--planes gl 2))
         :alpha (not (eq format 'rgb8)))))
     (t
      (let* ((color (nl-webgl--framebuffer-color fb))
             (depth (or (nl-webgl--framebuffer-depth fb)
                        (nl-webgl--framebuffer-depth-stencil fb)))
             (stencil (or (nl-webgl--framebuffer-stencil fb)
                          (nl-webgl--framebuffer-depth-stencil fb)))
             (object (and color (aref color 0)))
             (other (aref (or depth stencil [nil]) 0)))
        (cond
         ((and (nl-webgl--context-es3 gl) (nl-webgl--renderbuffer-p object)
               (nl-webgl2--multisampled-p fb))
          (if (not (nl-webgl-gpu--context-msaa c))
              "no 4-sample copies on this GPU"
            (let* ((rb (and other (aref (or depth stencil) 0)))
                   (pair (nl-webgl-gpu--pair c object rb))
                   (of (lambda (i)
                         (mapcar (lambda (p) (aref p i))
                                 (plist-get (nl-webgl--renderbuffer-es3 rb) :planes)))))
              (nl-webgl-gpu--target-make
               :store pair :dstore pair :level 0 :face 0 :width w :height h
               :depth (and depth (funcall of 1))
               :depth-scale (and depth (nl-webgl-gpu--depth-max gl rb))
               :stencil (and stencil (funcall of 2))
               :alpha t))))
         ((not (nl-webgl--texture-p object)) "colour renderbuffer")
         ((and other (nl-webgl--texture-p other)
               (or stencil (not (eql (aref depth 2) 0))
                   (not (eql (aref depth 1) nl-webgl-TEXTURE_2D))))
          "depth texture target with stencil or levels")
         ((and other (nl-webgl--texture-p other)
               (let ((l (nl-webgl-gpu--level other 0 0)))
                 (not (and l (eql (aref l 2) nl-webgl-DEPTH_COMPONENT)
                           (= (aref l 0) w) (= (aref l 1) h)))))
          "depth texture target of another size or format")
         ((and depth stencil (not (eq (aref depth 0) (aref stencil 0))))
          "separate depth and stencil")
         (t
          (let* ((face (if (eql (aref color 1) nl-webgl-TEXTURE_2D) 0
                         (- (aref color 1) nl-webgl-TEXTURE_CUBE_MAP_POSITIVE_X)))
                 (level (aref color 2))
                 (old (gethash object (nl-webgl-gpu--context-stores c)))
                 (store (nl-webgl-gpu--texture-store
                         c object (max (1+ level)
                                       (if old (nl-webgl-gpu--store-levels old) 1))
                         (if (eq format 'float) 'rgba32f 'rgba8))))
            (nl-webgl-gpu--target-make
             :store store :level level :face face :width w :height h
             :dstore (and other (if (nl-webgl--texture-p other)
                                    (nl-webgl-gpu--depth-texture c other)
                                  (nl-webgl-gpu--depth-store c other)))
             :depth (and depth
                         (list (if (nl-webgl--texture-p other)
                                   (aref (nl-webgl-gpu--level other 0 0) 4)
                                 (nl-webgl--renderbuffer-depth other))))
             :depth-scale (and depth
                               (if (nl-webgl--texture-p other)
                                   (nl-webgl-gpu--depth-top
                                    (nl-webgl-gpu--level other 0 0))
                                 (nl-webgl-gpu--depth-max gl other)))
             :stencil (and stencil (list (nl-webgl--renderbuffer-stencil other)))
             :alpha (not (eq format 'rgb8)))))))))))

(defun nl-webgl-gpu--place (c target)
  "Return the batch place of TARGET in context C."
  (let ((d (nl-webgl-gpu--target-dstore target)))
    (list (nl-webgl-gpu--store-image (nl-webgl-gpu--target-store target))
          (and d (nl-webgl-gpu--store-dimage d))
          (nl-webgl-gpu--target-level target)
          (nl-webgl-gpu--target-face target))))

(defun nl-webgl-gpu--prepare (c target place depth stencil)
  "Make the colour, and DEPTH and STENCIL if non-nil, of TARGET current.
Return nil when that cannot be done."
  (nl-webgl-gpu--current-color c (nl-webgl-gpu--target-store target) place)
  (and (or (not depth)
           (nl-webgl-gpu--current-depth
            c (nl-webgl-gpu--target-dstore target) place 'depth
            (nl-webgl-gpu--target-depth target)
            (nl-webgl-gpu--target-depth-scale target)))
       (or (not stencil)
           (nl-webgl-gpu--current-depth
            c (nl-webgl-gpu--target-dstore target) place 'stencil
            (nl-webgl-gpu--target-stencil target) 255))))

(defun nl-webgl-gpu--wrote (target depth stencil)
  "Note that the GPU wrote TARGET, and its DEPTH and STENCIL."
  (let ((store (nl-webgl-gpu--target-store target))
        (dstore (nl-webgl-gpu--target-dstore target)))
    (setf (nl-webgl-gpu--store-color store) 'gpu)
    (unless (or (eq (nl-webgl-gpu--store-object store) 'drawing-buffer)
                (nl-webgl--renderbuffer-p (nl-webgl-gpu--store-object store)))
      (let ((at (cons (nl-webgl-gpu--target-face target)
                      (nl-webgl-gpu--target-level target))))
        (unless (member at (nl-webgl-gpu--store-written store))
          (push at (nl-webgl-gpu--store-written store)))))
    (when depth
      (setf (nl-webgl-gpu--store-depth dstore) 'gpu
            (nl-webgl-gpu--store-shadow dstore) nil))
    (when stencil (setf (nl-webgl-gpu--store-stencil dstore) 'gpu))))

(defun nl-webgl-gpu--take-all (c)
  "Make every Lisp vector of context C current and every GPU copy stale.
For WebGL 2, where the CPU reads and writes textures and renderbuffers in ways
that are not all reported."
  (let ((drawing (nl-webgl-gpu--context-drawing c)))
    (when drawing (nl-webgl-gpu--take-back c drawing)))
  (maphash (lambda (object store)
             (when (or (nl-webgl-gpu--store-image store)
                       (nl-webgl-gpu--store-size store))
               (if (and (nl-webgl--texture-p object)
                        (nl-webgl-gpu--store-image store))
                   (progn (nl-webgl-gpu--read-color c store)
                          (setf (nl-webgl-gpu--store-color store) 'cpu))
                 (nl-webgl-gpu--take-back c store))))
           (nl-webgl-gpu--context-stores c)))

(defun nl-webgl-gpu--take-back (c s)
  "Make the Lisp vectors of store S of context C current, for the CPU to use."
  (let ((gl (nl-webgl-gpu--context-gl c)))
    (nl-webgl-gpu--read-color c s)
    (setf (nl-webgl-gpu--store-color s) 'cpu)
    (when (nl-webgl-gpu--store-size s)
      (nl-webgl-gpu--read-depth-texture c s)
      (setf (nl-webgl-gpu--store-depth s) 'cpu))
    (when (and (nl-webgl-gpu--store-dimage s) (not (nl-webgl-gpu--store-size s)))
      ;; Multisampled depth came back with the samples above.
      (unless (= (nl-webgl-gpu--store-samples s) 4)
        (let* ((drawing (eq (nl-webgl-gpu--store-object s) 'drawing-buffer))
               (rb (and (not drawing) (nl-webgl-gpu--store-object s)))
               (depth (if drawing (nl-webgl--context-depth gl)
                        (nl-webgl--renderbuffer-depth rb)))
               (stencil (if drawing (nl-webgl--context-stencil gl)
                          (nl-webgl--renderbuffer-stencil rb))))
          (when (and depth (eq (nl-webgl-gpu--store-depth s) 'gpu))
            (nl-webgl-gpu--read-depth
             c s 'depth depth
             (if drawing #xffffff
               (nl-webgl-gpu--depth-max gl rb))))
          (when (and stencil (eq (nl-webgl-gpu--store-stencil s) 'gpu))
            (nl-webgl-gpu--read-depth c s 'stencil stencil 255))))
      (setf (nl-webgl-gpu--store-depth s) 'cpu
            (nl-webgl-gpu--store-stencil s) 'cpu))))

(defvar nl-webgl-gpu-retire-after 8
  "Give a context to the CPU after this many frames in a row with a round trip.
A round trip is a fallback that has to read back what the GPU drew; in every
frame they cost more than the GPU saves.  Frames are those ended by
`nl-webgl-gpu-end-frame', and the fallbacks must have one reason.  Nil: never.")

(defvar nl-webgl-gpu--available nil "(SERVER . RESULT) of the last probe.")

(defun nl-webgl-gpu-available-p ()
  "Return non-nil when contexts can be drawn on a GPU here.  Probed once."
  (unless (equal (car nl-webgl-gpu--available) nelisp-gpu-server-bin)
    (setq nl-webgl-gpu--available
          (cons nelisp-gpu-server-bin
                (let ((nl-webgl-context-functions nil))
                  (and (nl-webgl-gpu-attach (nl-webgl-create-context 1 1)) t)))))
  (cdr nl-webgl-gpu--available))

(defun nl-webgl-gpu--webgl2 ()
  (and nl-webgl-gpu-auto-attach (nl-webgl-gpu-available-p)))

(add-hook 'nl-webgl-webgl2-gpu-functions #'nl-webgl-gpu--webgl2)

(defun nl-webgl-gpu-end-frame (gl)
  "Say that a frame of the context GL ends, for `nl-webgl-gpu-retire-after'."
  (let ((c (nl-webgl-gpu--data gl)))
    (when c (cl-incf (nl-webgl-gpu--context-frame c)))))

(defun nl-webgl-gpu--holds-p (c)
  "Non-nil when some image of context C is newer than its Lisp copy."
  (cl-flet ((newer (s) (and s (or (eq (nl-webgl-gpu--store-color s) 'gpu)
                                  (eq (nl-webgl-gpu--store-depth s) 'gpu)
                                  (eq (nl-webgl-gpu--store-stencil s) 'gpu)))))
    (or (newer (nl-webgl-gpu--context-drawing c))
        (cl-loop for s being the hash-values of (nl-webgl-gpu--context-stores c)
                 thereis (newer s)))))

(defun nl-webgl-gpu--retire (c reason)
  "Take everything back from the GPU and detach it from context C, for REASON."
  (nl-webgl-gpu--take-all c)
  (nl-webgl-gpu--flush c)
  (maphash (lambda (_object store) (nl-webgl-gpu--free-store c store))
           (nl-webgl-gpu--context-stores c))
  (clrhash (nl-webgl-gpu--context-stores c))
  (let ((drawing (nl-webgl-gpu--context-drawing c)))
    (when drawing
      (nl-webgl-gpu--free-store c drawing)
      (setf (nl-webgl-gpu--context-drawing c) nil)))
  (nl-webgl-gpu--flush c)
  (nl-webgl-gpu--count c (format "kept on the CPU after repeated %s" reason))
  (nl-webgl-set-backend (nl-webgl-gpu--context-gl c) nil))

(defun nl-webgl-gpu--fall-back (c reason)
  "Prepare context C for the CPU to do what the GPU cannot, for REASON.
Return nil."
  (nl-webgl-gpu--count c reason)
  (when (nl-webgl-gpu--holds-p c)
    ;; (LAST-FRAME . FRAMES-IN-A-ROW) by reason.
    (let ((last (cdr (assoc reason (nl-webgl-gpu--context-trips c))))
          (frame (nl-webgl-gpu--context-frame c)))
      (unless (eql (car last) frame)
        (setf (alist-get reason (nl-webgl-gpu--context-trips c) nil nil #'equal)
              (cons frame (if (eql (car last) (1- frame)) (1+ (cdr last)) 1))))))
  (let* ((gl (nl-webgl-gpu--context-gl c))
         (fb (nl-webgl--context-framebuffer gl))
         (stores nil))
    (if (nl-webgl--context-es3 gl)
        (nl-webgl-gpu--take-all c)
      (if (not fb)
          (when (nl-webgl-gpu--context-drawing c)
            (push (nl-webgl-gpu--context-drawing c) stores))
        (dolist (object (nl-webgl--target-objects gl))
          (let ((s (gethash object (nl-webgl-gpu--context-stores c))))
            (when s (push s stores)))))
      (dolist (s stores)
        (nl-webgl-gpu--take-back c s))))
  (when (and nl-webgl-gpu-retire-after
             (>= (or (cddr (assoc reason (nl-webgl-gpu--context-trips c))) 0)
                 nl-webgl-gpu-retire-after))
    (nl-webgl-gpu--retire c reason))
  nil)

;;;; Programs.

(defconst nl-webgl-gpu--shapes
  '((float 1 1) (vec2 1 2) (vec3 1 3) (vec4 1 4) (mat2 2 2) (mat3 3 3) (mat4 4 4)
    (int 1 1 t) (ivec2 1 2 t) (ivec3 1 3 t) (ivec4 1 4 t)
    (bool 1 1 t) (bvec2 1 2 t) (bvec3 1 3 t) (bvec4 1 4 t)
    (uint 1 1 t) (uvec2 1 2 t) (uvec3 1 3 t) (uvec4 1 4 t))
  "Columns, rows and integer flag of the uniform types.")

(cl-defstruct (nl-webgl-gpu--program (:constructor nl-webgl-gpu--program-make)
                                     (:copier nil))
  vertex fragment size
  id                        ; number of the program, for pipeline keys
  members                   ; list of (BLOCK-OFFSET FLOAT-OFFSET INTEGER-P)
  push
  integer                   ; non-nil with an integer attribute
  last-values last-block)

(defvar nl-webgl-gpu--programs 0 "Programs translated so far.")

(defun nl-webgl-gpu--translate (ir)
  "Return the program entry of the linked program IR."
  (let* ((spirv (or (nl-glsl-spirv ir) (error "no SPIR-V for this 3.00 program")))
         (members nil))
    (dolist (u (plist-get spirv :uniforms))
      (let* ((shape (or (cdr (assq (plist-get u :type) nl-webgl-gpu--shapes))
                        (error "uniform type %s" (plist-get u :type))))
             (columns (nth 0 shape))
             (rows (nth 1 shape)))
        (dotimes (e (or (plist-get u :count) 1))
          (dotimes (col columns)
            (dotimes (row rows)
              (push (list (+ (plist-get u :offset)
                             (* e (or (plist-get u :array-stride) 0))
                             (* col (or (plist-get u :matrix-stride) 0))
                             (* 4 row))
                          (+ (plist-get u :float-offset)
                             (* e columns rows) (* col rows) row)
                          (nth 2 shape))
                    members))))))
    (nl-webgl-gpu--program-make
     :id (setq nl-webgl-gpu--programs (1+ nl-webgl-gpu--programs))
     :vertex (plist-get spirv :vertex) :fragment (plist-get spirv :fragment)
     :size (plist-get spirv :uniform-block-size)
     :members (sort members (lambda (a b) (< (car a) (car b))))
     :push (> (plist-get spirv :push-constant-size) 0)
     :integer (cl-loop for a in (plist-get spirv :attributes)
                       thereis (memq (nth 1 a) '(int ivec2 ivec3 ivec4
                                                 uint uvec2 uvec3 uvec4))))))

(defun nl-webgl-gpu--program (c ir)
  "Return the program entry of IR in context C, or a reason string."
  (let ((entry (gethash ir (nl-webgl-gpu--context-programs c))))
    (or entry
        (puthash ir (condition-case err
                        (nl-webgl-gpu--translate ir)
                      (error (format "untranslatable program: %s"
                                     (error-message-string err))))
                 (nl-webgl-gpu--context-programs c)))))

(defun nl-webgl-gpu--uniforms (program values)
  "Return the uniform block of PROGRAM for the float vector VALUES."
  (cond
   ((= (nl-webgl-gpu--program-size program) 0) "")
   ((equal values (nl-webgl-gpu--program-last-values program))
    (nl-webgl-gpu--program-last-block program))
   (t
    (let ((at 0)
          (pieces nil))
      (dolist (m (nl-webgl-gpu--program-members program))
        (let ((offset (car m))
              (x (aref values (cadr m))))
          (when (> offset at) (push (make-string (- offset at) 0) pieces))
          (push (if (nth 2 m)
                    (nelisp-gpu--u32-bytes (logand (truncate x) #xffffffff))
                  (nl-webgl-gpu--float-bytes x))
                pieces)
          (setq at (+ offset 4))))
      (when (> (nl-webgl-gpu--program-size program) at)
        (push (make-string (- (nl-webgl-gpu--program-size program) at) 0) pieces))
      (setf (nl-webgl-gpu--program-last-values program) values
            (nl-webgl-gpu--program-last-block program)
            (apply #'concat (nreverse pieces)))))))

;;;; Vertex data.

(defun nl-webgl-gpu--buffer-entry (c buffer key make)
  "Return the handle of KEY for BUFFER in context C, made by MAKE if absent."
  (let* ((table (nl-webgl-gpu--context-buffers c))
         (entries (gethash buffer table))
         (found (assoc key entries)))
    (if found (cdr found)
      (let ((value (funcall make)))
        (puthash buffer (cons (cons key value) entries) table)
        value))))

(defun nl-webgl-gpu--forget-buffer (c buffer)
  "Free the copies of BUFFER in context C."
  (dolist (entry (gethash buffer (nl-webgl-gpu--context-buffers c)))
    ;; An entry holds a handle, (HANDLE . FORMAT) or (TYPE HANDLE).
    (let ((value (cdr entry)))
      (nl-webgl-gpu--later c #'nelisp-gpu-server-free
                           (cond ((not (consp value)) value)
                                 ((memq (car value) '(u16 u32)) (cadr value))
                                 (t (car value))))))
  (remhash buffer (nl-webgl-gpu--context-buffers c)))

(defun nl-webgl-gpu--component (bytes at type normalized)
  "Return the component of TYPE at byte AT of BYTES as a float."
  (cond
   ((eql type nl-webgl-FLOAT)
    (nl-webgl-gpu--decode-float (nl-webgl-gpu--word bytes at)))
   (t
    (let* ((wide (or (eql type nl-webgl-SHORT) (eql type nl-webgl-UNSIGNED_SHORT)))
           (signed (or (eql type nl-webgl-BYTE) (eql type nl-webgl-SHORT)))
           (v (if wide (logior (aref bytes at) (ash (aref bytes (1+ at)) 8))
                (aref bytes at)))
           (top (if wide 32768 128)))
      (when (and signed (>= v top)) (setq v (- v (* 2 top))))
      (cond ((not normalized) (float v))
            (signed (max -1.0 (/ v (float (1- top)))))
            (t (/ v (float (1- (* 2 top))))))))))

(defun nl-webgl-gpu--type-size (type)
  "Return the bytes of a component of TYPE."
  (cond ((eql type nl-webgl-FLOAT) 4)
        ((or (eql type nl-webgl-SHORT) (eql type nl-webgl-UNSIGNED_SHORT)) 2)
        (t 1)))

(defun nl-webgl-gpu--direct-format (type size normalized)
  "Return the vertex format the server has for TYPE, SIZE and NORMALIZED."
  (cond
   ((eql type nl-webgl-FLOAT) (aref [float1 float2 float3 float4] (1- size)))
   ((memql size '(2 4))
    (cond
     ((eql type nl-webgl-UNSIGNED_BYTE)
      (and (= size 4) (if normalized 'ubyte4-norm 'ubyte4)))
     ((eql type nl-webgl-BYTE)
      (and (= size 4) (if normalized 'byte4-norm 'byte4)))
     ((eql type nl-webgl-UNSIGNED_SHORT)
      (aref [ushort2-norm ushort4-norm ushort2 ushort4]
            (+ (if (= size 4) 1 0) (if normalized 0 2))))
     ((eql type nl-webgl-SHORT)
      (aref [short2-norm short4-norm short2 short4]
            (+ (if (= size 4) 1 0) (if normalized 0 2))))))))

(defun nl-webgl-gpu--attribute (c a)
  "Return (HANDLE OFFSET STRIDE FORMAT INSTANCE) for the attribute A.
Return nil when the GPU cannot read it."
  (let ((buffer (aref a 1))
        (offset (aref a 2))
        (stride (aref a 3))
        (type (aref a 4))
        (size (aref a 5))
        (normalized (aref a 6))
        (divisor (aref a 7)))
    (cond
     ((not buffer)
      (let* ((value (aref a 8))
             (table (nl-webgl-gpu--context-constants c)))
        (list (or (gethash value table)
                  (puthash value (nl-webgl-gpu--upload
                                  (mapconcat (lambda (x)
                                               (nl-webgl-gpu--float-bytes (float x)))
                                             value ""))
                           table))
              0 0 'float4 t)))
     (t
      (let ((format (nl-webgl-gpu--direct-format type size normalized)))
        (if (and format (< divisor 2) (= 0 (% offset 4)) (= 0 (% stride 4))
                 (<= stride 2048))
            (list (nl-webgl-gpu--buffer-entry
                   c buffer 'raw
                   (lambda () (nl-webgl-gpu--upload
                               (nl-webgl-gpu--bytes (nl-webgl--buffer-bytes buffer)))))
                  offset stride format (= divisor 1))
          (list
           (nl-webgl-gpu--buffer-entry
            c buffer (list offset stride type size normalized (max 1 divisor))
            (lambda ()
              (let* ((bytes (nl-webgl--buffer-bytes buffer))
                     (width (nl-webgl-gpu--type-size type))
                     (n (max 0 (1+ (/ (- (length bytes) offset (* width size))
                                      stride))))
                     (out nil))
                ;; The GPU has no divisor: repeat each value instead.
                (dotimes (i n)
                  (dotimes (_ (max 1 divisor))
                    (dotimes (k size)
                      (push (nl-webgl-gpu--float-bytes
                             (nl-webgl-gpu--component
                              bytes (+ offset (* i stride) (* k width))
                              type normalized))
                            out))))
                (nl-webgl-gpu--upload (apply #'concat "" (nreverse out))))))
           0 (* 4 size) (aref [float1 float2 float3 float4] (1- size))
           (> divisor 0)))))))) 

(defun nl-webgl-gpu--index-bytes (values wide)
  "Return the bytes of the indices VALUES, 32 bit when WIDE."
  (let* ((n (length values))
         (step (if wide 4 2))
         (s (make-string (* step n) 0)))
    (dotimes (i n)
      (let ((v (aref values i))
            (j (* step i)))
        (aset s j (logand v 255))
        (aset s (1+ j) (logand (ash v -8) 255))
        (when wide
          (aset s (+ j 2) (logand (ash v -16) 255))
          (aset s (+ j 3) (logand (ash v -24) 255)))))
    s))

(defun nl-webgl-gpu--indices (c call)
  "Return (INDEX FIRST COUNT TOPOLOGY) for CALL; INDEX is for a draw plist."
  (let* ((indices (nl-webgl--call-indices call))
         (first (nl-webgl--call-first call))
         (count (nl-webgl--call-count call))
         (mode (nl-webgl--call-mode call))
         (topology (aref [points lines line-strip line-strip triangles
                                 triangle-strip triangle-fan]
                         mode)))
    (cond
     ((= mode nl-webgl-LINE_LOOP)
      (let ((loop (make-vector (if (> count 1) (1+ count) 0) 0)))
        (dotimes (i (length loop))
          (let ((at (+ first (% i count))))
            (aset loop i (if indices (aref indices at) at))))
        (let ((handle (nl-webgl-gpu--upload (nl-webgl-gpu--index-bytes loop t))))
          (nl-webgl-gpu--later c #'nelisp-gpu-server-free handle)
          (list (list 'u32 handle) 0 (length loop) topology))))
     (indices
      (let* ((buffer (nl-webgl--context-element-buffer
                      (nl-webgl-gpu--context-gl c)))
             (entry (nl-webgl-gpu--buffer-entry
                     c buffer (list 'index (length indices))
                     (lambda ()
                       (let ((wide (cl-some (lambda (v) (> v 65535)) indices)))
                         (cons (if wide 'u32 'u16)
                               (list (nl-webgl-gpu--upload
                                      (nl-webgl-gpu--index-bytes indices wide)))))))))
        (list (list (car entry) (cadr entry)) first count topology)))
     (t (list nil first count topology)))))

;;;; Fixed state.

(defun nl-webgl-gpu--factor (f)
  "Return the blend factor symbol of the WebGL constant F."
  (cond ((eql f 0) 'zero)
        ((eql f 1) 'one)
        ((<= #x300 f #x308)
         (aref [src-color one-minus-src-color src-alpha one-minus-src-alpha
                          dst-alpha one-minus-dst-alpha dst-color
                          one-minus-dst-color src-alpha-saturate]
               (- f #x300)))
        (t (aref [constant-color one-minus-constant-color constant-alpha
                                 one-minus-constant-alpha]
                 (- f #x8001)))))

(defun nl-webgl-gpu--equation (e)
  "Return the blend operation symbol of the WebGL constant E."
  (pcase e
    (#x800A 'subtract) (#x800B 'reverse-subtract) (#x8007 'min) (#x8008 'max)
    (_ 'add)))

(defconst nl-webgl-gpu--functions
  [never less equal lequal greater notequal gequal always])

(defun nl-webgl-gpu--stencil-op (op)
  "Return the stencil operation symbol of the WebGL constant OP."
  (pcase op
    (#x1E00 'keep) (0 'zero) (#x1E01 'replace) (#x1E02 'incr) (#x1E03 'decr)
    (#x150A 'invert) (#x8507 'incr-wrap) (_ 'decr-wrap)))

(defun nl-webgl-gpu--stencil-face (s)
  "Return the pipeline description of the stencil face vector S."
  (list (nl-webgl-gpu--stencil-op (aref s 4))
        (nl-webgl-gpu--stencil-op (aref s 5))
        (nl-webgl-gpu--stencil-op (aref s 6))
        (aref nl-webgl-gpu--functions (- (aref s 0) #x200))
        (logand (aref s 2) 255) (logand (aref s 3) 255)))

(defun nl-webgl-gpu--clamp (x low high)
  (max low (min high x)))

(defun nl-webgl-gpu--rectangle (v)
  "Return the image rectangle of the GL rectangle V."
  (append v nil))

;;;; Drawing.

(defun nl-webgl-gpu--multisampled-depth-p (c)
  "Return non-nil when C draws into antialiased depth it could not get back."
  (let ((gl (nl-webgl-gpu--context-gl c)))
    (and (not (nl-webgl-gpu--context-msaa c))
         (nl-webgl--context-samples gl)
         (not (nl-webgl--context-framebuffer gl))
         (or (nl-webgl--context-depth gl) (nl-webgl--context-stencil gl)))))

(defun nl-webgl-gpu--shadow-flags (call)
  "Return, by sampler index of CALL, whether it is a shadow sampler."
  (cl-loop for u across (nl-webgl--program-uniforms (nl-webgl--call-program call))
           for type = (aref u 1)
           when (memql type (list nl-webgl-SAMPLER_2D nl-webgl-SAMPLER_CUBE #x8B62))
           append (make-list (aref u 2) (= type #x8B62))))

(defun nl-webgl-gpu--depth-top (level)
  "Return the largest depth integer of the depth texture LEVEL."
  (if (eql (aref level 3) nl-webgl-UNSIGNED_SHORT) #xffff #xffffff))

(defun nl-webgl-gpu--depth-texture (c texture)
  "Return the store of the depth TEXTURE in context C, or a reason string."
  (let ((level (nl-webgl-gpu--level texture 0 0))
        (table (nl-webgl-gpu--context-stores c)))
    (cond
     ((not (and level (eql (aref level 2) nl-webgl-DEPTH_COMPONENT)
                (= (length (nl-webgl--texture-faces texture)) 1)))
      "depth texture with stencil or faces")
     (t (let ((store (gethash texture table)))
          (when (and store (not (equal (cons (aref level 0) (aref level 1))
                                       (nl-webgl-gpu--store-size store))))
            (nl-webgl-gpu--free-store c store)
            (setq store nil))
          (or store
              (puthash texture
                       (nl-webgl-gpu--store-make
                        :object texture :samples 1 :depth 'cpu
                        :size (cons (aref level 0) (aref level 1))
                        :dimage (nelisp-gpu-draw-image (aref level 0) (aref level 1)
                                                       :kind 'depth))
                       table)))))))

(defun nl-webgl-gpu--read-depth-texture (c store)
  "Bring the Lisp texels of the depth texture STORE of context C up to date."
  (let ((level (nl-webgl-gpu--level (nl-webgl-gpu--store-object store) 0 0)))
    (nl-webgl-gpu--read-depth c store 'depth (aref level 4)
                              (nl-webgl-gpu--depth-top level))
    (when (eq (nl-webgl-gpu--store-depth store) 'gpu)
      (setf (nl-webgl-gpu--store-depth store) 'both))))

(defun nl-webgl-gpu--upload-depth-texture (c store)
  (when (eq (nl-webgl-gpu--store-depth store) 'cpu)
    (nl-webgl-gpu--flush c)
    (let ((level (nl-webgl-gpu--level (nl-webgl-gpu--store-object store) 0 0)))
      (nelisp-gpu-draw-write
       (nl-webgl-gpu--store-dimage store)
       (nl-webgl-gpu--scale-depth (aref level 4) (nl-webgl-gpu--depth-top level)
                                  #xffffff)
       0 0 (aref level 0) (aref level 1) :face 0))
    (setf (nl-webgl-gpu--store-depth store) 'both)))

(defun nl-webgl-gpu--textures (c call)
  "Return the draw plist textures of CALL in context C, or a reason string."
  (let* ((all (nl-webgl--call-textures call))
         (gl (nl-webgl-gpu--context-gl c))
         (es3 (nl-webgl--context-es3 gl))
         (shadows (nl-webgl-gpu--shadow-flags call))
         (out nil)
         (reason nil))
    (dotimes (i (length all))
      (let* ((entry (aref all i))
             (texture (aref entry 1))
             (shadow (pop shadows))
             (sampler (and es3 (aref (nl-webgl2--state-samplers es3) (aref entry 0))))
             (d (and texture
                     (if es3 (nl-webgl2--describe gl (aref entry 0) texture)
                       (nl-webgl--describe texture)))))
        (if (not (vectorp d))
            (when shadow (setq reason "shadow sampler without a texture"))
          ;; [MAG-LINEAR MIN-LINEAR MIP WRAP-S WRAP-T FACES TOP]
          (let* ((first (nl-webgl-gpu--level texture 0 0))
                 (depth (nl-webgl--depth-format-p (aref first 2)))
                 (p (and es3 (if sampler (nl-webgl2--sampler-more sampler)
                               (nl-webgl--texture-es3 texture))))
                 (compare (and depth
                               (eql (plist-get p :compare-mode)
                                    nl-webgl-COMPARE_REF_TO_TEXTURE)
                               (aref [never less equal lequal greater notequal
                                            gequal always]
                                     (- (or (plist-get p :compare-func)
                                            nl-webgl-LEQUAL)
                                        #x200))))
                 (wrap (lambda (w) (cond ((eql w nl-webgl-REPEAT) 'repeat)
                                         ((eql w nl-webgl-CLAMP_TO_EDGE) 'clamp)
                                         (t 'mirror))))
                 (linear (not (and (memq (aref d 1) '(nil 0))
                                   (memq (aref d 0) '(nil 0))))))
            (cond
             ((not (eq (and shadow t) (and compare t)))
              (setq reason "compare mode that does not fit the sampler"))
             ((and depth (/= (aref d 2) 0)) (setq reason "mipmapped depth texture"))
             ((and depth linear (not compare))
              (setq reason "linear depth texture"))
             (t
              (let* ((mip (aref d 2))
                     (old (gethash texture (nl-webgl-gpu--context-stores c)))
                     (store
                      (if depth (nl-webgl-gpu--depth-texture c texture)
                        (nl-webgl-gpu--texture-store
                         c texture (max (1+ (aref d 6))
                                        (if old (nl-webgl-gpu--store-levels old) 1))
                         (cond ((eql (aref first 3) nl-webgl-FLOAT) 'rgba32f)
                               ((nl-webgl-gpu--srgb-p first) 'srgba8)
                               (t 'rgba8))))))
                (if (stringp store)
                    (setq reason store)
                  (if depth
                      (nl-webgl-gpu--upload-depth-texture c store)
                    (when (eq (nl-webgl-gpu--store-color store) 'cpu)
                      (nl-webgl-gpu--write-texture c store)))
                  (push (list i (if depth (nl-webgl-gpu--store-dimage store)
                                  (nl-webgl-gpu--store-image store))
                              (apply
                               #'nl-webgl-gpu--sampler c
                               :min (if (memq (aref d 1) '(nil 0)) 'nearest 'linear)
                               :mag (if (memq (aref d 0) '(nil 0)) 'nearest 'linear)
                               :mip (aref [none nearest linear] mip)
                               :wrap-s (funcall wrap (aref d 3))
                               :wrap-t (funcall wrap (aref d 4))
                               (and compare (list :compare compare))))
                        out)))))))))
    (or reason (nreverse out))))

;;;; WebGL 2.

;; The GPU draws into the drawing buffer of a WebGL 2 context and into single
;; sampled RGBA8 or RGBA32F textures, sampling 2D and cube textures of 8 bit,
;; sRGB and float formats.  Before the CPU does anything, every image the GPU
;; wrote is read back.

(defun nl-webgl-gpu--es3-target-reason (gl)
  "Return why the GPU cannot write the current target of WebGL 2 context GL."
  (let ((fb (nl-webgl--context-framebuffer gl)))
    (cond
     ((not fb)
      (and (not (eql (nl-webgl2--state-draw-buffer (nl-webgl--context-es3 gl))
                     nl-webgl-BACK))
           "WebGL 2 draw buffer not BACK"))
     ((not (equal (nl-webgl2--pass-list gl) '(0))) "several or other draw buffers")
     ((nl-webgl2--multisampled-p fb)
      (let ((color (nl-webgl2--color fb 0))
            (depth (or (nl-webgl--framebuffer-depth fb)
                       (nl-webgl--framebuffer-depth-stencil fb)))
            (stencil (or (nl-webgl--framebuffer-stencil fb)
                         (nl-webgl--framebuffer-depth-stencil fb))))
        (cond
         ((not (and color (nl-webgl--renderbuffer-p (aref color 0))
                    (eql (nl-webgl--renderbuffer-format (aref color 0))
                         nl-webgl-RGBA8)))
          "multisampled colour that is no RGBA8 renderbuffer")
         ((and depth (not (nl-webgl--renderbuffer-p (aref depth 0))))
          "multisampled depth that is no renderbuffer")
         ((and stencil (not (and depth (eq (aref depth 0) (aref stencil 0)))))
          "separate multisampled depth and stencil"))))
     (t
      (let* ((color (nl-webgl2--color fb 0))
             (object (and color (aref color 0)))
             (level (and (nl-webgl--texture-p object)
                         (memql (aref color 1) (list nl-webgl-TEXTURE_2D))
                         (nl-webgl-gpu--level object 0 (aref color 2)))))
        (cond
         ((not level) "colour attachment that is no 2D texture")
         ((and (> (length level) 7)
               (not (memql (aref level 7)
                           (list nl-webgl-RGBA nl-webgl-RGBA8 #x881A ; RGBA16F
                                 nl-webgl-RGBA32F))))
          (format "WebGL 2 render target format #x%X" (aref level 7)))))))))

(declare-function nl-webgl2--multisampled-p "nl-webgl2-fbo")
(declare-function nl-webgl2--pass-list "nl-webgl2-fbo")
(declare-function nl-webgl2--state-read-buffer "nl-webgl2")
(declare-function nl-webgl2--color "nl-webgl2-fbo")
(declare-function nl-webgl2--describe "nl-webgl2-texture")
(declare-function nl-webgl2--sampler-more "nl-webgl2-texture")

(defconst nl-webgl-gpu--es3-sampled
  '(#x1908 #x1907 #x8058 #x8051 #x8229 #x822B #x8D62 #x8056 #x8057 ; 8 bit
    #x8C43 #x8C41                                                  ; sRGB
    #x822D #x822F #x881B #x881A #x822E #x8230 #x8815 #x8814)       ; float
  "Internal formats of the textures the GPU samples.")

(defun nl-webgl-gpu--srgb-p (level)
  (and (> (length level) 7) (memql (aref level 7) '(#x8C43 #x8C41)) t))

(defun nl-webgl-gpu--es3-texture-reason (gl entry)
  "Return why the GPU cannot sample ENTRY, [UNIT TEXTURE CUBE], in GL."
  (let ((texture (aref entry 1)))
    (cond
     (texture
      (let ((p (nl-webgl--texture-es3 texture))
            (level (nl-webgl-gpu--level texture 0 0)))
        (cond
         ((not (and (eql (or (plist-get p :base-level) 0) 0)
                    (>= (or (plist-get p :max-level) 1000) 1000)
                    (<= (or (plist-get p :min-lod) -1000) -1000)
                    (>= (or (plist-get p :max-lod) 1000) 1000)
                    (or (not level) (nl-webgl--depth-format-p (aref level 2))
                        (eql (or (plist-get p :compare-mode) nl-webgl-NONE)
                             nl-webgl-NONE))))
          "texture with level, LOD or compare parameters")
         ((and level (> (length level) 7)
               (not (nl-webgl--depth-format-p (aref level 2)))
               (not (memql (aref level 7) nl-webgl-gpu--es3-sampled)))
          (format "WebGL 2 texture format #x%X" (aref level 7)))))))))

(defun nl-webgl-gpu--es3-reason (gl call)
  "Return why the GPU cannot do CALL of the WebGL 2 context GL, or nil."
  (let* ((state (nl-webgl--context-es3 gl))
         (data (nl-webgl--program-es3 (nl-webgl--call-program call)))
         (feedback (nl-webgl2--feedback-of gl)))
    (or (nl-webgl-gpu--es3-target-reason gl)
        (and (nl-webgl2--state-queries state) "active query")
        (and (nl-webgl2--feedback-active feedback)
             (not (nl-webgl2--feedback-paused feedback))
             "transform feedback")
        (and data (nl-webgl2--link-flat data) "flat varyings")
        ;; Unsupported sampler types also leave `textures' out of step.
        (cl-loop for u across (nl-webgl--program-uniforms (nl-webgl--call-program call))
                 for type = (aref u 1)
                 when (memql type (list #x8B5F #x8DC1 #x8DC4 #x8DC5 #x8DCA
                                        #x8DCB #x8DCC #x8DCF #x8DD2 #x8DD3 #x8DD4
                                        #x8DD7))
                 return "3D, array, shadow or integer sampler")
        (cl-loop for a in (nl-webgl--call-attributes call)
                 unless (memql (aref a 4)
                               (list nl-webgl-BYTE nl-webgl-UNSIGNED_BYTE
                                     nl-webgl-SHORT nl-webgl-UNSIGNED_SHORT
                                     nl-webgl-FLOAT))
                 return "WebGL 2 attribute type")
        (cl-loop for entry across (nl-webgl--call-textures call)
                 thereis (nl-webgl-gpu--es3-texture-reason gl entry)))))

(defun nl-webgl-gpu--draw (c call)
  "Add CALL to the batch of context C.  Return non-nil when it is done."
  (let* ((ir (nl-webgl--call-ir call))
         (state (nl-webgl--call-state call))
         (plist (nl-webgl--call-target call))
         (program (cond ((not ir) "program of Lisp functions")
                        (t (nl-webgl-gpu--program c ir))))
         target attributes textures)
    (cond
     ((nl-webgl-gpu--multisampled-depth-p c)
      (nl-webgl-gpu--fall-back c "antialiased canvas with depth or stencil"))
     ((stringp program) (nl-webgl-gpu--fall-back c program))
     ((nl-webgl-gpu--program-integer program)
      (nl-webgl-gpu--fall-back c "integer attribute"))
     ((and (nl-webgl--context-es3 (nl-webgl-gpu--context-gl c))
           (nl-webgl-gpu--es3-reason (nl-webgl-gpu--context-gl c) call))
      (nl-webgl-gpu--fall-back
       c (nl-webgl-gpu--es3-reason (nl-webgl-gpu--context-gl c) call)))
     ((> (plist-get state :line-width) 1) (nl-webgl-gpu--fall-back c "wide lines"))
     ((and (= (plist-get plist :samples) 4)
           (or (plist-get state :sample-coverage)
               (plist-get state :alpha-to-coverage)))
      (nl-webgl-gpu--fall-back c "sample coverage"))
     ((stringp (setq target (nl-webgl-gpu--target-of c plist)))
      (nl-webgl-gpu--fall-back c target))
     ((stringp (setq textures (nl-webgl-gpu--textures c call)))
      (nl-webgl-gpu--fall-back c textures))
     (t (setq attributes (mapcar (lambda (a) (nl-webgl-gpu--attribute c a))
                                 (nl-webgl--call-attributes call)))
        (nl-webgl-gpu--submit c call program state target attributes textures)))))

(defun nl-webgl-gpu--submit (c call program state target attributes textures)
  "Append the draw of CALL to the batch of context C."
  (let* ((place (nl-webgl-gpu--place c target))
         (w (nl-webgl-gpu--target-width target))
         (h (nl-webgl-gpu--target-height target))
         (depth (and (plist-get state :depth) (nl-webgl-gpu--target-depth target)
                     (plist-get state :depth)))
         (stencil (and (plist-get state :stencil) (nl-webgl-gpu--target-stencil target)
                       (plist-get state :stencil)))
         (viewport (nl-webgl-gpu--rectangle (plist-get state :viewport)))
         (scissor (if (plist-get state :scissor)
                      (nl-webgl-gpu--rectangle (plist-get state :scissor))
                    (list 0 0 w h))))
    (cond
     ((not (nl-webgl-gpu--prepare c target place depth stencil))
      (nl-webgl-gpu--fall-back c "multisampled depth from the CPU"))
     ((or (<= (nth 2 viewport) 0) (<= (nth 3 viewport) 0)
          (= (nl-webgl--call-count call) 0))
      t)
     (t
      (let* ((index (nl-webgl-gpu--indices c call))
             (blend (plist-get state :blend))
             (mask (plist-get state :color-mask))
             (cull (plist-get state :cull))
             (offset (plist-get state :polygon-offset))
             (front (/= (plist-get state :front-face) nl-webgl-CCW))
             (bits (logior (if (aref mask 0) 1 0) (if (aref mask 1) 2 0)
                           (if (aref mask 2) 4 0)
                           (if (and (aref mask 3) (nl-webgl-gpu--target-alpha target))
                               8 0)))
             ;; The modules are long strings: keep them out of the key.
             (key (list (nl-webgl-gpu--program-id program)
                        :format (nl-webgl-gpu--store-format
                                 (nl-webgl-gpu--target-store target))
                        :samples (nl-webgl-gpu--store-samples
                                  (nl-webgl-gpu--target-store target))
                        :depth-buffer (and (nth 1 place) t)
                        :topology (nth 3 index)
                        :cull (cond ((not cull) 'none) ((= cull nl-webgl-FRONT) 'front)
                                    ((= cull nl-webgl-BACK) 'back) (t 'both))
                        :front (if front 'ccw 'cw)
                        :depth-test (and depth (aref nl-webgl-gpu--functions
                                                     (- (car depth) #x200)))
                        :depth-write (and depth (nth 1 depth))
                        :stencil (and stencil (nl-webgl-gpu--stencil-face (car stencil)))
                        :stencil-back (and stencil
                                           (nl-webgl-gpu--stencil-face (cadr stencil)))
                        :blend (and blend
                                    (let ((s (car blend)))
                                      (list (nl-webgl-gpu--factor (aref s 2))
                                            (nl-webgl-gpu--factor (aref s 3))
                                            (nl-webgl-gpu--equation (aref s 0))
                                            (nl-webgl-gpu--factor (aref s 4))
                                            (nl-webgl-gpu--factor (aref s 5))
                                            (nl-webgl-gpu--equation (aref s 1)))))
                        :color-mask bits
                        :polygon-offset (and offset (list (car offset) (cdr offset)))
                        :bindings (let ((out nil))
                                    (dolist (a attributes (nreverse out))
                                      (push (cons (nth 2 a) (nth 4 a)) out)))
                        :attributes (let ((out nil) (i 0))
                                      (cl-mapc
                                       (lambda (a spec)
                                         (push (list (aref spec 0) i (nth 3 a) 0) out)
                                         (setq i (1+ i)))
                                       attributes (nl-webgl--call-attributes call))
                                      (nreverse out))))
             (pipelines (nl-webgl-gpu--context-pipelines c))
             (pipeline (gethash key pipelines)))
        (unless pipeline
          (when (> (hash-table-count pipelines) 900)
            (nl-webgl-gpu--flush c)
            (maphash (lambda (_ p) (nelisp-gpu-draw-free-pipeline p)) pipelines)
            (clrhash pipelines))
          (setq pipeline (apply #'nelisp-gpu-draw-pipeline
                                (nl-webgl-gpu--program-vertex program)
                                (nl-webgl-gpu--program-fragment program)
                                (cdr key)))
          (puthash key pipeline pipelines))
        (let ((range (and depth (nth 2 depth)))
              (b (nl-webgl-gpu--batch-for c place)))
          (push (list :pipeline pipeline
                      :viewport viewport
                      :depth-range (if range (list (aref range 0) (aref range 1)) '(0 1))
                      :scissor (let ((x0 (max 0 (nth 0 scissor)))
                                     (y0 (max 0 (nth 1 scissor))))
                                 (list x0 y0
                                       (max 0 (- (min w (+ (nth 0 scissor)
                                                           (nth 2 scissor)))
                                                 x0))
                                       (max 0 (- (min h (+ (nth 1 scissor)
                                                           (nth 3 scissor)))
                                                 y0))))
                      :blend-color (and blend (append (cadr blend) nil))
                      :stencil-ref (and stencil
                                        (list (nl-webgl-gpu--clamp (aref (car stencil) 1) 0 255)
                                              (nl-webgl-gpu--clamp (aref (cadr stencil) 1) 0 255)))
                      :push (and (nl-webgl-gpu--program-push program)
                                 (list h 1 0 0))
                      :buffers (mapcar (lambda (a) (cons (nth 0 a) (nth 1 a))) attributes)
                      :index (car index)
                      :first (nth 1 index)
                      :count (nth 2 index)
                      :instances (nl-webgl--call-instances call)
                      :uniform (nl-webgl-gpu--uniforms program
                                                       (nl-webgl--call-uniforms call))
                      :textures textures)
                (nl-webgl-gpu--batch-draws b))
          (cl-incf (nl-webgl-gpu--context-draws c))
          (cl-incf nl-webgl-gpu-total-draws)
          (nl-webgl-gpu--wrote target (and depth (nth 1 depth)) stencil)
          (when (>= (cl-incf (nl-webgl-gpu--batch-count b)) nl-webgl-gpu-draw-limit)
            (nl-webgl-gpu--flush c)))
        t)))))

;;;; Clearing.

(defun nl-webgl-gpu--clear (c plist mask color depth stencil)
  "Clear on the GPU in context C.  Return non-nil when done."
  (let* ((gl (nl-webgl-gpu--context-gl c))
         (target (cond
                  ((nl-webgl-gpu--multisampled-depth-p c)
                   "antialiased canvas with depth or stencil")
                  ((and (nl-webgl--context-es3 gl)
                        (nl-webgl-gpu--es3-target-reason gl)))
                  (t (nl-webgl-gpu--target-of c plist)))))
    (if (stringp target)
        (nl-webgl-gpu--fall-back c target)
      (let* ((place (nl-webgl-gpu--place c target))
             (w (nl-webgl-gpu--target-width target))
             (h (nl-webgl-gpu--target-height target))
             (bounds (plist-get plist :bounds))
             (rect (nl-webgl-gpu--rectangle
                    (vector (nth 0 bounds) (nth 1 bounds)
                            (max 0 (- (nth 2 bounds) (nth 0 bounds)))
                            (max 0 (- (nth 3 bounds) (nth 1 bounds))))))
             (full (equal rect (list 0 0 w h)))
             (cm (plist-get plist :color-mask))
             (color-bits (logior (if (aref cm 0) 1 0) (if (aref cm 1) 2 0)
                                 (if (aref cm 2) 4 0) (if (aref cm 3) 8 0)))
             (stencil-mask (logand (plist-get plist :stencil-mask) 255))
             (do-color (/= 0 (logand mask nl-webgl-COLOR_BUFFER_BIT)))
             (do-depth (and (/= 0 (logand mask nl-webgl-DEPTH_BUFFER_BIT))
                            (nl-webgl-gpu--target-depth target)))
             (do-stencil (and (/= 0 (logand mask nl-webgl-STENCIL_BUFFER_BIT))
                              (nl-webgl-gpu--target-stencil target)))
             (color-full (and full (= color-bits 15)))
             (stencil-full (and full (= stencil-mask 255))))
        (cond
         ((or (<= (nth 2 rect) 0) (<= (nth 3 rect) 0)
              (not (or do-color do-depth do-stencil)))
          t)
         (t
          ;; What is only partly cleared has to be there first.
          (when (and do-color (not color-full))
            (nl-webgl-gpu--current-color c (nl-webgl-gpu--target-store target) place))
          (if (or (and do-depth (not full)
                       (not (nl-webgl-gpu--current-depth
                             c (nl-webgl-gpu--target-dstore target) place 'depth
                             (nl-webgl-gpu--target-depth target)
                             (nl-webgl-gpu--target-depth-scale target))))
                  (and do-stencil (not stencil-full)
                       (not (nl-webgl-gpu--current-depth
                             c (nl-webgl-gpu--target-dstore target) place 'stencil
                             (nl-webgl-gpu--target-stencil target) 255))))
              (nl-webgl-gpu--fall-back c "multisampled depth from the CPU")
            (nl-webgl-gpu--batch-clearing
             c place
             (append
              (list :rect rect)
              (and do-color
                   (list :clear-color
                         (list (aref color 0) (aref color 1) (aref color 2)
                               (if (nl-webgl-gpu--target-alpha target) (aref color 3) 1.0))
                         :color-mask (if color-full 15 color-bits)))
              (and do-depth (list :clear-depth depth))
              (and do-stencil (list :clear-stencil (logand stencil 255)
                                    :stencil-mask stencil-mask))))
            (nl-webgl-gpu--wrote target do-depth do-stencil)
            (unless do-color
              (setf (nl-webgl-gpu--store-color (nl-webgl-gpu--target-store target))
                    'gpu)
              (unless (eq (nl-webgl-gpu--store-object
                           (nl-webgl-gpu--target-store target))
                          'drawing-buffer)
                (nl-webgl-gpu--current-color
                 c (nl-webgl-gpu--target-store target) place)))
            t)))))))

;;;; The back end.

(defun nl-webgl-gpu--usable (c)
  "Return non-nil when context C may draw on the GPU."
  (nl-webgl-gpu--alive c))

(defun nl-webgl-gpu--store-for (c object)
  (if (eq object 'drawing-buffer) (nl-webgl-gpu--context-drawing c)
    (gethash object (nl-webgl-gpu--context-stores c))))

(defun nl-webgl-gpu--sync (c object write)
  "Bring the Lisp colour of OBJECT up to date; WRITE if it will change.
In a WebGL 2 context a write also takes back depth and stencil, and marks the
texture copies stale: the CPU writes textures there in ways not reported."
  (let ((store (nl-webgl-gpu--store-for c object))
        (es3 (and write (nl-webgl--context-es3 (nl-webgl-gpu--context-gl c)))))
    (when es3
      (nl-webgl-gpu--guard c (nl-webgl-gpu--take-all c)))
    (when (and store (nl-webgl-gpu--store-size store))
      (nl-webgl-gpu--guard c
        (nl-webgl-gpu--read-depth-texture c store)
        (when write (setf (nl-webgl-gpu--store-depth store) 'cpu))))
    (when (and store (nl-webgl-gpu--store-image store))
      (nl-webgl-gpu--guard c
        (nl-webgl-gpu--read-color
         c store (and (not write) (eq object 'drawing-buffer)))
        (when write
          (setf (nl-webgl-gpu--store-color store) 'cpu)
          (when (nl-webgl-gpu--multisampled-p c store)
            (setf (nl-webgl-gpu--store-depth store) 'cpu
                  (nl-webgl-gpu--store-stencil store) 'cpu)))))))

(defun nl-webgl-gpu--discard (c object)
  "Forget the GPU copy of OBJECT, which was replaced in Lisp."
  (cond
   ((nl-webgl--buffer-p object) (nl-webgl-gpu--forget-buffer c object))
   ((and (nl-webgl--renderbuffer-p object)
         (progn (nl-webgl-gpu--discard-pair c object) nil)))
   ((eq object 'drawing-buffer)
    (let ((store (nl-webgl-gpu--context-drawing c)))
      (when store
        (setf (nl-webgl-gpu--store-color store) 'cpu
              (nl-webgl-gpu--store-depth store) 'cpu
              (nl-webgl-gpu--store-stencil store) 'cpu))))
   (t (let ((store (gethash object (nl-webgl-gpu--context-stores c))))
        (when store
          (nl-webgl-gpu--free-store c store)
          (remhash object (nl-webgl-gpu--context-stores c)))))))

(defun nl-webgl-gpu--backend (c)
  "Return the back end of context C."
  (nl-webgl--backend-make
   :blit (lambda (_gl mask src dst)
           (and (nl-webgl-gpu--usable c)
                (nl-webgl-gpu--guard c (nl-webgl-gpu--blit c mask src dst))))
   :draw (lambda (_gl call)
           (and (nl-webgl-gpu--usable c)
                (nl-webgl-gpu--guard c (nl-webgl-gpu--draw c call))))
   :clear (lambda (_gl target mask color depth stencil)
            (and (nl-webgl-gpu--usable c)
                 (nl-webgl-gpu--guard c
                   (nl-webgl-gpu--clear c target mask color depth stencil))))
   :sync (lambda (_gl object write) (nl-webgl-gpu--sync c object write))
   :discard (lambda (_gl object)
              (nl-webgl-gpu--guard c (nl-webgl-gpu--discard c object)))
   :release (lambda (_gl object)
              (nl-webgl-gpu--guard c (nl-webgl-gpu--discard c object)))
   :finish (lambda (_gl) (nl-webgl-gpu--guard c (nl-webgl-gpu--flush c)))
   :present (lambda (_gl out)
              (and (nl-webgl-gpu--usable c)
                   (nl-webgl-gpu--guard c (nl-webgl-gpu--present c out))))
   :present-bytes (lambda (_gl)
                    (and (nl-webgl-gpu--usable c)
                         (nl-webgl-gpu--guard c (nl-webgl-gpu--present-bytes c))))
   :data c))

(defun nl-webgl-gpu--data (gl)
  "Return the GPU context of GL, or nil."
  (let ((b (nl-webgl--context-backend gl)))
    (and b (let ((c (nl-webgl--backend-data b)))
             (and (nl-webgl-gpu--context-p c) c)))))

(defun nl-webgl-gpu--probe-samples ()
  "Return non-nil when the server can move the samples of 4-sample images."
  (let ((color nil) (depth nil) (buffer nil))
    (unwind-protect
        (condition-case nil
            (progn (setq color (nelisp-gpu-draw-image 4 4 :samples 4)
                         depth (nelisp-gpu-draw-image 4 4 :kind 'depth :samples 4)
                         buffer (nelisp-gpu-server-alloc (* 4 4 12)))
                   (nelisp-gpu-draw-ms-copy color depth buffer)
                   t)
          (error nil))
      (when color (nelisp-gpu-draw-free-image color))
      (when depth (nelisp-gpu-draw-free-image depth))
      (when buffer (nelisp-gpu-server-free buffer)))))

;;;###autoload
(defun nl-webgl-gpu-attach (gl &rest options)
  "Let the GPU draw for the context GL.  Return GL, or nil without a GPU.
OPTIONS is a plist; :program is the server program to run."
  (nl-webgl--check gl)
  (if (nl-webgl-gpu--data gl) gl
    (condition-case err
        (let ((nelisp-gpu-server-bin
               (or (plist-get options :program) nelisp-gpu-server-bin)))
          (unless (nelisp-gpu-server-up-p) (nelisp-gpu-server-start))
          ;; The first drawing request sets up the graphics side.
          (nelisp-gpu-draw-free-image (nelisp-gpu-draw-image 4 4 :samples 4))
          (let ((c (nl-webgl-gpu--context-make
                    :gl gl :server nelisp-gpu--server-proc
                    :msaa (nl-webgl-gpu--probe-samples)
                    :stores (make-hash-table :test 'eq)
                    :buffers (make-hash-table :test 'eq)
                    :programs (make-hash-table :test 'eq)
                    :pipelines (make-hash-table :test 'equal)
                    :samplers (make-hash-table :test 'equal)
                    :constants (make-hash-table :test 'equal))))
            (nl-webgl-set-backend gl (nl-webgl-gpu--backend c))
            gl))
      (error (nl-webgl-gpu--complain (error-message-string err)) nil))))

(defun nl-webgl-gpu-attached-p (gl)
  "Return non-nil when the GPU draws for GL."
  (let ((c (nl-webgl-gpu--data gl)))
    (and c (not (nl-webgl-gpu--context-dead c)))))

(defun nl-webgl-gpu-statistics (gl)
  "Return (:draws N :batches N :fallbacks ALIST) for the context GL."
  (let ((c (nl-webgl-gpu--data gl))
        (reasons nil))
    (when c
      (maphash (lambda (k v) (push (cons k v) reasons))
               (nl-webgl-gpu--context-fallbacks c))
      (list :draws (nl-webgl-gpu--context-draws c)
            :batches (nl-webgl-gpu--context-batches c)
            :fallbacks reasons))))

(defun nl-webgl-gpu-pixels (gl)
  "Return the picture shown by GL as ARGB32 bytes (B G R A), top row first.
The colours are those of the drawing buffer, premultiplied when the context
says so.  Unless the context preserves its drawing buffer, it is cleared
afterwards, as `nl-webgl-present' does.  Return nil without a GPU."
  (nl-webgl--check gl)
  (let* ((c (nl-webgl-gpu--data gl))
         (w (nl-webgl--context-width gl))
         (h (nl-webgl--context-height gl))
         (attributes (nl-webgl-get-context-attributes gl)))
    (and c (nl-webgl-gpu--usable c)
         (nl-webgl-gpu--guard c
           (let* ((store (nl-webgl-gpu--drawing c))
                  (place (list (nl-webgl-gpu--store-image store)
                               (nl-webgl-gpu--store-dimage store) 0 0)))
             (nl-webgl-gpu--current-color c store place)
             (nl-webgl-gpu--flush c)
             (prog1 (car (nelisp-gpu-draw-read-frame
                          (nl-webgl-gpu--store-image store) :flip t))
               (nl-webgl-gpu--composited c store place)))))))

(defun nl-webgl-gpu--composited (c store place)
  "Clear the drawing buffer STORE at PLACE of context C after it was shown.
A context which preserves its drawing buffer keeps it."
  (let* ((gl (nl-webgl-gpu--context-gl c))
         (attributes (nl-webgl-get-context-attributes gl)))
    (unless (plist-get attributes :preserve-drawing-buffer)
      (nl-webgl-gpu--batch-clearing
       c place
       (append
        (list :rect (list 0 0 (nl-webgl--context-width gl)
                          (nl-webgl--context-height gl))
              :clear-color (list 0.0 0.0 0.0
                                 (if (plist-get attributes :alpha) 0.0 1.0)))
        (and (nl-webgl-gpu--store-dimage store)
             (list :clear-depth 1.0 :clear-stencil 0))))
      (setf (nl-webgl-gpu--store-shadow store) nil
            (nl-webgl-gpu--store-color store) 'gpu
            (nl-webgl-gpu--store-depth store) 'gpu
            (nl-webgl-gpu--store-stencil store) 'gpu))))

(defun nl-webgl-gpu--unpack-shown (bytes out width height straight)
  "Store the RGBA BYTES, bottom row first, into OUT, top row first.
OUT takes WIDTH by HEIGHT packed pixels.  With STRAIGHT the colours of BYTES
are premultiplied and those of OUT are not."
  (dotimes (y height)
    (let* ((i (* (- height 1 y) width))
           (j (* 4 y width))
           (end (+ i width)))
      (while (< i end)
        (let ((a (aref bytes (+ j 3))))
          (aset out i
                (cond
                 ((or (= a 255) (not straight))
                  (logior (ash (aref bytes j) 24) (ash (aref bytes (+ j 1)) 16)
                          (ash (aref bytes (+ j 2)) 8) a))
                 ((= a 0) 0)
                 (t (let ((half (ash a -1)))
                      (logior
                       (ash (min 255 (/ (+ (* (aref bytes j) 255) half) a)) 24)
                       (ash (min 255 (/ (+ (* (aref bytes (+ j 1)) 255) half) a)) 16)
                       (ash (min 255 (/ (+ (* (aref bytes (+ j 2)) 255) half) a)) 8)
                       a))))))
        (setq i (1+ i) j (+ j 4))))))

(defun nl-webgl-gpu--present (c out)
  "Write what context C shows into OUT, as `nl-webgl-present' does.
Return nil when the newest picture is not on the GPU."
  (let ((store (nl-webgl-gpu--context-drawing c)))
    (when (and store (not (eq (nl-webgl-gpu--store-color store) 'cpu)))
      (nl-webgl-gpu--flush c)
      (let* ((gl (nl-webgl-gpu--context-gl c))
             (attributes (nl-webgl-get-context-attributes gl))
             (image (nl-webgl-gpu--store-image store)))
        (nl-webgl-gpu--unpack-shown
         (nelisp-gpu-draw-read image) out
         (nl-webgl--context-width gl) (nl-webgl--context-height gl)
         (and (plist-get attributes :premultiplied-alpha)
              (plist-get attributes :alpha)))
        (nl-webgl-gpu--composited
         c store (list image (nl-webgl-gpu--store-dimage store) 0 0))
        t))))

(defun nl-webgl-gpu--present-bytes (c)
  "What context C shows, as `nl-webgl-present-bytes' returns it.
Return nil when the newest picture is not on the GPU."
  (let ((store (nl-webgl-gpu--context-drawing c)))
    (when (and store (not (eq (nl-webgl-gpu--store-color store) 'cpu)))
      (nl-webgl-gpu--flush c)
      (let ((image (nl-webgl-gpu--store-image store)))
        (prog1 (nelisp-gpu-draw-read-frame image :flip t)
          (nl-webgl-gpu--composited
           c store (list image (nl-webgl-gpu--store-dimage store) 0 0)))))))

(defun nl-webgl-gpu--new-context (gl)
  "Attach the GPU to the new context GL when `nl-webgl-gpu-auto-attach'."
  (when nl-webgl-gpu-auto-attach (nl-webgl-gpu-attach gl)))

(add-hook 'nl-webgl-context-functions #'nl-webgl-gpu--new-context)

(provide 'nl-webgl-gpu)
;;; nl-webgl-gpu.el ends here
