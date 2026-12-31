;;; nl-webgl-gpu-test.el --- tests of nl-webgl-gpu -*- lexical-binding: t; -*-

;;; Commentary:

;; Skipped without a GPU.  NELISP_GPU_LISP names the lisp directory of
;; nelisp-gpu when it is not on `load-path', NELISP_GPU_SERVER the server
;; program when it is not where nelisp-gpu looks.

;;; Code:

(require 'ert)
(require 'nl-webgl)
(require 'nl-webgl2)

(let ((dir (getenv "NELISP_GPU_LISP")))
  (when dir (add-to-list 'load-path dir)))

(defvar nwgt-available
  (condition-case err
      (require 'nl-webgl-gpu)
    (error (message "nl-webgl-gpu tests: skipped, %s" (error-message-string err))
           nil)))

(let ((server (getenv "NELISP_GPU_SERVER")))
  (when (and nwgt-available server)
    (setq nelisp-gpu-server-bin server)))

(defun nwgt-context (gpu &optional attributes)
  "Return a 16 by 16 context with a one-colour program, on the GPU if GPU."
  (let* ((gl (nl-webgl-create-context 16 16 attributes))
         (p (nl-webgl-create-program gl)))
    (when gpu
      (unless (and nwgt-available (nl-webgl-gpu-attach gl))
        (message "nl-webgl-gpu tests: skipped, no GPU")
        (ert-skip "no GPU")))
    (dolist (part (list (cons nl-webgl-VERTEX_SHADER
                              "attribute vec2 p; void main(){gl_Position=vec4(p,0.,1.);}")
                        (cons nl-webgl-FRAGMENT_SHADER
                              "precision mediump float; uniform vec4 c; void main(){gl_FragColor=c;}")))
      (let ((s (nl-webgl-create-shader gl (car part))))
        (nl-webgl-shader-source gl s (cdr part))
        (nl-webgl-compile-shader gl s)
        (nl-webgl-attach-shader gl p s)))
    (nl-webgl-link-program gl p)
    (nl-webgl-use-program gl p)
    (nl-webgl-bind-buffer gl nl-webgl-ARRAY_BUFFER (nl-webgl-create-buffer gl))
    (nl-webgl-buffer-data gl nl-webgl-ARRAY_BUFFER
                          (nl-webgl-float32-array [-1 -1 1 -1 -1 1])
                          nl-webgl-STATIC_DRAW)
    (nl-webgl-enable-vertex-attrib-array gl 0)
    (nl-webgl-vertex-attrib-pointer gl 0 2 nl-webgl-FLOAT nil 0 0)
    (nl-webgl-uniform4f gl (nl-webgl-get-uniform-location gl p "c") 1.0 0.0 0.0 1.0)
    gl))

(defun nwgt-picture (gl)
  "Clear blue, draw the lower left half red and return the pixels."
  (nl-webgl-clear-color gl 0.0 0.0 1.0 1.0)
  (nl-webgl-clear gl nl-webgl-COLOR_BUFFER_BIT)
  (nl-webgl-draw-arrays gl nl-webgl-TRIANGLES 0 3)
  (nl-webgl-pixels gl))

(ert-deftest nl-webgl-gpu-test-draws-and-reads ()
  (let* ((gl (nwgt-context t))
         (px (nwgt-picture gl)))
    (should (= (aref px (+ (* 14 16) 1)) #xff0000ff))
    (should (= (aref px (+ (* 1 16) 14)) #x0000ffff))
    (should (= (plist-get (nl-webgl-gpu-statistics gl) :draws) 1))
    (should-not (plist-get (nl-webgl-gpu-statistics gl) :fallbacks))))

(ert-deftest nl-webgl-gpu-test-display-bytes ()
  (let ((gl (nwgt-context t)))
    (nwgt-picture gl)
    (let ((s (nl-webgl-gpu-pixels gl))
          (at (* 4 (+ (* 14 16) 1))))
      (should (= (length s) 1024))
      (should (equal (list (aref s at) (aref s (+ at 1)) (aref s (+ at 2))) '(0 0 255))))
    ;; The buffer is not preserved.
    (should (= (aref (nl-webgl-pixels gl) 0) 0))))

(ert-deftest nl-webgl-gpu-test-fallback-and-back ()
  (let ((gl (nwgt-context t)))
    (nwgt-picture gl)
    (nl-webgl-line-width gl 2.0)
    (nl-webgl-draw-arrays gl nl-webgl-LINES 0 2)
    (nl-webgl-line-width gl 1.0)
    (should (equal (plist-get (nl-webgl-gpu-statistics gl) :fallbacks)
                   '(("wide lines" . 1))))
    (nl-webgl-draw-arrays gl nl-webgl-TRIANGLES 0 3)
    (should (= (aref (nl-webgl-pixels gl) (+ (* 14 16) 1)) #xff0000ff))))

(ert-deftest nl-webgl-gpu-test-lost-server ()
  (let ((gl (nwgt-context t)))
    (nwgt-picture gl)
    (nelisp-gpu-server-stop)
    (nl-webgl-draw-arrays gl nl-webgl-TRIANGLES 0 3)
    (should-not (nl-webgl-gpu-attached-p gl))
    (should (= (aref (nl-webgl-pixels gl) (+ (* 14 16) 1)) #xff0000ff))))

(ert-deftest nl-webgl-gpu-test-no-server ()
  (unless nwgt-available (ert-skip "no GPU"))
  (when (nelisp-gpu-server-up-p) (nelisp-gpu-server-stop))
  (let ((gl (nl-webgl-create-context 4 4 nil))
        (nl-webgl-gpu--complained nil))
    (should-not (nl-webgl-gpu-attach gl :program "/nonexistent/vkserver"))
    (should-not (nl-webgl-gpu-attached-p gl))))

;; A depth-tested triangle, then a draw only the CPU can do at the same
;; depth: it must lose where the triangle is.  Pixels away from the edges.
(defun nwgt-depth-after-fallback (gl)
  (nl-webgl-enable gl nl-webgl-DEPTH_TEST)
  (nl-webgl-clear gl (logior nl-webgl-COLOR_BUFFER_BIT nl-webgl-DEPTH_BUFFER_BIT))
  (nl-webgl-draw-arrays gl nl-webgl-TRIANGLES 0 3)
  (nl-webgl-uniform4f gl (nl-webgl-get-uniform-location
                          gl (nl-webgl-get-parameter gl nl-webgl-CURRENT_PROGRAM) "c")
                      0.0 1.0 0.0 1.0)
  (nl-webgl-buffer-data gl nl-webgl-ARRAY_BUFFER
                        (nl-webgl-float32-array
                         [-1 -0.5625 1 -0.5625 -1 0.5625 1 0.5625])
                        nl-webgl-STATIC_DRAW)
  (nl-webgl-line-width gl 2.0)
  (nl-webgl-draw-arrays gl nl-webgl-LINES 0 4)
  (let ((px (nl-webgl-pixels gl)))
    (mapcar (lambda (at) (aref px (+ (car at) (* 16 (cdr at)))))
            '((2 . 12) (13 . 12) (2 . 3) (13 . 3)))))

(ert-deftest nl-webgl-gpu-test-fallback-keeps-depth ()
  (dolist (attributes '((:antialias nil) (:antialias t) (:antialias t :depth nil)))
    (let ((gpu (nwgt-context t attributes)))
      (should (equal (nwgt-depth-after-fallback gpu)
                     (nwgt-depth-after-fallback (nwgt-context nil attributes)))))))

;; Stencil, depth and every sample survive the way to the CPU and back.
(defun nwgt-there-and-back (gl)
  (let ((color (nl-webgl-get-uniform-location
                gl (nl-webgl-get-parameter gl nl-webgl-CURRENT_PROGRAM) "c")))
    (nl-webgl-enable gl nl-webgl-DEPTH_TEST)
    (nl-webgl-enable gl nl-webgl-STENCIL_TEST)
    (nl-webgl-depth-func gl nl-webgl-LEQUAL)
    (nl-webgl-clear gl (logior nl-webgl-COLOR_BUFFER_BIT nl-webgl-DEPTH_BUFFER_BIT
                               nl-webgl-STENCIL_BUFFER_BIT))
    (nl-webgl-stencil-func gl nl-webgl-ALWAYS #xa5 255)
    (nl-webgl-stencil-op gl nl-webgl-KEEP nl-webgl-KEEP nl-webgl-REPLACE)
    ;; A sloped triangle, so depths differ between samples.
    (nl-webgl-buffer-data gl nl-webgl-ARRAY_BUFFER
                          (nl-webgl-float32-array [-1 -1 0.9 -1 -0.3 1])
                          nl-webgl-STATIC_DRAW)
    (nl-webgl-draw-arrays gl nl-webgl-TRIANGLES 0 3)
    ;; The CPU: wide lines, only where the triangle was.
    (nl-webgl-stencil-func gl nl-webgl-EQUAL #xa5 255)
    (nl-webgl-uniform4f gl color 0.0 1.0 0.0 1.0)
    (nl-webgl-line-width gl 2.0)
    (nl-webgl-buffer-data gl nl-webgl-ARRAY_BUFFER
                          (nl-webgl-float32-array [-1 -0.6 1 0.7])
                          nl-webgl-STATIC_DRAW)
    (nl-webgl-draw-arrays gl nl-webgl-LINES 0 2)
    ;; The GPU again, behind the first triangle in part.
    (nl-webgl-line-width gl 1.0)
    (nl-webgl-stencil-func gl nl-webgl-ALWAYS 3 255)
    (nl-webgl-uniform4f gl color 0.0 0.0 1.0 1.0)
    (nl-webgl-buffer-data gl nl-webgl-ARRAY_BUFFER
                          (nl-webgl-float32-array [-0.8 1 1 -0.9 1 1])
                          nl-webgl-STATIC_DRAW)
    (nl-webgl-draw-arrays gl nl-webgl-TRIANGLES 0 3)
    (nl-webgl-stencil-func gl nl-webgl-EQUAL 3 255)
    (nl-webgl-uniform4f gl color 1.0 1.0 0.0 1.0)
    (nl-webgl-line-width gl 2.0)
    (nl-webgl-buffer-data gl nl-webgl-ARRAY_BUFFER
                          (nl-webgl-float32-array [-1 0.4 1 -0.2])
                          nl-webgl-STATIC_DRAW)
    (nl-webgl-draw-arrays gl nl-webgl-LINES 0 2)
    (append (nl-webgl-pixels gl) nil)))

(ert-deftest nl-webgl-gpu-test-antialiased-there-and-back ()
  (let* ((attributes '(:antialias t :stencil t))
         (gpu (nwgt-context t attributes))
         (got (nwgt-there-and-back gpu))
         (want (nwgt-there-and-back (nwgt-context nil attributes))))
    (should (equal got want))
    (should (= (plist-get (nl-webgl-gpu-statistics gpu) :draws) 2))
    (should (equal (mapcar #'car (plist-get (nl-webgl-gpu-statistics gpu)
                                            :fallbacks))
                   '("wide lines")))))

;; The picture shown from the GPU is what the CPU would make of the same buffer.
(ert-deftest nl-webgl-gpu-test-present-matches-cpu ()
  (dolist (attributes '((:preserve-drawing-buffer t)
                        (:preserve-drawing-buffer t :premultiplied-alpha nil)
                        (:preserve-drawing-buffer t :alpha nil)))
    (let ((gl (nwgt-context t attributes)))
      (nl-webgl-uniform4f gl (nl-webgl-get-uniform-location
                              gl (nl-webgl-get-parameter gl nl-webgl-CURRENT_PROGRAM) "c")
                          0.4 0.2 0.05 0.3)
      (nl-webgl-draw-arrays gl nl-webgl-TRIANGLES 0 3)
      (let ((shown (nl-webgl-present gl))
            (again (make-vector 256 0)))
        (nl-webgl-pixels gl)
        (nl-webgl--present-cpu gl again)
        (should (equal shown again))))))

;; The images follow the size of the canvas.
(ert-deftest nl-webgl-gpu-test-resize ()
  (let ((gl (nwgt-context t)))
    (nwgt-picture gl)
    (nl-webgl-resize-drawing-buffer gl 32 24)
    (nl-webgl-viewport gl 0 0 32 24)
    (let ((px (nwgt-picture gl)))
      (should (= (length px) (* 32 24)))
      (should (= (aref px (+ (* 22 32) 1)) #xff0000ff))
      (should (= (aref px (+ (* 1 32) 30)) #x0000ffff)))))

;;; nl-webgl-gpu-test.el ends here
;; WebGL 2: a uniform block, a depth test and instances on the GPU, then a
;; blit and a flat varying on the CPU, and a GPU draw over the result.
(defun nwgt-es3 (gpu flat)
  (let* ((gl (nl-webgl2-create-context 16 16 '(:antialias nil)))
         (p (nl-webgl-create-program gl))
         (q (if flat "flat " "")))
    (when gpu
      (unless (and nwgt-available (nl-webgl-gpu-attach gl))
        (ert-skip "no GPU")))
    (dolist (part (list (cons nl-webgl-VERTEX_SHADER
                              (concat "#version 300 es\nin vec2 p; " q "out vec4 v; "
                                      "layout(std140) uniform B { vec4 c; };\n"
                                      "void main(){v=c; gl_Position=vec4(p*0.5+"
                                      "vec2(float(gl_InstanceID)*0.5),0.,1.);}"))
                        (cons nl-webgl-FRAGMENT_SHADER
                              (concat "#version 300 es\nprecision mediump float; " q
                                      "in vec4 v; out vec4 o; void main(){o=v;}"))))
      (let ((s (nl-webgl-create-shader gl (car part))))
        (nl-webgl-shader-source gl s (cdr part))
        (nl-webgl-compile-shader gl s)
        (nl-webgl-attach-shader gl p s)))
    (nl-webgl-link-program gl p)
    (nl-webgl-use-program gl p)
    (nl-webgl-bind-buffer gl nl-webgl-ARRAY_BUFFER (nl-webgl-create-buffer gl))
    (nl-webgl-buffer-data gl nl-webgl-ARRAY_BUFFER
                          (nl-webgl-float32-array [-1 -1 1 -1 -1 1])
                          nl-webgl-STATIC_DRAW)
    (nl-webgl-enable-vertex-attrib-array gl 0)
    (nl-webgl-vertex-attrib-pointer gl 0 2 nl-webgl-FLOAT nil 0 0)
    (nl-webgl-bind-buffer gl #x8A11 (nl-webgl-create-buffer gl))
    (nl-webgl-buffer-data gl #x8A11 (nl-webgl-float32-array [1 0 0 1])
                          nl-webgl-STATIC_DRAW)
    (nl-webgl2-bind-buffer-base
     gl #x8A11 0 (nl-webgl-get-parameter gl #x8A28))
    (nl-webgl-enable gl nl-webgl-DEPTH_TEST)
    (nl-webgl-clear-color gl 0.0 0.0 1.0 1.0)
    (nl-webgl-clear gl (logior nl-webgl-COLOR_BUFFER_BIT nl-webgl-DEPTH_BUFFER_BIT))
    (nl-webgl-draw-arrays-instanced gl nl-webgl-TRIANGLES 0 3 2)
    ;; Moves a part of the drawing buffer through the CPU.
    (let ((fb (nl-webgl-create-framebuffer gl))
          (rb (nl-webgl-create-renderbuffer gl)))
      (nl-webgl-bind-renderbuffer gl nl-webgl-RENDERBUFFER rb)
      (nl-webgl-renderbuffer-storage gl nl-webgl-RENDERBUFFER #x8058 16 16)
      (nl-webgl-bind-framebuffer gl #x8CA9 fb)
      (nl-webgl-framebuffer-renderbuffer gl #x8CA9 nl-webgl-COLOR_ATTACHMENT0
                                         nl-webgl-RENDERBUFFER rb)
      (nl-webgl2-blit-framebuffer gl 0 0 16 16 0 0 16 16
                                  nl-webgl-COLOR_BUFFER_BIT nl-webgl-NEAREST)
      (nl-webgl-bind-framebuffer gl #x8D40 nil))
    (nl-webgl-draw-arrays-instanced gl nl-webgl-TRIANGLES 0 3 2)
    (cons (nl-webgl-pixels gl) gl)))

;; New data in a buffer of indices frees the GPU copy of the old.
(ert-deftest nl-webgl-gpu-test-index-buffer-replaced ()
  (let ((gl (nwgt-context t)))
    (nl-webgl-bind-buffer gl nl-webgl-ELEMENT_ARRAY_BUFFER
                          (nl-webgl-create-buffer gl))
    (dotimes (_ 2)
      (nl-webgl-buffer-data gl nl-webgl-ELEMENT_ARRAY_BUFFER
                            (nl-webgl-uint16-array [0 1 2]) nl-webgl-STATIC_DRAW)
      (nl-webgl-draw-elements gl nl-webgl-TRIANGLES 3 nl-webgl-UNSIGNED_SHORT 0))
    (nl-webgl-pixels gl)
    (should (nl-webgl-gpu-attached-p gl))
    (should-not (plist-get (nl-webgl-gpu-statistics gl) :fallbacks))))

;; Round trips in frames that do not follow one another, or many in one
;; frame, leave the context on the GPU.
(ert-deftest nl-webgl-gpu-test-stays-with-few-trips ()
  (let ((nl-webgl-gpu-retire-after 3)
        (gl (nwgt-context t)))
    (dotimes (i 12)
      (nl-webgl-gpu-end-frame gl)
      (when (zerop (% i 3))
        (dotimes (_ 4)
          (nl-webgl-clear gl nl-webgl-COLOR_BUFFER_BIT)
          (nl-webgl-draw-arrays gl nl-webgl-TRIANGLES 0 3)
          (nl-webgl-line-width gl 2.0)
          (nl-webgl-draw-arrays gl nl-webgl-LINES 0 2)
          (nl-webgl-line-width gl 1.0))))
    (should (nl-webgl-gpu-attached-p gl))))

;; 4 samples into renderbuffers, resolved on the GPU; a blit under a scissor
;; is the CPU's, which needs the samples back.
(defun nwgt-es3-samples (gpu)
  (let* ((gl (nl-webgl2-create-context 16 16 '(:antialias nil)))
         (ms (nl-webgl-create-framebuffer gl))
         (plain (nl-webgl-create-framebuffer gl))
         target pictures)
    (when gpu
      (unless (and nwgt-available (nl-webgl-gpu-attach gl))
        (ert-skip "no GPU")))
    (setq target (nwgt-es3-texture gl #x8058 16 nl-webgl-UNSIGNED_BYTE nil))
    (nl-webgl-bind-framebuffer gl nl-webgl-FRAMEBUFFER plain)
    (nl-webgl-framebuffer-texture-2d gl nl-webgl-FRAMEBUFFER
                                     nl-webgl-COLOR_ATTACHMENT0
                                     nl-webgl-TEXTURE_2D target 0)
    (nl-webgl-bind-framebuffer gl nl-webgl-FRAMEBUFFER ms)
    (dolist (part (list (list #x8058 nl-webgl-COLOR_ATTACHMENT0)
                        (list #x81A6 nl-webgl-DEPTH_ATTACHMENT)))
      (let ((rb (nl-webgl-create-renderbuffer gl)))
        (nl-webgl-bind-renderbuffer gl nl-webgl-RENDERBUFFER rb)
        (nl-webgl2-renderbuffer-storage-multisample
         gl nl-webgl-RENDERBUFFER 4 (car part) 16 16)
        (nl-webgl-framebuffer-renderbuffer
         gl nl-webgl-FRAMEBUFFER (cadr part) nl-webgl-RENDERBUFFER rb)))
    (nl-webgl-bind-buffer gl nl-webgl-ARRAY_BUFFER (nl-webgl-create-buffer gl))
    (nl-webgl-buffer-data gl nl-webgl-ARRAY_BUFFER
                          (nl-webgl-float32-array [-1 -1 1 -0.7 -0.6 1])
                          nl-webgl-STATIC_DRAW)
    (nl-webgl-enable-vertex-attrib-array gl 0)
    (nl-webgl-vertex-attrib-pointer gl 0 2 nl-webgl-FLOAT nil 0 0)
    (nwgt-es3-program
     gl "in vec2 p; void main(){gl_Position=vec4(p,0.,1.);}"
     "precision mediump float; out vec4 o; void main(){o=vec4(0.,1.,0.,1.);}")
    (nl-webgl-enable gl nl-webgl-DEPTH_TEST)
    (nl-webgl-clear-color gl 1.0 0.0 0.0 1.0)
    (dolist (scissor '(nil t))
      (nl-webgl-bind-framebuffer gl nl-webgl-FRAMEBUFFER ms)
      (nl-webgl-clear gl (logior nl-webgl-COLOR_BUFFER_BIT
                                 nl-webgl-DEPTH_BUFFER_BIT))
      (nl-webgl-draw-arrays gl nl-webgl-TRIANGLES 0 3)
      (nl-webgl-bind-framebuffer gl #x8CA8 ms)
      (nl-webgl-bind-framebuffer gl #x8CA9 plain)
      (when scissor
        (nl-webgl-enable gl nl-webgl-SCISSOR_TEST)
        (nl-webgl-scissor gl 0 0 12 12))
      (nl-webgl2-blit-framebuffer gl 0 0 16 16 0 0 16 16
                                  nl-webgl-COLOR_BUFFER_BIT nl-webgl-NEAREST)
      (nl-webgl-bind-framebuffer gl #x8CA8 plain)
      (let ((out (nl-webgl-uint8-array 1024)))
        (nl-webgl-read-pixels gl 0 0 16 16 nl-webgl-RGBA nl-webgl-UNSIGNED_BYTE out)
        (push (nl-webgl--array-data out) pictures)))
    (cons pictures gl)))

(ert-deftest nl-webgl-gpu-test-webgl2-samples ()
  (let ((gpu (nwgt-es3-samples t))
        (cpu (nwgt-es3-samples nil)))
    (cl-mapc (lambda (a b)
               (should (< (cl-loop for x across a for y across b
                                   maximize (abs (- x y)))
                          4)))
             (car gpu) (car cpu))
    (should (= (nl-webgl-get-error (cdr gpu)) 0))
    (should-not (plist-get (nl-webgl-gpu-statistics (cdr gpu)) :fallbacks))))

;; A page that goes back and forth is left to the CPU, and draws the same.
(ert-deftest nl-webgl-gpu-test-retires ()
  (let* ((nl-webgl-gpu-retire-after 3)
         (gpu (nwgt-context t))
         (cpu (nwgt-context nil)))
    (dotimes (_ 5)
      (nl-webgl-gpu-end-frame gpu)
      (dolist (gl (list gpu cpu))
        (nl-webgl-clear gl nl-webgl-COLOR_BUFFER_BIT)
        (nl-webgl-draw-arrays gl nl-webgl-TRIANGLES 0 3)
        (nl-webgl-line-width gl 2.0)
        (nl-webgl-draw-arrays gl nl-webgl-LINES 0 2)
        (nl-webgl-line-width gl 1.0)))
    (should-not (nl-webgl-gpu-attached-p gpu))
    (should (equal (nl-webgl-pixels gpu) (nl-webgl-pixels cpu)))))

(ert-deftest nl-webgl-gpu-test-webgl2 ()
  (dolist (flat '(nil t))
    (let ((gpu (nwgt-es3 t flat))
          (cpu (nwgt-es3 nil flat)))
      (should (equal (car gpu) (car cpu)))
      (should (= (nl-webgl-get-error (cdr gpu)) 0))
      (let ((statistics (nl-webgl-gpu-statistics (cdr gpu))))
        (if flat
            (should (assoc "flat varyings" (plist-get statistics :fallbacks)))
          (should (= (plist-get statistics :draws) 2)))))))

;; WebGL 2: render into a texture with a depth renderbuffer, then sample it
;; and an sRGB texture, then blit on the CPU and sample again on the GPU.
(defun nwgt-es3-program (gl vertex fragment)
  (let ((p (nl-webgl-create-program gl)))
    (dolist (part (list (cons nl-webgl-VERTEX_SHADER vertex)
                        (cons nl-webgl-FRAGMENT_SHADER fragment)))
      (let ((s (nl-webgl-create-shader gl (car part))))
        (nl-webgl-shader-source gl s (concat "#version 300 es\n" (cdr part)))
        (nl-webgl-compile-shader gl s)
        (nl-webgl-attach-shader gl p s)))
    (nl-webgl-link-program gl p)
    (nl-webgl-use-program gl p)
    p))

(defun nwgt-es3-texture (gl internal size type data)
  (let ((texture (nl-webgl-create-texture gl)))
    (nl-webgl-bind-texture gl nl-webgl-TEXTURE_2D texture)
    (nl-webgl-tex-image-2d gl nl-webgl-TEXTURE_2D 0 internal size size 0
                           nl-webgl-RGBA type data)
    (dolist (name (list nl-webgl-TEXTURE_MIN_FILTER nl-webgl-TEXTURE_MAG_FILTER))
      (nl-webgl-tex-parameteri gl nl-webgl-TEXTURE_2D name nl-webgl-NEAREST))
    texture))

(defun nwgt-es3-render (gpu)
  (let* ((gl (nl-webgl2-create-context 16 16 '(:antialias nil)))
         (fb (nl-webgl-create-framebuffer gl))
         (rb (nl-webgl-create-renderbuffer gl))
         target srgb)
    (when gpu
      (unless (and nwgt-available (nl-webgl-gpu-attach gl))
        (ert-skip "no GPU")))
    (setq target (nwgt-es3-texture gl #x8058 8 nl-webgl-UNSIGNED_BYTE nil))
    (setq srgb (nwgt-es3-texture
                gl #x8C43 2 nl-webgl-UNSIGNED_BYTE
                (nl-webgl-uint8-array
                 [128 64 200 255 10 250 90 255 255 0 33 128 77 77 77 255])))
    (nl-webgl-bind-renderbuffer gl nl-webgl-RENDERBUFFER rb)
    (nl-webgl-renderbuffer-storage gl nl-webgl-RENDERBUFFER #x81A6 8 8)
    (nl-webgl-bind-framebuffer gl nl-webgl-FRAMEBUFFER fb)
    (nl-webgl-framebuffer-texture-2d gl nl-webgl-FRAMEBUFFER
                                     nl-webgl-COLOR_ATTACHMENT0
                                     nl-webgl-TEXTURE_2D target 0)
    (nl-webgl-framebuffer-renderbuffer gl nl-webgl-FRAMEBUFFER
                                       nl-webgl-DEPTH_ATTACHMENT
                                       nl-webgl-RENDERBUFFER rb)
    (nl-webgl-bind-buffer gl nl-webgl-ARRAY_BUFFER (nl-webgl-create-buffer gl))
    (nl-webgl-buffer-data gl nl-webgl-ARRAY_BUFFER
                          (nl-webgl-float32-array [-1 -1 1 -1 -1 1])
                          nl-webgl-STATIC_DRAW)
    (nl-webgl-enable-vertex-attrib-array gl 0)
    (nl-webgl-vertex-attrib-pointer gl 0 2 nl-webgl-FLOAT nil 0 0)
    (nwgt-es3-program
     gl "in vec2 p; void main(){gl_Position=vec4(p,0.,1.);}"
     "precision mediump float; out vec4 o; void main(){o=vec4(0.,1.,0.,1.);}")
    (nl-webgl-enable gl nl-webgl-DEPTH_TEST)
    (nl-webgl-viewport gl 0 0 8 8)
    (nl-webgl-clear-color gl 1.0 0.0 0.0 1.0)
    (nl-webgl-clear gl (logior nl-webgl-COLOR_BUFFER_BIT nl-webgl-DEPTH_BUFFER_BIT))
    (nl-webgl-draw-arrays gl nl-webgl-TRIANGLES 0 3)
    (nl-webgl-bind-framebuffer gl nl-webgl-FRAMEBUFFER nil)
    (nl-webgl-viewport gl 0 0 16 16)
    (nwgt-es3-program
     gl "in vec2 p; out vec2 t; void main(){t=p; gl_Position=vec4(p,0.,1.);}"
     (concat "precision mediump float; in vec2 t; uniform sampler2D s; "
             "out vec4 o; void main(){o=texture(s,t+1.);}"))
    (let (pictures)
      (dolist (texture (list target srgb))
        (nl-webgl-bind-texture gl nl-webgl-TEXTURE_2D texture)
        (nl-webgl-clear gl (logior nl-webgl-COLOR_BUFFER_BIT
                                   nl-webgl-DEPTH_BUFFER_BIT))
        (nl-webgl-draw-arrays gl nl-webgl-TRIANGLES 0 3)
        (push (nl-webgl-pixels gl) pictures))
      ;; Read one framebuffer while drawing into another, then out of it on
      ;; the CPU.
      (nl-webgl-bind-framebuffer gl #x8CA8 fb)
      (let ((out (nl-webgl-uint8-array 256)))
        (nl-webgl-read-pixels gl 0 0 8 8 nl-webgl-RGBA nl-webgl-UNSIGNED_BYTE out)
        (push (copy-sequence out) pictures))
      (nl-webgl2-blit-framebuffer gl 0 0 8 8 0 0 16 16
                                  nl-webgl-COLOR_BUFFER_BIT nl-webgl-NEAREST)
      (push (nl-webgl-pixels gl) pictures)
      (cons pictures gl))))

(ert-deftest nl-webgl-gpu-test-webgl2-textures ()
  (let ((gpu (nwgt-es3-render t))
        (cpu (nwgt-es3-render nil)))
    (should (equal (car gpu) (car cpu)))
    (should (= (nl-webgl-get-error (cdr gpu)) 0))
    (should (= (plist-get (nl-webgl-gpu-statistics (cdr gpu)) :draws) 3))))

