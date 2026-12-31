;;; nl-webgl-gpu-test.el --- tests of nl-webgl-gpu -*- lexical-binding: t; -*-

;;; Commentary:

;; Skipped without a GPU.  NELISP_GPU_LISP names the lisp directory of
;; nelisp-gpu when it is not on `load-path', NELISP_GPU_SERVER the server
;; program when it is not where nelisp-gpu looks.

;;; Code:

(require 'ert)
(require 'nl-webgl)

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
