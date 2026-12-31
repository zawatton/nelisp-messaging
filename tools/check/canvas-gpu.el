;;; canvas-gpu.el --- compare GPU and CPU pixels  -*- lexical-binding: t; -*-
(require 'nl-canvas-gpu)
(require 'nl-canvas-worker)

(when (getenv "NL_GPU_SERVER")
  (setq nelisp-gpu-server-bin (getenv "NL_GPU_SERVER")))

(defvar nl-canvas-gpu-check--create (symbol-function 'nl-canvas-create))

(defun nl-canvas-gpu-check--gpu (width height &optional background)
  (fset 'nl-canvas-create nl-canvas-gpu-check--create)
  (unwind-protect
      (nl-canvas-gpu-create width height :background background)
    (fset 'nl-canvas-create #'nl-canvas-gpu-check--gpu)))

(defun nl-canvas-gpu-check--draw (gpu thunk)
  "Call THUNK with canvases on the GPU when GPU; return its pixels."
  (when gpu (fset 'nl-canvas-create #'nl-canvas-gpu-check--gpu))
  (unwind-protect (funcall thunk)
    (fset 'nl-canvas-create nl-canvas-gpu-check--create)))

(defun nl-canvas-gpu-check--scene (line)
  (let ((request (json-parse-string line :object-type 'alist :array-type 'list
                                    :null-object :null :false-object :false))
        (pixels nil))
    (let ((write (symbol-function 'nl-canvas-worker--write)))
      (fset 'nl-canvas-worker--write
            (lambda (canvas _output)
              (setq pixels (nl-canvas-gpu-pixels canvas))))
      (unwind-protect (nl-canvas-worker--draw request)
        (fset 'nl-canvas-worker--write write)))
    pixels))

(defun nl-canvas-gpu-check ()
  (if (not (nl-canvas-gpu-available-p))
      (princ "canvas-gpu-check: SKIPPED (no usable GPU)\n")
    (nl-canvas-gpu-compile)
    (let* ((tamper (equal (getenv "NL_TAMPER") "1"))
           (cases
            (append
             (mapcar (lambda (line) (lambda () (nl-canvas-gpu-check--scene line)))
                     (split-string (with-temp-buffer
                                     (insert-file-contents (getenv "NL_SCENES"))
                                     (buffer-string))
                                   "\n" t))
             (list (lambda () (nl-canvas-gpu-pixels (nl-canvas-demo))))))
           (failed 0) (n 0))
      (when (getenv "NL_CASES")
        (setq cases (mapcar (lambda (k) (nth (string-to-number k) cases))
                            (split-string (getenv "NL_CASES")))))
      (dolist (thunk cases)
        (let* ((cpu (nl-canvas-gpu-check--draw nil thunk))
               (gpu (progn (nl-canvas-gpu-reset-stats)
                           (nl-canvas-gpu-check--draw t thunk)))
               (worst 0) (over 0) (i 0))
          (when tamper
            (setq gpu (copy-sequence gpu))
            (aset gpu 0 (logxor (aref gpu 0) 128)))
          (while (< i (length cpu))
            (let ((d (abs (- (aref cpu i) (aref gpu i)))))
              (when (> d worst) (setq worst d))
              (when (> d 1) (setq over (1+ over))))
            (setq i (1+ i)))
          (when (> worst 1) (setq failed (1+ failed)))
          (princ (format "case %d: max %d, bytes over 1: %d, %s\n" n worst over
                         (plist-get (nl-canvas-gpu-stats) :fallbacks)))
          (setq n (1+ n))))
      (princ (format "canvas-gpu-check: %d cases, %d failed\n" n failed))
      (kill-emacs (if (= failed 0) 0 1)))))
;;; canvas-gpu.el ends here
