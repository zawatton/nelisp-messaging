;;; webgl-apps.el --- run the programs of apps/ with nl-js and compare -*- lexical-binding: t; -*-

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; (nla-main APPS BROWSER-OUTPUT SIZE): run every program unchanged and compare
;; the picture with what Chromium drew.  Status 1 when one differs too much.

;;; Code:

(require 'cl-lib)
(require 'nl-webgl-js)

(defvar nl-webgl-gpu-auto-attach nil)
(when (equal (getenv "NL_GPU") "1")
  (setq nl-webgl-gpu-auto-attach t)
  (require 'nl-webgl-gpu))

(defconst nla-read
  "var __px = new Uint8Array(canvas.width * canvas.height * 4);\
gl.readPixels(0, 0, canvas.width, canvas.height, gl.RGBA, gl.UNSIGNED_BYTE, __px);\
var __out = Array.prototype.join.call(__px, \",\");")

(defconst nla-tolerance 3 "Largest difference of a channel that counts as equal.")

(defconst nla-allowances
  '(("grid-lines.js" 0 8)               ; lines of width fwidth
    ("grid-lines.js.aa" 0 8)
    ;; Edges inside a 2D canvas, which nl-canvas antialiases its own way.
    ("canvas2d-texture.js" 76 3)
    ("canvas2d-texture.js.aa" 76 3)
    ("gl-matrix-cube.js.aa" 1 3)        ; 1 pixel on an edge of the cube
    ("twgl-primitives.js.aa" 1 3)       ; 1 pixel on an edge
    ("shadow-map.js.aa" 2 3)            ; 2 pixels on an edge of the box
    ("instances-by-loop.js" 2 3)        ; 2 pixels on edges of rotated squares
    ("instances-by-loop.js.aa" 2 3))
  "List of (NAME PIXELS TOLERANCE) for the programs that need more.")

(defun nla-file (file)
  "Return the text of FILE."
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

(defun nla-run (source size &optional library)
  "Run SOURCE with a canvas of SIZE and return the channel values it read.
LIBRARY is a file run before it."
  (let ((realm (nl-webgl-js-install (nl-js-make-realm))))
    (nl-js-dom-add-element realm "c" "canvas" size size)
    (when library (nl-js-run realm (nla-file library)))
    (nl-js-run realm source)
    (nl-js-run-timers realm 1000)
    (nl-js-run realm nla-read)
    (let ((values (mapcar #'string-to-number
                          (split-string (nl-js-from-utf16 (nl-js-get realm "__out")) ","))))
      ;; The negative control: a picture with red and blue exchanged.
      (if (equal (getenv "NL_TAMPER") "channel") (nla-swap values) values))))

(defun nla-compare (ours theirs tolerance)
  "Return (PIXELS . LARGEST) differing between OURS and THEIRS."
  (let ((count 0) (largest 0))
    (while ours
      (let ((bad 0))
        (dotimes (_ 4)
          (let ((d (abs (- (car ours) (car theirs)))))
            (setq largest (max largest d))
            (when (> d tolerance) (setq bad 1)))
          (setq ours (cdr ours) theirs (cdr theirs)))
        (setq count (+ count bad))))
    (cons count largest)))

;; The rule for NL_GPU=1 is that of webgl-gpu-diff.js.  NL_TAMPER=channel
;; swaps red and blue of our picture and NL_TAMPER=uniform changes the first
;; float uniform of every draw: the comparison must then fail.

(defconst nla-gpu-exceptions
  '(("render-to-texture.js" 1 "a tie on an edge in the texture, magnified")
    ("render-to-texture.js.aa" 1 "as above"))
  "List of (NAME PIXELS WHY) of unexplained pixels allowed with NL_GPU=1.")

(defun nla-gpu-compare (ours theirs size)
  "Return (UNEXPLAINED EDGE LARGEST) of the differences of a GPU picture."
  (let ((a (vconcat theirs)) (b (vconcat ours)) (unexplained 0) (edge 0) (largest 0))
    (unless (and (= (length a) (* 4 size size)) (= (length b) (length a)))
      (error "Bad picture: %d channels from the browser, %d from us"
             (length a) (length b)))
    (dotimes (p (* size size))
      (let ((differs nil))
        (dotimes (c 4)
          (let ((d (abs (- (aref a (+ (* 4 p) c)) (aref b (+ (* 4 p) c))))))
            (setq largest (max largest d))
            (when (> d nla-tolerance) (setq differs t))))
        (when differs
          (let ((x (% p size)) (y (/ p size)) (flat t) (within t))
            (dotimes (c 4)
              (let ((low 255) (high 0) (mine (aref b (+ (* 4 p) c))))
                (dotimes (dv 3)
                  (dotimes (du 3)
                    (let ((u (+ x du -1)) (v (+ y dv -1)))
                      (when (and (< -1 u size) (< -1 v size))
                        (let ((w (aref a (+ (* 4 (+ (* v size) u)) c))))
                          (setq low (min low w) high (max high w)))))))
                (when (> (- high low) 3) (setq flat nil))
                (when (or (< mine (- low 8)) (> mine (+ high 8))) (setq within nil))))
            (if (and within (not flat))
                (setq edge (1+ edge))
              (setq unexplained (1+ unexplained)))))))
    (list unexplained edge largest)))

(defun nla-swap (values)
  "Return the RGBA channel VALUES with red and blue exchanged."
  (let ((v (vconcat values)) (i 0))
    (while (< i (length v))
      (let ((r (aref v i)))
        (aset v i (aref v (+ i 2)))
        (aset v (+ i 2) r))
      (setq i (+ i 4)))
    (append v nil)))

(defun nla-tamper-uniforms ()
  "Change the first float uniform of every draw on the GPU."
  (advice-add
   'nl-webgl-gpu--uniforms :around
   (lambda (f program values)
     (let ((m (cl-find-if-not (lambda (m) (nth 2 m))
                              (nl-webgl-gpu--program-members program))))
       (when m
         (setq values (copy-sequence values))
         (aset values (cadr m) (+ 0.3 (* 0.5 (aref values (cadr m)))))))
     (funcall f program values))))

(defun nla-main (apps browser size &optional only libs shared)
  "Compare the programs of the directory APPS with the pictures in BROWSER.
SIZE is the width and height of the canvas; ONLY limits the run to one file.
Every program runs twice, the second time antialiased.  With LIBS a program
names a library file there on its first line; SHARED is the directory of
common.js when it is not APPS."
  (when (equal (getenv "NL_TAMPER") "uniform") (nla-tamper-uniforms))
  (setq nl-webgl-enable-webgl2 t        ; the programs of apps2/
        nl-webgl-subpixel-bits 4        ; as SwiftShader
        nl-webgl-mirror-sample-depth t)
  (let ((common (nla-file (expand-file-name "common.js" (or shared apps))))
        (failures 0)
        (count 0))
    (dolist (file (directory-files apps nil "\\.js\\'"))
      (unless (or (equal file "common.js")
                  (and only (not (member file (if (listp only) only (list only))))))
        (dolist (suffix '("" ".aa"))
          (setq count (1+ count))
          (let* ((name (concat file suffix))
                 (allowance (assoc name nla-allowances))
                 (source (concat common (nla-file (expand-file-name file apps))))
                 (text (nla-file (expand-file-name file apps)))
                 (library (and libs (string-match "\\`// lib: \\([^ \n]+\\)" text)
                               (expand-file-name (match-string 1 text) libs)))
                 (result
                  (condition-case err
                      (funcall
                       (if nl-webgl-gpu-auto-attach
                           (lambda (ours theirs _)
                             (nla-gpu-compare ours theirs size))
                         #'nla-compare)
                       (nla-run (if (equal suffix "")
                                    source
                                  (string-replace "antialias: false" "antialias: true" source))
                                size library)
                       (mapcar #'string-to-number
                               (split-string
                                (nla-file (expand-file-name (concat name ".pixels") browser)) ","))
                       (or (nth 2 allowance) nla-tolerance))
                    (error (format "%S" err))))
                 (gpu (and nl-webgl-gpu-auto-attach
                           (cadr (assoc name nla-gpu-exceptions))))
                 (ok (and (consp result)
                          (if nl-webgl-gpu-auto-attach
                              (<= (car result) (or gpu 0))
                            (<= (car result) (or (nth 1 allowance) 0))))))
            (unless ok (setq failures (1+ failures)))
            (when (and nl-webgl-gpu-auto-attach (consp result))
              (princ (format "%s %s: unexplained %d (allowed %d) edge %d max %d\n"
                             (if ok "ok  " "FAIL") name (car result) (or gpu 0)
                             (cadr result) (nth 2 result))))
            (princ (if (consp result)
                       (if nl-webgl-gpu-auto-attach ""
                         (format "%s %s: %d differ (allowed %d), max %d\n" (if ok "ok  " "FAIL")
                               name (car result) (or (nth 1 allowance) 0) (cdr result)))
                     (format "FAIL %s: %s\n" name
                             (substring result 0 (min 300 (length result))))))))))
    (when nl-webgl-gpu-auto-attach
      (princ (concat (nl-webgl-gpu-report) "\n")))
    (princ (format "%d programs, %d failures\n" count failures))
    (kill-emacs (if (= failures 0) 0 1))))

;;; webgl-apps.el ends here
