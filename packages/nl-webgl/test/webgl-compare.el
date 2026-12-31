;;; webgl-compare.el --- draw the comparison scenes with nl-webgl -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; Run by tools/webgl-compare.sh.  NL_SCENES names webgl-scenes.sexp, NL_OUT
;; the directory for NAME.txt (the RGBA bytes read back, bottom row first) and
;; constants.txt.  NL_TAMPER=1 draws slightly differently: the comparison must
;; then fail.  The shader functions mirror the GLSL of webgl-compare.js.

;;; Code:

(require 'nl-webgl)

(defvar nl-webgl-gpu-auto-attach nil)
(when (equal (getenv "NL_GPU") "1")
  (setq nl-webgl-gpu-auto-attach t)
  (require 'nl-webgl-gpu))

(defun nlc-position (attribs out)
  "Copy the first attribute of ATTRIBS into gl_Position of OUT."
  (aset out 0 (aref attribs 0)) (aset out 1 (aref attribs 1))
  (aset out 2 (aref attribs 2)) (aset out 3 (aref attribs 3)))

(defun nlc-flat-vertex (_u a out _env) "Vertex of flat." (nlc-position a out))
(defun nlc-flat-fragment (u _v out _env)
  "Fragment of flat."
  (dotimes (i 4) (aset out i (aref u i)))
  t)
(defun nlc-color-vertex (_u a out _env)
  "Vertex of color."
  (nlc-position a out)
  (dotimes (i 4) (aset out (+ 5 i) (aref a (+ 4 i)))))
(defun nlc-color-fragment (_u v out _env)
  "Fragment of color."
  (dotimes (i 4) (aset out i (aref v i)))
  t)
(defun nlc-uv-vertex (_u a out _env)
  "Vertex of pattern and tex."
  (nlc-position a out)
  (aset out 5 (aref a 4))
  (aset out 6 (aref a 5)))
(defun nlc-pattern-fragment (_u v out _env)
  "Fragment of pattern."
  (let ((c (mod (+ (floor (* (aref v 0) 8.0)) (floor (* (aref v 1) 8.0))) 2)))
    (aset out 0 (float c)) (aset out 1 (aref v 0)) (aset out 2 (aref v 1)) (aset out 3 1.0))
  t)
(defun nlc-tex-fragment (u _v out env)
  "Fragment of tex."
  (nl-webgl-texture2d-varying env (aref u 0) 0 out 0)
  t)
(defun nlc-cube-vertex (_u a out _env)
  "Vertex of cube."
  (nlc-position a out)
  (dotimes (i 3) (aset out (+ 5 i) (aref a (+ 4 i)))))
(defun nlc-cube-fragment (u _v out env)
  "Fragment of cube."
  (nl-webgl-texture-cube-varying env (aref u 0) 0 out 0)
  t)
(defun nlc-point-vertex (u a out _env)
  "Vertex of point."
  (nlc-position a out)
  (aset out 4 (aref u 0)))
(defun nlc-point-fragment (_u _v out env)
  "Fragment of point."
  (aset out 0 (nl-webgl-point-coord-x env))
  (aset out 1 (nl-webgl-point-coord-y env))
  (aset out 2 0.0)
  (aset out 3 1.0)
  t)
(defun nlc-holes-fragment (u _v out env)
  "Fragment of holes."
  (when (/= (% (floor (nl-webgl-frag-coord-x env)) 3) 0)
    (dotimes (i 4) (aset out i (aref u i)))
    t))

(defconst nlc-glsl
  '((flat "" "" "uniform vec4 color; void main(){gl_FragColor=color;}")
    (holes "" "" "uniform vec4 color; void main(){if(mod(floor(gl_FragCoord.x),3.0)==0.0)discard; gl_FragColor=color;}")
    (color "attribute vec4 a1; varying vec4 v;\n" "v=a1;" "varying vec4 v; void main(){gl_FragColor=v;}" "a1")
    (pattern "attribute vec2 a1; varying vec2 v;\n" "v=a1;" "varying vec2 v; void main(){float c=mod(floor(v.x*8.0)+floor(v.y*8.0),2.0); gl_FragColor=vec4(c,v.x,v.y,1.0);}" "a1")
    (tex "attribute vec2 a1; varying vec2 v;\n" "v=a1;" "uniform sampler2D s; varying vec2 v; void main(){gl_FragColor=texture2D(s,v);}" "a1")
    (cube "attribute vec3 a1; varying vec3 v;\n" "v=a1;" "uniform samplerCube s; varying vec3 v; void main(){gl_FragColor=textureCube(s,v);}" "a1")
    (point "uniform float size;\n" "gl_PointSize=size;" "void main(){gl_FragColor=vec4(gl_PointCoord,0.0,1.0);}"))
  "The GLSL of webgl-compare.js: the GPU draws no programs of Lisp functions.")

(defun nlc-glsl-program (gl name)
  "Compile and link the GLSL program NAME for GL."
  (let ((s (assq name nlc-glsl))
        (p (nl-webgl-create-program gl)))
    (dolist (part (list (cons nl-webgl-VERTEX_SHADER
                              (concat "attribute vec4 a0; " (nth 1 s)
                                      "void main(){gl_Position=a0; " (nth 2 s) "}"))
                        (cons nl-webgl-FRAGMENT_SHADER
                              (concat "precision highp float; " (nth 3 s)))))
      (let ((shader (nl-webgl-create-shader gl (car part))))
        (nl-webgl-shader-source gl shader (cdr part))
        (nl-webgl-compile-shader gl shader)
        (nl-webgl-attach-shader gl p shader)))
    (let ((i 0))
      (dolist (a (cons "a0" (nthcdr 4 s)))
        (nl-webgl-bind-attrib-location gl p i a)
        (setq i (1+ i))))
    (nl-webgl-link-program gl p)
    (unless (nl-webgl-get-program-parameter gl p nl-webgl-LINK_STATUS)
      (error "%s: %s" name (nl-webgl-get-program-info-log gl p)))
    p))

(defun nlc-program (gl name)
  "Make the program NAME for GL."
  (let ((p4 (list "a0" nl-webgl-FLOAT_VEC4)))
    (cond
     ((eq name 'flat)
      (nl-webgl-program gl :attributes (list p4) :uniforms (list (list "color" nl-webgl-FLOAT_VEC4))
                        :vertex #'nlc-flat-vertex :fragment #'nlc-flat-fragment
                        :shape '(uniform "color")))
     ((eq name 'holes)
      (nl-webgl-program gl :attributes (list p4) :uniforms (list (list "color" nl-webgl-FLOAT_VEC4))
                        :vertex #'nlc-flat-vertex :fragment #'nlc-holes-fragment))
     ((eq name 'color)
      (nl-webgl-program gl :attributes (list p4 (list "a1" nl-webgl-FLOAT_VEC4)) :varyings 4
                        :vertex #'nlc-color-vertex :fragment #'nlc-color-fragment
                        :shape '(varying 0 4)))
     ((eq name 'pattern)
      (nl-webgl-program gl :attributes (list p4 (list "a1" nl-webgl-FLOAT_VEC2)) :varyings 2
                        :vertex #'nlc-uv-vertex :fragment #'nlc-pattern-fragment))
     ((eq name 'tex)
      (nl-webgl-program gl :attributes (list p4 (list "a1" nl-webgl-FLOAT_VEC2)) :varyings 2
                        :uniforms (list (list "s" nl-webgl-SAMPLER_2D))
                        :vertex #'nlc-uv-vertex :fragment #'nlc-tex-fragment
                        :shape '(texture "s" 0)))
     ((eq name 'cube)
      (nl-webgl-program gl :attributes (list p4 (list "a1" nl-webgl-FLOAT_VEC3)) :varyings 3
                        :uniforms (list (list "s" nl-webgl-SAMPLER_CUBE))
                        :vertex #'nlc-cube-vertex :fragment #'nlc-cube-fragment))
     (t (nl-webgl-program gl :attributes (list p4) :uniforms (list (list "size" nl-webgl-FLOAT))
                          :vertex #'nlc-point-vertex :fragment #'nlc-point-fragment)))))

(defun nlc-noise (count seed limit)
  "Return COUNT pseudo random integers below LIMIT from SEED."
  (let ((v (make-vector count 0))
        (x (+ (* seed 2654435) 12345)))
    (dotimes (i count)
      (setq x (% (+ (* x 1103515245) 12345) 2147483648))
      (aset v i (% (/ x 65536) limit)))
    v))

(defun nlc-kebab (name)
  "Return the nl-webgl function symbol of the WebGL method NAME."
  (let ((case-fold-search nil)
        (s (symbol-name name))
        (out "")
        (i 0))
    (setq s (replace-regexp-in-string "2D" "-2d" s t t))
    (while (< i (length s))
      (let ((c (aref s i)))
        (if (and (>= c ?A) (<= c ?Z))
            (setq out (concat out "-" (char-to-string (+ c 32))))
          (setq out (concat out (char-to-string c)))))
      (setq i (1+ i)))
    (intern (concat "nl-webgl-" out))))

(defun nlc-value (x vars)
  "Evaluate the scene argument X with the alist VARS."
  (cond
   ((or (numberp x) (stringp x) (null x) (eq x t)) x)
   ((symbolp x)
    (if (= (aref (symbol-name x) 0) ?$) (cdr (assq x vars))
      (symbol-value (intern (concat "nl-webgl-" (symbol-name x))))))
   ((eq (car x) 'f32) (nl-webgl-float32-array (cdr x)))
   ((eq (car x) 'u16) (nl-webgl-uint16-array (cdr x)))
   ((eq (car x) 'u8) (nl-webgl-uint8-array (cdr x)))
   ((eq (car x) 'i8) (nl-webgl-int8-array (cdr x)))
   ((eq (car x) 'noise)
    (nl-webgl-uint8-array (nlc-noise (* (nth 1 x) (nth 2 x) (nth 3 x)) (nth 4 x) 256)))
   ((eq (car x) 'noise16)
    (nl-webgl-uint16-array (nlc-noise (* (nth 1 x) (nth 2 x)) (nth 3 x) 65536)))
   ((eq (car x) 'or) (apply #'logior (mapcar (lambda (y) (nlc-value y vars)) (cdr x))))
   (t (error "Bad argument %S" x))))

(defun nlc-scene (commands tamper)
  "Draw COMMANDS and return the Uint8Array of the pixels."
  (let ((gl (nl-webgl-create-context 64 64 '(:stencil t :antialias nil
                                             :preserve-drawing-buffer t)))
        (vars nil)
        (program nil))
    (cl-labels
        ((array-attribute (index size type normalized data)
           (let ((b (nl-webgl-create-buffer gl)))
             (nl-webgl-bind-buffer gl nl-webgl-ARRAY_BUFFER b)
             (nl-webgl-buffer-data gl nl-webgl-ARRAY_BUFFER data nl-webgl-STATIC_DRAW)
             (nl-webgl-enable-vertex-attrib-array gl index)
             (nl-webgl-vertex-attrib-pointer gl index size type normalized 0 0)))
         (run (c)
           (let ((op (car c))
                 (args (cdr c)))
             (cond
              ((eq op 'program)
               (setq program (if nl-webgl-gpu-auto-attach
                                 (nlc-glsl-program gl (car args))
                               (nlc-program gl (car args))))
               (nl-webgl-use-program gl program))
              ((eq op 'attribute)
               (array-attribute (nth 0 args) (nth 1 args) nl-webgl-FLOAT nil
                                (nlc-value (nth 2 args) vars)))
              ((eq op 'attribute8)
               (array-attribute (nth 0 args) (nth 1 args) (nlc-value (nth 2 args) vars)
                                (nth 3 args) (nlc-value (nth 4 args) vars)))
              ((eq op 'elements)
               (let ((b (nl-webgl-create-buffer gl)))
                 (nl-webgl-bind-buffer gl nl-webgl-ELEMENT_ARRAY_BUFFER b)
                 (nl-webgl-buffer-data gl nl-webgl-ELEMENT_ARRAY_BUFFER
                                       (nlc-value (car args) vars) nl-webgl-STATIC_DRAW)))
              ((eq op 'uniform)
               (apply (nlc-kebab (cadr args)) gl
                      (nl-webgl-get-uniform-location gl program (car args))
                      (mapcar (lambda (x) (nlc-value x vars)) (cddr args))))
              ((eq op 'set)
               (push (cons (car args) (run (cadr args))) vars))
              (t (apply (nlc-kebab op) gl
                        (mapcar (lambda (x) (nlc-value x vars)) args)))))))
      (dolist (c commands) (run c)))
    (let ((err (nl-webgl-get-error gl))
          (pixels (nl-webgl-uint8-array (* 64 64 4))))
      (unless (= err 0) (error "GL error %d" err))
      (when tamper
        (nl-webgl-bind-framebuffer gl nl-webgl-FRAMEBUFFER nil)
        (nl-webgl-enable gl nl-webgl-SCISSOR_TEST)
        (nl-webgl-scissor gl 10 10 6 6)
        (nl-webgl-clear-color gl 1 0 1 1)
        (nl-webgl-color-mask gl t t t t)
        (nl-webgl-clear gl nl-webgl-COLOR_BUFFER_BIT))
      (nl-webgl-read-pixels gl 0 0 64 64 nl-webgl-RGBA nl-webgl-UNSIGNED_BYTE pixels)
      pixels)))

;; SwiftShader snaps vertices to 1/16 pixel.
(setq nl-webgl-subpixel-bits 4)

(defun nlc-main ()
  "Draw every scene into NL_OUT."
  (when nl-webgl-gpu-auto-attach
    (add-hook 'kill-emacs-hook (lambda () (princ (concat (nl-webgl-gpu-report) "\n")))))
  (let ((out (getenv "NL_OUT"))
        (tamper (equal (getenv "NL_TAMPER") "1"))
        (scenes (with-temp-buffer
                  (insert-file-contents (getenv "NL_SCENES"))
                  (goto-char (point-min))
                  (read (current-buffer)))))
    (dolist (scene scenes)
      (let ((name (car scene)))
        (condition-case err
            (let ((data (nl-webgl-array-data (nlc-scene (cddr scene) tamper))))
              (with-temp-file (concat out "/" name ".txt")
                (insert (mapconcat #'number-to-string data " "))))
          (error (message "scene %s: %S" name err)))))
    (with-temp-file (concat out "/constants.txt")
      (dolist (n nl-webgl--constant-names)
        (insert (format "%s %d\n" n (symbol-value (intern (format "nl-webgl-%s" n)))))))))

(nlc-main)
;;; webgl-compare.el ends here
