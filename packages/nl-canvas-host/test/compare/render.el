;;; render.el --- Draw the frames of a comparison plan  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Arguments: PLAN-FILE OUTPUT-DIRECTORY.  Each entry of the plan is
;; (NAME FILE TIMES EVENTS); the events are (TIME TYPE ARGUMENT...).

;;; Code:

(require 'nl-canvas-host)

;; NL_GPU=1 draws WebGL with nl-webgl-gpu, else the CPU does.
(defvar nl-canvas-host-gpu)
(defvar nelisp-gpu-server-bin)
(setq nl-canvas-host-gpu (equal (getenv "NL_GPU") "1"))
(when nl-canvas-host-gpu
  (require 'nl-webgl-gpu)
  (when (getenv "NL_GPU_SERVER")
    (setq nelisp-gpu-server-bin (getenv "NL_GPU_SERVER"))))

;; A page whose plan says "webgl2":true runs with WebGL 2 contexts.
(defvar nl-webgl-enable-webgl2)

(defun render--webgl2-p (file)
  "Non-nil when the plan of FILE asks for WebGL 2."
  (with-temp-buffer
    (insert-file-contents file)
    (and (search-forward "\"webgl2\":true" nil t) t)))

(defun render--event (host event)
  "Send EVENT to HOST."
  (pcase event
    (`(,_ ,(and type (or 'keydown 'keyup)) ,key)
     (nl-canvas-host-key host (if (eq type 'keydown) 'down 'up) key))
    (`(,_ ,type ,x ,y)
     (unless (eq type 'mousemove) (nl-canvas-host-mouse host 'move x y))
     (nl-canvas-host-mouse host (pcase type ('mousemove 'move) ('mousedown 'down) (_ 'up)) x y))))

(defun render--one (job out)
  "Draw the frames of JOB into the directory OUT."
  (pcase-let* ((`(,name ,file ,times ,events) job)
               ;; Else as a host leaves it: WebGL 2 where the GPU draws.
               (nl-webgl-enable-webgl2 (if (render--webgl2-p file) t 'gpu))
               (font (getenv "NL_FONT"))
               (host (nl-canvas-host-open
                      file
                      :width 320 :height 240
                      :seed (string-to-number (getenv "NL_SEED"))
                      :epoch (string-to-number (getenv "NL_EPOCH"))
                      :fonts (list (cons "default" font) (cons "NL" font))
                      :console (lambda (level text) (princ (format "%s %s: %s\n" level name text)))
                      :error (lambda (text) (princ (format "ERR %s: %s\n" name text))))))
    (let ((points nil) (i 0))
      (dolist (e events) (push (cons (car e) e) points))
      (dolist (at times) (push (cons at i) points) (setq i (1+ i)))
      (setq points (sort (nreverse points) (lambda (a b) (< (car a) (car b)))))
      (dolist (point points)
        (nl-canvas-host-frame host (car point))
        (if (integerp (cdr point))
            (nl-canvas-write-png (plist-get (nl-canvas-host-canvas host) :picture)
                                 (format "%s/%s-%d-nl.png" out name (cdr point)))
          (render--event host (cdr point)))))
    (render--report name host)))

(defvar nl-webgl-gpu-total-draws)
(defvar nl-webgl-gpu-fallbacks)

(defun render--report (name host)
  "Say where the canvases of the program NAME were drawn."
  (when (fboundp 'nl-webgl-gpu-report)
    (princ (format "webgl %s: %s\n" name (nl-webgl-gpu-report)))
    (setq nl-webgl-gpu-total-draws 0)
    (clrhash nl-webgl-gpu-fallbacks))
  (let* ((r (nl-canvas-host-report host))
         (where (mapcar (lambda (c) (nth 2 c)) (plist-get r :canvases))))
    (when where
      (princ (format "2d %s: canvases %S, gpu draws %d, fallbacks %S\n" name
                     where (plist-get r :draws) (plist-get r :fallbacks))))))

(let* ((plan (car command-line-args-left))
       (out (cadr command-line-args-left))
       (jobs (with-temp-buffer (insert-file-contents plan) (read (current-buffer)))))
  (setq command-line-args-left nil)
  (nl-canvas-compile)
  (dolist (job jobs)
    (condition-case err
        (render--one job out)
      (error (princ (format "ERR %s: %S\n" (car job) err)))))
  ;; Some NeLisp runtimes go on to read the plan and directory arguments as
  ;; their own and then exit 2.
  (kill-emacs 0))

;;; render.el ends here
