;;; nl-image-dump.el --- Decode files for the comparison script  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The file named by NL_IMAGE_LIST names one picture per line.  Each is
;; decoded into a file with the extension .out, holding for each frame
;; "WIDTH HEIGHT DELAY\n" and the R G B A bytes.

;;; Code:

(require 'nl-image)

(defun nl-image-dump--read (file)
  "Return the bytes of FILE."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (let ((coding-system-for-read 'binary))
      (insert-file-contents-literally file))
    (buffer-string)))

(defun nl-image-dump--file (file)
  "Decode FILE and write FILE.out."
  (let ((frames (nl-image-frames (nl-image-dump--read file)))
        (out (concat (file-name-sans-extension file) ".out")))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (dolist (frame frames)
        (let* ((picture (nl-image-frame-picture frame))
               (data (nl-image-picture-data picture))
               (n (length data))
               (bytes (make-string n 0))
               (i 0))
          (while (< i n)
            (aset bytes i (aref data i))
            (setq i (1+ i)))
          (insert (format "%d %d %d\n" (nl-image-picture-width picture)
                          (nl-image-picture-height picture) (nl-image-frame-delay frame))
                  (string-to-unibyte bytes))))
      (let ((coding-system-for-write 'binary))
        (write-region (point-min) (point-max) out nil 'quiet)))))

(require 'nl-image-jpeg)
(require 'nl-image-gif nil t)
(require 'nl-image-webp nil t)
(require 'nl-image-svg nil t)
(nl-image-compile)
(when (fboundp 'nl-canvas-compile)
  (nl-canvas-compile))
(defvar nl-image-svg-fonts)
(let ((font "/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf"))
  (when (file-exists-p font)
    (setq nl-image-svg-fonts (list font))))

(with-temp-buffer
  (insert-file-contents (getenv "NL_IMAGE_LIST"))
  (dolist (file (split-string (buffer-string) "\n" t))
    (condition-case err
        (nl-image-dump--file file)
      (error (princ (format "%s: %S\n" (file-name-nondirectory file) err))))))

;;; nl-image-dump.el ends here
