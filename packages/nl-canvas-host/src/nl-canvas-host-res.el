;;; nl-canvas-host-res.el --- data: addresses, local files and pictures  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; A page reads only `data:' addresses and files below its own directory:
;; no other scheme, no absolute path, no parent directory, no network.

;;; Code:

(require 'nl-canvas)
(require 'nl-image)
(require 'nl-image-canvas)

(defvar nl-canvas-host-res--max-bytes (* 16 1024 1024)
  "Largest address or file read.")

(defconst nl-canvas-host-res--max-pixels (* 4096 4096)
  "Most pixels of a decoded picture.")

(defun nl-canvas-host-res--unescape (s)
  "Replace the %XX sequences of the string S by their bytes."
  (if (not (string-match-p "%" s))
      s
    (let ((i 0) (n (length s)) (out nil))
      (while (< i n)
        (if (and (eq (aref s i) ?%) (< (+ i 2) n)
                 (string-match-p "\\`[0-9A-Fa-f][0-9A-Fa-f]\\'" (substring s (1+ i) (+ i 3))))
            (progn (push (string-to-number (substring s (1+ i) (+ i 3)) 16) out)
                   (setq i (+ i 3)))
          (let ((c (aref s i)))
            (if (< c 128)
                (push c out)
              (dolist (b (append (encode-coding-string (string c) 'utf-8) nil))
                (push b out))))
          (setq i (1+ i))))
      (apply #'unibyte-string (nreverse out)))))

(defun nl-canvas-host-res-data-url (url)
  "Return (MIME . BYTES) of the data: address URL, or nil."
  (when (and (<= (length url) nl-canvas-host-res--max-bytes)
             (string-prefix-p "data:" url))
    (let ((comma (string-search "," url)))
      (when (and comma (< comma 200))
        (let* ((head (substring url 5 comma))
               (body (substring url (1+ comma)))
               (base64 (string-suffix-p ";base64" head))
               (mime (car (split-string (if base64 (substring head 0 -7) head) ";"))))
          (condition-case nil
              (cons (or mime "text/plain")
                    (if base64
                        (base64-decode-string (replace-regexp-in-string "[ \t\n\r]+" "" body))
                      (let ((b (nl-canvas-host-res--unescape body)))
                        (if (multibyte-string-p b) (encode-coding-string b 'utf-8) b))))
            (error nil)))))))

(defun nl-canvas-host-res--type (file)
  "The type letter of FILE itself as `ls' shows it, or nil: ?- ?d ?l ?p ..."
  (let ((mode (nth 8 (file-attributes (directory-file-name file)))))
    (and (stringp mode) (> (length mode) 0) (aref mode 0))))

(defun nl-canvas-host-res-path (root url)
  "The file that the relative address URL names below ROOT, or nil.
ROOT is the directory of the page.  Symbolic links below ROOT are refused, and
so is everything but plain files.  The test looks at every part of the name
and not at `file-truename' and `file-regular-p', which a NeLisp without its
editor image answers wrongly."
  (when (and root (stringp url) (< (length url) 1000))
    (let* ((plain (car (split-string url "[?#]")))
           (name (and plain (nl-canvas-host-res--unescape plain))))
      (when name
        (unless (multibyte-string-p name)
          (setq name (decode-coding-string name 'utf-8-unix)))
        (let ((parts (split-string name "/")))
          (unless (or (equal name "")
                      (string-match-p "\\`[/\\\\~]" name)
                      (string-match-p "[:\\\\\0]" name)
                      (member ".." parts))
            (setq parts (delete "." (delete "" parts)))
            (let ((file (file-name-as-directory (expand-file-name root)))
                  (ok (and parts t)))
              (while (and ok parts)
                (setq file (concat file (car parts))
                      ok (eq (nl-canvas-host-res--type file) (if (cdr parts) ?d ?-)))
                (when (setq parts (cdr parts))
                  (setq file (concat file "/"))))
              (and ok file))))))))

(defun nl-canvas-host-res-resolve (specifier base &optional import)
  "The name that SPECIFIER, found in the script named BASE, stands for, or nil.
The result is a data: address or a name below the directory of the page, with
no `.' and `..' parts.  BASE is such a result, or nil for the page itself.
With IMPORT non-nil SPECIFIER is that of a module import, which has to begin
with ./ or ../ unless it is a data: address.  Return nil for a name outside
the directory, an absolute name and every other scheme."
  (cond
   ((or (not (stringp specifier)) (= (length specifier) 0)) nil)
   ((string-prefix-p "data:" specifier) specifier)
   ((or (> (length specifier) 1000)
        (and import (not (or (string-prefix-p "./" specifier)
                             (string-prefix-p "../" specifier))))
        (and base (string-prefix-p "data:" base)))
    nil)
   (t
    (let* ((end (or (string-match "[?#]" specifier) (length specifier)))
           (name (substring specifier 0 end))
           (parts (and base
                       (cdr (reverse (split-string
                                      (car (split-string base "[?#]")) "/" t)))))
           (ok (not (string-match-p "\\`[/\\~]\\|[:\\\\\0]" name))))
      ;; PARTS holds the directory, innermost first.
      (dolist (part (split-string name "/" t))
        (cond ((equal part "."))
              ((equal part "..") (if parts (pop parts) (setq ok nil)))
              (t (push part parts))))
      (and ok parts
           (concat (mapconcat #'identity (reverse parts) "/")
                   (substring specifier end)))))))

(defun nl-canvas-host-res-read (root url)
  "The bytes that URL names, a data: address or a file below ROOT, or nil."
  (if (string-prefix-p "data:" url)
      (cdr (nl-canvas-host-res-data-url url))
    (let ((file (nl-canvas-host-res-path root url))
          (max nl-canvas-host-res--max-bytes))
      (when (and file (<= (or (nth 7 (file-attributes file)) 0) max))
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (insert-file-contents-literally file nil 0 (1+ max))
          (and (<= (buffer-size) max) (buffer-string)))))))

(defun nl-canvas-host-res-picture (bytes)
  "The picture in BYTES as an nl-canvas picture, or nil."
  (condition-case nil
      (let* ((type (and bytes (nl-image-type bytes)))
             (size (and type (nl-image-size bytes))))
        (when (and size
                   (> (car size) 0) (> (cdr size) 0)
                   (<= (* (car size) (cdr size)) nl-canvas-host-res--max-pixels))
          (if (eq type 'png)
              (nl-canvas-read-png bytes)
            (nl-image-canvas
             (nl-image-decode bytes :max-pixels nl-canvas-host-res--max-pixels)))))
    (nl-image-error nil)
    (nl-canvas-error nil)))

(provide 'nl-canvas-host-res)
;;; nl-canvas-host-res.el ends here
