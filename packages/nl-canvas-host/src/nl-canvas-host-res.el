;;; nl-canvas-host-res.el --- data: addresses, local files and pictures  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; A page reads only `data:' addresses and files below its own directory:
;; no other scheme, no absolute path, no parent directory, no network.

;;; Code:

(require 'nl-canvas)
(require 'nl-image)
(require 'nl-image-canvas)

(defconst nl-canvas-host-res--max-bytes (* 16 1024 1024)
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

(defun nl-canvas-host-res-path (root url)
  "The file that the relative address URL names below ROOT, or nil.
ROOT is the directory of the page."
  (when (and root (stringp url) (< (length url) 1000))
    (let* ((plain (car (split-string url "[?#]")))
           (name (and plain (nl-canvas-host-res--unescape plain))))
      (when name
        (unless (multibyte-string-p name)
          (setq name (decode-coding-string name 'utf-8)))
        (unless (or (equal name "")
                    (string-match-p "\\`[/\\\\~]" name)
                    (string-match-p "[:\\\\\0]" name)
                    (member ".." (split-string name "/")))
          (nl-canvas-host-res--walk
           (file-name-as-directory (expand-file-name root))
           (delete "." (delete "" (split-string name "/")))))))))

(defun nl-canvas-host-res--walk (dir parts)
  "The regular file that the list of names PARTS leads to from DIR, or nil.
No part may be a symbolic link; all but the last must be directories.
The type is taken from the mode string, as NeLisp's `file-regular-p'
is true for pipes and devices, and its `file-truename' keeps links."
  (let ((path (and parts dir)))
    (while (and path parts)
      (let* ((next (concat path (car parts)))
             (mode (and (not (file-symlink-p next))
                        (nth 8 (file-attributes next)))))
        (setq parts (cdr parts)
              path (and mode
                        (eq (aref mode 0) (if parts ?d ?-))
                        (if parts (concat next "/") next)))))
    path))

(defun nl-canvas-host-res-read (root url)
  "The bytes that URL names, a data: address or a file below ROOT, or nil."
  (if (string-prefix-p "data:" url)
      (cdr (nl-canvas-host-res-data-url url))
    (let ((file (nl-canvas-host-res-path root url)))
      (when file
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (insert-file-contents-literally
           file nil 0 (1+ nl-canvas-host-res--max-bytes))
          (and (<= (buffer-size) nl-canvas-host-res--max-bytes)
               (buffer-string)))))))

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
