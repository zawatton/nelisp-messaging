;;; png-emit.el --- Pictures for png.py  -*- lexical-binding: t; -*-

;; NL_PNG_DIR holds the pictures made by png.py; write ours there too and
;; record the SHA-256 of the RGBA bytes of every picture as Lisp sees it.

;;; Code:

(require 'nl-canvas)

(let* ((dir (file-name-as-directory (getenv "NL_PNG_DIR")))
       (hashes nil)
       (record
        (lambda (name canvas)
          (let ((bytes nil))
            (dotimes (y (nl-canvas-height canvas))
              (dotimes (x (nl-canvas-width canvas))
                (push (apply #'unibyte-string (nl-canvas-get-pixel canvas x y)) bytes)))
            (push (format "%s %s\n" name
                          (secure-hash 'sha256 (apply #'concat (nreverse bytes))))
                  hashes)))))
  (dolist (name '("py-rgba.png" "py-rgb.png" "py-grey.png" "py-greya.png" "py-pal.png"
                  "py-stored.png"))
    (funcall record name (nl-canvas-read-png (concat dir name))))
  (let ((flat (nl-canvas-create 320 240 "#eee"))
        (soft (nl-canvas-create 200 150))
        (gradient (nl-canvas-create-linear-gradient 0 0 200 150)))
    (nl-canvas-set-fill-style flat "#36c")
    (nl-canvas-fill-rect flat 20 20 100 100)
    (nl-canvas-begin-path flat)
    (nl-canvas-arc flat 200 120 80 0 7)
    (nl-canvas-fill flat)
    (nl-canvas-add-color-stop gradient 0 "rgba(255,0,0,0.2)")
    (nl-canvas-add-color-stop gradient 1 "#00f")
    (nl-canvas-set-fill-style soft gradient)
    (nl-canvas-begin-path soft)
    (nl-canvas-ellipse soft 100 75 90 60 0.4 0 7)
    (nl-canvas-fill soft)
    (dolist (pair (list (cons "nl-flat.png" flat) (cons "nl-soft.png" soft)
                        (cons "nl-one.png" (nl-canvas-create 1 1 "#102030"))))
      (nl-canvas-write-png (cdr pair) (concat dir (car pair)))
      (funcall record (car pair) (cdr pair))))
  (let ((coding-system-for-write 'binary))
    (write-region (apply #'concat (nreverse hashes)) nil (concat dir "hashes.txt") nil 'silent)))

;;; png-emit.el ends here
