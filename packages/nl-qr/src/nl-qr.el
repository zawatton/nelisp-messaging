;;; nl-qr.el --- QR codes as matrix, SVG and terminal text  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Renders the module matrix of qrencode.el (third-party/qrencode.el,
;; GPL-3.0-or-later, unmodified) as an SVG document or as terminal text.
;; Nothing is sent over the network: a secret in a QR code must never be
;; given to an online QR service.

;;; Code:

;; The seq library of NeLisp 8fb9a7c0a lacks two functions that qrencode.el
;; uses.  They are defined only where they are missing.
(require 'seq)
(eval-and-compile
  (unless (fboundp 'seq-copy)
    (defun seq-copy (sequence)
      "Return a shallow copy of SEQUENCE."
      (copy-sequence sequence)))
  (unless (fboundp 'seq-doseq)
    (defmacro seq-doseq (spec &rest body)
      "Run BODY with (car SPEC) bound to each element of (nth 1 SPEC)."
      (declare (indent 1))
      (list 'mapc (cons 'lambda (cons (list (car spec)) body))
            (nth 1 spec)))))

;; Not named "vendor": the nelix emacs-package build drops such directories.
(eval-and-compile
  (add-to-list 'load-path
               (expand-file-name
                "third-party"
                (file-name-directory (or load-file-name
                                         (and (boundp 'byte-compile-current-file)
                                              byte-compile-current-file)
                                         buffer-file-name
                                         default-directory))))
  (require 'qrencode))

(defun nl-qr-matrix (string &optional errcorr)
  "Return the QR module matrix for STRING as a vector of row vectors.
A module value of 1 is dark.  ERRCORR is L, M, Q, H or nil, which picks
the strongest level that fits the smallest version."
  (qrencode string nil errcorr 'return-raw))

(defun nl-qr-to-svg (string &optional module-px quiet-zone errcorr)
  "Return an SVG document string encoding STRING as a QR code.
MODULE-PX is the module size in pixels (default 8); QUIET-ZONE is the
margin in modules (default 4); ERRCORR is as in `nl-qr-matrix'."
  (let* ((m (nl-qr-matrix string errcorr))
         (n (length m))
         (px (or module-px 8))
         (qz (or quiet-zone 4))
         (total (* px (+ n (* 2 qz))))
         (parts nil))
    (dotimes (y n)
      (let ((row (aref m y)))
        (dotimes (x n)
          (when (eql (aref row x) 1)
            (push (format "M%d %dh%dv%dh-%dz"
                          (* px (+ x qz)) (* px (+ y qz)) px px px)
                  parts)))))
    (concat
     (format "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"%d\" height=\"%d\" viewBox=\"0 0 %d %d\" shape-rendering=\"crispEdges\">"
             total total total total)
     (format "<rect width=\"%d\" height=\"%d\" fill=\"#ffffff\"/>" total total)
     "<path fill=\"#000000\" d=\""
     (mapconcat #'identity (nreverse parts) "")
     "\"/></svg>\n")))

(defun nl-qr-write-svg (string file)
  "Write STRING as a QR code SVG to FILE and return FILE."
  (let ((coding-system-for-write 'utf-8-unix))
    (with-temp-file file
      (insert (nl-qr-to-svg string))))
  file)

(defun nl-qr-to-text (string &optional quiet-zone invert errcorr)
  "Return STRING as a QR code drawn with half-block characters.
Each line holds two rows of modules and ends with a newline.  Dark modules
are drawn in the foreground colour, which suits dark text on a light
background; with INVERT non-nil light modules are drawn instead, for light
text on a dark background.  QUIET-ZONE (default 4) and ERRCORR are as in
`nl-qr-to-svg'."
  (let* ((m (nl-qr-matrix string errcorr))
         (n (length m))
         (qz (or quiet-zone 4))
         (size (+ n (* 2 qz)))
         (ink (if invert 0 1))
         (lines nil)
         (y 0))
    (while (< y size)
      (let ((chars nil))
        (dotimes (x size)
          (let* ((top (nl-qr--module m (- x qz) (- y qz)))
                 (bottom (nl-qr--module m (- x qz) (- (1+ y) qz)))
                 (a (= top ink))
                 (b (and (< (1+ y) size) (= bottom ink))))
            (push (cond ((and a b) #x2588) (a #x2580) (b #x2584) (t ?\s))
                  chars)))
        (push (concat (apply #'string (nreverse chars)) "\n") lines))
      (setq y (+ y 2)))
    (apply #'concat (nreverse lines))))

(defun nl-qr--module (matrix x y)
  "Return module X Y of MATRIX, 0 (light) outside it."
  (let ((n (length matrix)))
    (if (and (>= x 0) (< x n) (>= y 0) (< y n)
             (eql (aref (aref matrix y) x) 1))
        1
      0)))

(provide 'nl-qr)
;;; nl-qr.el ends here
