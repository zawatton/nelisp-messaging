;;; render.el --- frame N of a canvas page as a PNG file  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; NL_PAGE=examples/bounce.html NL_FRAME=60 NL_OUT=frame.png \
;;   emacs -Q --batch -L src -L ../nl-js/src -L ../nl-canvas/src \
;;   -L ../nl-image/src -l examples/render.el
;;
;; NeLisp takes the same arguments.  NL_PAGE is an HTML page or a .js file,
;; NL_FRAME counts animation frames of 1/60 s (default 1), NL_OUT names the
;; picture.  The frames are run one by one and the mean time of one is shown.

;;; Code:

(require 'nl-canvas-host)

(let ((page (or (getenv "NL_PAGE") (error "NL_PAGE names no page")))
      (frames (string-to-number (or (getenv "NL_FRAME") "1")))
      (out (or (getenv "NL_OUT") "frame.png")))
  (unless (and (> frames 0) (<= frames 100000))
    (error "NL_FRAME is not a frame number"))
  (let ((host (nl-canvas-host-open
               page :error (lambda (s) (princ (concat s "\n")))
               :console (lambda (&rest s) (princ (format "%s\n" (car (last s)))))))
        (start (float-time))
        (i 0))
    (while (< i frames)
      (setq i (1+ i))
      (nl-canvas-host-frame host (/ (* i 1000.0) 60)))
    (princ (format "%.1f ms per frame over %d frames\n"
                   (/ (* 1000 (- (float-time) start)) frames) frames))
    (nl-canvas-write-png (plist-get (nl-canvas-host-canvas host) :picture) out)
    (princ (format "wrote %s\n" out))))

;;; render.el ends here
