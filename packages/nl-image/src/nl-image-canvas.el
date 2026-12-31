;;; nl-image-canvas.el --- A decoded picture as an nl-canvas canvas  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `nl-image-canvas' gives a canvas that `nl-canvas-draw-image' accepts.

;;; Code:

(require 'nl-image-common)
(require 'nl-canvas)

(defun nl-image-canvas (picture)
  "Return a new canvas holding PICTURE."
  (let* ((width (nl-image-picture-width picture))
         (height (nl-image-picture-height picture))
         (canvas (nl-canvas-create width height))
         (image (nl-canvas-create-image-data width height))
         (from (nl-image-picture-data picture))
         (to (nl-canvas-image-data-data image)))
    (dotimes (i (length from))
      (aset to i (aref from i)))
    (nl-canvas-put-image-data canvas image 0 0)
    canvas))

(provide 'nl-image-canvas)
;;; nl-image-canvas.el ends here
