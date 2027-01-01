;;; nl-webgl-canvas.el --- The picture of a context as a canvas -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Shared by nl-webgl-js and nl-canvas-3d: take what a context shows into a
;; canvas of nl-canvas which has its pixels here.

;;; Code:

(require 'nl-webgl-core)
(require 'nl-canvas)

(defun nl-webgl-canvas-present (gl canvas)
  "Show the picture of GL in CANVAS, of the same size and without a back end.
The bytes of the back end become the frame of CANVAS when it has them, else
the pixels are copied.  The drawing buffer is cleared afterwards unless the
context preserves it."
  (let ((ready (nl-webgl-present-bytes gl)))
    (if ready
        (let* ((attributes (nl-webgl--context-attributes gl))
               (alpha (plist-get attributes :alpha)))
          (nl-canvas--set-frame
           canvas (car ready)
           (and alpha (plist-get attributes :premultiplied-alpha) t)
           (if (or (not alpha) (cdr ready)) t 'no)))
      ;; All of it is replaced, so an older frame need not be unpacked.
      (nl-canvas--drop-frame canvas)
      (nl-webgl-present gl (nl-canvas--canvas-pixels canvas))))
  canvas)

(provide 'nl-webgl-canvas)
;;; nl-webgl-canvas.el ends here
