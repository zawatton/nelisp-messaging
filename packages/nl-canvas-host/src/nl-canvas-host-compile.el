;;; nl-canvas-host-compile.el --- Keep the rasterizer compiled -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The functions of nl-canvas, nl-canvas-gpu and this package are kept compiled by
;; `nl-canvas-cache' in the private cache of nl-js (`nl-js-cache-directory',
;; subdirectory "canvas"), under the switches of nl-js.  Without a cache,
;; nothing is compiled in the foreground until the frames of a page have taken
;; `nl-canvas-host-compile-after' seconds.

;;; Code:

(require 'nl-js)
(require 'nl-canvas-cache)

(defvar nl-canvas-host-compile-after 2.0
  "Seconds of drawing after which the loops are compiled in this process.")

(defconst nl-canvas-host-compile--files
  '("nl-canvas-host-css" "nl-canvas-host-dom" "nl-canvas-host-gpu2d" "nl-canvas-host-js"
    "nl-canvas-host-objects" "nl-canvas-host-2d" "nl-canvas-host")
  "The libraries of this package which are compiled besides the known ones.")

(defun nl-canvas-host-compile--directory ()
  (and nl-js-cache-directory
       (concat (file-name-as-directory (expand-file-name nl-js-cache-directory))
               "canvas")))

(defun nl-canvas-host-compile-load ()
  "Load the compiled loops from the cache.  Non-nil when done."
  (let ((nl-canvas-cache-directory (nl-canvas-host-compile--directory)))
    (nl-canvas-cache-load nl-canvas-host-compile--files)))

(defun nl-canvas-host-compile-start ()
  "Use the cache, else ask a child for it.  Nothing is compiled here."
  (let ((nl-canvas-cache-directory (nl-canvas-host-compile--directory))
        (nl-canvas-cache-program nl-js-background-program)
        ;; The parent must be private too, as for the other files of nl-js.
        (nl-canvas-cache-background
         (and nl-js-cache-directory nl-js-background-compile nl-js--spawn
              (ignore-errors (nl-js--private-directory))
              'always)))
    (nl-canvas-cache-start nl-canvas-host-compile--files)))

(defun nl-canvas-host-compile-now ()
  "Compile the loops in this process."
  (nl-canvas-cache-now))

(provide 'nl-canvas-host-compile)
;;; nl-canvas-host-compile.el ends here
