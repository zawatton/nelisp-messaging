;;; nl-canvas-host-gpu2d.el --- 2D canvases of pages on the GPU -*- lexical-binding: t; -*-

;;; Commentary:

;; Where nl-canvas-native is installed and can be used (`nl-canvas-host-native'),
;; machine code draws every 2D canvas first.  After `nl-canvas-host-gpu-max-reads'
;; copies of the picture back to Lisp it goes to Lisp for good.  Not to the GPU:
;; what machine code leaves to Lisp (patterns, conic gradients, cubic pictures,
;; reads), nl-canvas-gpu does too, and it is slower than Lisp for shadows.
;; Measured on NeLisp at 800x600, machine code is as fast as the GPU or up to
;; eight times faster for all that both can draw.
;;
;; Else a 2D canvas draws with nl-canvas-gpu when `nl-canvas-host-gpu' is on, a
;; device is there, it has at least `nl-canvas-host-gpu-min-pixels' pixels and
;; its context was not asked for with willReadFrequently.  After
;; `nl-canvas-host-gpu-max-reads' reads (getImageData, putImageData, the CPU
;; reading the picture back) it goes to the CPU for good, keeping the picture.
;; nl-canvas-gpu is loaded only when wanted.

;;; Code:

(require 'nl-canvas-common)

(defvar nl-canvas-host-gpu)
(declare-function nl-canvas-gpu-available-p "nl-canvas-gpu")
(declare-function nl-canvas-gpu-attach "nl-canvas-gpu")
(declare-function nl-canvas-gpu-release "nl-canvas-gpu")
(declare-function nl-canvas-gpu-discard "nl-canvas-gpu")
(declare-function nl-canvas-gpu-note-read "nl-canvas-gpu")
(declare-function nl-canvas-gpu-reads "nl-canvas-gpu")
(declare-function nl-canvas-native-attach "nl-canvas-native")
(declare-function nl-canvas-native-detach "nl-canvas-native")
(declare-function nl-canvas-native-p "nl-canvas-native")

(defvar nl-canvas-host-gpu-min-pixels (* 128 128)
  "Smaller 2D canvases stay on the CPU.")

(defvar nl-canvas-host-gpu-max-reads 4
  "Reads after which a 2D canvas goes back to the CPU, or to Lisp.")

(defvar nl-canvas-host-native t
  "Non-nil to draw 2D canvases in machine code where that can be used.")

(defun nl-canvas-host-gpu2d-load ()
  "Return non-nil when nl-canvas-gpu could be loaded."
  (condition-case nil (require 'nl-canvas-gpu nil t) (error nil)))

(defun nl-canvas-host-gpu2d-load-native ()
  "Return non-nil when nl-canvas-native could be loaded."
  (condition-case nil (require 'nl-canvas-native nil t) (error nil)))

(defun nl-canvas-host-gpu2d--native (picture)
  "Let machine code draw the transparent PICTURE.  Return nil when it can't."
  (and nl-canvas-host-native
       (nl-canvas-host-gpu2d-load-native)
       (nl-canvas-native-attach picture t nl-canvas-host-gpu-max-reads)))

(defun nl-canvas-host-gpu2d--native-p (picture)
  "Non-nil when machine code draws PICTURE."
  (and (fboundp 'nl-canvas-native-p) (nl-canvas-native-p picture)))

(defun nl-canvas-host-gpu2d-attach (picture)
  "Choose what draws PICTURE, a transparent one.
Return `native', `gpu' or the reason why Lisp draws."
  (if (nl-canvas-host-gpu2d--native picture)
      'native
    (nl-canvas-host-gpu2d--gpu picture)))

(defun nl-canvas-host-gpu2d--gpu (picture)
  "Put PICTURE on the GPU when the rule for 2D canvases says so.
Return `gpu' or the reason why not."
  (cond
   ((not nl-canvas-host-gpu) 'off)
   ((< (* (nl-canvas--canvas-width picture) (nl-canvas--canvas-height picture))
       nl-canvas-host-gpu-min-pixels)
    'small)
   ((and (nl-canvas-host-gpu2d-load)
         (nl-canvas-gpu-attach picture))
    'gpu)
   (t 'no-device)))

(defun nl-canvas-host-gpu2d-discard (picture)
  "Free the copy of PICTURE outside Lisp, which is being thrown away."
  (when (and picture (nl-canvas--canvas-backend picture))
    (cond ((nl-canvas-host-gpu2d--native-p picture)
           (nl-canvas-native-detach picture t))
          ((fboundp 'nl-canvas-gpu-discard)
           (nl-canvas-gpu-discard picture)))))

(defun nl-canvas-host-gpu2d-read (picture &optional explicit)
  "Take PICTURE off the GPU when it was read too often.
EXPLICIT counts one more read, for getImageData and putImageData.  Return
non-nil when the picture has just gone back to the CPU."
  (when (and picture (nl-canvas--canvas-backend picture)
             (fboundp 'nl-canvas-gpu-reads)
             (>= (if explicit
                     (nl-canvas-gpu-note-read picture)
                   (nl-canvas-gpu-reads picture))
                 nl-canvas-host-gpu-max-reads))
    (nl-canvas-gpu-release picture)
    t))

(provide 'nl-canvas-host-gpu2d)
;;; nl-canvas-host-gpu2d.el ends here
