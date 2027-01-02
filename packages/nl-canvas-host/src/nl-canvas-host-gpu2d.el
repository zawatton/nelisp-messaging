;;; nl-canvas-host-gpu2d.el --- 2D canvases of pages on the GPU -*- lexical-binding: t; -*-

;;; Commentary:

;; Where nl-canvas-native is installed and can be used (`nl-canvas-host-native'),
;; machine code draws every 2D canvas first.  After `nl-canvas-host-gpu-max-reads'
;; copies of the picture back to Lisp the canvas leaves it for good: for the GPU
;; when gradients, patterns and scaled pictures were the reason and the rule
;; below allows it, else for Lisp.  Measured on NeLisp at 800x600, machine code
;; is two to eight times faster than the GPU for plain shapes, text and sprites,
;; the GPU ten times faster for gradients, and slower than Lisp for shadows.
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

(defvar nl-canvas-host-gpu2d--left (make-hash-table :test 'eq :weakness 'key)
  "Why pictures left machine code: `style' or `read'.")

(defun nl-canvas-host-gpu2d--leave (picture reason)
  (puthash picture reason nl-canvas-host-gpu2d--left))

(defun nl-canvas-host-gpu2d--native (picture)
  "Let machine code draw the transparent PICTURE.  Return nil when it can't."
  (and nl-canvas-host-native
       (nl-canvas-host-gpu2d-load-native)
       (nl-canvas-native-attach picture t nl-canvas-host-gpu-max-reads
                                #'nl-canvas-host-gpu2d--leave)))

(defun nl-canvas-host-gpu2d-left (picture)
  "Where PICTURE goes when machine code has given it up, else nil.
It is `gpu' or `reads-often'."
  (let ((reason (gethash picture nl-canvas-host-gpu2d--left)))
    (when reason
      (remhash picture nl-canvas-host-gpu2d--left)
      (if (and (eq reason 'style)
               (eq (nl-canvas-host-gpu2d--gpu picture) 'gpu))
          'gpu
        'reads-often))))

(defun nl-canvas-host-gpu2d--native-p (picture)
  "Non-nil when machine code draws PICTURE."
  (and (fboundp 'nl-canvas-native-p) (nl-canvas-native-p picture)))

(defun nl-canvas-host-gpu2d-attach (picture &optional gpu)
  "Choose what draws PICTURE, a transparent one.
GPU non-nil says that machine code did not suit the canvas before.  Return
`native', `gpu' or the reason why Lisp draws."
  (if (and (not gpu) (nl-canvas-host-gpu2d--native picture))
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
