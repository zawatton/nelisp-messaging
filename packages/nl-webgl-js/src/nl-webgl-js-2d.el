;;; nl-webgl-js-2d.el --- a 2D context over nl-canvas, for textures -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; The part of CanvasRenderingContext2D with which WebGL programs make their
;; textures: paths, rectangles, styles, gradients, transforms, drawImage and
;; image data.  There is no text.  nl-canvas is loaded on the first use.

;;; Code:

(require 'nl-js)

(declare-function nl-canvas-create "nl-canvas")
(declare-function nl-canvas-get-image-data "nl-canvas-data")
(declare-function nl-canvas-put-image-data "nl-canvas-data")
(declare-function nl-canvas-image-data-data "nl-canvas-data")
(declare-function nl-canvas--image-data-make "nl-canvas-data")
(declare-function nl-canvas-draw-image "nl-canvas-image")
(declare-function nl-canvas-create-linear-gradient "nl-canvas-style")
(declare-function nl-canvas-create-radial-gradient "nl-canvas-style")
(declare-function nl-canvas-add-color-stop "nl-canvas-style")

;; (NAME FUNCTION ARGUMENTS OPTIONAL): methods passing numbers on.
(defconst nl-webgl-js-2d--methods
  '(("save" nl-canvas-save 0 0) ("restore" nl-canvas-restore 0 0)
    ("translate" nl-canvas-translate 2 0) ("rotate" nl-canvas-rotate 1 0)
    ("scale" nl-canvas-scale 2 0) ("transform" nl-canvas-transform 6 0)
    ("setTransform" nl-canvas-set-transform 6 0)
    ("resetTransform" nl-canvas-reset-transform 0 0)
    ("beginPath" nl-canvas-begin-path 0 0) ("closePath" nl-canvas-close-path 0 0)
    ("moveTo" nl-canvas-move-to 2 0) ("lineTo" nl-canvas-line-to 2 0)
    ("bezierCurveTo" nl-canvas-bezier-curve-to 6 0)
    ("quadraticCurveTo" nl-canvas-quadratic-curve-to 4 0)
    ("arc" nl-canvas-arc 5 1) ("ellipse" nl-canvas-ellipse 7 1)
    ("arcTo" nl-canvas-arc-to 5 0) ("rect" nl-canvas-rect 4 0)
    ("fillRect" nl-canvas-fill-rect 4 0) ("clearRect" nl-canvas-clear-rect 4 0)
    ("strokeRect" nl-canvas-stroke-rect 4 0)))

;; (NAME SETTER DEFAULT): settable properties.
(defconst nl-webgl-js-2d--properties
  '(("fillStyle" nl-canvas-set-fill-style "#000000")
    ("strokeStyle" nl-canvas-set-stroke-style "#000000")
    ("lineWidth" nl-canvas-set-line-width 1)
    ("lineCap" nl-canvas-set-line-cap "butt")
    ("lineJoin" nl-canvas-set-line-join "miter")
    ("miterLimit" nl-canvas-set-miter-limit 10)
    ("globalAlpha" nl-canvas-set-global-alpha 1)
    ("imageSmoothingEnabled" nl-canvas-set-image-smoothing t)))

(defun nl-webgl-js-2d--number (v)
  "Return the JavaScript argument V as a finite number, or nil."
  (let ((n (nl-js--to-number v)))
    (and (= n n) (< (abs n) 1.0e9)
         (if (and (floatp n) (= n (ftruncate n))) (truncate n) n))))

(defun nl-webgl-js-2d--guard (thunk)
  "Call THUNK, turning an error of nl-canvas into a JavaScript TypeError."
  (let ((failure nil) value)
    (condition-case err
        (setq value (funcall thunk))
      (nl-js-throw (signal (car err) (cdr err)))
      (error (setq failure (error-message-string err))))
    (when failure (nl-js--throw-error "TypeError" failure))
    value))

(defun nl-webgl-js-2d-new-image-data (realm width height)
  "Return a new ImageData of WIDTH by HEIGHT in REALM."
  (nl-js--construct (nl-js-get realm "ImageData") (list (float width) (float height))))

(defun nl-webgl-js-2d--read (realm canvas x y width height)
  "Return the rectangle X Y WIDTH HEIGHT of CANVAS as an ImageData of REALM."
  (unless (and (< 0 width 4097) (< 0 height 4097))
    (nl-js--throw-error "RangeError" "bad image data size"))
  (let* ((source (nl-canvas-image-data-data
                  (nl-canvas-get-image-data canvas x y width height)))
         (image (nl-webgl-js-2d-new-image-data realm width height))
         (data (nl-js--get image "data")))
    (dotimes (i (* width height 4))
      (nl-js--typed-set-impl data i (float (aref source i))))
    image))

(defun nl-webgl-js-2d--put (canvas image x y)
  "Write the ImageData IMAGE to CANVAS at X, Y."
  (let* ((width (nl-webgl-js-2d--number (nl-js--get image "width")))
         (height (nl-webgl-js-2d--number (nl-js--get image "height")))
         (data (nl-js--get image "data")))
    (unless (and width height (< 0 width 4097) (< 0 height 4097))
      (nl-js--throw-error "TypeError" "bad image data"))
    (let ((bytes (make-vector (* width height 4) 0)))
      (dotimes (i (length bytes))
        (aset bytes i (truncate (nl-js--typed-get-impl data i))))
      (nl-canvas-put-image-data
       canvas (nl-canvas--image-data-make :width width :height height :data bytes) x y))))

(defun nl-webgl-js-2d-context (realm element surface source)
  "Return the 2D context of the canvas ELEMENT in REALM.
SURFACE returns the nl-canvas of the element, SOURCE the nl-canvas for a
value given to drawImage."
  (require 'nl-canvas)
  (let ((values (make-hash-table :test 'equal))
        (methods nil)
        (accessors nil))
    (dolist (m nl-webgl-js-2d--methods)
      (let ((function (nth 1 m)) (count (nth 2 m)) (optional (nth 3 m)))
        (push (cons (car m)
                    (lambda (_this &rest args)
                      (let ((numbers nil) (ok (>= (length args) count)) (i 0))
                        (while (and ok args (< i (+ count optional)))
                          (let ((n (if (< i count)
                                       (nl-webgl-js-2d--number (car args))
                                     (nl-js--truthy (car args)))))
                            (when (and (< i count) (not n)) (setq ok nil))
                            (push n numbers))
                          (setq args (cdr args) i (1+ i)))
                        (when ok
                          (nl-webgl-js-2d--guard
                           (lambda ()
                             (apply function (funcall surface) (nreverse numbers))))))
                      :undefined))
              methods)))
    (dolist (p nl-webgl-js-2d--properties)
      (let ((name (car p)) (setter (nth 1 p)) (default (nth 2 p)))
        (push (list name
                    (lambda (_this)
                      (let ((v (gethash name values default)))
                        (cond ((stringp v) (if (equal v default) (nl-js-to-utf16 v) v))
                              ((numberp v) (float v))
                              (t v))))
                    (lambda (_this v)
                      (let ((value (cond ((and (nl-js--objectp v) (nl-js-host-data v)))
                                         ((stringp v) (nl-js-from-utf16 v))
                                         ((eq setter 'nl-canvas-set-image-smoothing)
                                          (nl-js--truthy v))
                                         (t (nl-webgl-js-2d--number v)))))
                        ;; A value the canvas refuses is ignored, as in browsers.
                        (when (or value (eq setter 'nl-canvas-set-image-smoothing))
                          (condition-case nil
                              (progn (funcall setter (funcall surface) value)
                                     (puthash name v values))
                            (error nil))))))
              accessors)))
    (dolist (m '(("fill" . nl-canvas-fill) ("stroke" . nl-canvas-stroke)
                 ("clip" . nl-canvas-clip)))
      (let ((function (cdr m)))
        (push (cons (car m) (lambda (_this &rest _)
                              (nl-webgl-js-2d--guard
                               (lambda () (funcall function (funcall surface))))
                              :undefined))
              methods)))
    (dolist (g '(("createLinearGradient" nl-canvas-create-linear-gradient 4)
                 ("createRadialGradient" nl-canvas-create-radial-gradient 6)))
      (let ((function (nth 1 g)) (count (nth 2 g)))
        (push (cons (car g)
                    (lambda (_this &rest args)
                      (let ((numbers (mapcar #'nl-webgl-js-2d--number args)))
                        (unless (and (= (length numbers) count) (not (memq nil numbers)))
                          (nl-js--throw-error "TypeError" "bad gradient"))
                        (let* ((gradient (nl-webgl-js-2d--guard
                                          (lambda () (apply function numbers))))
                               (object (nl-js-define-object
                                        realm nil
                                        :methods
                                        (list (cons "addColorStop"
                                                    (lambda (_this offset color)
                                                      (nl-webgl-js-2d--guard
                                                       (lambda ()
                                                         (nl-canvas-add-color-stop
                                                          gradient
                                                          (nl-webgl-js-2d--number offset)
                                                          (nl-js-from-utf16 color))))
                                                      :undefined))))))
                          (nl-js-set-host-data object gradient)
                          object))))
              methods)))
    (push (cons "drawImage"
                (lambda (_this image &rest args)
                  (let ((from (funcall source image))
                        (numbers (mapcar #'nl-webgl-js-2d--number args)))
                    (when (and from (not (memq nil numbers)))
                      (nl-webgl-js-2d--guard
                       (lambda ()
                         (apply #'nl-canvas-draw-image (funcall surface) from numbers)))))
                  :undefined))
          methods)
    (push (cons "getImageData"
                (lambda (_this x y width height)
                  (let ((numbers (mapcar #'nl-webgl-js-2d--number (list x y width height))))
                    (when (memq nil numbers)
                      (nl-js--throw-error "TypeError" "bad rectangle"))
                    (nl-webgl-js-2d--guard
                     (lambda ()
                       (apply #'nl-webgl-js-2d--read realm (funcall surface)
                              (mapcar #'truncate numbers)))))))
          methods)
    (push (cons "createImageData"
                (lambda (_this width &optional height)
                  (let ((w (nl-webgl-js-2d--number
                            (if (nl-js--objectp width) (nl-js--get width "width") width)))
                        (h (nl-webgl-js-2d--number
                            (if (nl-js--objectp width) (nl-js--get width "height")
                              (or height :undefined)))))
                    (unless (and w h (< 0 w 4097) (< 0 h 4097))
                      (nl-js--throw-error "RangeError" "bad image data size"))
                    (nl-webgl-js-2d-new-image-data realm w h))))
          methods)
    (push (cons "putImageData"
                (lambda (_this image x y &rest _)
                  (let ((x (nl-webgl-js-2d--number x)) (y (nl-webgl-js-2d--number y)))
                    (when (and x y (nl-js--objectp image))
                      (nl-webgl-js-2d--guard
                       (lambda ()
                         (nl-webgl-js-2d--put (funcall surface) image
                                              (truncate x) (truncate y))))))
                  :undefined))
          methods)
    (let ((object (nl-js-define-object realm nil :methods methods :accessors accessors)))
      (nl-js--call-in realm
                      (lambda () (nl-js--define object "canvas" element nil t nil)))
      object)))

(provide 'nl-webgl-js-2d)
;;; nl-webgl-js-2d.el ends here
