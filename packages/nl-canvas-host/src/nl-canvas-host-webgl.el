;;; nl-canvas-host-webgl.el --- getContext('webgl') through nl-webgl-js  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; nl-webgl-js is optional: it is loaded at the first getContext of WebGL, and
;; without it that returns null.  The drawing buffer of a canvas is apart from
;; its picture: the picture is what was last shown, at the end of a frame,
;; while scripts read the buffer itself.

;;; Code:

(require 'nl-canvas-host-js)

(declare-function nl-webgl-js-attach "nl-webgl-js")
(declare-function nl-webgl-js-define-classes "nl-webgl-js")
(declare-function nl-webgl-js-prototypes "nl-webgl-js")
(declare-function nl-webgl-js-context-object "nl-webgl-js")
(declare-function nl-webgl-js-resize "nl-webgl-js")
(declare-function nl-webgl-js-picture "nl-webgl-js")
(declare-function nl-webgl-js--canvas-gl "nl-webgl-js")
(declare-function nl-webgl-gpu-attach "nl-webgl-gpu")
(declare-function nl-webgl-gpu-end-frame "nl-webgl-gpu")
(declare-function nl-webgl-gpu-available-p "nl-webgl-gpu")
(declare-function nl-webgl-webgl2-enabled-p "nl-webgl-js")

(defvar nl-canvas-host-webgl-kind "webgl"
  "The kind of the context being made: \"webgl\" or \"webgl2\".
`nl-canvas-host-webgl-function' is called with it bound.")

(defun nl-canvas-host-webgl2-p ()
  "Non-nil when pages may have WebGL 2: see `nl-webgl-enable-webgl2'."
  (and (require 'nl-webgl-js nil t)
       (nl-webgl-webgl2-enabled-p)))

(defun nl-canvas-host-webgl--gpu-p ()
  "Non-nil when the host draws WebGL on a GPU."
  (and (bound-and-true-p nl-canvas-host-gpu)
       (require 'nl-webgl-gpu nil t)
       (nl-webgl-gpu-available-p)))

(defvar nl-webgl-webgl2-gpu-functions)
(add-hook 'nl-webgl-webgl2-gpu-functions #'nl-canvas-host-webgl--gpu-p)

(defcustom nl-canvas-host-gpu t
  "Non-nil to draw WebGL pages on the GPU when nl-webgl-gpu finds one.
The CPU draws when nl-webgl-gpu cannot be loaded or there is no device."
  :type 'boolean
  :group 'multimedia)

(defvar nl-canvas-host-webgl--told nil
  "Non-nil after the message that nl-webgl-gpu cannot be loaded.")

(defun nl-canvas-host-webgl--attach (handle)
  "Let the GPU draw for the nl-webgl-js HANDLE, if wanted and possible."
  (when nl-canvas-host-gpu
    (if (condition-case nil (require 'nl-webgl-gpu nil t) (error nil))
        ;; Says so itself, once, when there is no device.
        (nl-webgl-gpu-attach (nl-webgl-js--canvas-gl handle))
      (unless nl-canvas-host-webgl--told
        (setq nl-canvas-host-webgl--told t)
        (message "nl-canvas-host: nl-webgl-gpu cannot be loaded, WebGL on the CPU")))))

(defconst nl-canvas-host-webgl--max-pixels (* 2048 2048)
  "Most pixels of a WebGL canvas: its drawing buffer takes many words each.")

(cl-defstruct (nl-canvas-host-webgl--state (:constructor nl-canvas-host-webgl--state-make)
                                           (:copier nil))
  handle                         ; of nl-webgl-js
  drawn                          ; non-nil: drawn since it was last shown
  seen)                          ; the buffer as scripts read it, or nil

(defun nl-canvas-host-webgl--size (node)
  "The drawing buffer size (WIDTH . HEIGHT) of the canvas NODE, checked."
  (let ((width (max 1 (nl-canvas-host-node-width node)))
        (height (max 1 (nl-canvas-host-node-height node))))
    (when (> (* width height) nl-canvas-host-webgl--max-pixels)
      (nl-canvas-host--range-error "WebGL canvas of %dx%d is too large" width height))
    (cons width height)))

(defun nl-canvas-host-webgl-global (host name)
  "The global NAME of HOST when it is a WebGL context class, made now; else nil.
Libraries look for it before they ask any canvas for a context."
  (when (and (or (equal name "WebGLRenderingContext")
                 (and (equal name "WebGL2RenderingContext") (nl-canvas-host-webgl2-p)))
             (nl-canvas-host-webgl host)
             (require 'nl-webgl-js nil t))
    (unless (nl-canvas-host-webgl-classes host)
      (setf (nl-canvas-host-webgl-classes host)
            (nl-webgl-js-define-classes (nl-canvas-host-realm host))))
    (symbol-value (nl-js--global-cell name))))

(defun nl-canvas-host-webgl-context (host node attributes)
  "A WebGL context of the canvas NODE of HOST with ATTRIBUTES, or nil.
Return nil when nl-webgl-js cannot be loaded or the canvas is too large."
  (if (not (require 'nl-webgl-js nil t))
      (progn (nl-canvas-host--warn-once host "WebGL") nil)
    (when (<= (* (nl-canvas-host-node-width node) (nl-canvas-host-node-height node))
              nl-canvas-host-webgl--max-pixels)
      (let* ((size (nl-canvas-host-webgl--size node))
             (state (nl-canvas-host-webgl--state-make))
             (handle
              (nl-webgl-js-attach
               (nl-canvas-host-realm host) (nl-canvas-host-node-object node)
               (car size) (cdr size) attributes (nl-canvas-host-webgl-classes host)
               (lambda ()
                 (setf (nl-canvas-host-webgl--state-drawn state) t
                       (nl-canvas-host-webgl--state-seen state) nil)
                 (unless (memq node (nl-canvas-host-webgl-drawn host))
                   (push node (nl-canvas-host-webgl-drawn host))))
               (lambda (object)
                 (let ((source (nl-canvas-host--data object)))
                   (and (nl-canvas-host-node-p source)
                        (nl-canvas-host-webgl-source source))))
               nl-canvas-host-webgl-kind)))
        (nl-canvas-host-webgl--attach handle)
        (setf (nl-canvas-host-webgl-classes host) (nl-webgl-js-prototypes handle)
              (nl-canvas-host-webgl--state-handle state) handle
              (nl-canvas-host-node-context-data node) state)
        (nl-webgl-js-context-object handle)))))

(defun nl-canvas-host-webgl-source (node)
  "The picture of the canvas or image NODE as scripts read it."
  (let ((state (nl-canvas-host-node-context-data node)))
    (if (not (nl-canvas-host-webgl--state-p state))
        (nl-canvas-host-node-pic node)
      (if (or (= (nl-canvas-host-node-width node) 0) (= (nl-canvas-host-node-height node) 0))
          (nl-canvas-host-node-pic node)
        (or (nl-canvas-host-webgl--state-seen state)
            (setf (nl-canvas-host-webgl--state-seen state)
                  (nl-webgl-js-picture (nl-canvas-host-webgl--state-handle state))))))))

(defun nl-canvas-host-webgl--shown-p (host node)
  "Non-nil when NODE is in the document of HOST."
  (let ((n 0))
    (while (and node (not (eq node (nl-canvas-host-document host))) (< n 200))
      (setq node (nl-canvas-host-node-parent node) n (1+ n)))
    (and node (< n 200))))

(defun nl-canvas-host-webgl-composite (host)
  "Show what was drawn into the WebGL canvases of HOST.
Only a canvas of the document is shown, and so loses its drawing buffer."
  (dolist (node (prog1 (nl-canvas-host-webgl-drawn host)
                  (setf (nl-canvas-host-webgl-drawn host) nil)))
    (let ((state (nl-canvas-host-node-context-data node)))
      (when (and (nl-canvas-host-webgl--state-p state)
                 (nl-canvas-host-webgl--state-drawn state)
                 (> (nl-canvas-host-node-width node) 0)
                 (> (nl-canvas-host-node-height node) 0))
        (when (fboundp 'nl-webgl-gpu-end-frame)
          (nl-webgl-gpu-end-frame
           (nl-webgl-js--canvas-gl (nl-canvas-host-webgl--state-handle state))))
        (setf (nl-canvas-host-node-pic node)
              (nl-webgl-js-picture (nl-canvas-host-webgl--state-handle state)
                                   (nl-canvas-host-webgl--shown-p host node)
                                   (nl-canvas-host-node-pic node))
              (nl-canvas-host-node-dirty node) t
              (nl-canvas-host-webgl--state-drawn state) nil
              (nl-canvas-host-webgl--state-seen state) nil)))))

(defun nl-canvas-host-webgl-resized (node)
  "Give the WebGL context of NODE, if it has one, the new size of its canvas."
  (let ((state (nl-canvas-host-node-context-data node)))
    (when (nl-canvas-host-webgl--state-p state)
      (let ((size (nl-canvas-host-webgl--size node)))
        (nl-webgl-js-resize (nl-canvas-host-webgl--state-handle state)
                            (car size) (cdr size)))
      (setf (nl-canvas-host-webgl--state-drawn state) nil
            (nl-canvas-host-webgl--state-seen state) nil))))

(provide 'nl-canvas-host-webgl)
;;; nl-canvas-host-webgl.el ends here
