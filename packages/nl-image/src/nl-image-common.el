;;; nl-image-common.el --- Shared definitions for nl-image  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The error, the limits, the picture and frame records and small byte
;; readers used by the decoders.

;;; Code:

(require 'cl-lib)

(define-error 'nl-image-error "nl-image error")

(defconst nl-image-max-dimension 32768
  "Largest width or height of a decoded picture.")

(defconst nl-image-default-max-pixels (* 16 1024 1024)
  "Default largest number of pixels of one picture.")

(defconst nl-image-default-max-frames 1000
  "Default largest number of frames of an animation.")

(defconst nl-image-default-max-total-pixels (* 32 1024 1024)
  "Default largest number of pixels of all frames together.")

(defconst nl-image-default-max-work (* 512 1024 1024)
  "Default amount of work, in about one unit per pixel or symbol handled.")

;; DATA is a vector of 4*WIDTH*HEIGHT bytes, R G B A of each pixel in turn,
;; rows from the top, not premultiplied (the layout of Canvas 2D image data).
(cl-defstruct (nl-image-picture (:constructor nl-image--make-picture (width height data))
                                (:copier nil))
  width height data)

;; DELAY is in milliseconds.
(cl-defstruct (nl-image-frame (:constructor nl-image--make-frame (picture delay))
                              (:copier nil))
  picture delay)

(defun nl-image--error (code format &rest args)
  "Signal `nl-image-error' with CODE and a message made of FORMAT and ARGS."
  (signal 'nl-image-error (list code (apply #'format format args))))

(defvar nl-image--max-pixels nl-image-default-max-pixels)
(defvar nl-image--max-frames nl-image-default-max-frames)
(defvar nl-image--max-total-pixels nl-image-default-max-total-pixels)
(defvar nl-image--work nl-image-default-max-work
  "Work still allowed in the current decode.")

(defun nl-image--spend (n)
  "Take N units from the allowed work, or signal a limit error."
  (setq nl-image--work (- nl-image--work n))
  (when (< nl-image--work 0)
    (nl-image--error 'limit "too much work")))

(defun nl-image--check-size (width height)
  "Signal an error unless WIDTH by HEIGHT is within the limits."
  (unless (and (> width 0) (> height 0))
    (nl-image--error 'bad-data "empty picture"))
  (unless (and (<= width nl-image-max-dimension)
               (<= height nl-image-max-dimension)
               (<= (* width height) nl-image--max-pixels))
    (nl-image--error 'limit "picture of %dx%d is too large" width height)))

(defun nl-image--need (bytes end)
  "Signal an error unless the string BYTES has at least END bytes."
  (when (> end (length bytes))
    (nl-image--error 'bad-data "data ends early")))

(defun nl-image--be16 (s i)
  (+ (ash (aref s i) 8) (aref s (+ i 1))))

(defun nl-image--be32 (s i)
  (+ (ash (aref s i) 24) (ash (aref s (+ i 1)) 16)
     (ash (aref s (+ i 2)) 8) (aref s (+ i 3))))

(defun nl-image--le16 (s i)
  (+ (aref s i) (ash (aref s (+ i 1)) 8)))

(defun nl-image--le24 (s i)
  (+ (aref s i) (ash (aref s (+ i 1)) 8) (ash (aref s (+ i 2)) 16)))

(defun nl-image--le32 (s i)
  (+ (aref s i) (ash (aref s (+ i 1)) 8) (ash (aref s (+ i 2)) 16)
     (ash (aref s (+ i 3)) 24)))

(provide 'nl-image-common)
;;; nl-image-common.el ends here
