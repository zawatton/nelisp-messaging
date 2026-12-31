;;; nl-image.el --- JPEG, GIF, WebP and SVG pictures in Lisp  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `nl-image-type', `nl-image-size', `nl-image-decode' and `nl-image-frames'.
;; BYTES is always a unibyte string.  Every failure signals `nl-image-error'
;; with (CODE MESSAGE), CODE being `bad-data', `unsupported' or `limit'.

;;; Code:

(require 'nl-image-common)

(declare-function nl-image-jpeg-decode "nl-image-jpeg" (data))
(declare-function nl-image-jpeg-size "nl-image-jpeg" (data))
(declare-function nl-image-jpeg-orientation "nl-image-jpeg" (data))
(declare-function nl-image-gif-size "nl-image-gif" (data))
(declare-function nl-image-gif-frames "nl-image-gif" (data first))
(declare-function nl-image-gif-loop-count "nl-image-gif" (data))
(declare-function nl-image-webp-size "nl-image-webp" (data))
(declare-function nl-image-webp-frames "nl-image-webp" (data first))
(declare-function nl-image-webp-loop-count "nl-image-webp" (data))
(declare-function nl-image-svg-size "nl-image-svg" (data))
(declare-function nl-image-svg-decode "nl-image-svg" (data))
(declare-function nl-canvas-compile "nl-canvas" ())

(defun nl-image--svg-p (bytes)
  "Return non-nil when BYTES looks like an SVG document."
  (let ((n (length bytes))
        (i (if (and (>= (length bytes) 3) (equal (substring bytes 0 3) "\357\273\277")) 3 0))
        (result nil)
        (done nil))
    ;; Skip space, comments, the XML declaration and a DOCTYPE, within 64 KB.
    (setq n (min n 65536))
    (while (not done)
      (while (and (< i n) (memq (aref bytes i) '(?\s ?\t ?\r ?\n)))
        (setq i (1+ i)))
      (cond ((> (+ i 4) n) (setq done t))
            ((/= (aref bytes i) ?<) (setq done t))
            ((memq (aref bytes (1+ i)) '(?! ??))
             (let ((close (if (equal (substring bytes i (+ i 4)) "<!--") "-->" ">"))
                   (j (+ i 2)))
               (while (and (< j n)
                           (not (and (<= (+ j (length close)) n)
                                     (equal (substring bytes j (+ j (length close))) close))))
                 (setq j (1+ j)))
               (setq i (+ j (length close)))))
            (t (setq result (and (<= (+ i 4) n)
                                 (equal (substring bytes (1+ i) (+ i 4)) "svg"))
                     done t))))
    result))

(defun nl-image-type (bytes)
  "Return the kind of picture in BYTES: `jpeg', `gif', `webp', `png', `svg' or nil."
  (unless (and (stringp bytes) (not (multibyte-string-p bytes)))
    (nl-image--error 'bad-data "a unibyte string is required"))
  (let ((n (length bytes)))
    (cond ((and (>= n 3) (= (aref bytes 0) 255) (= (aref bytes 1) #xd8) (= (aref bytes 2) 255))
           'jpeg)
          ((and (>= n 6) (member (substring bytes 0 6) '("GIF87a" "GIF89a"))) 'gif)
          ((and (>= n 12) (equal (substring bytes 0 4) "RIFF")
                (equal (substring bytes 8 12) "WEBP"))
           'webp)
          ((and (>= n 8) (equal (substring bytes 0 8) "\211PNG\r\n\032\n")) 'png)
          ((nl-image--svg-p bytes) 'svg))))

(defmacro nl-image--guard (&rest body)
  "Run BODY, turning any other error into `nl-image-error'."
  `(condition-case err
       (progn ,@body)
     (nl-image-error (signal (car err) (cdr err)))
     (error (nl-image--error 'bad-data "internal: %S" err))))

(defun nl-image--kind (bytes)
  "Return the type of BYTES and load its decoder, or signal an error."
  (let ((type (nl-image-type bytes)))
    (cond ((eq type 'jpeg) (require 'nl-image-jpeg))
          ((eq type 'gif) (require 'nl-image-gif))
          ((eq type 'webp) (require 'nl-image-webp))
          ((eq type 'svg) (require 'nl-image-svg))
          ((eq type 'png))
          (t (nl-image--error 'unsupported "not a known picture")))
    type))

(defun nl-image-size (bytes)
  "Return (WIDTH . HEIGHT) of the picture in BYTES without decoding it."
  (nl-image--guard
   (let* ((type (nl-image--kind bytes))
          (size (cond ((eq type 'jpeg) (nl-image-jpeg-size bytes))
                      ((eq type 'gif) (nl-image-gif-size bytes))
                      ((eq type 'webp) (nl-image-webp-size bytes))
                      ((eq type 'svg) (nl-image-svg-size bytes))
                      (t (nl-image--need bytes 24)
                         (cons (nl-image--be32 bytes 16) (nl-image--be32 bytes 20))))))
     (unless (and (> (car size) 0) (> (cdr size) 0))
       (nl-image--error 'bad-data "empty picture"))
     size)))

(defun nl-image--run (bytes limits first)
  "Decode BYTES within LIMITS and return a list of frames.
With FIRST non-nil, stop after the first frame."
  (let ((nl-image--max-pixels nl-image-default-max-pixels)
        (nl-image--max-frames nl-image-default-max-frames)
        (nl-image--max-total-pixels nl-image-default-max-total-pixels)
        (nl-image--work nl-image-default-max-work))
    (while limits
      (let ((key (car limits))
            (value (cadr limits)))
        (unless (and (integerp value) (>= value 0))
          (nl-image--error 'bad-data "bad limit"))
        (cond ((eq key :max-pixels) (setq nl-image--max-pixels value))
              ((eq key :max-frames) (setq nl-image--max-frames value))
              ((eq key :max-total-pixels) (setq nl-image--max-total-pixels value))
              ((eq key :max-work) (setq nl-image--work value))
              (t (nl-image--error 'bad-data "unknown limit %S" key))))
      (setq limits (cddr limits)))
    (nl-image--guard
     (let ((type (nl-image--kind bytes)))
       (cond ((eq type 'jpeg) (list (nl-image--make-frame (nl-image-jpeg-decode bytes) 0)))
             ((eq type 'gif) (nl-image-gif-frames bytes first))
             ((eq type 'webp) (nl-image-webp-frames bytes first))
             ((eq type 'svg) (list (nl-image--make-frame (nl-image-svg-decode bytes) 0)))
             (t (nl-image--error 'unsupported "PNG is read by nl-canvas")))))))

(defun nl-image-decode (bytes &rest limits)
  "Return the picture in BYTES, the first frame of an animation.
LIMITS are :max-pixels, :max-total-pixels, :max-frames and :max-work, each
followed by a number."
  (nl-image-frame-picture (car (nl-image--run bytes limits t))))

(defun nl-image-frames (bytes &rest limits)
  "Return the list of `nl-image-frame' of BYTES, each the whole picture.
LIMITS are as for `nl-image-decode'."
  (nl-image--run bytes limits nil))

(defun nl-image-loop-count (bytes)
  "Return how often the animation in BYTES plays; 0 means for ever."
  (nl-image--guard
   (let ((type (nl-image--kind bytes)))
     (cond ((eq type 'gif) (nl-image-gif-loop-count bytes))
           ((eq type 'webp) (nl-image-webp-loop-count bytes))
           (t 1)))))

(defun nl-image-orientation (bytes)
  "Return the EXIF orientation (1 to 8) of BYTES; it is not applied by decoding."
  (nl-image--guard
   (if (eq (nl-image--kind bytes) 'jpeg)
       (nl-image-jpeg-orientation bytes)
     1)))

(defun nl-image-compile ()
  "Byte compile the decoders that are loaded as source.
Only the decoders already loaded are compiled; on NeLisp this makes them
several times faster."
  (when (and (fboundp 'byte-compile) (require 'bytecomp nil t))
    (when (fboundp 'nl-canvas-compile)
      (nl-canvas-compile))
    (mapatoms
     (lambda (f)
       (when (and (fboundp f)
                  (string-prefix-p "nl-image" (symbol-name f))
                  (not (macrop f))
                  (not (subrp (symbol-function f)))
                  (not (compiled-function-p (symbol-function f))))
         (byte-compile f))))))

(provide 'nl-image)
;;; nl-image.el ends here
