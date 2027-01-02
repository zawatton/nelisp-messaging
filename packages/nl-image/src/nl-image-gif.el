;;; nl-image-gif.el --- GIF decoder for nl-image  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; GIF87a and GIF89a with animation, interlace and transparency, composed as
;; a browser does: the screen starts transparent, disposal "background"
;; clears the rectangle of the frame to transparent, and a first frame larger
;; than the screen enlarges it.

;;; Code:

(require 'nl-image-common)

;; X Y WIDTH HEIGHT of the image, FLAGS of its descriptor, PALETTE the offset
;; and number of colours, CODE the offset of its LZW data, and the graphic
;; control values.
(cl-defstruct (nl-image-gif--image (:constructor nl-image-gif--make-image) (:copier nil))
  x y width height interlace palette colors code disposal transparent delay)

(defun nl-image-gif--skip-blocks (data pos)
  "Return the position after the sub-blocks of DATA at POS, or nil."
  (let ((n (length data))
        (done nil))
    (while (not done)
      (if (>= pos n)
          (setq done t pos nil)
        (let ((len (aref data pos)))
          (setq pos (+ pos 1 len))
          (when (= len 0) (setq done t)))))
    pos))

(defun nl-image-gif--walk (data fn)
  "Call FN with each `nl-image-gif--image' of DATA until it returns nil.
Return (LOOPS . TOO-SHORT), LOOPS from the NETSCAPE block or nil."
  (nl-image--need data 13)
  (let* ((n (length data))
         (flags (aref data 10))
         (global (and (/= (logand flags 128) 0) 13))
         (gcolors (if global (ash 2 (logand flags 7)) 0))
         (pos (+ 13 (* 3 gcolors)))
         (disposal 0) (transparent nil) (delay 0)
         (loops nil) (short nil) (done nil))
    (while (not done)
      (nl-image--spend 1)
      (if (>= pos n)
          (setq done t)
        (let ((tag (aref data pos)))
          (cond
           ((= tag #x3b) (setq done t))
           ((= tag #x21)
            (if (>= (+ pos 2) n)
                (setq done t short t)
              (let ((label (aref data (1+ pos)))
                    (body (+ pos 2)))
                (cond ((and (= label #xf9) (< (+ body 4) n) (>= (aref data body) 4))
                       (let ((f (aref data (1+ body))))
                         (setq disposal (logand (ash f -2) 7)
                               delay (* 10 (nl-image--le16 data (+ body 2)))
                               transparent (and (/= (logand f 1) 0) (aref data (+ body 4))))))
                      ((and (= label #xff) (< (+ body 16) n) (= (aref data body) 11)
                            (member (substring data (1+ body) (+ body 12))
                                    '("NETSCAPE2.0" "ANIMEXTS1.0"))
                            (>= (aref data (+ body 12)) 3)
                            (= (aref data (+ body 13)) 1))
                       (setq loops (nl-image--le16 data (+ body 14)))))
                (setq pos (nl-image-gif--skip-blocks data body))
                (unless pos (setq done t short t)))))
           ((= tag #x2c)
            (if (> (+ pos 11) n)
                (setq done t short t)
              (let* ((f (aref data (+ pos 9)))
                     (local (/= (logand f 128) 0))
                     (lcolors (if local (ash 2 (logand f 7)) 0))
                     (code (+ pos 10 (* 3 lcolors)))
                     (image (nl-image-gif--make-image
                             :x (nl-image--le16 data (+ pos 1))
                             :y (nl-image--le16 data (+ pos 3))
                             :width (nl-image--le16 data (+ pos 5))
                             :height (nl-image--le16 data (+ pos 7))
                             :interlace (/= (logand f 64) 0)
                             :palette (if local (+ pos 10) global)
                             :colors (if local lcolors gcolors)
                             :code code :disposal disposal
                             :transparent transparent :delay delay)))
                (if (>= code n)
                    (setq done t short t)
                  (unless (funcall fn image) (setq done t))
                  (unless done
                    (setq pos (nl-image-gif--skip-blocks data (1+ code)))
                    (unless pos (setq done t short t)))
                  (setq disposal 0 transparent nil delay 0)))))
           (t (setq done t short t))))))
    (cons loops short)))

(defun nl-image-gif--screen (data first)
  "Return (WIDTH . HEIGHT) of DATA whose first image is FIRST."
  (let ((w (nl-image--le16 data 6))
        (h (nl-image--le16 data 8)))
    (cons (max w (+ (nl-image-gif--image-x first) (nl-image-gif--image-width first)))
          (max h (+ (nl-image-gif--image-y first) (nl-image-gif--image-height first))))))

(defun nl-image-gif-size (data)
  "Return (WIDTH . HEIGHT) of the GIF DATA."
  (let ((first nil))
    (nl-image-gif--walk data (lambda (image) (setq first image) nil))
    (unless first
      (nl-image--error 'bad-data "no image"))
    (nl-image-gif--screen data first)))

(defun nl-image-gif-loop-count (data)
  "Return how often the GIF DATA plays, 0 for ever."
  (let ((loops (car (nl-image-gif--walk data (lambda (_) t)))))
    (cond ((not loops) 1)
          ((= loops 0) 0)
          (t (1+ loops)))))

(defun nl-image-gif--lzw (data pos out)
  "Decode the image data of DATA at POS into the vector OUT.
Return the number of values written."
  (let ((mcs (aref data pos))
        (n (length data)))
    (unless (and (>= mcs 1) (<= mcs 11))
      (nl-image--error 'bad-data "bad code size"))
    (let* ((clear (ash 1 mcs))
           (eoi (1+ clear))
           (size (1+ mcs))
           (next (+ clear 2))
           (prefix (make-vector 4096 0))
           (suffix (make-vector 4096 0))
           (head (make-vector 4096 0))
           (len (make-vector 4096 1))
           (total (length out))
           (outpos 0)
           (buf 0) (cnt 0) (left 0) (prev -1) (done nil))
      (setq pos (1+ pos))
      (dotimes (i (min clear 4096))
        (aset suffix i i)
        (aset head i i))
      (while (not done)
        (while (and (< cnt size) (not done))
          (cond ((> left 0)
                 (if (>= pos n)
                     (setq done t)
                   (setq buf (logior buf (ash (aref data pos) cnt))
                         cnt (+ cnt 8)
                         pos (1+ pos)
                         left (1- left))))
                ((or (>= pos n) (= (aref data pos) 0)) (setq done t))
                (t (setq left (aref data pos) pos (1+ pos)))))
        (unless done
          (let ((code (logand buf (1- (ash 1 size))))
                (chain 0))
            (setq buf (ash buf (- size))
                  cnt (- cnt size))
            (cond
             ((= code clear)
              (setq size (1+ mcs) next (+ clear 2) prev -1))
             ((= code eoi) (setq done t))
             (t
              (if (< prev 0)
                  (unless (< code clear)
                    (nl-image--error 'bad-data "bad code"))
                (when (or (> code next) (= code 4096))
                  (nl-image--error 'bad-data "bad code"))
                (when (< next 4096)
                  (aset prefix next prev)
                  (aset head next (aref head prev))
                  (aset len next (1+ (aref len prev)))
                  (aset suffix next (aref head (if (= code next) prev code)))
                  (setq next (1+ next))
                  (when (and (= next (ash 1 size)) (< size 12))
                    (setq size (1+ size)))))
              ;; Write the string of CODE backwards, clipped to OUT.
              (setq chain code)
              (let ((at (+ outpos (aref len code) -1))
                    (k (aref len code)))
                (nl-image--spend k)
                (while (> k 0)
                  (when (< at total)
                    (aset out at (aref suffix chain)))
                  (setq chain (aref prefix chain) at (1- at) k (1- k)))
                (setq outpos (+ outpos (aref len code))))
              (setq prev code)
              (when (>= outpos total)
                (setq done t outpos total)))))))
      outpos)))

(defun nl-image-gif--draw (data image canvas width height)
  "Draw IMAGE of DATA on the CANVAS of WIDTH by HEIGHT."
  (let* ((fw (nl-image-gif--image-width image))
         (fh (nl-image-gif--image-height image))
         (fx (nl-image-gif--image-x image))
         (fy (nl-image-gif--image-y image))
         (palette (nl-image-gif--image-palette image))
         (colors (nl-image-gif--image-colors image))
         (transparent (or (nl-image-gif--image-transparent image) -1)))
    (when (and (> fw 0) (> fh 0))
      (nl-image--check-size fw fh)
      (unless palette
        (nl-image--error 'bad-data "no colour table"))
      (nl-image--need data (+ palette (* 3 colors)))
      (nl-image--spend (* fw fh))
      (let* ((out (make-vector (* fw fh) -1))
             (got (nl-image-gif--lzw data (nl-image-gif--image-code image) out))
             (interlace (nl-image-gif--image-interlace image))
             (pass 0)
             (row 0)
             (src 0))
        (dotimes (line fh)
          (let ((y (if interlace row line)))
            (when (< (+ fy y) height)
              (let ((x 0)
                    (w (min fw (- width fx)))
                    (at (* 4 (+ (* (+ fy y) width) fx))))
                (while (< x w)
                  (let ((p (+ src x)))
                    (when (< p got)
                      (let ((index (aref out p)))
                        (unless (or (eq index transparent) (>= index colors) (< index 0))
                          (let ((c (+ palette (* 3 index))))
                            (aset canvas at (aref data c))
                            (aset canvas (+ at 1) (aref data (+ c 1)))
                            (aset canvas (+ at 2) (aref data (+ c 2)))
                            (aset canvas (+ at 3) 255))))))
                  (setq x (1+ x) at (+ at 4))))))
          (setq src (+ src fw))
          (when interlace
            (setq row (+ row (cond ((= pass 0) 8) ((= pass 1) 8) ((= pass 2) 4) (t 2))))
            (while (and (>= row fh) (< pass 3))
              (setq pass (1+ pass)
                    row (cond ((= pass 1) 4) ((= pass 2) 2) (t 1))))))))))

(defun nl-image-gif--clear (image canvas width height)
  "Make the rectangle of IMAGE on CANVAS transparent."
  (let ((x0 (min width (nl-image-gif--image-x image)))
        (y (min height (nl-image-gif--image-y image))))
    (let ((x1 (min width (+ x0 (nl-image-gif--image-width image))))
          (y1 (min height (+ y (nl-image-gif--image-height image)))))
      (nl-image--spend (* (- x1 x0) (- y1 y)))
      (while (< y y1)
        (let ((at (* 4 (+ (* y width) x0)))
              (end (* 4 (+ (* y width) x1))))
          (while (< at end)
            (aset canvas at 0)
            (setq at (1+ at))))
        (setq y (1+ y))))))

(defun nl-image-gif-frames (data first)
  "Return the frames of the GIF DATA, only one when FIRST is non-nil."
  (or
   (nl-image-gif-native-frames data first)
  (let ((width nil) (height nil) (canvas nil)
        (frames nil) (count 0))
    (nl-image-gif--walk
     data
     (lambda (image)
       (unless canvas
         (let ((screen (nl-image-gif--screen data image)))
           (setq width (car screen) height (cdr screen))
           (nl-image--check-size width height)
           (nl-image--spend (* width height))
           (setq canvas (make-vector (* 4 width height) 0))))
       (setq count (1+ count))
       (when (> count nl-image--max-frames)
         (nl-image--error 'limit "too many frames"))
       (when (> (* count width height) nl-image--max-total-pixels)
         (nl-image--error 'limit "animation too large"))
       (let* ((disposal (nl-image-gif--image-disposal image))
              (saved (and (= disposal 3) (not first) (copy-sequence canvas))))
         (nl-image-gif--draw data image canvas width height)
         (nl-image--spend (* width height))
         (push (nl-image--make-frame
                (nl-image--make-picture width height (if first canvas (copy-sequence canvas)))
                (nl-image-gif--image-delay image))
               frames)
         (unless first
           (cond ((= disposal 2) (nl-image-gif--clear image canvas width height))
                 ((= disposal 3) (setq canvas saved)))))
       (not first)))
    (unless frames
      (nl-image--error 'bad-data "no image"))
    (nreverse frames))))

(provide 'nl-image-gif)
;; Machine code for the frames; it needs the definitions above.
(require 'nl-image-gif-native)
;;; nl-image-gif.el ends here
