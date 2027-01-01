;;; nl-canvas-image.el --- Show an nl-canvas picture in Emacs  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; An image descriptor for a `display' property: of type canvas where the
;; running Emacs has it (Emacs 32), else a PNG image.
;;
;; A canvas image is shown without blending its alpha, so the pixels are
;; blended here with the background that Emacs puts behind a PNG image:
;; the :background property, else the background of the selected frame.

;;; Code:

(require 'nl-canvas)

(defun nl-canvas-image--canvas-p ()
  "Return non-nil when this Emacs has canvas images."
  (and (fboundp 'canvas-refresh)
       (ignore-errors (image-type-available-p 'canvas))))

(defun nl-canvas-image--background (props)
  "Return the colour behind an image with PROPS as #xRRGGBB."
  (let* ((name (or (plist-get props :background)
                   (and (fboundp 'frame-parameter)
                        (frame-parameter nil 'background-color))))
         ;; A window system knows more names than `nl-canvas-parse-color'.
         (rgb (and name (fboundp 'display-graphic-p) (display-graphic-p)
                   (color-values name))))
    (if rgb
        (logior (ash (ash (nth 0 rgb) -8) 16) (ash (ash (nth 1 rgb) -8) 8)
                (ash (nth 2 rgb) -8))
      (condition-case nil
          (ash (nl-canvas-parse-color name) -8)
        (error #xffffff)))))

(defun nl-canvas-image--convert (canvas vector background x0 y0 x1 y1)
  "Write the pixels of CANVAS into VECTOR as #xFFRRGGBB.
Only columns X0 up to X1 and rows Y0 up to Y1, all inside the canvas.  Pixels
that are not opaque are blended with BACKGROUND, #xRRGGBB, as libpng does."
  ;; `/', `%' and `+' are byte codes, unlike `ash' and `logand'.
  (let ((pixels (nl-canvas--peek canvas))
        (width (nl-canvas--canvas-width canvas))
        (br (/ background 65536))
        (bg (% (/ background 256) 256))
        (bb (% background 256))
        (y y0))
    (while (< y y1)
      (let ((i (+ (* y width) x0))
            (end (+ (* y width) x1)))
        (while (< i end)
          (let* ((p (aref pixels i))
                 (a (% p 256)))
            (aset vector i
                  (if (= a 255)
                      (+ (/ p 256) 4278190080) ; #xff000000
                    (let* ((na (- 255 a))
                           (r (+ (* (/ p 16777216) a) (* br na) 128))
                           (g (+ (* (% (/ p 65536) 256) a) (* bg na) 128))
                           (b (+ (* (% (/ p 256) 256) a) (* bb na) 128)))
                      (+ 4278190080
                         (* (/ (+ r (/ r 256)) 256) 65536)
                         (* (/ (+ g (/ g 256)) 256) 256)
                         (/ (+ b (/ b 256)) 256))))))
          (setq i (1+ i))))
      (setq y (1+ y)))))

(defvar nl-canvas-image-data-type 'vector
  "How new canvas images hold their pixels: `vector' or `string'.
A unibyte string of little-endian ARGB32 is for a display that copies strings
much faster than vectors, as nemacs does.  Emacs 32 converts into a vector
about twice as fast, so `vector' is the default.")

(defvar nl-canvas-image-direct 0
  "How many times the ready bytes of a picture were shown as they are.")

(defvar nl-canvas-image-composed 0
  "How many times ready bytes were put over a background first.")

(defvar nl-canvas-image-use-bytes t
  "Non-nil to show the ready bytes of a picture without its pixel vector.")

(defun nl-canvas-image--opaque-p (bytes)
  "Non-nil when every alpha byte of BYTES is 255."
  (let ((i 0)
        (n (length bytes)))
    ;; Eight pixels a turn: the loop costs more than the reading.
    (let ((end (- n (% n 32))))
      (while (and (< i end)
                  (= 255 (logand (aref bytes (+ i 3)) (aref bytes (+ i 7))
                                 (aref bytes (+ i 11)) (aref bytes (+ i 15))
                                 (aref bytes (+ i 19)) (aref bytes (+ i 23))
                                 (aref bytes (+ i 27)) (aref bytes (+ i 31)))))
        (setq i (+ i 32)))
      (when (= i end)
        (while (and (< i n) (= 255 (aref bytes (+ i 3))))
          (setq i (+ i 4)))))
    (= i n)))

;; A pixel of ready bytes, A R G B, put over the background BR BG BB, as the
;; value of a vector image.
(defun nl-canvas-image--over (a r g b premultiplied br bg bb)
  (when premultiplied
    (if (= a 0)
        (setq r 0 g 0 b 0)
      (let ((half (ash a -1)))
        (setq r (min 255 (/ (+ (* r 255) half) a))
              g (min 255 (/ (+ (* g 255) half) a))
              b (min 255 (/ (+ (* b 255) half) a))))))
  (let ((na (- 255 a)))
    (setq r (+ (* r a) (* br na) 128)
          g (+ (* g a) (* bg na) 128)
          b (+ (* b a) (* bb na) 128))
    (logior #xff000000
            (ash (/ (+ r (/ r 256)) 256) 16)
            (ash (/ (+ g (/ g 256)) 256) 8)
            (/ (+ b (/ b 256)) 256))))

(defun nl-canvas-image--compose-chunk (chunk premultiplied br bg bb)
  "Put the translucent pixels of the fresh string CHUNK over BR BG BB.
A pixel like the one before it becomes what that one became."
  (let ((i 0)
        (n (length chunk))
        ;; The translucent pixel last seen, and what it became.
        (la -1) (lr 0) (lg 0) (lb 0)
        (sr 0) (sg 0) (sb 0))
    (while (< i n)
      (let ((a (aref chunk (+ i 3))))
        (when (< a 255)
          (let ((b (aref chunk i))
                (g (aref chunk (+ i 1)))
                (r (aref chunk (+ i 2))))
            (unless (and (= a la) (= b lb) (= g lg) (= r lr))
              (let ((p (nl-canvas-image--over a r g b premultiplied br bg bb)))
                (setq la a lr r lg g lb b
                      sb (logand p 255)
                      sg (logand (ash p -8) 255)
                      sr (logand (ash p -16) 255))))
            (aset chunk i sb)
            (aset chunk (+ i 1) sg)
            (aset chunk (+ i 2) sr)
            (aset chunk (+ i 3) 255))))
      (setq i (+ i 4)))
    chunk))

(defun nl-canvas-image--compose (bytes premultiplied background)
  "BYTES over BACKGROUND, as `nl-canvas-image--convert-string' makes them.
PREMULTIPLIED says that the colours of BYTES are premultiplied by alpha.
BYTES is taken 64 pixels at a time: a chunk which is opaque or of one colour
needs no more than whole-string operations."
  (let* ((br (/ background 65536))
         (bg (% (/ background 256) 256))
         (bb (% background 256))
         (n (length bytes))
         (i 0)
         ;; The chunk of one colour last seen, and what it became.
         (flat nil) (shown nil)
         (pieces nil) (rows nil) (count 0))
    (while (< i n)
      (let ((chunk (substring bytes i (min n (+ i 256)))))
        (push (cond
               ((nl-canvas-image--opaque-p chunk) chunk)
               ((and flat (equal chunk flat)) shown)
               ((and (> (length chunk) 4)
                     (equal (substring chunk 4) (substring chunk 0 -4)))
                (setq flat (copy-sequence chunk)
                      shown (nl-canvas-image--compose-chunk chunk premultiplied
                                                            br bg bb)))
               (t (nl-canvas-image--compose-chunk chunk premultiplied br bg bb)))
              pieces))
      (setq i (+ i 256) count (1+ count))
      (when (or (= count 64) (>= i n))
        (push (apply #'concat (nreverse pieces)) rows)
        (setq pieces nil count 0)))
    (apply #'concat (nreverse rows))))

(defun nl-canvas-image--ready-vector (canvas vector background)
  "Fill the image data VECTOR from the frame of CANVAS over BACKGROUND.
Return nil, having done nothing, when CANVAS holds no frame."
  (let ((frame (and nl-canvas-image-use-bytes (nl-canvas--canvas-frame canvas))))
    (when frame
      (let ((bytes (car frame))
            (premultiplied (nth 1 frame))
            (br (/ background 65536))
            (bg (% (/ background 256) 256))
            (bb (% background 256))
            (n (length vector))
            (empty (logior #xff000000 background))
            (i 0)
            (j 0))
        (while (< i n)
          (let ((a (aref bytes (+ j 3))))
            (aset vector i
                  (cond
                   ((= a 255)
                    (logior #xff000000 (ash (aref bytes (+ j 2)) 16)
                            (ash (aref bytes (+ j 1)) 8) (aref bytes j)))
                   ((= a 0) empty)
                   (t (nl-canvas-image--over a (aref bytes (+ j 2))
                                             (aref bytes (+ j 1)) (aref bytes j)
                                             premultiplied br bg bb)))))
          (setq i (1+ i) j (+ j 4)))
        (setq nl-canvas-image-composed (1+ nl-canvas-image-composed))
        t))))

(defun nl-canvas-image--ready-string (canvas background)
  "The image data string of CANVAS over BACKGROUND, from ready bytes, or nil.
Neither the pixel vector of CANVAS nor its back end's is made."
  (let* ((over (and nl-canvas-image-use-bytes
                    (nl-canvas--over-bytes canvas background)))
         (ready (and (not over) nl-canvas-image-use-bytes
                     (nl-canvas--ready-bytes canvas))))
    (if (not ready)
        (when over
          (setq nl-canvas-image-composed (1+ nl-canvas-image-composed))
          over)
      (let ((bytes (car ready)))
        (if (or (eq (nth 2 ready) t)
                (and (null (nth 2 ready)) (nl-canvas-image--opaque-p bytes)))
            (progn (setq nl-canvas-image-direct (1+ nl-canvas-image-direct))
                   bytes)
          (setq nl-canvas-image-composed (1+ nl-canvas-image-composed))
          (nl-canvas-image--compose bytes (nth 1 ready) background))))))

(defun nl-canvas-image--convert-string (canvas string background x0 y0 x1 y1)
  "Like `nl-canvas-image--convert' into STRING, bytes B G R A per pixel."
  (let ((pixels (nl-canvas--peek canvas))
        (width (nl-canvas--canvas-width canvas))
        (br (/ background 65536))
        (bg (% (/ background 256) 256))
        (bb (% background 256))
        (y y0))
    (while (< y y1)
      (let* ((i (+ (* y width) x0))
             (end (+ (* y width) x1))
             (o (* 4 i)))
        (while (< i end)
          (let* ((p (aref pixels i))
                 (a (% p 256))
                 (r (/ p 16777216))
                 (g (% (/ p 65536) 256))
                 (b (% (/ p 256) 256)))
            (when (< a 255)
              (let ((na (- 255 a)))
                (setq r (+ (* r a) (* br na) 128)
                      g (+ (* g a) (* bg na) 128)
                      b (+ (* b a) (* bb na) 128)
                      r (/ (+ r (/ r 256)) 256)
                      g (/ (+ g (/ g 256)) 256)
                      b (/ (+ b (/ b 256)) 256))))
            (aset string o b)
            (aset string (+ o 1) g)
            (aset string (+ o 2) r)
            (aset string (+ o 3) 255))
          (setq i (1+ i) o (+ o 4))))
      (setq y (1+ y)))))

(defun nl-canvas-image (canvas &rest props)
  "Return an image descriptor of CANVAS for a `display' property.
PROPS go to `create-image'; :scale is 1.0 unless given.  The image does not
follow later drawing until `nl-canvas-image-refresh' is called."
  (let* ((width (nl-canvas-width canvas))
         (height (nl-canvas-height canvas))
         (type (if (nl-canvas-image--canvas-p) 'canvas 'png))
         (ready (and (eq type 'canvas) (eq nl-canvas-image-data-type 'string)
                     (nl-canvas-image--ready-string
                      canvas (nl-canvas-image--background props))))
         (data (if (eq type 'png)
                   (nl-canvas-to-png canvas)
                 (or ready
                  (let ((store (if (eq nl-canvas-image-data-type 'string)
                                  (make-string (* 4 width height) 0)
                                (make-vector (* width height) 0))))
                    (unless (and (vectorp store)
                                 (nl-canvas-image--ready-vector
                                  canvas store (nl-canvas-image--background props)))
                      (funcall (if (stringp store)
                                   #'nl-canvas-image--convert-string
                                 #'nl-canvas-image--convert)
                               canvas store (nl-canvas-image--background props)
                               0 0 width height))
                   store))))
         (all (append (list :data-width width :data-height height)
                      (unless (plist-member props :scale) (list :scale 1.0))
                      props)))
    ;; NeLisp has `create-image' but no image support behind it.
    (if (and (fboundp 'create-image) (boundp 'data-directory))
        (apply #'create-image data type t all)
      (append (list 'image :type type :data data) all))))

(defun nl-canvas-image-refresh (image canvas &optional x y width height)
  "Show the current pixels of CANVAS in IMAGE, made by `nl-canvas-image'.
With X, Y, WIDTH and HEIGHT only that rectangle of a canvas image is converted
again; a PNG image is always encoded whole.  A program that refreshes in a loop
must call `redisplay' itself."
  (let* ((plist (cdr image))
         (w (nl-canvas-width canvas))
         (h (nl-canvas-height canvas)))
    (unless (and (eql (plist-get plist :data-width) w)
                 (eql (plist-get plist :data-height) h))
      (nl-canvas--error 'bad-argument "the image is %sx%s, the canvas %dx%d"
                        (plist-get plist :data-width)
                        (plist-get plist :data-height) w h))
    (unless (or (not (or x y width height))
                (and (numberp x) (numberp y) (numberp width) (numberp height)))
      (nl-canvas--error 'bad-argument "a rectangle is four numbers"))
    (if (eq (plist-get plist :type) 'canvas)
        (let ((ready (and (stringp (plist-get plist :data))
                          (nl-canvas-image--ready-string
                           canvas (nl-canvas-image--background plist))))
              (x0 (if x (max 0 (floor x)) 0))
              (y0 (if x (max 0 (floor y)) 0))
              (x1 (if x (min w (ceiling (+ x width))) w))
              (y1 (if x (min h (ceiling (+ y height))) h)))
          (cond
           (ready
            ;; The whole picture, as a new string: the display reads it from
            ;; the descriptor, which stays the same object.
            (plist-put plist :data ready)
            (when (fboundp 'canvas-refresh)
              (canvas-refresh image t)))
           ((and (vectorp (plist-get plist :data))
                 (nl-canvas-image--ready-vector
                  canvas (plist-get plist :data)
                  (nl-canvas-image--background plist)))
            (when (fboundp 'canvas-refresh)
              (canvas-refresh image t)))
           ((and (< x0 x1) (< y0 y1))
            (funcall (if (stringp (plist-get plist :data))
                         #'nl-canvas-image--convert-string
                       #'nl-canvas-image--convert)
                     canvas (plist-get plist :data)
                     (nl-canvas-image--background plist) x0 y0 x1 y1)
            (when (fboundp 'canvas-refresh)
              (canvas-refresh image t)))))
      (let ((png (nl-canvas-to-png canvas)))
        ;; Forget the old picture while IMAGE still describes it, which also
        ;; makes Emacs redraw it, then change the descriptor itself: the
        ;; `display' property holds this object.
        (when (fboundp 'image-flush)
          (ignore-errors (image-flush image t)))
        (plist-put plist :data png)))
    image))

(defun nl-canvas-insert (canvas)
  "Insert an image of CANVAS at point and return the image descriptor."
  (let ((image (nl-canvas-image canvas)))
    (insert (propertize "#" 'display image 'rear-nonsticky '(display)))
    image))

(provide 'nl-canvas-image)
;;; nl-canvas-image.el ends here
