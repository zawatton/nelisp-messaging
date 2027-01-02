;;; nl-canvas-png.el --- PNG encoding and decoding in Lisp  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The encoder writes 8-bit RGB (all pixels opaque) or RGBA, compressed with
;; one fixed-Huffman deflate block whose matches copy the previous pixel or
;; the row above.  The decoder reads 8-bit grey, grey+alpha, RGB, RGBA and
;; 1/2/4/8-bit palette pictures, not interlaced.

;;; Code:

(require 'nl-canvas-common)

(defconst nl-canvas--png-magic (unibyte-string 137 80 78 71 13 10 26 10))

;;; Machine code

;; nl-canvas-native-png.el sets these.  Each function returns nil when Lisp
;; has to do the work; the pixels, bytes and errors are those of this file.

(defvar nl-canvas--crc32-function nil
  "Nil, or a function (STRING START) like `nl-canvas--crc32'.")
(defvar nl-canvas--pixels-function nil
  "Nil, or a function (DATA W H COLOR DEPTH PALETTE TRANS).
DATA is the zlib stream; the value is the pixel vector.")
(defvar nl-canvas--encode-function nil
  "Nil, or a function (CANVAS) like `nl-canvas--encode-png'.")

;;; Checksums

(defconst nl-canvas--crc-table
  (let ((table (make-vector 256 0)))
    (dotimes (n 256)
      (let ((c n))
        (dotimes (_ 8)
          (setq c (if (= (logand c 1) 1) (logxor #xedb88320 (ash c -1)) (ash c -1))))
        (aset table n c)))
    table))

(defun nl-canvas--crc32 (string &optional start)
  "Return the CRC-32 of STRING, continuing from the value START."
  (or
   (and nl-canvas--crc32-function (funcall nl-canvas--crc32-function string start))
   (let ((c (logxor (or start 0) #xffffffff))
         (i 0)
         (n (length string))
         (table nl-canvas--crc-table))
     (while (< i n)
       (setq c (logxor (aref table (logand (logxor c (aref string i)) 255)) (ash c -8)))
       (setq i (1+ i)))
     (logxor c #xffffffff))))

(defun nl-canvas--adler32 (bytes n)
  "Return the Adler-32 of the first N values of the string or vector BYTES."
  (let ((a 1) (b 0) (i 0))
    (while (< i n)
      (let ((stop (min n (+ i 3800))))
        (while (< i stop)
          (setq a (+ a (aref bytes i)))
          (setq b (+ b a))
          (setq i (1+ i)))
        (setq a (% a 65521))
        (setq b (% b 65521))))
    (+ (* b 65536) a)))

;;; Deflate writer

;; Output: BUF is a vector of bytes that is turned into a string when full.
(cl-defstruct (nl-canvas--bits (:constructor nl-canvas--bits-make ()) (:copier nil))
  (buf (make-vector 4096 0)) (fill 0) (chunks nil) (acc 0) (count 0))

(defun nl-canvas--bits-byte (out byte)
  (let ((fill (nl-canvas--bits-fill out)))
    (aset (nl-canvas--bits-buf out) fill byte)
    (setq fill (1+ fill))
    (when (= fill 4096)
      (push (apply #'unibyte-string (append (nl-canvas--bits-buf out) nil))
            (nl-canvas--bits-chunks out))
      (setq fill 0))
    (setf (nl-canvas--bits-fill out) fill)))

(defun nl-canvas--bits-put (out value count)
  "Write the COUNT low bits of VALUE to OUT, least significant first."
  (let ((acc (logior (nl-canvas--bits-acc out) (ash value (nl-canvas--bits-count out))))
        (n (+ (nl-canvas--bits-count out) count)))
    (while (>= n 8)
      (nl-canvas--bits-byte out (logand acc 255))
      (setq acc (ash acc -8))
      (setq n (- n 8)))
    (setf (nl-canvas--bits-acc out) acc)
    (setf (nl-canvas--bits-count out) n)))

(defun nl-canvas--bits-string (out)
  (when (> (nl-canvas--bits-count out) 0)
    (nl-canvas--bits-byte out (logand (nl-canvas--bits-acc out) 255))
    (setf (nl-canvas--bits-acc out) 0)
    (setf (nl-canvas--bits-count out) 0))
  (let ((last (nl-canvas--bits-fill out)))
    (when (> last 0)
      (push (apply #'unibyte-string
                   (append (substring (nl-canvas--bits-buf out) 0 last) nil))
            (nl-canvas--bits-chunks out))
      (setf (nl-canvas--bits-fill out) 0))
    (mapconcat #'identity (reverse (nl-canvas--bits-chunks out)) "")))

(defun nl-canvas--reverse-bits (value count)
  (let ((r 0))
    (dotimes (_ count)
      (setq r (logior (ash r 1) (logand value 1)))
      (setq value (ash value -1)))
    r))

;; Fixed Huffman codes, bit reversed, as (CODE . LENGTH).
(defconst nl-canvas--lit-codes
  (let ((table (make-vector 288 nil)))
    (dotimes (s 288)
      (let ((code (cond ((< s 144) (cons (+ #x30 s) 8))
                        ((< s 256) (cons (+ #x190 (- s 144)) 9))
                        ((< s 280) (cons (- s 256) 7))
                        (t (cons (+ #xc0 (- s 280)) 8)))))
        (aset table s (cons (nl-canvas--reverse-bits (car code) (cdr code)) (cdr code)))))
    table))

(defconst nl-canvas--length-base
  [3 4 5 6 7 8 9 10 11 13 15 17 19 23 27 31 35 43 51 59 67 83 99 115 131 163 195 227 258])
(defconst nl-canvas--length-extra
  [0 0 0 0 0 0 0 0 1 1 1 1 2 2 2 2 3 3 3 3 4 4 4 4 5 5 5 5 0])
(defconst nl-canvas--dist-base
  [1 2 3 4 5 7 9 13 17 25 33 49 65 97 129 193 257 385 513 769 1025 1537 2049 3073
     4097 6145 8193 12289 16385 24577])
(defconst nl-canvas--dist-extra
  [0 0 0 0 1 1 2 2 3 3 4 4 5 5 6 6 7 7 8 8 9 9 10 10 11 11 12 12 13 13])

(defun nl-canvas--bits-literal (out byte)
  (let ((code (aref nl-canvas--lit-codes byte)))
    (nl-canvas--bits-put out (car code) (cdr code))))

(defun nl-canvas--code-index (table value)
  "Return the last index of TABLE whose entry is not above VALUE."
  (let ((i (1- (length table))))
    (while (> (aref table i) value)
      (setq i (1- i)))
    i))

(defun nl-canvas--bits-match (out length distance)
  "Write a copy of LENGTH bytes from DISTANCE back, in as many pieces as needed."
  (let* ((d (nl-canvas--code-index nl-canvas--dist-base distance))
         (dcode (nl-canvas--reverse-bits d 5))
         (dextra (- distance (aref nl-canvas--dist-base d)))
         (dbits (aref nl-canvas--dist-extra d)))
    (while (> length 0)
      (let* ((n (cond ((<= length 258) length)
                      ((< (- length 258) 3) 255)
                      (t 258)))
             (l (if (= n 258) 28 (nl-canvas--code-index nl-canvas--length-base n)))
             (code (aref nl-canvas--lit-codes (+ 257 l))))
        (nl-canvas--bits-put out (car code) (cdr code))
        (nl-canvas--bits-put out (- n (aref nl-canvas--length-base l))
                             (aref nl-canvas--length-extra l))
        (nl-canvas--bits-put out dcode 5)
        (nl-canvas--bits-put out dextra dbits)
        (setq length (- length n))))))

;;; Encoder

(defun nl-canvas--be32 (v)
  (unibyte-string (logand (ash v -24) 255) (logand (ash v -16) 255)
                  (logand (ash v -8) 255) (logand v 255)))

(defun nl-canvas--chunk (type data)
  (concat (nl-canvas--be32 (length data)) type data
          (nl-canvas--be32 (nl-canvas--crc32 data (nl-canvas--crc32 type)))))

(defun nl-canvas--opaque-p (pixels)
  (let ((i 0) (n (length pixels)))
    (while (and (< i n) (= (logand (aref pixels i) 255) 255))
      (setq i (1+ i)))
    (= i n)))

(defun nl-canvas--row-same-p (pixels a b w)
  "Return non-nil when the W pixels at A and at B are equal."
  (let ((i 0))
    (while (and (< i w) (= (aref pixels (+ a i)) (aref pixels (+ b i))))
      (setq i (1+ i)))
    (= i w)))

(defun nl-canvas--row-sums (pixels start w alpha)
  "Return (SUM . WEIGHTED) of the bytes of one filtered row for Adler-32.
The row is the filter byte 0 and W pixels of PIXELS from START; ALPHA says
whether the alpha byte is stored."
  (let ((a 0) (b 0) (x 0))
    (while (< x w)
      (let* ((p (aref pixels (+ start x)))
             (r (ash p -24))
             (g (logand (ash p -16) 255))
             (bl (logand (ash p -8) 255)))
        (if alpha
            (let ((al (logand p 255)))
              (setq b (+ b (* 4 a) (* 4 r) (* 3 g) (* 2 bl) al))
              (setq a (+ a r g bl al)))
          (setq b (+ b (* 3 a) (* 3 r) (* 2 g) bl))
          (setq a (+ a r g bl)))
        (when (> b 1000000000000)
          (setq b (% b 65521))))
      (setq x (1+ x)))
    (cons a b)))

(defun nl-canvas--common (pixels i j limit)
  "Return how many pixels from I and from J are equal, at most LIMIT."
  (let ((n 0))
    (while (and (< n limit) (= (aref pixels (+ i n)) (aref pixels (+ j n))))
      (setq n (1+ n)))
    n))

(defun nl-canvas--emit-row (out pixels start w bpp alpha above seen)
  "Write the pixels of one row to OUT.
ABOVE says whether matches may use the previous row (its start is START - W).
SEEN maps two neighbouring pixels to where they were last written, so that the
colours of anti-aliased edges are found again."
  (let ((x 0)
        (stride (1+ (* w bpp)))
        (y (/ start w)))
    (while (< x w)
      (let ((i (+ start x))
            (run 0)
            (up 0)
            (old 0)
            (distance 0))
        (when (> x 0)
          (setq run (nl-canvas--common pixels i (1- i) (- w x))))
        (when above
          (setq up (nl-canvas--common pixels i (- i w) (- w x))))
        (when (and (< run 8) (< up 8) (< (1+ x) w))
          (let* ((key (+ (* (aref pixels i) 1000003) (aref pixels (1+ i))))
                 (j (gethash key seen)))
            (puthash key i seen)
            (when j
              (let ((d (- (+ (* y stride) (* x bpp))
                          (+ (* (/ j w) stride) (* (% j w) bpp)))))
                (when (<= d 32768)
                  (setq old (nl-canvas--common pixels i j (min (- w x) (- w (% j w))))
                        distance d))))))
        (cond
         ((and (> old 1) (> old run) (> old up))
          (nl-canvas--bits-match out (* old bpp) distance)
          (setq x (+ x old)))
         ((and (> up 0) (>= up run))
          (nl-canvas--bits-match out (* up bpp) stride)
          (setq x (+ x up)))
         ((> run 0)
          (nl-canvas--bits-match out (* run bpp) bpp)
          (setq x (+ x run)))
         (t
          (let ((p (aref pixels i)))
            (nl-canvas--bits-literal out (ash p -24))
            (nl-canvas--bits-literal out (logand (ash p -16) 255))
            (nl-canvas--bits-literal out (logand (ash p -8) 255))
            (when alpha
              (nl-canvas--bits-literal out (logand p 255))))
          (setq x (1+ x))))))))

(defun nl-canvas--zlib-pixels (pixels w h alpha)
  "Return the zlib stream of the filtered rows of PIXELS (W by H)."
  (let* ((out (nl-canvas--bits-make))
         (bpp (if alpha 4 3))
         (stride (1+ (* w bpp)))
         (far (<= stride 32768))
         (s1 1) (s2 0)
         (sums nil)
         (seen (make-hash-table :test 'eql))
         (y 0))
    (nl-canvas--bits-byte out #x78)
    (nl-canvas--bits-byte out #x01)
    ;; One final block with the fixed codes.
    (nl-canvas--bits-put out 1 1)
    (nl-canvas--bits-put out 1 2)
    (while (< y h)
      (let ((start (* y w))
            (same 0))
        (if (and far (> y 0) (nl-canvas--row-same-p pixels start (- start w) w))
            ;; Identical rows: one long copy, filter bytes included.
            (progn
              (setq same 1)
              (while (and (< (+ y same) h)
                          (nl-canvas--row-same-p pixels (* (+ y same) w)
                                                 (* (+ y same -1) w) w))
                (setq same (1+ same)))
              (nl-canvas--bits-match out (* same stride) stride))
          (setq sums (nl-canvas--row-sums pixels start w alpha))
          (nl-canvas--bits-literal out 0)
          (nl-canvas--emit-row out pixels start w bpp alpha (and far (> y 0)) seen))
        (dotimes (_ (max same 1))
          (setq s2 (% (+ s2 (* stride s1) (cdr sums)) 65521))
          (setq s1 (% (+ s1 (car sums)) 65521)))
        (setq y (+ y (max same 1)))))
    (nl-canvas--bits-literal out 256)
    (when (> (nl-canvas--bits-count out) 0)
      (nl-canvas--bits-put out 0 (- 8 (nl-canvas--bits-count out))))
    (concat (nl-canvas--bits-string out) (nl-canvas--be32 (+ (* s2 65536) s1)))))

(defun nl-canvas--encode-png (canvas)
  "Return CANVAS as a PNG file in a unibyte string."
  (or
   (and nl-canvas--encode-function (funcall nl-canvas--encode-function canvas))
   (let* ((w (nl-canvas--canvas-width canvas))
         (h (nl-canvas--canvas-height canvas))
         (pixels (nl-canvas--peek canvas))
         (alpha (not (nl-canvas--opaque-p pixels))))
    (concat nl-canvas--png-magic
            (nl-canvas--chunk "IHDR" (concat (nl-canvas--be32 w) (nl-canvas--be32 h)
                                             (unibyte-string 8 (if alpha 6 2) 0 0 0)))
            (nl-canvas--chunk "IDAT" (nl-canvas--zlib-pixels pixels w h alpha))
            (nl-canvas--chunk "IEND" "")))))

;;; Inflate

;; Input: the zlib data as a unibyte string, a byte position and a bit buffer.
(cl-defstruct (nl-canvas--input (:constructor nl-canvas--input-make (data pos)) (:copier nil))
  data pos (acc 0) (count 0))

(defun nl-canvas--take (in n)
  "Return the next N bits of IN, least significant first."
  (let ((acc (nl-canvas--input-acc in))
        (count (nl-canvas--input-count in))
        (data (nl-canvas--input-data in))
        (pos (nl-canvas--input-pos in)))
    (while (< count n)
      (unless (< pos (length data))
        (nl-canvas--error 'png "compressed data ends early"))
      (setq acc (logior acc (ash (aref data pos) count)))
      (setq pos (1+ pos))
      (setq count (+ count 8)))
    (setf (nl-canvas--input-pos in) pos)
    (setf (nl-canvas--input-acc in) (ash acc (- n)))
    (setf (nl-canvas--input-count in) (- count n))
    (logand acc (1- (ash 1 n)))))

(defun nl-canvas--huffman (lengths)
  "Return a decoder (BITS . TABLE) for the code lengths in the vector LENGTHS.
TABLE maps the next BITS input bits to SYMBOL*16+LENGTH, or -1."
  (let ((max 0) (count (make-vector 16 0)) (next (make-vector 16 0)) (code 0) (left 1))
    (dotimes (i (length lengths))
      (let ((l (aref lengths i)))
        (when (> l max) (setq max l))
        (aset count l (1+ (aref count l)))))
    (aset count 0 0)
    (dotimes (k 15)
      (setq left (- (* left 2) (aref count (1+ k))))
      (when (< left 0)
        (nl-canvas--error 'png "over-subscribed Huffman code")))
    (dotimes (k 15)
      (setq code (ash (+ code (aref count k)) 1))
      (aset next (1+ k) code))
    (let ((table (make-vector (ash 1 (max max 1)) -1))
          (size (ash 1 (max max 1))))
      (dotimes (s (length lengths))
        (let ((l (aref lengths s)))
          (when (> l 0)
            (let ((i (nl-canvas--reverse-bits (aref next l) l))
                  (entry (+ (* s 16) l)))
              (aset next l (1+ (aref next l)))
              (while (< i size)
                (aset table i entry)
                (setq i (+ i (ash 1 l))))))))
      (cons (max max 1) table))))

(defun nl-canvas--decode (in huffman)
  (let ((bits (car huffman))
        (data (nl-canvas--input-data in))
        (acc (nl-canvas--input-acc in))
        (count (nl-canvas--input-count in))
        (pos (nl-canvas--input-pos in)))
    (while (and (< count bits) (< pos (length data)))
      (setq acc (logior acc (ash (aref data pos) count)))
      (setq pos (1+ pos))
      (setq count (+ count 8)))
    (let* ((entry (aref (cdr huffman) (logand acc (1- (ash 1 bits)))))
           (l (logand entry 15)))
      (when (or (< entry 0) (> l count))
        (nl-canvas--error 'png "bad Huffman code"))
      (setf (nl-canvas--input-pos in) pos)
      (setf (nl-canvas--input-acc in) (ash acc (- l)))
      (setf (nl-canvas--input-count in) (- count l))
      (ash entry -4))))

(defconst nl-canvas--code-order [16 17 18 0 8 7 9 6 10 5 11 4 12 3 13 2 14 1 15])

(defun nl-canvas--dynamic-codes (in)
  (let* ((hlit (+ 257 (nl-canvas--take in 5)))
         (hdist (+ 1 (nl-canvas--take in 5)))
         (hclen (+ 4 (nl-canvas--take in 4)))
         (cl (make-vector 19 0))
         (all (make-vector (+ hlit hdist) 0))
         (i 0))
    (dotimes (k hclen)
      (aset cl (aref nl-canvas--code-order k) (nl-canvas--take in 3)))
    (let ((huffman (nl-canvas--huffman cl)))
      (while (< i (+ hlit hdist))
        (let ((s (nl-canvas--decode in huffman)) (value 0) (n 1))
          (cond ((< s 16) (setq value s))
                ((= s 16)
                 (when (= i 0) (nl-canvas--error 'png "repeat without a length"))
                 (setq value (aref all (1- i)) n (+ 3 (nl-canvas--take in 2))))
                ((= s 17) (setq n (+ 3 (nl-canvas--take in 3))))
                (t (setq n (+ 11 (nl-canvas--take in 7)))))
          (when (> (+ i n) (+ hlit hdist))
            (nl-canvas--error 'png "too many code lengths"))
          (dotimes (_ n)
            (aset all i value)
            (setq i (1+ i))))))
    (cons (nl-canvas--huffman (substring all 0 hlit))
          (nl-canvas--huffman (substring all hlit)))))

(defun nl-canvas--inflate (data size)
  "Return the SIZE bytes of the zlib stream DATA as a vector."
  (unless (and (> (length data) 6)
               (= (logand (aref data 0) 15) 8)
               (= (% (+ (* 256 (aref data 0)) (aref data 1)) 31) 0)
               (= (logand (aref data 1) 32) 0))
    (nl-canvas--error 'png "not a zlib stream"))
  (let ((in (nl-canvas--input-make data 2))
        (out (make-vector size 0))
        (n 0)
        (final 0))
    (while (= final 0)
      (setq final (nl-canvas--take in 1))
      (let ((type (nl-canvas--take in 2)))
        (cond
         ((= type 0)
          (nl-canvas--take in (% (nl-canvas--input-count in) 8))
          (let ((len (nl-canvas--take in 16))
                (nlen (nl-canvas--take in 16)))
            (unless (= (logxor len nlen) 65535)
              (nl-canvas--error 'png "bad stored block"))
            (when (> (+ n len) size)
              (nl-canvas--error 'png "too much data"))
            (dotimes (_ len)
              (aset out n (nl-canvas--take in 8))
              (setq n (1+ n)))))
         ((= type 3) (nl-canvas--error 'png "bad block type"))
         (t
          (let* ((codes (if (= type 1)
                            (let ((lit (make-vector 288 8)))
                              (cl-loop for s from 144 below 256 do (aset lit s 9))
                              (cl-loop for s from 256 below 280 do (aset lit s 7))
                              (cons (nl-canvas--huffman lit)
                                    (nl-canvas--huffman (make-vector 30 5))))
                          (nl-canvas--dynamic-codes in)))
                 (lit (car codes))
                 (dist (cdr codes))
                 (s 0))
            (while (/= (setq s (nl-canvas--decode in lit)) 256)
              (if (< s 256)
                  (progn
                    (when (>= n size) (nl-canvas--error 'png "too much data"))
                    (aset out n s)
                    (setq n (1+ n)))
                (when (> s 285) (nl-canvas--error 'png "bad length code"))
                (let* ((l (- s 257))
                       (len (+ (aref nl-canvas--length-base l)
                               (nl-canvas--take in (aref nl-canvas--length-extra l))))
                       (d (nl-canvas--decode in dist)))
                  (when (> d 29) (nl-canvas--error 'png "bad distance code"))
                  (let ((from (- n (aref nl-canvas--dist-base d)
                                 (nl-canvas--take in (aref nl-canvas--dist-extra d)))))
                    (when (< from 0) (nl-canvas--error 'png "distance too far back"))
                    (when (> (+ n len) size) (nl-canvas--error 'png "too much data"))
                    (while (> len 0)
                      (aset out n (aref out from))
                      (setq n (1+ n) from (1+ from) len (1- len)))))))))))) 
    (unless (= n size)
      (nl-canvas--error 'png "picture data is short"))
    (nl-canvas--take in (% (nl-canvas--input-count in) 8))
    (let ((sum 0))
      (dotimes (_ 4)
        (setq sum (+ (* sum 256) (nl-canvas--take in 8))))
      (unless (= sum (nl-canvas--adler32 out size))
        (nl-canvas--error 'png "bad Adler-32")))
    out))

;;; Decoder

(defun nl-canvas--u32 (s i)
  (+ (* (aref s i) 16777216) (* (aref s (+ i 1)) 65536)
     (* (aref s (+ i 2)) 256) (aref s (+ i 3))))

(defun nl-canvas--unfilter (raw h stride bpp)
  "Undo the row filters of the vector RAW in place.
STRIDE is the number of data bytes per row."
  (let ((y 0))
    (while (< y h)
      (let* ((base (* y (1+ stride)))
             (type (aref raw base))
             (start (1+ base))
             (prior (- start (1+ stride)))
             (i 0))
        (when (> type 4)
          (nl-canvas--error 'png "unknown filter %d" type))
        (unless (= type 0)
          (while (< i stride)
            (let* ((a (if (>= i bpp) (aref raw (+ start i (- bpp))) 0))
                   (b (if (> y 0) (aref raw (+ prior i)) 0))
                   (c (if (and (>= i bpp) (> y 0)) (aref raw (+ prior i (- bpp))) 0))
                   (add (cond ((= type 1) a)
                              ((= type 2) b)
                              ((= type 3) (/ (+ a b) 2))
                              (t (let* ((p (- (+ a b) c))
                                        (pa (abs (- p a)))
                                        (pb (abs (- p b)))
                                        (pc (abs (- p c))))
                                   (cond ((and (<= pa pb) (<= pa pc)) a)
                                         ((<= pb pc) b)
                                         (t c)))))))
              (aset raw (+ start i) (logand (+ (aref raw (+ start i)) add) 255)))
            (setq i (1+ i)))))
      (setq y (1+ y)))))

(defun nl-canvas--decode-png (data)
  "Return the picture in the PNG file DATA (a unibyte string) as a canvas."
  (unless (and (stringp data) (>= (length data) 45)
               (equal (substring data 0 8) nl-canvas--png-magic))
    (nl-canvas--error 'png "not a PNG file"))
  (let ((pos 8) (idat nil) (ihdr nil) (palette nil) (trans nil) (end nil))
    (while (not end)
      (unless (<= (+ pos 12) (length data))
        (nl-canvas--error 'png "file ends early"))
      (let ((len (nl-canvas--u32 data pos)))
        (unless (<= (+ pos 12 len) (length data))
          (nl-canvas--error 'png "chunk ends early"))
        (let ((type (substring data (+ pos 4) (+ pos 8)))
              (body (substring data (+ pos 8) (+ pos 8 len))))
          (unless (= (nl-canvas--u32 data (+ pos 8 len))
                     (nl-canvas--crc32 body (nl-canvas--crc32 type)))
            (nl-canvas--error 'png "bad CRC in %s" type))
          (cond ((equal type "IHDR") (setq ihdr body))
                ((equal type "PLTE") (setq palette body))
                ((equal type "tRNS") (setq trans body))
                ((equal type "IDAT") (push body idat))
                ((equal type "IEND") (setq end t))
                ((= (logand (aref type 0) 32) 0)
                 (nl-canvas--error 'png "unknown critical chunk %s" type))))
        (setq pos (+ pos 12 len))))
    (unless (and ihdr (= (length ihdr) 13) idat)
      (nl-canvas--error 'png "missing IHDR or IDAT"))
    (let* ((w (nl-canvas--u32 ihdr 0))
           (h (nl-canvas--u32 ihdr 4))
           (depth (aref ihdr 8))
           (color (aref ihdr 9))
           (channels (cond ((= color 0) 1) ((= color 2) 3) ((= color 3) 1)
                           ((= color 4) 2) ((= color 6) 4))))
      (nl-canvas--check-size w h)
      (unless (and channels (= (aref ihdr 10) 0) (= (aref ihdr 11) 0))
        (nl-canvas--error 'png "unsupported colour type %d" color))
      (unless (= (aref ihdr 12) 0)
        (nl-canvas--error 'png "interlaced pictures are not supported"))
      (unless (or (= depth 8) (and (= color 3) (memq depth '(1 2 4))))
        (nl-canvas--error 'png "bit depth %d is not supported" depth))
      (when (and (= color 3) (not (and palette (= (% (length palette) 3) 0))))
        (nl-canvas--error 'png "missing palette"))
      (setq idat (list (mapconcat #'identity (nreverse idat) "")))
      (let ((made (and nl-canvas--pixels-function
                       (funcall nl-canvas--pixels-function
                                (car idat) w h color depth palette trans))))
        (if made
            (nl-canvas--make-canvas :width w :height h :store made)
      (let* ((stride (/ (+ (* w channels depth) 7) 8))
             (bpp (if (= depth 8) channels 1))
             (raw (nl-canvas--inflate (car idat) (* h (1+ stride))))
             (pixels (make-vector (* w h) 0))
             (colors (and (= color 3) (/ (length palette) 3)))
             (key-grey (and trans (= color 0) (>= (length trans) 2) (aref trans 1)))
             (key-rgb (and trans (= color 2) (>= (length trans) 6)
                           (+ (* (aref trans 1) 65536) (* (aref trans 3) 256) (aref trans 5))))
             (y 0))
        (nl-canvas--unfilter raw h stride bpp)
        (while (< y h)
          (let ((start (1+ (* y (1+ stride))))
                (x 0))
            (while (< x w)
              (aset
               pixels (+ (* y w) x)
               (cond
                ((= color 3)
                 (let ((i (if (= depth 8)
                              (aref raw (+ start x))
                            (logand (ash (aref raw (+ start (/ (* x depth) 8)))
                                         (- (- 8 depth (% (* x depth) 8))))
                                    (1- (ash 1 depth))))))
                   (unless (< i colors)
                     (nl-canvas--error 'png "palette index out of range"))
                   (+ (* (aref palette (* i 3)) 16777216)
                      (* (aref palette (+ (* i 3) 1)) 65536)
                      (* (aref palette (+ (* i 3) 2)) 256)
                      (if (and trans (< i (length trans))) (aref trans i) 255))))
                ((= color 0)
                 (let ((g (aref raw (+ start x))))
                   (+ (* g #x1010100) (if (eql g key-grey) 0 255))))
                ((= color 4)
                 (+ (* (aref raw (+ start (* x 2))) #x1010100)
                    (aref raw (+ start (* x 2) 1))))
                (t
                 (let* ((i (+ start (* x channels)))
                        (rgb (+ (* (aref raw i) 65536) (* (aref raw (+ i 1)) 256)
                                (aref raw (+ i 2)))))
                   (+ (* rgb 256)
                      (cond ((= color 6) (aref raw (+ i 3)))
                            ((eql rgb key-rgb) 0)
                            (t 255)))))))
              (setq x (1+ x))))
          (setq y (1+ y)))
        (nl-canvas--make-canvas :width w :height h :store pixels)))))))

(provide 'nl-canvas-png)
;;; nl-canvas-png.el ends here
