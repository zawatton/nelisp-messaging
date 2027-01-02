;;; nl-canvas-native-png-test.el --- machine code PNG against Lisp  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Random pictures and damaged files go through machine code and Lisp.  The
;; environment variable NL_PNG_CASES multiplies the number of cases.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'nl-canvas)
(require 'nl-canvas-native)

(defvar nl-canvas-native-png-test--state 1)

(defun nl-canvas-native-png-test--random (n)
  "A number below N, the same on every runtime."
  (setq nl-canvas-native-png-test--state
        (% (+ (* nl-canvas-native-png-test--state 48271) 11) 2147483647))
  (% (/ nl-canvas-native-png-test--state 7) n))

(defalias 'nl-canvas-native-png-test--r #'nl-canvas-native-png-test--random)

(defun nl-canvas-native-png-test--scale ()
  (max 1 (string-to-number (or (getenv "NL_PNG_CASES") "1"))))

(defmacro nl-canvas-native-png-test--lisp (&rest body)
  `(let ((nl-canvas--crc32-function nil)
         (nl-canvas--pixels-function nil)
         (nl-canvas--encode-function nil))
     ,@body))

(defun nl-canvas-native-png-test--compile ()
  "Compile the loops where this runtime can."
  (ignore-errors (nl-canvas-compile)))

;;;; Writing deflate streams of every kind

(defun nl-canvas-native-png-test--lengths (symbols total limit)
  "A vector of TOTAL code lengths, a complete code for SYMBOLS up to LIMIT bits."
  (let ((leaves (list 0))
        (out (make-vector total 0)))
    (while (< (length leaves) (length symbols))
      (let* ((open (cl-remove-if-not (lambda (d) (< d limit)) leaves))
             (d (nth (nl-canvas-native-png-test--r (length open)) open)))
        (setq leaves (cons (1+ d) (cons (1+ d) (cl-remove d leaves :count 1))))))
    (dolist (s symbols)
      (let ((d (nth (nl-canvas-native-png-test--r (length leaves)) leaves)))
        (setq leaves (cl-remove d leaves :count 1))
        (aset out s (max d 1))))
    out))

(defun nl-canvas-native-png-test--codes (lengths)
  "Canonical codes of LENGTHS, bit reversed, as a vector of (CODE . LENGTH)."
  (let ((count (make-vector 16 0)) (next (make-vector 16 0)) (code 0)
        (out (make-vector (length lengths) nil)))
    (cl-loop for l across lengths when (> l 0) do (aset count l (1+ (aref count l))))
    (dotimes (k 15)
      (setq code (ash (+ code (aref count k)) 1))
      (aset next (1+ k) code))
    (dotimes (s (length lengths))
      (let ((l (aref lengths s)))
        (when (> l 0)
          (aset out s (cons (nl-canvas--reverse-bits (aref next l) l) l))
          (aset next l (1+ (aref next l))))))
    out))

(defun nl-canvas-native-png-test--tokens (data)
  "DATA as literals and (LENGTH . DISTANCE) copies."
  (let ((i 0) (n (length data)) (out nil) (last (make-hash-table)))
    (while (< i n)
      (let ((best 0) (dist 0))
        (dolist (d (list 1 3 4 (1+ (nl-canvas-native-png-test--r 300))
                         (let ((j (gethash (aref data i) last)))
                           (if j (- i j) 1))))
          (when (and (> d 0) (<= d i) (<= d 32768))
            (let ((k 0))
              (while (and (< (+ i k) n) (< k 258)
                          (= (aref data (+ i k)) (aref data (+ i k (- d)))))
                (setq k (1+ k)))
              (when (> k best) (setq best k dist d)))))
        (puthash (aref data i) i last)
        (if (and (>= best 3) (> (nl-canvas-native-png-test--r 8) 0))
            (progn (push (cons best dist) out) (setq i (+ i best)))
          (push (aref data i) out)
          (setq i (1+ i)))))
    (nreverse out)))

(defun nl-canvas-native-png-test--put (out codes symbol)
  (let ((c (aref codes symbol)))
    (nl-canvas--bits-put out (car c) (cdr c))))

(defun nl-canvas-native-png-test--body (out tokens lit dist)
  (dolist (token tokens)
    (if (integerp token)
        (nl-canvas-native-png-test--put out lit token)
      (let* ((len (car token))
             (l (if (= len 258) 28
                  (nl-canvas--code-index nl-canvas--length-base len)))
             (d (nl-canvas--code-index nl-canvas--dist-base (cdr token))))
        (nl-canvas-native-png-test--put out lit (+ 257 l))
        (nl-canvas--bits-put out (- len (aref nl-canvas--length-base l))
                             (aref nl-canvas--length-extra l))
        (nl-canvas-native-png-test--put out dist d)
        (nl-canvas--bits-put out (- (cdr token) (aref nl-canvas--dist-base d))
                             (aref nl-canvas--dist-extra d)))))
  (nl-canvas-native-png-test--put out lit 256))

(defun nl-canvas-native-png-test--dynamic (out tokens)
  "Write the header of a dynamic block for TOKENS and the block."
  (let ((ls (list 256)) (ds nil))
    (dolist (token tokens)
      (if (integerp token)
          (cl-pushnew token ls)
        (cl-pushnew (+ 257 (if (= (car token) 258) 28
                             (nl-canvas--code-index nl-canvas--length-base
                                                    (car token))))
                    ls)
        (cl-pushnew (nl-canvas--code-index nl-canvas--dist-base (cdr token)) ds)))
    (unless (cdr ls) (push 0 ls))
    (dotimes (_ (nl-canvas-native-png-test--r 20))
      (cl-pushnew (nl-canvas-native-png-test--r 286) ls))
    (while (< (length ds) 2) (cl-pushnew (nl-canvas-native-png-test--r 30) ds))
    (let* ((hlit (max 257 (1+ (apply #'max ls))))
           (hdist (1+ (apply #'max ds)))
           (lit (nl-canvas-native-png-test--lengths ls hlit 15))
           (dist (nl-canvas-native-png-test--lengths ds hdist 15))
           (all (append lit dist nil))
           (symbols nil) (used nil))
      ;; The code lengths with their repeat symbols, used at random.
      (while all
        (let* ((v (car all)) (run 0) (tail all))
          (while (and tail (= (car tail) v)) (setq run (1+ run) tail (cdr tail)))
          (cond
           ((and (= v 0) (>= run 11) (> (nl-canvas-native-png-test--r 4) 0))
            (let ((n (min run 138)))
              (push (list 18 (- n 11) 7) symbols)
              (setq all (nthcdr n all))))
           ((and (= v 0) (>= run 3) (> (nl-canvas-native-png-test--r 4) 0))
            (let ((n (min run 10)))
              (push (list 17 (- n 3) 3) symbols)
              (setq all (nthcdr n all))))
           ((and symbols (>= run 3) (> (nl-canvas-native-png-test--r 3) 0)
                 (let ((p (car (car symbols))))
                   (or (= p v) (and (>= p 17) (= v 0)))))
            (let ((n (min run 6)))
              (push (list 16 (- n 3) 2) symbols)
              (setq all (nthcdr n all))))
           (t (push (list v 0 0) symbols)
              (setq all (cdr all))))))
      (setq symbols (nreverse symbols))
      (dolist (s symbols) (cl-pushnew (car s) used))
      (while (< (length used) 2) (cl-pushnew (nl-canvas-native-png-test--r 19) used))
      (let* ((cl (nl-canvas-native-png-test--lengths used 19 7))
             (codes (nl-canvas-native-png-test--codes cl)))
        (nl-canvas--bits-put out (- hlit 257) 5)
        (nl-canvas--bits-put out (- hdist 1) 5)
        (nl-canvas--bits-put out 15 4)
        (cl-loop for s across nl-canvas--code-order
                 do (nl-canvas--bits-put out (aref cl s) 3))
        (dolist (s symbols)
          (nl-canvas-native-png-test--put out codes (car s))
          (nl-canvas--bits-put out (nth 1 s) (nth 2 s)))
        (nl-canvas-native-png-test--body
         out tokens (nl-canvas-native-png-test--codes lit)
         (nl-canvas-native-png-test--codes dist))))))

(defun nl-canvas-native-png-test--fixed-codes ()
  (let ((lit (make-vector 288 8)))
    (cl-loop for s from 144 below 256 do (aset lit s 9))
    (cl-loop for s from 256 below 280 do (aset lit s 7))
    (cons (nl-canvas-native-png-test--codes lit)
          (nl-canvas-native-png-test--codes (make-vector 30 5)))))

(defun nl-canvas-native-png-test--zlib (data)
  "The vector DATA as a zlib stream of one or more blocks of any kind."
  (let ((out (nl-canvas--bits-make))
        (n (length data))
        (start 0)
        (final nil))
    (nl-canvas--bits-byte out #x78)
    (nl-canvas--bits-byte out #x01)
    (while (not final)
      (let* ((end (if (= (nl-canvas-native-png-test--r 3) 0)
                      (min n (+ start 1 (nl-canvas-native-png-test--r (1+ n))))
                    n))
             (part (substring data start end))
             (type (nl-canvas-native-png-test--r 3)))
        (setq final (= end n) start end)
        (nl-canvas--bits-put out (if final 1 0) 1)
        (nl-canvas--bits-put out type 2)
        (cond
         ((= type 0)
          (when (> (nl-canvas--bits-count out) 0)
            (nl-canvas--bits-put out 0 (- 8 (nl-canvas--bits-count out))))
          (nl-canvas--bits-put out (length part) 16)
          (nl-canvas--bits-put out (logxor (length part) 65535) 16)
          (cl-loop for b across part do (nl-canvas--bits-put out b 8)))
         ((= type 1)
          (let ((codes (nl-canvas-native-png-test--fixed-codes)))
            (nl-canvas-native-png-test--body
             out (nl-canvas-native-png-test--tokens part) (car codes) (cdr codes))))
         (t (nl-canvas-native-png-test--dynamic
             out (nl-canvas-native-png-test--tokens part))))))
    (concat (nl-canvas--bits-string out)
            (nl-canvas--be32 (nl-canvas--adler32 data n)))))

;;;; Writing pictures

(defun nl-canvas-native-png-test--bytes (n below)
  (let ((v (make-vector n 0)))
    (dotimes (i n)
      (aset v i (nl-canvas-native-png-test--r below)))
    v))

(defun nl-canvas-native-png-test--string (v)
  (apply #'unibyte-string (append v nil)))

(defun nl-canvas-native-png-test--picture ()
  "A random picture as a list of chunks (TYPE . DATA)."
  (let* ((color (nth (nl-canvas-native-png-test--r 5) '(0 2 3 4 6)))
         (depth (if (= color 3) (nth (nl-canvas-native-png-test--r 4) '(1 2 4 8)) 8))
         (w (1+ (nl-canvas-native-png-test--r 24)))
         (h (1+ (nl-canvas-native-png-test--r 12)))
         (channels (nth color '(1 nil 3 1 2 nil 4)))
         (stride (/ (+ (* w channels depth) 7) 8))
         (colors (if (= color 3) (1+ (nl-canvas-native-png-test--r (ash 1 depth))) 0))
         (rows (make-vector (* h (1+ stride)) 0))
         (smooth (nl-canvas-native-png-test--r 2))
         (chunks nil))
    (dotimes (i (length rows))
      (aset rows i (cond ((= 0 (% i (1+ stride))) (nl-canvas-native-png-test--r 5))
                         ;; Mostly valid indices; a bad one now and then.
                         ((and (= color 3) (> (nl-canvas-native-png-test--r 40) 0))
                          (if (= depth 8) (nl-canvas-native-png-test--r colors) 0))
                         ((= smooth 1) (nl-canvas-native-png-test--r 3))
                         (t (nl-canvas-native-png-test--r 256)))))
    (push (cons "IHDR" (concat (nl-canvas--be32 w) (nl-canvas--be32 h)
                               (unibyte-string depth color 0 0 0)))
          chunks)
    (when (= color 3)
      (push (cons "PLTE" (nl-canvas-native-png-test--string
                          (nl-canvas-native-png-test--bytes (* 3 colors) 256)))
            chunks))
    (when (and (memq color '(0 2 3)) (= 0 (nl-canvas-native-png-test--r 2)))
      (push (cons "tRNS" (nl-canvas-native-png-test--string
                          (nl-canvas-native-png-test--bytes
                           (nl-canvas-native-png-test--r 9)
                           (if (= smooth 1) 3 256))))
            chunks))
    (let* ((z (nl-canvas-native-png-test--zlib rows))
           (cut (nl-canvas-native-png-test--r (1+ (length z)))))
      (push (cons "IDAT" (substring z 0 cut)) chunks)
      (push (cons "IDAT" (substring z cut)) chunks))
    (push (cons "IEND" "") chunks)
    (nreverse chunks)))

(defun nl-canvas-native-png-test--file (chunks)
  (concat nl-canvas--png-magic
          (mapconcat (lambda (c) (nl-canvas--chunk (car c) (cdr c))) chunks "")))

;;;; Damage

(defun nl-canvas-native-png-test--flip (s)
  "S with a few bytes changed."
  (let ((v (vconcat s)))
    (dotimes (_ (1+ (nl-canvas-native-png-test--r 3)))
      (when (> (length v) 0)
        (let ((i (nl-canvas-native-png-test--r (length v))))
          (aset v i (if (= 0 (nl-canvas-native-png-test--r 2))
                        (nl-canvas-native-png-test--r 256)
                      (logxor (aref v i) (ash 1 (nl-canvas-native-png-test--r 8))))))))
    (nl-canvas-native-png-test--string v)))

(defun nl-canvas-native-png-test--damage (chunks)
  "A damaged file made from CHUNKS."
  (let* ((kind (nl-canvas-native-png-test--r 10))
         (idat (mapconcat #'cdr (cl-remove-if-not
                                 (lambda (c) (equal (car c) "IDAT")) chunks)
                          ""))
         (others (cl-remove-if (lambda (c) (member (car c) '("IDAT" "IEND")))
                               chunks))
         (with (lambda (z)
                 (nl-canvas-native-png-test--file
                  (append others (list (cons "IDAT" z) (cons "IEND" "")))))))
    (cond
     ((<= kind 3) (funcall with (nl-canvas-native-png-test--flip idat)))
     ((= kind 4)
      (funcall with (substring idat 0 (nl-canvas-native-png-test--r (length idat)))))
     ((= kind 5)                        ; a random stream behind a good header
      (funcall with (concat (unibyte-string #x78 #x01)
                            (nl-canvas-native-png-test--string
                             (nl-canvas-native-png-test--bytes
                              (+ 5 (nl-canvas-native-png-test--r 60)) 256)))))
     ((= kind 6)                        ; one chunk changed, its CRC right
      (let ((i (nl-canvas-native-png-test--r (length chunks))))
        (nl-canvas-native-png-test--file
         (cl-loop for c in chunks for j from 0
                  collect (cond ((/= i j) c)
                                ((equal (car c) "IHDR")
                                 ;; Small sizes only, and any other byte.
                                 (let ((v (vconcat (cdr c)))
                                       (k (nth (nl-canvas-native-png-test--r 7)
                                               '(3 7 8 9 10 11 12))))
                                   (aset v k (nl-canvas-native-png-test--r
                                              (if (< k 8) 40 20)))
                                   (cons "IHDR" (nl-canvas-native-png-test--string v))))
                                ((> (length (cdr c)) 0)
                                 (cons (car c)
                                       (substring (cdr c) 0
                                                  (nl-canvas-native-png-test--r
                                                   (length (cdr c))))))
                                (t c))))))
     (t
      (let ((file (nl-canvas-native-png-test--file chunks)))
        (if (= kind 7)
            (substring file 0 (nl-canvas-native-png-test--r (length file)))
          (nl-canvas-native-png-test--flip file)))))))

(defun nl-canvas-native-png-test--result (file)
  (condition-case err
      (let ((c (nl-canvas--decode-png file)))
        (list 'ok (nl-canvas--canvas-width c) (nl-canvas--canvas-height c)
              (nl-canvas--canvas-pixels c)))
    (error err)))

(defun nl-canvas-native-png-test--same (file case)
  (let ((lisp (nl-canvas-native-png-test--lisp
               (nl-canvas-native-png-test--result file)))
        (native (nl-canvas-native-png-test--result file)))
    (unless (equal lisp native)
      (ert-fail (list 'case case 'lisp lisp 'native native)))
    lisp))

(defmacro nl-canvas-native-png-test--with-all (&rest body)
  "Run BODY with machine code for every CRC, however short."
  `(let ((nl-canvas-native--png-crc-least 0))
     ,@body))

(ert-deftest nl-canvas-native-png-test-decode ()
  (skip-unless (nl-canvas-native--png-available-p))
  (nl-canvas-native-png-test--compile)
  (setq nl-canvas-native-png-test--state 11)
  (let ((calls nl-canvas-native-png-calls)
        (good 0))
    (nl-canvas-native-png-test--with-all
     (dotimes (i (* 100 (nl-canvas-native-png-test--scale)))
       (when (eq 'ok (car (nl-canvas-native-png-test--same
                           (nl-canvas-native-png-test--file
                            (nl-canvas-native-png-test--picture))
                           i)))
         (setq good (1+ good)))))
    (should (> good (* 50 (nl-canvas-native-png-test--scale))))
    (should (> nl-canvas-native-png-calls calls))))

(ert-deftest nl-canvas-native-png-test-damaged ()
  (skip-unless (nl-canvas-native--png-available-p))
  (nl-canvas-native-png-test--compile)
  (setq nl-canvas-native-png-test--state 23)
  (let ((messages (make-hash-table :test 'equal)))
    (nl-canvas-native-png-test--with-all
     (dotimes (i (* 320 (nl-canvas-native-png-test--scale)))
       (let ((r (nl-canvas-native-png-test--same
                 (nl-canvas-native-png-test--damage
                  (nl-canvas-native-png-test--picture))
                 i)))
         (puthash (if (eq (car r) 'ok) 'ok (nth 2 r)) t messages))))
    ;; The damage reaches into the stream, not only its CRC.
    (should (> (hash-table-count messages) 10))))

(defun nl-canvas-native-png-test--far-code (symbol)
  "A dynamic block which copies with the distance code SYMBOL."
  (let ((out (nl-canvas--bits-make))
        (lit (make-vector 258 0))
        (dist (make-vector 31 0))
        (cl (make-vector 19 0)))
    (aset lit 97 1) (aset lit 256 2) (aset lit 257 2)
    (aset dist 0 1) (aset dist 30 1)
    (aset cl 0 1) (aset cl 1 2) (aset cl 2 2)
    (nl-canvas--bits-byte out #x78)
    (nl-canvas--bits-byte out #x01)
    (dolist (f (list '(1 . 1) '(2 . 2) '(1 . 5) '(30 . 5) '(15 . 4)))
      (nl-canvas--bits-put out (car f) (cdr f)))
    (cl-loop for s across nl-canvas--code-order
             do (nl-canvas--bits-put out (aref cl s) 3))
    (let ((codes (nl-canvas-native-png-test--codes cl)))
      (cl-loop for l across (vconcat lit dist)
               do (nl-canvas-native-png-test--put out codes l)))
    (let ((l (nl-canvas-native-png-test--codes lit)))
      (nl-canvas-native-png-test--put out l 97)
      (nl-canvas-native-png-test--put out l 257)
      (nl-canvas-native-png-test--put out (nl-canvas-native-png-test--codes dist)
                                      symbol))
    (concat (nl-canvas--bits-string out) (unibyte-string 0 0 0 0))))

(ert-deftest nl-canvas-native-png-test-rare-errors ()
  (skip-unless (nl-canvas-native--png-available-p))
  (let* ((head (cons "IHDR" (concat (nl-canvas--be32 3) (nl-canvas--be32 2)
                                    (unibyte-string 8 0 0 0 0))))
         (end '("IEND" . ""))
         (rows (lambda (filter)
                 (cons "IDAT" (nl-canvas-native-png-test--zlib
                               (vector 0 1 2 3 filter 4 5 6))))))
    (nl-canvas-native-png-test--with-all
     (cl-loop
      for (want . chunks)
      in (list (list "unknown filter 5" head (funcall rows 5) end)
               (list "unknown filter 255" head (funcall rows 255) end)
               (list "bad distance code" head
                     (cons "IDAT" (nl-canvas-native-png-test--far-code 30)) end)
               (list "unknown critical chunk ABCD" head '("ABCD" . "x") end)
               (list "missing IHDR or IDAT" head '("abCd" . "0123456789ab") end))
      do (should (equal (nl-canvas-native-png-test--same
                         (nl-canvas-native-png-test--file chunks) want)
                        (list 'nl-canvas-error 'png want)))))))

(defun nl-canvas-native-png-test--canvas (w h)
  "A random canvas with repeated colours, runs and rows."
  (let* ((c (nl-canvas-create w h))
         (p (nl-canvas--canvas-pixels c))
         (opaque (= 0 (nl-canvas-native-png-test--r 2)))
         (colors (vconcat
                  (cl-loop repeat (1+ (nl-canvas-native-png-test--r 12))
                           collect (logior (ash (nl-canvas-native-png-test--r 16777216) 8)
                                           (if (or opaque (= 0 (nl-canvas-native-png-test--r 2)))
                                               255
                                             (nl-canvas-native-png-test--r 256))))))
         (noise (nl-canvas-native-png-test--r 4)))
    (dotimes (y h)
      (if (and (> y 0) (= 0 (nl-canvas-native-png-test--r 3)))
          (dotimes (x w) (aset p (+ (* y w) x) (aref p (+ (* (1- y) w) x))))
        (let ((x 0))
          (while (< x w)
            (let ((color (if (= noise 0)
                             (logior (ash (nl-canvas-native-png-test--r 16777216) 8)
                                     (if opaque 255 (nl-canvas-native-png-test--r 256)))
                           (aref colors (nl-canvas-native-png-test--r (length colors)))))
                  (run (if (= 0 (nl-canvas-native-png-test--r 3))
                           (1+ (nl-canvas-native-png-test--r 120))
                         1)))
              (while (and (> run 0) (< x w))
                (aset p (+ (* y w) x) color)
                (setq x (1+ x) run (1- run))))))))
    c))

(defun nl-canvas-native-png-test--encode (canvas case)
  (let ((lisp (nl-canvas-native-png-test--lisp (nl-canvas--encode-png canvas)))
        (native (nl-canvas--encode-png canvas)))
    (unless (equal lisp native)
      (ert-fail (list 'case case 'size (nl-canvas--canvas-width canvas)
                      (nl-canvas--canvas-height canvas)
                      (length lisp) (length native))))
    native))

(ert-deftest nl-canvas-native-png-test-encode ()
  (skip-unless (nl-canvas-native--png-available-p))
  (nl-canvas-native-png-test--compile)
  (setq nl-canvas-native-png-test--state 37)
  (let ((calls nl-canvas-native-png-calls)
        (n (* 150 (nl-canvas-native-png-test--scale))))
    (dotimes (i n)
      (let* ((w (1+ (nl-canvas-native-png-test--r (if (= 0 (% i 9)) 300 40))))
             (h (1+ (nl-canvas-native-png-test--r 16))))
        (nl-canvas-native-png-test--encode (nl-canvas-native-png-test--canvas w h) i)))
    (should (= nl-canvas-native-png-calls (+ calls n)))))

(ert-deftest nl-canvas-native-png-test-encode-far ()
  ;; Colour pairs which come back beyond the deflate window, and rows too
  ;; long to be copied.
  (skip-unless (nl-canvas-native--png-available-p))
  (nl-canvas-native-png-test--compile)
  (setq nl-canvas-native-png-test--state 41)
  (nl-canvas-native-png-test--encode (nl-canvas-native-png-test--canvas 190 130) 'window)
  (nl-canvas-native-png-test--encode (nl-canvas-native-png-test--canvas 10923 2) 'wide)
  (let* ((c (nl-canvas-create 100 240))
         (p (nl-canvas--canvas-pixels c)))
    ;; The same noise again after more than the window.
    (dotimes (i 12000)
      (aset p i (logior (ash (nl-canvas-native-png-test--r 16777216) 8) 255)))
    (dotimes (i 12000)
      (aset p (+ i 12000) (aref p (if (< i 6000) i (- i 5000)))))
    (nl-canvas-native-png-test--encode c 'noise)))

(ert-deftest nl-canvas-native-png-test-encode-bytes ()
  ;; A picture held as bytes, and one drawn by machine code.
  (skip-unless (nl-canvas-native--png-available-p))
  (nl-canvas-native-png-test--compile)
  (setq nl-canvas-native-png-test--state 43)
  (dotimes (_ 12)
    (let* ((w (+ 3 (nl-canvas-native-png-test--r 30)))
           (h (+ 3 (nl-canvas-native-png-test--r 30)))
           (framed (nl-canvas-create w h))
           (bytes (nl-canvas-native-png-test--string
                   (nl-canvas-native-png-test--bytes (* 4 w h) 256)))
           (drawn (nl-canvas-native-create w h "#123456"))
           file)
      (nl-canvas--set-frame framed bytes nil nil)
      (setq file (nl-canvas--encode-png framed))
      ;; The frame is still there, and Lisp writes the same from it.
      (should (nl-canvas--canvas-frame framed))
      (should (equal file (nl-canvas-native-png-test--lisp
                           (nl-canvas--encode-png framed))))
      (nl-canvas-fill-rect drawn 1 1 (1- w) 2)
      (should (equal (nl-canvas--encode-png drawn)
                     (nl-canvas-native-png-test--lisp
                      (nl-canvas--encode-png drawn)))))))

(ert-deftest nl-canvas-native-png-test-broken-constant ()
  ;; The comparison notices a wrong table entry.
  (skip-unless (nl-canvas-native--png-available-p))
  (nl-canvas-native-png-test--compile)
  (let* ((c (nl-canvas-create 20 6 "#336699"))
         (good (nl-canvas-native-png-test--lisp (nl-canvas--encode-png c))))
    (should (equal (nl-canvas--encode-png c) good))
    (unwind-protect
        (progn
          ;; The literal 0 starts every row.
          (ptr-write-u64 (nl-canvas-native--png-work)
                         nl-canvas-native--png-literals
                         (nl-canvas-native--png-code 1))
          (should-not (equal (nl-canvas--encode-png c) good)))
      (ptr-write-u64 (nl-canvas-native--png-work)
                     nl-canvas-native--png-literals
                     (nl-canvas-native--png-code 0)))
    (should (equal (nl-canvas--encode-png c) good))))

(provide 'nl-canvas-native-png-test)
;;; nl-canvas-native-png-test.el ends here
