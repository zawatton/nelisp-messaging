;;; nl-image-jpeg-native-test.el --- Machine code against Lisp, JPEG and GIF -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Every case is decoded by the machine code and by the Lisp code; the
;; pictures, delays or errors must be equal.  The files are made here from a
;; seed: JPEG files of random sampling, tables, scans and entropy data, GIF
;; files of random frames and codes, and damaged copies of real pictures.
;; NL_IMAGE_NATIVE_CASES sets the number of cases of each kind.

;;; Code:

(require 'ert)
(require 'nl-image)
(require 'nl-image-jpeg)
(require 'nl-image-gif)

(defconst nl-image-jpeg-native-test--dir
  (file-name-directory (or load-file-name buffer-file-name default-directory)))
(load (expand-file-name "nl-image-data.el" nl-image-jpeg-native-test--dir) nil t)

(defvar nl-image-jpeg-native-test--seed 1)

(defun nl-image-jpeg-native-test--random (n)
  "A number from 0 to N-1."
  (setq nl-image-jpeg-native-test--seed
        (logand (+ (* nl-image-jpeg-native-test--seed 1103515245) 12345) #x7fffffff))
  (% (ash nl-image-jpeg-native-test--seed -8) n))

(defalias 'nl-image-jpeg-native-test--r #'nl-image-jpeg-native-test--random)

(defun nl-image-jpeg-native-test--chance (n)
  (= (nl-image-jpeg-native-test--r n) 0))

(defun nl-image-jpeg-native-test--pick (&rest values)
  (nth (nl-image-jpeg-native-test--r (length values)) values))

(defun nl-image-jpeg-native-test--count (default)
  (let ((s (getenv "NL_IMAGE_NATIVE_CASES")))
    (if s (string-to-number s) default)))

(defun nl-image-jpeg-native-test--skip ()
  "Nil when the machine code can't run here."
  (and (nl-image-jpeg-native--ready-p) (nl-image-gif-native--ready-p)))

(defun nl-image-jpeg-native-test--decode (bytes limits)
  "Return the frames of BYTES within LIMITS as lists, or the error."
  (condition-case err
      (mapcar (lambda (f)
                (let ((p (nl-image-frame-picture f)))
                  (list (nl-image-picture-width p) (nl-image-picture-height p)
                        (nl-image-frame-delay f) (nl-image-picture-data p))))
              (apply #'nl-image-frames bytes limits))
    (nl-image-error (cons 'failed (cdr err)))))

(defun nl-image-jpeg-native-test--same (bytes &optional limits)
  "Non-nil when both ways give the same for BYTES within LIMITS.
Return `ok' or `error' according to what they give, nil when they differ."
  (let ((native (nl-image-jpeg-native-test--decode bytes limits))
        (lisp (let ((nl-image-native nil))
                (nl-image-jpeg-native-test--decode bytes limits))))
    (cond ((not (equal native lisp)) nil)
          ((eq (car native) 'failed) 'error)
          (t 'ok))))

(defun nl-image-jpeg-native-test--run (seed count make)
  "Compare COUNT files of MAKE from SEED; return (DECODED . REFUSED)."
  (let ((ok 0) (bad 0))
    (dotimes (i count)
      (setq nl-image-jpeg-native-test--seed (+ seed (* i 7919)))
      (let* ((bytes (funcall make i))
             (limits (append (list :max-pixels 200000 :max-total-pixels 400000)
                             (and (nl-image-jpeg-native-test--chance 8)
                                  (list :max-work (nl-image-jpeg-native-test--r 60000)))
                             (and (nl-image-jpeg-native-test--chance 12)
                                  (list :max-frames (nl-image-jpeg-native-test--r 4)))))
             (result (nl-image-jpeg-native-test--same bytes limits)))
        (unless result
          (ert-fail (list 'differs :seed seed :case i :limits limits
                          :bytes (base64-encode-string bytes t))))
        (if (eq result 'ok) (setq ok (1+ ok)) (setq bad (1+ bad)))))
    (cons ok bad)))

;;;; Random JPEG files

(defun nl-image-jpeg-native-test--segment (marker body)
  (let ((n (+ (length body) 2)))
    (concat (unibyte-string 255 marker (ash n -8) (logand n 255)) body)))

(defun nl-image-jpeg-native-test--bytes (list)
  (apply #'unibyte-string list))

(defun nl-image-jpeg-native-test--huffman (class id)
  "A DHT body with a random table; CLASS 0 is DC."
  (let ((code 0) (counts nil) (total 0) (symbols nil)
        (full (nl-image-jpeg-native-test--r 4)))
    (dotimes (i 16)
      (let* ((l (1+ i))
             (free (- (ash 1 l) code))
             (n (nl-image-jpeg-native-test--r (1+ (min free (if (< l 4) 2 6))))))
        ;; Most tables fill the code space, as random bits then always decode.
        (when (and (> full 0) (= l (+ 7 full)) (<= free (- 256 total)))
          (setq n free))
        (setq n (min n 255 (- 256 total)))
        (push n counts)
        (setq total (+ total n) code (* 2 (+ code n)))))
    (dotimes (_ total)
      (push (if (= class 0)
                (if (nl-image-jpeg-native-test--chance 200)
                    (+ 17 (nl-image-jpeg-native-test--r 200))
                  (nl-image-jpeg-native-test--r
                   (nl-image-jpeg-native-test--pick 9 12 12 17)))
              (+ (* 16 (if (nl-image-jpeg-native-test--chance 3)
                           (nl-image-jpeg-native-test--r 16)
                         (nl-image-jpeg-native-test--r 3)))
                 (if (nl-image-jpeg-native-test--chance 4)
                     0
                   (nl-image-jpeg-native-test--r
                    (nl-image-jpeg-native-test--pick 2 7 11 16)))))
            symbols))
    (nl-image-jpeg-native-test--bytes
     (append (list (+ (* class 16) id)) (nreverse counts) symbols))))

(defun nl-image-jpeg-native-test--entropy (bytes restart)
  "About BYTES random bytes of scan data, with restart markers when RESTART."
  (let ((out nil) (marker 0))
    (dotimes (_ bytes)
      (let ((c (if (nl-image-jpeg-native-test--chance 6)
                   (nl-image-jpeg-native-test--pick 0 255)
                 (nl-image-jpeg-native-test--r 256))))
        (push c out)
        (when (= c 255)
          (push (if (nl-image-jpeg-native-test--chance 400)
                    (nl-image-jpeg-native-test--r 256)
                  0)
                out)))
      (when (and restart (nl-image-jpeg-native-test--chance 12))
        (push 255 out)
        (push (+ #xd0 (% marker 8)) out)
        (setq marker (1+ marker))))
    (nl-image-jpeg-native-test--bytes (nreverse out))))

(defun nl-image-jpeg-native-test--scan (ids ss se ah al bytes restart)
  (concat (nl-image-jpeg-native-test--segment
           #xda (nl-image-jpeg-native-test--bytes
                 (append (list (length ids))
                         (apply #'append
                                (mapcar (lambda (id)
                                          (list id (+ (* 16 (nl-image-jpeg-native-test--r 2))
                                                      (nl-image-jpeg-native-test--r 2))))
                                        ids))
                         (list ss se (+ (* 16 ah) al)))))
          (nl-image-jpeg-native-test--entropy bytes restart)))

(defun nl-image-jpeg-native-test--jpeg (_)
  (let* ((r #'nl-image-jpeg-native-test--r)
         (ncomp (nl-image-jpeg-native-test--pick 1 1 3 3 3 3 4 4))
         (width (1+ (funcall r (nl-image-jpeg-native-test--pick 8 40 40))))
         (height (1+ (funcall r (nl-image-jpeg-native-test--pick 8 32 32))))
         (progressive (nl-image-jpeg-native-test--chance 2))
         (restart (and (nl-image-jpeg-native-test--chance 3) (1+ (funcall r 6))))
         (hmax (nl-image-jpeg-native-test--pick 1 2 2 2 4))
         (vmax (nl-image-jpeg-native-test--pick 1 2 2 2 4))
         (ids (if (and (= ncomp 3) (nl-image-jpeg-native-test--chance 6))
                  '(82 71 66)
                (cl-subseq '(1 2 3 4) 0 ncomp)))
         (bytes (* 2 width height))
         (parts (list (unibyte-string 255 216))))
    (when (nl-image-jpeg-native-test--chance 3)
      (push (nl-image-jpeg-native-test--segment #xe0 (concat "JFIF\0" (unibyte-string 1 1 0))) parts))
    (when (nl-image-jpeg-native-test--chance 3)
      (push (nl-image-jpeg-native-test--segment
             #xee (concat "Adobe" (unibyte-string 0 100 0 0 0 0 (funcall r 3))))
            parts))
    (dotimes (tq 2)
      (let ((wide (nl-image-jpeg-native-test--chance 5))
            (body nil))
        (dotimes (_ 64)
          (if wide
              (progn (push (funcall r 256) body) (push (funcall r 256) body))
            (push (1+ (funcall r 40)) body)))
        (push (nl-image-jpeg-native-test--segment
               #xdb (nl-image-jpeg-native-test--bytes
                     (cons (+ (if wide 16 0) tq) (nreverse body))))
              parts)))
    (push (nl-image-jpeg-native-test--segment
           (if progressive #xc2 (nl-image-jpeg-native-test--pick #xc0 #xc1))
           (nl-image-jpeg-native-test--bytes
            (append (list 8 0 height 0 width ncomp)
                    (let ((i 0))
                      (mapcan (lambda (id)
                                (prog1 (list id
                                             (if (= i 0)
                                                 (+ (* 16 hmax) vmax)
                                               (+ (* 16 (nl-image-jpeg-native-test--pick 1 1 hmax))
                                                  (nl-image-jpeg-native-test--pick 1 1 vmax)))
                                             (funcall r 2))
                                  (setq i (1+ i))))
                              ids)))))
          parts)
    (dotimes (class 2)
      (dotimes (id 2)
        (push (nl-image-jpeg-native-test--segment
               #xc4 (nl-image-jpeg-native-test--huffman class id))
              parts)))
    (when restart
      (push (nl-image-jpeg-native-test--segment #xdd (unibyte-string 0 restart)) parts))
    (if progressive
        (progn
          (push (nl-image-jpeg-native-test--scan
                 ids 0 0 0 (funcall r 4) (funcall r bytes) restart)
                parts)
          (dotimes (_ (funcall r 10))
            (let ((ah (if (nl-image-jpeg-native-test--chance 2) 0 (1+ (funcall r 3))))
                  (al (if (nl-image-jpeg-native-test--chance 12) (funcall r 14) (funcall r 3))))
              (when (nl-image-jpeg-native-test--chance 5)
                (push (nl-image-jpeg-native-test--segment
                       #xc4 (nl-image-jpeg-native-test--huffman (funcall r 2) (funcall r 2)))
                      parts))
              (push (if (nl-image-jpeg-native-test--chance 5)
                        (nl-image-jpeg-native-test--scan
                         ids 0 0 ah al (funcall r bytes) restart)
                      (let* ((ss (1+ (funcall r (nl-image-jpeg-native-test--pick 1 63))))
                             (se (if (nl-image-jpeg-native-test--chance 2)
                                     63
                                   (+ ss (funcall r (- 64 ss))))))
                        (nl-image-jpeg-native-test--scan
                         (list (nth (funcall r ncomp) ids)) ss se ah al
                         (funcall r bytes) restart)))
                    parts))))
      (if (nl-image-jpeg-native-test--chance 4)
          (dotimes (_ (1+ (funcall r (1+ ncomp))))
            (push (nl-image-jpeg-native-test--scan
                   (list (nth (funcall r ncomp) ids)) 0 63 0 0 (funcall r bytes) restart)
                  parts))
        (push (nl-image-jpeg-native-test--scan
               ids 0 63 0 0 (+ 4 (funcall r (* 2 bytes))) restart)
              parts)))
    (push (unibyte-string 255 217) parts)
    (apply #'concat (nreverse parts))))

;;;; Random GIF files

(defun nl-image-jpeg-native-test--le16 (n)
  (list (logand n 255) (logand (ash n -8) 255)))

(defvar nl-image-jpeg-native-test--long nil
  "Non-nil for long streams, which fill the code table.")

(defun nl-image-jpeg-native-test--lzw (mcs pixels)
  "Sub-blocks of random codes of minimum size MCS for about PIXELS pixels."
  (let* ((clear (ash 1 mcs))
         (size (1+ mcs))
         (next (+ clear 2))
         (prev nil)
         (buf 0) (cnt 0) (out nil)
         (codes (if nl-image-jpeg-native-test--long
                    (+ 4500 (nl-image-jpeg-native-test--r 1500))
                  (+ 2 (nl-image-jpeg-native-test--r (+ 2 pixels)))))
         (rare (if nl-image-jpeg-native-test--long 20000 1))
         (deep (nl-image-jpeg-native-test--chance 3)))
    (dotimes (_ codes)
      (let ((code (cond
                   ((nl-image-jpeg-native-test--chance (* 40 rare)) clear)
                   ((nl-image-jpeg-native-test--chance (* 300 rare)) (1+ clear))
                   ((nl-image-jpeg-native-test--chance (* 500 rare))
                    (nl-image-jpeg-native-test--r (ash 1 size)))
                   ((not prev) (nl-image-jpeg-native-test--r (min clear 4096)))
                   ((and (or deep nl-image-jpeg-native-test--long) (< next 4096)
                         (nl-image-jpeg-native-test--chance (if nl-image-jpeg-native-test--long 8 2)))
                    next)
                   ((nl-image-jpeg-native-test--chance 2)
                    (nl-image-jpeg-native-test--r (min next 4096)))
                   (t (nl-image-jpeg-native-test--r (min clear 4096))))))
        (setq buf (logior buf (ash code cnt)) cnt (+ cnt size))
        (while (>= cnt 8)
          (push (logand buf 255) out)
          (setq buf (ash buf -8) cnt (- cnt 8)))
        (cond ((= code clear) (setq size (1+ mcs) next (+ clear 2) prev nil))
              ((/= code (1+ clear))
               (when (and prev (< next 4096))
                 (setq next (1+ next))
                 (when (and (= next (ash 1 size)) (< size 12))
                   (setq size (1+ size))))
               (setq prev t)))))
    (when (> cnt 0) (push (logand buf 255) out))
    (setq out (nreverse out))
    (let ((blocks nil))
      (while out
        (let* ((n (min (length out) (1+ (nl-image-jpeg-native-test--r 255))))
               (block (cl-subseq out 0 n)))
          (push (cons n block) blocks)
          (setq out (nthcdr n out))))
      (append (apply #'append (nreverse blocks)) (list 0)))))

(defun nl-image-jpeg-native-test--palette (n)
  (let (out)
    (dotimes (_ (* 3 n))
      (push (nl-image-jpeg-native-test--r 256) out))
    out))

(defun nl-image-jpeg-native-test--gif (_)
  (let* ((r #'nl-image-jpeg-native-test--r)
         (width (1+ (funcall r 40)))
         (height (1+ (funcall r 32)))
         (bits (funcall r 8))
         (global (not (nl-image-jpeg-native-test--chance 8)))
         (out (append (string-to-list "GIF89a")
                      (nl-image-jpeg-native-test--le16 width)
                      (nl-image-jpeg-native-test--le16 height)
                      (list (if global (+ 128 bits) 0) 0 0)
                      (and global (nl-image-jpeg-native-test--palette (ash 2 bits))))))
    (dotimes (_ (1+ (funcall r (nl-image-jpeg-native-test--pick 1 4 8))))
      (unless (nl-image-jpeg-native-test--chance 4)
        (setq out (append out (list #x21 #xf9 4
                                    (+ (* 4 (funcall r (if (nl-image-jpeg-native-test--chance 8) 8 4)))
                                       (funcall r 2)))
                          (nl-image-jpeg-native-test--le16 (funcall r 100))
                          (list (funcall r (ash 2 bits)) 0))))
      (let* ((small (nl-image-jpeg-native-test--chance 2))
             (fw (funcall r (1+ (if small 6 (+ width 4)))))
             (fh (funcall r (1+ (if small 6 (+ height 4)))))
             (local (or (not global) (nl-image-jpeg-native-test--chance 4)))
             (lbits (funcall r 8))
             (mcs (cond ((nl-image-jpeg-native-test--chance 20) (funcall r 13))
                        ((nl-image-jpeg-native-test--chance 4) (+ 1 (funcall r 11)))
                        (t (max 2 (1+ lbits))))))
        (setq out (append out (list #x2c)
                          (nl-image-jpeg-native-test--le16 (funcall r width))
                          (nl-image-jpeg-native-test--le16 (funcall r height))
                          (nl-image-jpeg-native-test--le16 fw)
                          (nl-image-jpeg-native-test--le16 fh)
                          (list (+ (if local (+ 128 lbits) 0)
                                   (if (nl-image-jpeg-native-test--chance 2) 64 0)))
                          (and local (nl-image-jpeg-native-test--palette (ash 2 lbits)))
                          (list mcs)
                          (nl-image-jpeg-native-test--lzw (max 1 (min 11 mcs)) (* fw fh))))))
    (nl-image-jpeg-native-test--bytes (append out (list #x3b)))))

(defun nl-image-jpeg-native-test--long-gif (_)
  "A GIF of one frame whose codes fill the table to 12 bits."
  (let ((mcs (nl-image-jpeg-native-test--pick 2 8 8 11))
        (w 90) (h 80))
    (nl-image-jpeg-native-test--bytes
     (append (string-to-list "GIF89a")
             (nl-image-jpeg-native-test--le16 w) (nl-image-jpeg-native-test--le16 h)
             (list 135 0 0) (nl-image-jpeg-native-test--palette 256)
             (list #x2c 0 0 0 0) (nl-image-jpeg-native-test--le16 w)
             (nl-image-jpeg-native-test--le16 h)
             (list (if (nl-image-jpeg-native-test--chance 2) 64 0) mcs)
             (let ((nl-image-jpeg-native-test--long t))
               (nl-image-jpeg-native-test--lzw mcs (* w h)))
             (list #x3b)))))

;;;; Damaged files

(defun nl-image-jpeg-native-test--damage (bytes)
  "Return a damaged copy of BYTES."
  (let ((s (copy-sequence bytes))
        (r #'nl-image-jpeg-native-test--r))
    (dotimes (_ (1+ (funcall r 4)))
      (let ((n (length s)))
        (when (> n 8)
          (let ((at (if (nl-image-jpeg-native-test--chance 3)
                        (funcall r (min n 200))
                      (funcall r n))))
            (pcase (funcall r 5)
              (0 (aset s at (funcall r 256)))
              (1 (aset s at (logxor (aref s at) (ash 1 (funcall r 8)))))
              (2 (setq s (substring s 0 (max 8 at))))
              (3 (setq s (concat (substring s 0 at) (unibyte-string (funcall r 256))
                                 (substring s at))))
              (_ (setq s (concat (substring s 0 at)
                                 (substring s (min n (+ at 1 (funcall r 16))))))))))))
    s))

(defun nl-image-jpeg-native-test--seeds (prefix)
  "The test pictures of the data file whose names begin with PREFIX."
  (delq nil (mapcar (lambda (c)
                      (and (string-prefix-p prefix (symbol-name (car c)))
                           (base64-decode-string (nth 3 c))))
                    nl-image-data-cases)))

;;;; Tests

(ert-deftest nl-image-jpeg-native-pictures ()
  (skip-unless (nl-image-jpeg-native-test--skip))
  (dolist (bytes (append (nl-image-jpeg-native-test--seeds "jpeg-")
                         (nl-image-jpeg-native-test--seeds "gif-")))
    (should (eq (nl-image-jpeg-native-test--same bytes) 'ok))))

(ert-deftest nl-image-jpeg-native-random ()
  (skip-unless (nl-image-jpeg-native-test--skip))
  (let* ((n (nl-image-jpeg-native-test--count 150))
         (result (nl-image-jpeg-native-test--run 11 n #'nl-image-jpeg-native-test--jpeg)))
    (message "random JPEG: %d decoded, %d refused" (car result) (cdr result))
    (should (> (car result) (/ n 4)))))

(ert-deftest nl-image-gif-native-random ()
  (skip-unless (nl-image-jpeg-native-test--skip))
  (let* ((n (nl-image-jpeg-native-test--count 250))
         (result (nl-image-jpeg-native-test--run 23 n #'nl-image-jpeg-native-test--gif)))
    (message "random GIF: %d decoded, %d refused" (car result) (cdr result))
    (should (> (car result) (/ n 4)))))

(ert-deftest nl-image-gif-native-long ()
  (skip-unless (nl-image-jpeg-native-test--skip))
  (let* ((n (nl-image-jpeg-native-test--count 16))
         (result (nl-image-jpeg-native-test--run 61 n #'nl-image-jpeg-native-test--long-gif)))
    (message "long GIF: %d decoded, %d refused" (car result) (cdr result))
    (should (= (+ (car result) (cdr result)) n))))

(ert-deftest nl-image-jpeg-native-damaged ()
  (skip-unless (nl-image-jpeg-native-test--skip))
  (let* ((seeds (vconcat (nl-image-jpeg-native-test--seeds "jpeg-")))
         (n (nl-image-jpeg-native-test--count 200))
         (result (nl-image-jpeg-native-test--run
                  37 n (lambda (i)
                         (nl-image-jpeg-native-test--damage
                          (aref seeds (% i (length seeds))))))))
    (message "damaged JPEG: %d decoded, %d refused" (car result) (cdr result))
    (should (= (+ (car result) (cdr result)) n))))

(ert-deftest nl-image-gif-native-damaged ()
  (skip-unless (nl-image-jpeg-native-test--skip))
  (let* ((seeds (vconcat (nl-image-jpeg-native-test--seeds "gif-")))
         (n (nl-image-jpeg-native-test--count 200))
         (result (nl-image-jpeg-native-test--run
                  41 n (lambda (i)
                         (nl-image-jpeg-native-test--damage
                          (aref seeds (% i (length seeds))))))))
    (message "damaged GIF: %d decoded, %d refused" (car result) (cdr result))
    (should (= (+ (car result) (cdr result)) n))))
(ert-deftest nl-image-jpeg-native-idct ()
  ;; The IDCT alone, also with coefficients too large for its kernel, which
  ;; Lisp then transforms.  Only damaged files can reach such values.
  (skip-unless (nl-image-jpeg-native-test--skip))
  (setq nl-image-jpeg-native-test--seed 53)
  (dotimes (round (nl-image-jpeg-native-test--count 40))
    (let* ((bw (1+ (nl-image-jpeg-native-test--r 3)))
           (bh (1+ (nl-image-jpeg-native-test--r 3)))
           (blocks (* bw bh))
           (coefs (make-vector (* 64 blocks) 0))
           (quant (make-vector 64 0))
           (address (nl-image-native--buffer 'jpeg-coefs-0 (* 256 blocks)))
           (expected (make-vector (* 64 blocks) 0))
           (wide (nl-image-jpeg-native-test--chance 2))
           (ws (make-vector 64 0)))
      (dotimes (i 64)
        (aset quant i (if wide
                          (nl-image-jpeg-native-test--r 65536)
                        (1+ (nl-image-jpeg-native-test--r 40)))))
      (dotimes (i (* 64 blocks))
        (let ((v (cond ((nl-image-jpeg-native-test--chance 2) 0)
                       ((and (= (% round 2) 1) (nl-image-jpeg-native-test--chance 60))
                        (- (nl-image-jpeg-native-test--r (ash 1 23)) (ash 1 22)))
                       (t (- (nl-image-jpeg-native-test--r 2048) 1024)))))
          (aset coefs i v)
          (ptr-write-u32 address (* 4 i) (logand v #xffffffff))))
      (dotimes (b blocks)
        (nl-image-jpeg--idct coefs (* 64 b) quant ws expected
                             (+ (* (/ b bw) bw 64) (* (% b bw) 8)) (* bw 8)))
      (let* ((comp (nl-image-jpeg--make-comp :bw bw :bh bh :quant quant))
             (nl-image-jpeg-native--state
              (cons nil (vector (list (cons 'address address)))))
             (plane (nl-image-jpeg-native--transform comp 0)))
        (should (equal (vconcat (ptr-read-bytes plane (* 64 blocks))) expected))))))

(provide 'nl-image-jpeg-native-test)
;;; nl-image-jpeg-native-test.el ends here
