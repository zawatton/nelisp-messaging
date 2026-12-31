;;; nl-image-test.el --- Tests for nl-image  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Expected pixels are in nl-image-data.el, written by make-data.py from
;; independent encoders and decoders.

;;; Code:

(require 'ert)
(require 'nl-image)
(defconst nl-image-test--dir
  (file-name-directory (or load-file-name buffer-file-name default-directory)))
(load (expand-file-name "nl-image-data.el" nl-image-test--dir) nil t)
(load (expand-file-name "nl-image-fuzz.el" nl-image-test--dir) nil t)

(defun nl-image-test--bytes (name)
  "Return the bytes of the test picture NAME."
  (base64-decode-string (nth 3 (assq name nl-image-data-cases))))

(defun nl-image-test--hash (picture)
  "Return the SHA-256 of the pixels of PICTURE, transparent ones as zeros."
  (let* ((data (nl-image-picture-data picture))
         (n (length data))
         (s (make-string n 0))
         (i 0))
    (while (< i n)
      (unless (= (aref data (+ i 3)) 0)
        (dotimes (k 4) (aset s (+ i k) (aref data (+ i k)))))
      (setq i (+ i 4)))
    (secure-hash 'sha256 (string-to-unibyte s))))

(defun nl-image-test--check (name)
  "Decode the test picture NAME and compare size, delays and pixels."
  (let* ((case (assq name nl-image-data-cases))
         (bytes (nl-image-test--bytes name))
         (frames (nl-image-frames bytes)))
    (should (equal (nl-image-size bytes) (cons (nth 1 case) (nth 2 case))))
    (should (= (length frames) (length (nthcdr 4 case))))
    (cl-mapc (lambda (frame expected)
               (let ((p (nl-image-frame-picture frame)))
                 (should (= (nl-image-picture-width p) (nth 1 case)))
                 (should (= (nl-image-picture-height p) (nth 2 case)))
                 (should (= (nl-image-frame-delay frame) (car expected)))
                 (should (equal (nl-image-test--hash p) (cdr expected)))))
             frames (nthcdr 4 case))))

(defun nl-image-test--code (&rest args)
  "Return the code of the `nl-image-error' of decoding with ARGS, or nil."
  (condition-case err
      (progn (apply #'nl-image-decode args) nil)
    (nl-image-error (nth 1 err))))

(ert-deftest nl-image-jpeg-pixels ()
  (dolist (name '(jpeg-420 jpeg-444 jpeg-grey jpeg-progressive jpeg-cmyk jpeg-restart jpeg-rgb))
    (nl-image-test--check name)))

(ert-deftest nl-image-gif-pixels ()
  (dolist (name '(gif-interlaced gif-keep gif-background gif-previous))
    (nl-image-test--check name)))

(ert-deftest nl-image-gif-loops-and-limits ()
  (let ((bytes (nl-image-test--bytes 'gif-keep)))
    ;; The NETSCAPE block says 2 repetitions: 3 plays.
    (should (= (nl-image-loop-count bytes) 3))
    (should (eq (car (condition-case err (nl-image-frames bytes :max-frames 2)
                       (nl-image-error (cdr err))))
                'limit))
    (should (eq (nl-image-test--code bytes :max-pixels 10) 'limit))))

(ert-deftest nl-image-webp-pixels ()
  (dolist (name '(webp-lossless webp-indexed webp-lossy webp-lossy-alpha webp-animation))
    (nl-image-test--check name))
  (should (= (nl-image-loop-count (nl-image-test--bytes 'webp-animation)) 4))
  (should (eq (nl-image-test--code (nl-image-test--bytes 'webp-lossy) :max-pixels 100) 'limit)))

(ert-deftest nl-image-svg-pixels ()
  (pcase-let ((`(,width ,height ,text . ,samples) nl-image-data-svg))
    (let* ((bytes (encode-coding-string text 'utf-8))
           (p (nl-image-decode bytes))
           (data (nl-image-picture-data p))
           (wrong 0))
      (should (equal (nl-image-size bytes) (cons width height)))
      (should (= (nl-image-picture-width p) width))
      (should (> (length samples) 100))
      (dolist (s samples)
        (let ((at (* 4 (+ (* (nth 1 s) width) (nth 0 s)))))
          ;; A transparent pixel has no colour.
          (dotimes (k 4)
            (when (and (> (abs (- (aref data (+ at k)) (nth (+ 2 k) s))) 6)
                       (or (= k 3) (> (nth 5 s) 0)))
              (setq wrong (1+ wrong))))))
      (should (= wrong 0)))))

(defun nl-image-test--svg (body &rest limits)
  "Return the error code of an SVG of BODY, or nil when it is drawn."
  (apply #'nl-image-test--code
         (encode-coding-string
          (concat "<svg xmlns='http://www.w3.org/2000/svg' width='8' height='8'>" body "</svg>")
          'utf-8)
         limits))

(ert-deftest nl-image-svg-refusals ()
  (should-not (nl-image-test--svg "<rect width='4' height='4'/>"))
  (should-not (nl-image-test--svg "<a href='https://example.org/'><rect width='4' height='4'/></a>"))
  (dolist (body '("<script>x()</script>"
                  "<rect onload='x()' width='4' height='4'/>"
                  "<use href='other.svg#a'/>"
                  "<image href='https://example.org/a.png'/>"
                  "<rect fill='url(https://example.org/g)' width='4' height='4'/>"
                  "<style>@import url(x.css);</style>"
                  "<text>&nbsp;</text>"))
    (should (eq (nl-image-test--svg body) 'unsupported)))
  (should (eq (nl-image-test--code "<!DOCTYPE svg [<!ENTITY a 'b'>]><svg/>") 'unsupported))
  (should (eq (nl-image-test--code "<svg width='100000' height='100000'/>") 'limit)))

(ert-deftest nl-image-svg-bombs ()
  ;; Ten uses of ten uses of ... must hit a limit, not run for ever.
  (let ((body "<defs><g id='a0'><rect width='1' height='1'/></g>"))
    (dotimes (i 8)
      (setq body (concat body (format "<g id='a%d'>" (1+ i))
                         (mapconcat #'identity (make-list 10 (format "<use href='#a%d'/>" i)) "")
                         "</g>")))
    (should (eq (nl-image-test--svg (concat body "</defs><use href='#a8'/>")) 'limit)))
  (should (eq (nl-image-test--svg "<g id='s'><use href='#s'/></g>") 'limit))
  (should (eq (nl-image-test--svg (apply #'concat (make-list 200 "<g>"))) 'limit)))

(ert-deftest nl-image-canvas-holds-the-picture ()
  (require 'nl-image-canvas)
  (let* ((p (nl-image-decode (nl-image-test--bytes 'gif-interlaced)))
         (canvas (nl-image-canvas p))
         (data (nl-canvas-image-data-data
                (nl-canvas-get-image-data canvas 0 0 (nl-canvas-width canvas)
                                          (nl-canvas-height canvas)))))
    (should (equal data (nl-image-picture-data p)))))

(ert-deftest nl-image-type-of-bytes ()
  (should (eq (nl-image-type (nl-image-test--bytes 'jpeg-420)) 'jpeg))
  (should (eq (nl-image-type "GIF89a......") 'gif))
  (should (eq (nl-image-type "RIFF\4\0\0\0WEBPVP8 ") 'webp))
  (should (eq (nl-image-type "<?xml version=\"1.0\"?>\n<!-- a --><svg/>") 'svg))
  (should (eq (nl-image-type "\211PNG\r\n\032\n") 'png))
  (should-not (nl-image-type "plain text"))
  (should-not (nl-image-type ""))
  (should (eq (nl-image-test--code "plain text") 'unsupported))
  (should-error (nl-image-type "é") :type 'nl-image-error))

(ert-deftest nl-image-jpeg-exif-orientation ()
  ;; A TIFF block of one entry, tag 0x0112, type SHORT (TIFF 6.0, Exif 2.3).
  (let* ((bytes (nl-image-test--bytes 'jpeg-420))
         (tiff (unibyte-string ?M ?M 0 42 0 0 0 8 0 1 1 18 0 3 0 0 0 1 0 6 0 0 0 0 0 0))
         (app1 (concat (unibyte-string 255 225 0 (+ 2 6 (length tiff))) "Exif\0\0" tiff))
         (with (concat (substring bytes 0 2) app1 (substring bytes 2))))
    (should (= (nl-image-orientation with) 6))
    (should (= (nl-image-orientation bytes) 1))
    (should (equal (nl-image-size with) (nl-image-size bytes)))))

(ert-deftest nl-image-limits ()
  (let ((bytes (nl-image-test--bytes 'jpeg-420)))
    (should (eq (nl-image-test--code bytes :max-pixels 100) 'limit))
    (should (eq (nl-image-test--code bytes :max-work 100) 'limit))
    (should (eq (nl-image-test--code bytes :bad 1) 'bad-data))
    (should-not (nl-image-test--code bytes :max-pixels 209)))
  ;; A header declaring 65535 by 65535 is refused before any allocation.
  (should (eq (nl-image-test--code
               (unibyte-string 255 216 255 192 0 11 8 255 255 255 255 1 1 17 0))
              'limit)))

(ert-deftest nl-image-damaged-input ()
  (let ((result (nl-image-fuzz-run
                 (mapcar (lambda (c) (nl-image-test--bytes (car c))) nl-image-data-cases)
                 0 200)))
    (should-not (nth 3 result))
    (should-not (nth 2 result))
    (should (= (+ (nth 0 result) (nth 1 result)) 200))))

(provide 'nl-image-test)
;;; nl-image-test.el ends here
