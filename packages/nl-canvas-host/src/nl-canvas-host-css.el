;;; nl-canvas-host-css.el --- CSS colours and the font shorthand  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `fillStyle', `strokeStyle', `shadowColor' and colour stops take any CSS
;; colour of the common forms; `font' takes the CSS shorthand.  A value that
;; does not parse gives nil, which the caller ignores.

;;; Code:

(require 'cl-lib)
(require 'nl-canvas)
(require 'nl-image-svg-colors)

(defconst nl-canvas-host-css--number
  "[-+]?\\(?:[0-9]+\\(?:\\.[0-9]*\\)?\\|\\.[0-9]+\\)\\(?:[eE][-+]?[0-9]+\\)?"
  "A CSS number.")

(defvar nl-canvas-host-css--cache (make-hash-table :test 'equal :size 64)
  "Colour strings parsed before, emptied when it grows large.")

(defun nl-canvas-host-css--clamp (v)
  "Round V to an integer from 0 to 255."
  (cond ((<= v 0) 0) ((>= v 255) 255) (t (floor (+ v 0.5)))))

(defun nl-canvas-host-css--args (text)
  "Split the arguments TEXT of a colour function.
Return a list of (NUMBER . PERCENT-P), or nil when TEXT is not one."
  (let ((parts (split-string text "[ \t\n\r,/]+" t))
        (ok t) out)
    (dolist (p parts)
      (if (string-match (concat "\\`\\(" nl-canvas-host-css--number "\\)\\(%\\|deg\\|turn\\|rad\\)?\\'") p)
          (let ((n (float (string-to-number (match-string 1 p))))
                (unit (match-string 2 p)))
            (cond ((equal unit "turn") (setq n (* n 360) unit nil))
                  ((equal unit "rad") (setq n (/ (* n 180) nl-canvas-host--pi) unit nil))
                  ((equal unit "deg") (setq unit nil)))
            (push (cons n (and unit t)) out))
        (setq ok nil)))
    (and ok (nreverse out))))

(defun nl-canvas-host-css--hue (p q h)
  "One channel of HSL from P, Q and the hue fraction H."
  (cond ((< h 0) (setq h (+ h 1.0)))
        ((> h 1) (setq h (- h 1.0))))
  (cond ((< h (/ 1.0 6)) (+ p (* (- q p) 6 h)))
        ((< h 0.5) q)
        ((< h (/ 2.0 3)) (+ p (* (- q p) (- (/ 2.0 3) h) 6)))
        (t p)))

(defun nl-canvas-host-css--alpha (a)
  "The 8-bit alpha of the argument A."
  (if a
      (nl-canvas-host-css--clamp (* 255 (if (cdr a) (/ (car a) 100) (car a))))
    255))

(defun nl-canvas-host-css--function (name args)
  "The colour #xRRGGBBAA of the function NAME with ARGS, or nil."
  (when (memq (length args) '(3 4))
    (pcase name
      ((or "rgb" "rgba")
       (let ((c (lambda (x) (nl-canvas-host-css--clamp (if (cdr x) (* 2.55 (car x)) (car x))))))
         (+ (* (funcall c (nth 0 args)) 16777216)
            (* (funcall c (nth 1 args)) 65536)
            (* (funcall c (nth 2 args)) 256)
            (nl-canvas-host-css--alpha (nth 3 args)))))
      ((or "hsl" "hsla")
       (let* ((h (/ (mod (car (nth 0 args)) 360.0) 360.0))
              (s (max 0.0 (min 1.0 (/ (car (nth 1 args)) 100))))
              (l (max 0.0 (min 1.0 (/ (car (nth 2 args)) 100))))
              (q (if (< l 0.5) (* l (+ 1 s)) (- (+ l s) (* l s))))
              (p (- (* 2 l) q)))
         (+ (* (nl-canvas-host-css--clamp (* 255 (nl-canvas-host-css--hue p q (+ h (/ 1.0 3))))) 16777216)
            (* (nl-canvas-host-css--clamp (* 255 (nl-canvas-host-css--hue p q h))) 65536)
            (* (nl-canvas-host-css--clamp (* 255 (nl-canvas-host-css--hue p q (- h (/ 1.0 3))))) 256)
            (nl-canvas-host-css--alpha (nth 3 args))))))))

(defun nl-canvas-host-css--parse (s)
  "The colour #xRRGGBBAA of the lower case trimmed string S, or nil."
  (cond
   ((equal s "transparent") 0)
   ((equal s "currentcolor") 255)
   ((cdr (assoc s nl-image-svg--colors)))
   ((and (> (length s) 1) (eq (aref s 0) ?#))
    (when (string-match-p "\\`#[0-9a-f]+\\'" s)
      (let ((n (string-to-number (substring s 1) 16)))
        (pcase (length s)
          (4 (+ (* 17 (ash n -8) 16777216) (* 17 (logand (ash n -4) 15) 65536)
                (* 17 (logand n 15) 256) 255))
          (5 (+ (* 17 (ash n -12) 16777216) (* 17 (logand (ash n -8) 15) 65536)
                (* 17 (logand (ash n -4) 15) 256) (* 17 (logand n 15))))
          (7 (+ (* n 256) 255))
          (9 n)))))
   ((string-match "\\`\\(rgba?\\|hsla?\\)([ \t]*\\([^()]*\\))\\'" s)
    (let* ((name (match-string 1 s))
           (args (nl-canvas-host-css--args (match-string 2 s))))
      (and args (nl-canvas-host-css--function name args))))))

(defun nl-canvas-host-css-color (string)
  "Return the CSS colour STRING as the integer #xRRGGBBAA, or nil."
  (let ((hit (gethash string nl-canvas-host-css--cache 0)))
    (if (not (eql hit 0)) hit
      (let ((c (and (< (length string) 200)
                    (nl-canvas-host-css--parse (downcase (string-trim string))))))
        (when (> (hash-table-count nl-canvas-host-css--cache) 2000)
          (clrhash nl-canvas-host-css--cache))
        (puthash (copy-sequence string) c nl-canvas-host-css--cache)))))

(defun nl-canvas-host-css-serialize (color)
  "Return the colour COLOR, #xRRGGBBAA, as browsers report it."
  (let ((r (ash color -24)) (g (logand (ash color -16) 255))
        (b (logand (ash color -8) 255)) (a (logand color 255)))
    (if (= a 255)
        (format "#%02x%02x%02x" r g b)
      (let* ((v (/ a 255.0))
             (two (/ (fround (* v 100)) 100)))
        (unless (= (floor (+ (* two 255) 0.5)) a)
          (setq two (/ (fround (* v 1000)) 1000)))
        (format "rgba(%d, %d, %d, %s)" r g b
                (if (= a 0) "0" (number-to-string two)))))))

;;;; Fonts

(defun nl-canvas-host-css--families (text)
  "The family names of the list TEXT."
  (delete "" (mapcar (lambda (f) (string-trim (string-trim f) "[\"']+" "[\"']+"))
                     (split-string text ","))))

(defvar nl-canvas-host-css--font-cache (make-hash-table :test 'equal)
  "Parsed CSS fonts; the value is nil for a string that is not valid.")

(defun nl-canvas-host-css-font (string)
  "Parse the CSS font shorthand STRING.
Return (SIZE BOLD ITALIC FAMILIES CANONICAL), or nil when it is not valid.
The result is kept for the next time: don't change it."
  (let ((found (gethash string nl-canvas-host-css--font-cache 'none)))
    (when (eq found 'none)
      (setq found (nl-canvas-host-css--parse-font string))
      (when (>= (hash-table-count nl-canvas-host-css--font-cache) 256)
        (clrhash nl-canvas-host-css--font-cache))
      (puthash (copy-sequence string) found nl-canvas-host-css--font-cache))
    found))

(defun nl-canvas-host-css--parse-font (string)
  "`nl-canvas-host-css-font' without looking for an earlier result."
  (when (and (< (length string) 500)
             (string-match
              (concat "\\`[ \t]*\\(\\(?:[-a-zA-Z0-9]+[ \t]+\\)*\\)\\("
                      nl-canvas-host-css--number
                      "\\)\\(px\\|pt\\|em\\|rem\\)\\(?:/[^ \t]+\\)?[ \t]+\\(.+\\)\\'")
              string))
    (let* ((prefix (match-string 1 string))
           (number (string-to-number (match-string 2 string)))
           (unit (match-string 3 string))
           (rest (match-string 4 string))
           ;; Splitting changes the match data, so it comes after the groups.
           (words (split-string (downcase prefix) "[ \t]+" t))
           (families (nl-canvas-host-css--families rest))
           (size (pcase (downcase unit)
                   ("px" (float number))
                   ("pt" (/ (* number 4.0) 3))
                   ("em" (* number 10.0))
                   (_ (* number 16.0))))
           (bold nil) (italic nil) (weight nil) (variant nil) (ok t))
      (dolist (w words)
        (cond ((member w '("italic" "oblique")) (setq italic w))
              ((equal w "bold") (setq bold t weight "bold"))
              ((equal w "bolder") (setq bold t weight "bolder"))
              ((equal w "lighter") (setq weight "lighter"))
              ((string-match-p "\\`[1-9]00\\'" w)
               (setq bold (>= (string-to-number w) 600)
                     weight (cond ((equal w "400") nil) ((equal w "700") "bold") (t w))))
              ((equal w "small-caps") (setq variant w))
              ((member w '("normal" "condensed" "expanded" "semi-condensed" "semi-expanded")))
              (t (setq ok nil))))
      (when (and ok families (>= size 0) (<= size 4096))
        (list size bold (and italic t) families
              (concat (and italic (concat italic " "))
                      (and variant (concat variant " "))
                      (and weight (concat weight " "))
                      (let ((n (/ (fround (* size 1000)) 1000)))
                        (if (= n (ftruncate n)) (number-to-string (truncate n)) (number-to-string n)))
                      "px "
                      (mapconcat (lambda (f) (if (string-match-p "\\`[A-Za-z_-][A-Za-z0-9_-]*\\'" f) f
                                               (concat "\"" f "\"")))
                                 families ", ")))))))

(defvar nl-canvas-host-css--files (make-hash-table :test 'equal)
  "Font files found before, by (FAMILY-KIND BOLD ITALIC).")

(defun nl-canvas-host-css--variant (file bold italic)
  "The file next to FILE holding its BOLD or ITALIC face, else FILE."
  (let ((dir (file-name-directory file))
        (base (file-name-sans-extension (file-name-nondirectory file)))
        (ext (file-name-extension file t))
        found)
    (when (string-match "\\`\\(.*?\\)\\(-Regular\\)?\\'" base)
      (let* ((stem (match-string 1 base))
             (mono (string-match-p "Mono" stem))
             (serifs (and (string-match-p "\\`Liberation" stem) t))
             (names (cond ((and bold italic) (list "-BoldItalic" "-BoldOblique"))
                          (bold (list "-Bold"))
                          (italic (list "-Italic" "-Oblique")))))
        (ignore mono serifs)
        (dolist (n names)
          (unless found
            (let ((f (concat dir stem n ext)))
              (when (file-exists-p f) (setq found f)))))))
    (or found file)))

(defun nl-canvas-host-css-font-files (map families bold italic)
  "Font files for FAMILIES, BOLD and ITALIC, best first.
MAP is an alist (FAMILY . FILE) of lower case family names."
  (let (file)
    (dolist (f families)
      (unless file
        (setq file (cdr (assoc (downcase f) map)))))
    (unless file
      (setq file (cdr (assoc "default" map))))
    (unless file
      (let ((key 'latin))
        (setq file (or (gethash key nl-canvas-host-css--files)
                       (puthash key (nl-canvas-find-font 'latin) nl-canvas-host-css--files)))))
    (let ((cjk (let ((hit (gethash 'japanese nl-canvas-host-css--files 0)))
                 (if (eql hit 0)
                     (puthash 'japanese (nl-canvas-find-font 'japanese) nl-canvas-host-css--files)
                   hit))))
      (delq nil (list (and file
                           (if (or bold italic)
                               (let ((key (list file bold italic)))
                                 (or (gethash key nl-canvas-host-css--files)
                                     (puthash key (nl-canvas-host-css--variant file bold italic)
                                              nl-canvas-host-css--files)))
                             file))
                      (and (not (equal cjk file)) cjk))))))

(provide 'nl-canvas-host-css)
;;; nl-canvas-host-css.el ends here
