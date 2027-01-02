;;; nl-canvas-text.el --- Spacing, kerning and text metrics  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `letterSpacing', `wordSpacing', `fontKerning' and `measureText'.  Kerning
;; is the pair adjustment of the `kern' feature of `GPOS', or else the format
;; 0 subtables of `kern'; it is off unless asked for.  Ligatures, shaping and
;; right-to-left text are not handled.

;;; Code:

(require 'nl-canvas-common)
(require 'nl-canvas-font)

(declare-function nl-canvas--finite-p "nl-canvas" (&rest numbers))
(declare-function nl-canvas--keyword "nl-canvas" (value choices))
(declare-function nl-canvas--layout "nl-canvas" (canvas text))
(declare-function nl-canvas--fonts-of "nl-canvas" (canvas))
(declare-function nl-canvas--glyph-subpaths "nl-canvas" (m outline scale ox oy))
(declare-function nl-canvas--multiply "nl-canvas" (m a b c d e f))

;;; Properties

(defun nl-canvas--spacing (value)
  "Return the pixels of VALUE, a number or a string such as \"2px\"."
  (cond ((and (numberp value) (nl-canvas--finite-p value)) (float value))
        ((and (stringp value)
              (string-match "\\`\\(-?[0-9]*\\.?[0-9]+\\)px\\'" value))
         (float (string-to-number (match-string 1 value))))))

(defun nl-canvas-set-letter-spacing (canvas spacing)
  "Add SPACING after every character; a bad value is ignored."
  (let ((v (nl-canvas--spacing spacing)))
    (when v
      (setf (nl-canvas--state-letter-spacing (nl-canvas--st canvas)) v))))

(defun nl-canvas-set-word-spacing (canvas spacing)
  "Add SPACING after every space; a bad value is ignored."
  (let ((v (nl-canvas--spacing spacing)))
    (when v
      (setf (nl-canvas--state-word-spacing (nl-canvas--st canvas)) v))))

(defun nl-canvas-set-font-kerning (canvas kerning)
  "Set KERNING: \"auto\" or \"normal\" kerns, \"none\" (the default) does not."
  (setf (nl-canvas--state-kerning (nl-canvas--st canvas))
        (not (eq (nl-canvas--keyword kerning '(auto normal none)) 'none))))

;;; Kerning tables

(defvar nl-canvas--kern-cache (make-hash-table :test 'eq :weakness 'key)
  "Per font: (KIND . DATA).")

(defun nl-canvas--popcount (v)
  (let ((n 0))
    (while (> v 0)
      (setq n (+ n (logand v 1)) v (ash v -1)))
    n))

(defun nl-canvas--coverage (s at glyph)
  "Return the index of GLYPH in the coverage table at AT of S, or nil."
  (let ((format (nl-canvas--u16 s at))
        (low 0)
        (high (1- (nl-canvas--u16 s (+ at 2))))
        (found nil))
    (while (and (not found) (<= low high))
      (let ((mid (/ (+ low high) 2)))
        (if (= format 1)
            (let ((g (nl-canvas--u16 s (+ at 4 (* 2 mid)))))
              (cond ((< g glyph) (setq low (1+ mid)))
                    ((> g glyph) (setq high (1- mid)))
                    (t (setq found mid))))
          (let* ((r (+ at 4 (* 6 mid)))
                 (a (nl-canvas--u16 s r)))
            (cond ((< (nl-canvas--u16 s (+ r 2)) glyph) (setq low (1+ mid)))
                  ((> a glyph) (setq high (1- mid)))
                  (t (setq found (+ (nl-canvas--u16 s (+ r 4)) (- glyph a)))))))))
    found))

(defun nl-canvas--class (s at glyph)
  "Return the class of GLYPH in the class definition at AT of S."
  (if (= (nl-canvas--u16 s at) 1)
      (let ((first (nl-canvas--u16 s (+ at 2))))
        (if (and (>= glyph first) (< glyph (+ first (nl-canvas--u16 s (+ at 4)))))
            (nl-canvas--u16 s (+ at 6 (* 2 (- glyph first))))
          0))
    (let ((low 0)
          (high (1- (nl-canvas--u16 s (+ at 2))))
          (class 0))
      (while (<= low high)
        (let* ((mid (/ (+ low high) 2))
               (r (+ at 4 (* 6 mid))))
          (cond ((< (nl-canvas--u16 s (+ r 2)) glyph) (setq low (1+ mid)))
                ((> (nl-canvas--u16 s r) glyph) (setq high (1- mid)))
                (t (setq class (nl-canvas--u16 s (+ r 4)) low (1+ high))))))
      class)))

(defun nl-canvas--pair-value (s at first second)
  "Return the x advance the PairPos subtable at AT gives, or nil."
  (let ((format (nl-canvas--u16 s at))
        (index (nl-canvas--coverage s (+ at (nl-canvas--u16 s (+ at 2))) first))
        (vf1 (nl-canvas--u16 s (+ at 4)))
        (vf2 (nl-canvas--u16 s (+ at 6))))
    (when index
      (let* ((size (* 2 (+ (nl-canvas--popcount vf1) (nl-canvas--popcount vf2))))
             (advance (* 2 (nl-canvas--popcount (logand vf1 3))))
             (value (lambda (r)
                      (if (= (logand vf1 4) 0) 0 (nl-canvas--s16 s (+ r advance))))))
        (cond
         ((= format 1)
          (let* ((set (+ at (nl-canvas--u16 s (+ at 10 (* 2 index)))))
                 (low 0)
                 (high (1- (nl-canvas--u16 s set)))
                 (found nil))
            (while (and (not found) (<= low high))
              (let* ((mid (/ (+ low high) 2))
                     (r (+ set 2 (* mid (+ 2 size))))
                     (g (nl-canvas--u16 s r)))
                (cond ((< g second) (setq low (1+ mid)))
                      ((> g second) (setq high (1- mid)))
                      (t (setq found (funcall value (+ r 2)))))))
            found))
         ((= format 2)
          (let ((c1 (nl-canvas--class s (+ at (nl-canvas--u16 s (+ at 8))) first))
                (c2 (nl-canvas--class s (+ at (nl-canvas--u16 s (+ at 10))) second))
                (n1 (nl-canvas--u16 s (+ at 12)))
                (n2 (nl-canvas--u16 s (+ at 14))))
            (and (< c1 n1) (< c2 n2)
                 (funcall value (+ at 16 (* size (+ (* c1 n2) c2))))))))))))

(defun nl-canvas--kern-lookups (s)
  "Return for each lookup of the `kern' feature its PairPos subtable offsets."
  (let ((features (nl-canvas--u16 s 6))
        (lookups (nl-canvas--u16 s 8))
        (indices nil))
    (dotimes (i (nl-canvas--u16 s features))
      (let ((r (+ features 2 (* 6 i))))
        (when (equal (substring s r (+ r 4)) "kern")
          (let ((f (+ features (nl-canvas--u16 s (+ r 4)))))
            (dotimes (k (nl-canvas--u16 s (+ f 2)))
              (let ((index (nl-canvas--u16 s (+ f 4 (* 2 k)))))
                (unless (memq index indices)
                  (push index indices))))))))
    (mapcar (lambda (index)
              (let* ((l (+ lookups (nl-canvas--u16 s (+ lookups 2 (* 2 index)))))
                     (type (nl-canvas--u16 s l))
                     (tables nil))
                (dotimes (k (nl-canvas--u16 s (+ l 4)))
                  (let ((at (+ l (nl-canvas--u16 s (+ l 6 (* 2 k))))))
                    (cond ((= type 2) (push at tables))
                          ((and (= type 9) (= (nl-canvas--u16 s (+ at 2)) 2))
                           (push (+ at (nl-canvas--u32b s (+ at 4))) tables)))))
                (nreverse tables)))
            (sort indices #'<))))

(defun nl-canvas--kern-load (font)
  (let* ((gpos (nl-canvas--table font "GPOS"))
         (lookups (and gpos (nl-canvas--kern-lookups gpos))))
    (cond
     (lookups (cons 'gpos (cons (encode-coding-string gpos 'no-conversion) lookups)))
     (t
      (let ((s (nl-canvas--table font "kern"))
            (pairs (make-hash-table :test 'eql)))
        (when (and s (= (nl-canvas--u16 s 0) 0))
          (let ((at 4))
            (dotimes (_ (nl-canvas--u16 s 2))
              ;; Format 0, horizontal values.
              (when (and (= (ash (nl-canvas--u16 s (+ at 4)) -8) 0)
                         (= (logand (nl-canvas--u16 s (+ at 4)) 7) 1))
                (dotimes (i (nl-canvas--u16 s (+ at 6)))
                  (let ((r (+ at 14 (* 6 i))))
                    (puthash (nl-canvas--u32b s r) (nl-canvas--s16 s (+ r 4)) pairs))))
              (setq at (+ at (nl-canvas--u16 s (+ at 2)))))))
        (cons 'kern pairs))))))

(defvar nl-canvas--pair-cache (make-hash-table :test 'eq :weakness 'key)
  "Per font: glyph pairs whose GPOS adjustment was looked up.")

(defun nl-canvas--kerning (font first second)
  "Return the adjustment in font units between the glyphs FIRST and SECOND."
  (let ((data (or (gethash font nl-canvas--kern-cache)
                  (puthash font (condition-case nil
                                    (nl-canvas--kern-load font)
                                  (args-out-of-range (list 'none)))
                           nl-canvas--kern-cache))))
    (cond
     ((eq (car data) 'kern) (gethash (+ (* first 65536) second) (cdr data) 0))
     ((eq (car data) 'gpos)
      (let* ((kept (or (gethash font nl-canvas--pair-cache)
                       (puthash font (make-hash-table :test 'eql)
                                nl-canvas--pair-cache)))
             (key (+ (* first 65536) second)))
        (or (gethash key kept)
            (let ((s (cadr data))
                  (sum 0))
              (dolist (tables (cddr data))
                (let ((value nil))
                  (while (and tables (not value))
                    (setq value (nl-canvas--pair-value s (car tables) first second)
                          tables (cdr tables)))
                  (setq sum (+ sum (or value 0)))))
              (when (>= (hash-table-count kept) nl-canvas-lookup-cache-limit)
                (clrhash kept))
              (puthash key sum kept)))))
     (t 0))))

(defun nl-canvas--space-text (st text layout)
  "Apply kerning, letter and word spacing of ST to LAYOUT of TEXT."
  (let ((letter (nl-canvas--state-letter-spacing st))
        (word (nl-canvas--state-word-spacing st))
        (kerning (nl-canvas--state-kerning st)))
    (if (not (or kerning (/= letter 0) (/= word 0)))
        layout
      (let ((size (nl-canvas--state-font-size st))
            (shift 0.0)
            (previous nil)
            (i 0))
        (dolist (glyph (cdr layout))
          (when (and kerning previous (eq (nth 0 previous) (nth 0 glyph)))
            (setq shift (+ shift (/ (* size (nl-canvas--kerning
                                             (nth 0 glyph) (nth 1 previous) (nth 1 glyph)))
                                    (nl-canvas--font-units (nth 0 glyph))))))
          ;; Only its font and number are read later; they stay.
          (setq previous glyph)
          (setcar (nthcdr 2 glyph) (+ (nth 2 glyph) shift))
          (setq shift (+ shift letter (if (memq (aref text i) '(?\s #xa0 ?\t ?\n ?\r))
                                          word
                                        0.0))
                i (1+ i)))
        (cons (+ (car layout) shift) (cdr layout))))))

;;; Metrics

(defun nl-canvas--typo (font)
  "Return (ASCENT . DESCENT) of the em box in font units, from `OS/2'."
  (let* ((s (nl-canvas--table font "OS/2"))
         (a (if (and s (>= (length s) 72)) (nl-canvas--s16 s 68) (nl-canvas--font-ascent font)))
         (d (if (and s (>= (length s) 72))
                (- (nl-canvas--s16 s 70))
              (nl-canvas--font-descent font))))
    (if (> (+ a d) 0)
        ;; Scaled so that both together are one em.
        (let ((k (/ (float (nl-canvas--font-units font)) (+ a d))))
          (cons (* a k) (* d k)))
      (cons a d))))

(defun nl-canvas--baseline-shift (canvas)
  "Return the distance of the alphabetic baseline below the anchor."
  (let* ((st (nl-canvas--st canvas))
         (font (car (nl-canvas--fonts-of canvas)))
         (k (/ (nl-canvas--state-font-size st) (nl-canvas--font-units font)))
         (ascent (* k (nl-canvas--font-ascent font)))
         (descent (* k (nl-canvas--font-descent font)))
         (em (nl-canvas--typo font)))
    (pcase (nl-canvas--state-text-baseline st)
      ('top (* k (car em)))
      ('hanging (* 0.8 ascent))
      ('middle (* k (/ (- (car em) (cdr em)) 2.0)))
      ('bottom (- (* k (cdr em))))
      ('ideographic (- descent))
      (_ 0.0))))

(defvar nl-canvas--measured nil
  "Measured texts: a list of (FONTS . TABLE), the font list last used first.")

(defun nl-canvas--measured-table (fonts)
  "Return the table of texts measured with the list FONTS."
  (let ((entry (cl-find-if (lambda (e)
                             (let ((a (car e)) (b fonts))
                               (while (and a b (eq (car a) (car b)))
                                 (setq a (cdr a) b (cdr b)))
                               (not (or a b))))
                           nl-canvas--measured)))
    (if entry
        (unless (eq entry (car nl-canvas--measured))
          (setq nl-canvas--measured
                (cons entry (delq entry nl-canvas--measured))))
      (setq entry (cons fonts (make-hash-table :test 'equal)))
      (setq nl-canvas--measured
            (cons entry (seq-take nl-canvas--measured 7))))
    (cdr entry)))

(defun nl-canvas-measure-text (canvas text)
  "Return the metrics of TEXT as a plist, the values of `TextMetrics'.
The keys are :width, :actual-bounding-box-left, -right, -ascent and -descent,
:font-bounding-box-ascent and -descent, :em-height-ascent and -descent,
:hanging-baseline, :alphabetic-baseline and :ideographic-baseline; :ascent and
:descent are those of the font box from the alphabetic baseline."
  (if (not (and (stringp text) (< (length text) 256)))
      (nl-canvas--measure-text canvas text)
    (let* ((st (nl-canvas--st canvas))
           (table (nl-canvas--measured-table (nl-canvas--fonts-of canvas)))
           ;; All that the measures depend on.
           (key (list text (nl-canvas--state-font-size st)
                      (nl-canvas--state-text-align st)
                      (nl-canvas--state-text-baseline st)
                      (nl-canvas--state-letter-spacing st)
                      (nl-canvas--state-word-spacing st)
                      (nl-canvas--state-kerning st)))
           (found (gethash key table)))
      (unless found
        (setq found (nl-canvas--measure-text canvas text))
        (when (>= (hash-table-count table) 512)
          (clrhash table))
        (puthash (cons (copy-sequence text) (cdr key)) found table))
      (copy-sequence found))))

(defun nl-canvas--measure-text (canvas text)
  "`nl-canvas-measure-text' without looking for an earlier result."
  (let* ((layout (nl-canvas--layout canvas text))
         (width (car layout))
         (st (nl-canvas--st canvas))
         (size (nl-canvas--state-font-size st))
         (font (car (nl-canvas--fonts-of canvas)))
         (k (/ size (nl-canvas--font-units font)))
         (ascent (* k (nl-canvas--font-ascent font)))
         (descent (* k (nl-canvas--font-descent font)))
         (em (nl-canvas--typo font))
         (shift (nl-canvas--baseline-shift canvas))
         (dx (pcase (nl-canvas--state-text-align st)
               ('center (- (/ width 2.0)))
               ((or 'right 'end) (- width))
               (_ 0.0)))
         (left 1e30) (top 1e30) (right -1e30) (bottom -1e30)
         (unit (vector 1.0 0.0 0.0 1.0 0.0 0.0)))
    (dolist (g (cdr layout))
      (let ((face (nth 0 g)))
        (dolist (sub (nl-canvas--glyph-subpaths
                      unit (nl-canvas-font-outline face (nth 1 g))
                      (/ size (nl-canvas--font-units face)) (nth 2 g) 0.0))
          (dolist (p (nl-canvas--sub-points sub))
            (setq left (min left (car p)) right (max right (car p))
                  top (min top (cdr p)) bottom (max bottom (cdr p)))))))
    (when (> left right)
      (setq left 0.0 right 0.0 top 0.0 bottom 0.0))
    (list :width width
          :actual-bounding-box-left (- (+ left dx))
          :actual-bounding-box-right (+ right dx)
          :actual-bounding-box-ascent (- (+ top shift))
          :actual-bounding-box-descent (+ bottom shift)
          :font-bounding-box-ascent (- (fround ascent) shift)
          :font-bounding-box-descent (+ (fround descent) shift)
          :em-height-ascent (- (* k (car em)) shift)
          :em-height-descent (+ (* k (cdr em)) shift)
          :hanging-baseline (- (* 0.8 ascent) shift)
          :alphabetic-baseline (- shift)
          :ideographic-baseline (- (- descent) shift)
          :ascent ascent :descent descent)))

;;; Text drawn by the back end

(defconst nl-canvas--run-text-limit 1024
  "Longest text a back end is asked to draw.")

(defconst nl-canvas--run-limit 512
  "Number of texts laid out which are kept for each list of fonts.")

(defvar nl-canvas--runs nil
  "Laid out texts: a list of (FONTS . TABLE), the font list last used first.")

(defun nl-canvas--text-run (canvas text)
  "Return [WIDTH GLYPHS SIZE DATA FONTS KEY] for TEXT on CANVAS.
GLYPHS are those of `nl-canvas--layout'.  DATA is for the back end.  The same
vector comes back while the text, the fonts, the size and the spacing stay."
  (let* ((st (nl-canvas--st canvas))
         (fonts (nl-canvas--fonts-of canvas))
         (size (nl-canvas--state-font-size st))
         (letter (nl-canvas--state-letter-spacing st))
         (word (nl-canvas--state-word-spacing st))
         (kerning (nl-canvas--state-kerning st))
         (entry (car nl-canvas--runs)))
    (unless (and entry
                 (let ((a (car entry)) (b fonts))
                   (while (and a b (eq (car a) (car b)))
                     (setq a (cdr a) b (cdr b)))
                   (not (or a b))))
      (setq entry nil)
      (dolist (e nl-canvas--runs)
        (let ((a (car e)) (b fonts))
          (while (and a b (eq (car a) (car b)))
            (setq a (cdr a) b (cdr b)))
          (unless (or entry a b) (setq entry e))))
      (unless entry
        (setq entry (cons (copy-sequence fonts) (make-hash-table :test 'equal))))
      (setq nl-canvas--runs (cons entry (seq-take (delq entry nl-canvas--runs) 3))))
    (let* ((table (cdr entry))
           (found (gethash text table))
           (run nil))
      (dolist (r found)
        (let ((key (aref r 5)))
          (when (and (not run) (= (aref r 2) size) (= (car key) letter)
                     (= (cadr key) word) (eq (nth 2 key) kerning))
            (setq run r))))
      (or run
          (let ((layout (nl-canvas--layout canvas text)))
            (setq run (vector (car layout) (cdr layout) size nil (car entry)
                              (list letter word kerning)))
            (when (>= (hash-table-count table) nl-canvas--run-limit)
              (clrhash table)
              (setq found nil))
            ;; The caller may reuse and change its string.
            (puthash (copy-sequence text)
                     (cons run (and (< (length found) 4) found))
                     table)
            run)))))

(defun nl-canvas--text-by-backend (canvas text x y max-width style)
  "Fill TEXT through the `text' hook of the back end of CANVAS.
Return nil when the caller has to do it."
  (let* ((b (nl-canvas--canvas-backend canvas))
         (draw (and b (nl-canvas--backend-text b)))
         (st (nl-canvas--st canvas)))
    (and draw
         (not (nl-canvas--state-effects st))
         (stringp text)
         (<= (length text) nl-canvas--run-text-limit)
         (nl-canvas--finite-p x y)
         (or (null max-width) (numberp max-width))
         (or (integerp style)
             (and (nl-canvas--gradient-p style)
                  (memq (nl-canvas--gradient-kind style) '(linear radial))))
         (let* ((run (nl-canvas--text-run canvas text))
                (width (aref run 0))
                (squeeze (if (and max-width (< max-width width) (> width 0))
                             (/ (max 0 max-width) width)
                           1.0))
                (dy (nl-canvas--baseline-shift canvas))
                (dx (* squeeze (pcase (nl-canvas--state-text-align st)
                                 ('center (- (/ width 2.0)))
                                 ((or 'right 'end) (- width))
                                 (_ 0.0)))))
           (and (> squeeze 0)
                (aref run 1)
                (funcall draw canvas run
                         (nl-canvas--multiply (nl-canvas--state-matrix st)
                                              squeeze 0.0 0.0 1.0
                                              (+ x dx) (+ y dy))
                         style))))))

(provide 'nl-canvas-text)
;;; nl-canvas-text.el ends here
