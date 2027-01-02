;;; nl-canvas-font.el --- TrueType and CFF outlines in Lisp  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Reads .ttf, .otf and .ttc files by ranges: the tables that are small or
;; needed for every character once, glyph data one glyph at a time.  Outlines
;; come from `glyf' (simple and composite) or `CFF ' (Type 2 charstrings, CID
;; fonts too); CFF2, variations, hinting and kerning are not applied.

;; An outline is a list of contours.  A contour is a list whose first element
;; is the start point [X Y] and whose other elements are segments in font
;; units: [X Y], [CX CY X Y] (quadratic) or [C1X C1Y C2X C2Y X Y] (cubic).

;;; Code:

(require 'nl-canvas-common)

(defconst nl-canvas-glyph-cache-limit 2000
  "Number of glyph outlines kept before the cache is emptied.")

(cl-defstruct (nl-canvas--font (:constructor nl-canvas--font-make) (:copier nil))
  file tables units ascent descent glyphs metrics hmetrics cmap cmap-format
  loca-long cff cache
  ;; Character to glyph and glyph to advance, as looked up before.
  gids advances
  ;; How often CACHE was emptied: what was made from the outlines is old then.
  (epoch 0))

(defconst nl-canvas-lookup-cache-limit 8192
  "Number of glyph numbers or advances kept for a font before emptying.")

(defconst nl-canvas-file-cache-limit (* 8 1024 1024)
  "Bytes of font files kept in memory before all are dropped.")

(defvar nl-canvas--file-cache (make-hash-table :test 'equal)
  "Ranges read from font files: (FILE BEG . N) to (STAMP . BYTES).")

(defvar nl-canvas--file-cache-bytes 0
  "Total length of the strings in `nl-canvas--file-cache'.")

(defvar nl-canvas--file-cache-age 2.0
  "A file changed fewer seconds ago is read every time.
Times may have whole seconds only, so a second change could look like none.")

(defvar nl-canvas--fonts (make-hash-table :test 'equal)
  "Open fonts by (FILE . INDEX).")

(defun nl-canvas-clear-font-cache ()
  "Forget all opened fonts and their glyph outlines."
  (clrhash nl-canvas--fonts)
  (clrhash nl-canvas--file-cache)
  (setq nl-canvas--file-cache-bytes 0))

;;; Reading numbers

(defsubst nl-canvas--u8 (s i) (aref s i))
(defsubst nl-canvas--u16 (s i) (+ (* (aref s i) 256) (aref s (1+ i))))
(defsubst nl-canvas--s16 (s i)
  (let ((v (nl-canvas--u16 s i))) (if (>= v 32768) (- v 65536) v)))
(defsubst nl-canvas--u24 (s i) (+ (* (aref s i) 65536) (nl-canvas--u16 s (1+ i))))
(defsubst nl-canvas--u32b (s i) (+ (* (nl-canvas--u16 s i) 65536) (nl-canvas--u16 s (+ i 2))))

(defun nl-canvas--read-range (file beg n)
  "The N bytes of FILE at BEG, from memory while the file stays as it is.
The result is shared and must not be changed."
  (let* ((a (file-attributes file))
         ;; Modification and change time, size and inode.
         (stamp (and a (list (nth 5 a) (nth 6 a) (nth 7 a) (nth 10 a))))
         (key (cons file (cons beg n)))
         (hit (gethash key nl-canvas--file-cache)))
    (if (and hit (equal (car hit) stamp))
        (cdr hit)
      (when hit
        (remhash key nl-canvas--file-cache)
        (setq nl-canvas--file-cache-bytes
              (- nl-canvas--file-cache-bytes (length (cdr hit)))))
      (let ((s (nl-canvas--read-file file beg (+ beg n))))
        (when (and stamp (= (length s) n)
                   (<= n (/ nl-canvas-file-cache-limit 2))
                   (> (- (float-time) (float-time (nth 5 a)))
                      nl-canvas--file-cache-age))
          (when (> (+ nl-canvas--file-cache-bytes n) nl-canvas-file-cache-limit)
            (clrhash nl-canvas--file-cache)
            (setq nl-canvas--file-cache-bytes 0))
          (puthash key (cons stamp s) nl-canvas--file-cache)
          (setq nl-canvas--file-cache-bytes (+ nl-canvas--file-cache-bytes n)))
        s))))

(defun nl-canvas--font-read (file beg n)
  "Return N bytes of FILE at BEG; signal an error if fewer are there."
  (when (or (< beg 0) (< n 0) (> n (* 32 1024 1024)))
    (nl-canvas--error 'font "bad font offset"))
  (let ((s (if (= n 0) "" (nl-canvas--read-range file beg n))))
    (unless (= (length s) n)
      (nl-canvas--error 'font "font file %s ends early" file))
    s))

(defun nl-canvas--table (font tag &optional offset length)
  "Return LENGTH bytes at OFFSET of table TAG, or the whole table; nil if absent."
  (let ((entry (cdr (assoc tag (nl-canvas--font-tables font)))))
    (when entry
      (let ((offset (or offset 0)))
        (nl-canvas--font-read (nl-canvas--font-file font) (+ (car entry) offset)
                              (or length (- (cdr entry) offset)))))))

;;; Opening

(defun nl-canvas-font-open (file &optional index)
  "Return the font in FILE; INDEX selects a face of a .ttc file (default 0)."
  (let* ((index (or index 0))
         (key (cons (expand-file-name file) index)))
    (or (gethash key nl-canvas--fonts)
        (puthash key (nl-canvas--font-load (car key) index) nl-canvas--fonts))))

(defun nl-canvas--font-load (file index)
  (unless (file-readable-p file)
    (nl-canvas--error 'font "cannot read font %s" file))
  (condition-case err
      (nl-canvas--font-load-1 file index)
    (nl-canvas-error (signal (car err) (cdr err)))
    (error (nl-canvas--error 'font "malformed font %s: %S" file err))))

(defun nl-canvas--font-load-1 (file index)
  (let ((head (nl-canvas--font-read file 0 12))
        (base 0))
    (if (equal (substring head 0 4) "ttcf")
        (let ((n (nl-canvas--u32b head 8)))
          (unless (< -1 index n)
            (nl-canvas--error 'font "no face %d in %s" index file))
          (setq base (nl-canvas--u32b (nl-canvas--font-read file (+ 12 (* 4 index)) 4) 0))
          (setq head (nl-canvas--font-read file base 12)))
      (unless (= index 0)
        (nl-canvas--error 'font "%s is not a collection" file)))
    (let ((version (substring head 0 4)))
      (unless (or (equal version "OTTO") (equal version "true")
                  (equal version (unibyte-string 0 1 0 0)))
        (nl-canvas--error 'font "%s is not an OpenType font" file)))
    (let* ((count (nl-canvas--u16 head 4))
           (records (nl-canvas--font-read file (+ base 12) (* 16 count)))
           (tables nil))
      (dotimes (i count)
        (let ((o (* 16 i)))
          (push (cons (substring records o (+ o 4))
                      (cons (nl-canvas--u32b records (+ o 8))
                            (nl-canvas--u32b records (+ o 12))))
                tables)))
      (let* ((font (nl-canvas--font-make :file file :tables tables
                                         :cache (make-hash-table :test 'eql)))
             (th (nl-canvas--table font "head" 0 54))
             (hh (nl-canvas--table font "hhea" 0 36))
             (mx (nl-canvas--table font "maxp" 0 6)))
        (unless (and th hh mx)
          (nl-canvas--error 'font "%s lacks head, hhea or maxp" file))
        (setf (nl-canvas--font-units font) (nl-canvas--u16 th 18))
        (setf (nl-canvas--font-loca-long font) (= (nl-canvas--u16 th 50) 1))
        (unless (> (nl-canvas--font-units font) 0)
          (nl-canvas--error 'font "bad unitsPerEm"))
        (setf (nl-canvas--font-ascent font) (nl-canvas--s16 hh 4))
        (setf (nl-canvas--font-descent font) (- (nl-canvas--s16 hh 6)))
        (setf (nl-canvas--font-metrics font) (nl-canvas--u16 hh 34))
        (setf (nl-canvas--font-glyphs font) (nl-canvas--u16 mx 4))
        (setf (nl-canvas--font-hmetrics font) (nl-canvas--table font "hmtx"))
        (nl-canvas--load-cmap font)
        (cond ((assoc "glyf" tables)
               (unless (assoc "loca" tables)
                 (nl-canvas--error 'font "%s has glyf without loca" file)))
              ((assoc "CFF " tables)
               (setf (nl-canvas--font-cff font) (nl-canvas--cff-load font)))
              (t (nl-canvas--error 'font "%s has no supported outlines" file)))
        font))))

(defun nl-canvas--load-cmap (font)
  (let ((cmap (nl-canvas--table font "cmap"))
        (best nil)
        (score 0))
    (unless cmap (nl-canvas--error 'font "no cmap table"))
    (dotimes (i (nl-canvas--u16 cmap 2))
      (let* ((o (+ 4 (* 8 i)))
             (platform (nl-canvas--u16 cmap o))
             (encoding (nl-canvas--u16 cmap (+ o 2)))
             (at (nl-canvas--u32b cmap (+ o 4)))
             (format (nl-canvas--u16 cmap at))
             (s (cond ((not (or (= platform 0) (and (= platform 3) (memq encoding '(1 10))))) 0)
                      ((= format 12) 2)
                      ((= format 4) 1)
                      (t 0))))
        (when (> s score)
          (setq score s best (cons at format)))))
    (unless best
      (nl-canvas--error 'font "no Unicode cmap of format 4 or 12"))
    (setf (nl-canvas--font-cmap font) (substring cmap (car best)))
    (setf (nl-canvas--font-cmap-format font) (cdr best))))

;;; Character to glyph, advances

(defun nl-canvas-font-glyph (font char)
  "Return the glyph number of CHAR in FONT, or 0 when it has none."
  (let ((kept (nl-canvas--font-gids font)))
    (unless kept
      (setq kept (make-hash-table :test 'eql))
      (setf (nl-canvas--font-gids font) kept))
    (or (gethash char kept)
        (condition-case nil
            (let ((gid (if (= (nl-canvas--font-cmap-format font) 12)
                           (nl-canvas--cmap12 (nl-canvas--font-cmap font) char)
                         (nl-canvas--cmap4 (nl-canvas--font-cmap font) char))))
              (unless (< gid (nl-canvas--font-glyphs font)) (setq gid 0))
              (when (>= (hash-table-count kept) nl-canvas-lookup-cache-limit)
                (clrhash kept))
              (puthash char gid kept))
          (args-out-of-range (nl-canvas--error 'font "malformed cmap"))))))

(defun nl-canvas--cmap12 (s char)
  (let ((lo 0)
        (hi (1- (min (nl-canvas--u32b s 12) (/ (- (length s) 16) 12))))
        (gid 0))
    (while (<= lo hi)
      (let* ((mid (/ (+ lo hi) 2))
             (o (+ 16 (* 12 mid))))
        (cond ((< char (nl-canvas--u32b s o)) (setq hi (1- mid)))
              ((> char (nl-canvas--u32b s (+ o 4))) (setq lo (1+ mid)))
              (t (setq gid (+ (nl-canvas--u32b s (+ o 8)) (- char (nl-canvas--u32b s o))))
                 (setq lo (1+ hi))))))
    gid))

(defun nl-canvas--cmap4 (s char)
  (if (> char 65535)
      0
    (let* ((count (/ (nl-canvas--u16 s 6) 2))
           (ends 14)
           (starts (+ 16 (* 2 count)))
           (deltas (+ starts (* 2 count)))
           (ranges (+ deltas (* 2 count)))
           (lo 0)
           (hi (1- count)))
      ;; The first segment whose end is not below CHAR.
      (while (< lo hi)
        (let ((mid (/ (+ lo hi) 2)))
          (if (< (nl-canvas--u16 s (+ ends (* 2 mid))) char)
              (setq lo (1+ mid))
            (setq hi mid))))
      (let ((start (nl-canvas--u16 s (+ starts (* 2 lo))))
            (end (nl-canvas--u16 s (+ ends (* 2 lo))))
            (delta (nl-canvas--u16 s (+ deltas (* 2 lo))))
            (range (nl-canvas--u16 s (+ ranges (* 2 lo)))))
        (cond ((or (< char start) (> char end)) 0)
              ((= range 0) (logand (+ char delta) 65535))
              (t (let ((gid (nl-canvas--u16 s (+ ranges (* 2 lo) range (* 2 (- char start))))))
                   (if (= gid 0) 0 (logand (+ gid delta) 65535)))))))))

(defun nl-canvas-font-advance (font gid)
  "Return the advance width of glyph GID of FONT in font units."
  (let ((kept (nl-canvas--font-advances font)))
    (unless kept
      (setq kept (make-hash-table :test 'eql))
      (setf (nl-canvas--font-advances font) kept))
    (or (gethash gid kept)
        (let ((i (* 4 (max 0 (min gid (1- (nl-canvas--font-metrics font))))))
              (hmtx (nl-canvas--font-hmetrics font)))
          (when (>= (hash-table-count kept) nl-canvas-lookup-cache-limit)
            (clrhash kept))
          (puthash gid (if (and hmtx (<= (+ i 2) (length hmtx)))
                           (nl-canvas--u16 hmtx i)
                         (/ (nl-canvas--font-units font) 2))
                   kept)))))

;;; Outlines

(defun nl-canvas-font-outline (font gid)
  "Return the contours of glyph GID of FONT; see the file commentary."
  (let* ((cache (nl-canvas--font-cache font))
         (hit (gethash gid cache)))
    (if hit
        (car hit)
      (let ((outline
               (condition-case err
                   (if (nl-canvas--font-cff font)
                       (nl-canvas--cff-outline font gid)
                     (nl-canvas--glyf-outline font gid 0))
                 (nl-canvas-error (signal (car err) (cdr err)))
                 (error (nl-canvas--error 'font "malformed glyph %d: %S" gid err)))))
          (when (>= (hash-table-count cache) nl-canvas-glyph-cache-limit)
            (clrhash cache)
            (setf (nl-canvas--font-epoch font) (1+ (nl-canvas--font-epoch font))))
          (puthash gid (list outline) cache)
          outline))))

(defun nl-canvas--glyf-data (font gid)
  (let ((long (nl-canvas--font-loca-long font)))
    (unless (< -1 gid (nl-canvas--font-glyphs font))
      (nl-canvas--error 'font "glyph %d out of range" gid))
    (let* ((s (nl-canvas--table font "loca" (* gid (if long 4 2)) (if long 8 4)))
           (a (if long (nl-canvas--u32b s 0) (* 2 (nl-canvas--u16 s 0))))
           (b (if long (nl-canvas--u32b s 4) (* 2 (nl-canvas--u16 s 2)))))
      (if (> b a)
          (nl-canvas--table font "glyf" a (- b a))
        ""))))

(defun nl-canvas--glyf-outline (font gid depth)
  (let ((s (nl-canvas--glyf-data font gid)))
    (cond ((= (length s) 0) nil)
          ((>= (nl-canvas--s16 s 0) 0) (nl-canvas--glyf-simple s))
          (t
           (when (> depth 5)
             (nl-canvas--error 'font "composite glyphs nest too deep"))
           (nl-canvas--glyf-composite font s depth)))))

(defun nl-canvas--glyf-composite (font s depth)
  (let ((pos 10) (more t) (parts 0) (result nil))
    (while more
      (setq parts (1+ parts))
      (when (> parts 64)
        (nl-canvas--error 'font "too many glyph components"))
      (let* ((flags (nl-canvas--u16 s pos))
             (gid (nl-canvas--u16 s (+ pos 2)))
             (words (/= (logand flags 1) 0))
             (dx 0) (dy 0) (a 1.0) (b 0.0) (c 0.0) (d 1.0))
        (setq pos (+ pos 4))
        (when (/= (logand flags 2) 0)
          (if words
              (setq dx (nl-canvas--s16 s pos) dy (nl-canvas--s16 s (+ pos 2)))
            (setq dx (aref s pos) dy (aref s (1+ pos)))
            (when (> dx 127) (setq dx (- dx 256)))
            (when (> dy 127) (setq dy (- dy 256)))))
        (setq pos (+ pos (if words 4 2)))
        (cond ((/= (logand flags 8) 0)
               (setq a (/ (nl-canvas--s16 s pos) 16384.0) d a pos (+ pos 2)))
              ((/= (logand flags 64) 0)
               (setq a (/ (nl-canvas--s16 s pos) 16384.0)
                     d (/ (nl-canvas--s16 s (+ pos 2)) 16384.0)
                     pos (+ pos 4)))
              ((/= (logand flags 128) 0)
               (setq a (/ (nl-canvas--s16 s pos) 16384.0)
                     b (/ (nl-canvas--s16 s (+ pos 2)) 16384.0)
                     c (/ (nl-canvas--s16 s (+ pos 4)) 16384.0)
                     d (/ (nl-canvas--s16 s (+ pos 6)) 16384.0)
                     pos (+ pos 8))))
        (dolist (contour (nl-canvas--glyf-outline font gid (1+ depth)))
          (push (mapcar (lambda (seg)
                          (let ((v (make-vector (length seg) 0))
                                (i 0))
                            (while (< i (length seg))
                              (let ((x (aref seg i)) (y (aref seg (1+ i))))
                                (aset v i (+ (* a x) (* c y) dx))
                                (aset v (1+ i) (+ (* b x) (* d y) dy)))
                              (setq i (+ i 2)))
                            v))
                        contour)
                result))
        (setq more (/= (logand flags 32) 0))))
    (nreverse result)))

(defun nl-canvas--glyf-simple (s)
  (let* ((n (nl-canvas--s16 s 0))
         (ends (make-vector n 0))
         (pos 10)
         (last -1))
    (dotimes (i n)
      (let ((e (nl-canvas--u16 s pos)))
        (unless (> e last) (nl-canvas--error 'font "bad contour ends"))
        (aset ends i e)
        (setq last e pos (+ pos 2))))
    (let* ((points (1+ last))
           (flags (make-vector points 0))
           (xs (make-vector points 0))
           (ys (make-vector points 0))
           (i 0))
      (setq pos (+ pos 2 (nl-canvas--u16 s pos)))
      (while (< i points)
        (let ((f (aref s pos)))
          (setq pos (1+ pos))
          (aset flags i f)
          (setq i (1+ i))
          (when (/= (logand f 8) 0)
            (let ((r (aref s pos)))
              (setq pos (1+ pos))
              (while (and (> r 0) (< i points))
                (aset flags i f)
                (setq i (1+ i) r (1- r)))))))
      (dolist (axis (list (list xs 2 16) (list ys 4 32)))
        (let ((v (nth 0 axis)) (short (nth 1 axis)) (same (nth 2 axis))
              (value 0) (k 0))
          (while (< k points)
            (let ((f (aref flags k)))
              (cond ((/= (logand f short) 0)
                     (setq value (if (/= (logand f same) 0)
                                     (+ value (aref s pos))
                                   (- value (aref s pos))))
                     (setq pos (1+ pos)))
                    ((= (logand f same) 0)
                     (setq value (+ value (nl-canvas--s16 s pos)) pos (+ pos 2))))
              (aset v k value))
            (setq k (1+ k)))))
      (let ((first 0) (result nil))
        (dotimes (c n)
          (let ((contour (nl-canvas--quad-contour flags xs ys first (aref ends c))))
            (when contour (push contour result)))
          (setq first (1+ (aref ends c))))
        (nreverse result)))))

(defun nl-canvas--quad-contour (flags xs ys first last)
  "Turn the points FIRST..LAST into a contour; off-curve points are controls."
  (let ((n (1+ (- last first))))
    (when (> n 1)
      (let* ((on (lambda (i) (/= (logand (aref flags i) 1) 0)))
             (k first)
             sx sy (from 0) (count n) (segs nil) (ctrl nil))
        (while (and (<= k last) (not (funcall on k)))
          (setq k (1+ k)))
        (if (<= k last)
            (setq sx (aref xs k) sy (aref ys k) from (1+ (- k first)) count (1- n))
          ;; No point on the curve: start between the first two controls.
          (setq sx (/ (+ (aref xs first) (aref xs (1+ first))) 2.0)
                sy (/ (+ (aref ys first) (aref ys (1+ first))) 2.0)
                from 1 count n))
        (dotimes (j count)
          (let* ((i (+ first (% (+ from j) n)))
                 (x (aref xs i))
                 (y (aref ys i)))
            (if (funcall on i)
                (progn
                  (push (if ctrl (vector (car ctrl) (cdr ctrl) x y) (vector x y)) segs)
                  (setq ctrl nil))
              (when ctrl
                (push (vector (car ctrl) (cdr ctrl)
                              (/ (+ (car ctrl) x) 2.0) (/ (+ (cdr ctrl) y) 2.0))
                      segs))
              (setq ctrl (cons x y)))))
        (push (if ctrl (vector (car ctrl) (cdr ctrl) sx sy) (vector sx sy)) segs)
        (cons (vector sx sy) (nreverse segs))))))

;;; CFF

;; OFFSET is the start of the CFF table; CHARSTRINGS and GSUBRS are INDEX
;; records; SUBRS holds one (LOCAL-INDEX) per Private DICT, FDSELECT the table
;; choosing among them.
(cl-defstruct (nl-canvas--cff (:constructor nl-canvas--cff-make) (:copier nil))
  charstrings gsubrs privates fdselect)

(cl-defstruct (nl-canvas--index (:constructor nl-canvas--index-make) (:copier nil))
  count offsets data end cache)

(defun nl-canvas--cff-index (font pos)
  "Read the INDEX at POS of the CFF table: offsets now, data later."
  (let* ((head (nl-canvas--table font "CFF " pos 2))
         (count (nl-canvas--u16 head 0)))
    (if (= count 0)
        (nl-canvas--index-make :count 0 :end (+ pos 2))
      (let* ((size (nl-canvas--u8 (nl-canvas--table font "CFF " (+ pos 2) 1) 0))
             (n (* (1+ count) size))
             (offsets (and (<= 1 size 4) (nl-canvas--table font "CFF " (+ pos 3) n))))
        (unless offsets (nl-canvas--error 'font "bad CFF INDEX"))
        (let* ((v (make-vector (1+ count) 0))
               (data (+ pos 3 n -1))
               (i 0))
          (while (<= i count)
            (let ((x 0))
              (dotimes (k size)
                (setq x (+ (* x 256) (aref offsets (+ (* i size) k)))))
              (aset v i x))
            (setq i (1+ i)))
          (nl-canvas--index-make :count count :offsets v :data data
                                 :end (+ data (aref v count))
                                 :cache (make-hash-table :test 'eql)))))))

(defun nl-canvas--index-item (font index i)
  "Return item I of INDEX as a unibyte string."
  (unless (< -1 i (nl-canvas--index-count index))
    (nl-canvas--error 'font "CFF index out of range"))
  (let ((a (aref (nl-canvas--index-offsets index) i))
        (b (aref (nl-canvas--index-offsets index) (1+ i))))
    (nl-canvas--table font "CFF " (+ (nl-canvas--index-data index) a) (- b a))))

(defun nl-canvas--index-cached (font index i)
  (or (gethash i (nl-canvas--index-cache index))
      (puthash i (nl-canvas--index-item font index i) (nl-canvas--index-cache index))))

(defun nl-canvas--cff-dict (s)
  "Return an alist (OPERATOR . OPERANDS) of the DICT in S."
  (let ((i 0) (n (length s)) (stack nil) (result nil))
    (while (< i n)
      (let ((b (aref s i)))
        (cond
         ((<= b 21)
          (let ((op b))
            (when (= b 12)
              (setq i (1+ i) op (+ 1200 (aref s i))))
            (push (cons op (nreverse stack)) result)
            (setq stack nil i (1+ i))))
         ((= b 30)
          ;; A real number: only its end matters here.
          (setq i (1+ i))
          (while (let ((x (aref s i)))
                   (setq i (1+ i))
                   (not (or (= (logand x 15) 15) (= (ash x -4) 15)))))
          (push 0 stack))
         (t
          (cond ((= b 28) (push (nl-canvas--s16 s (1+ i)) stack) (setq i (+ i 3)))
                ((= b 29)
                 (let ((v (nl-canvas--u32b s (1+ i))))
                   (push (if (>= v #x80000000) (- v #x100000000) v) stack))
                 (setq i (+ i 5)))
                ((<= 32 b 246) (push (- b 139) stack) (setq i (1+ i)))
                ((<= 247 b 250) (push (+ (* (- b 247) 256) (aref s (1+ i)) 108) stack)
                 (setq i (+ i 2)))
                ((<= 251 b 254) (push (- (* (- 251 b) 256) (aref s (1+ i)) 108) stack)
                 (setq i (+ i 2)))
                (t (nl-canvas--error 'font "bad CFF DICT")))))))
    result))

(defun nl-canvas--cff-private (font dict)
  "Return the local subroutine INDEX named by the Private entry of DICT."
  (let ((private (cdr (assq 18 dict))))
    (when private
      (let* ((size (nth 0 private))
             (at (nth 1 private))
             (subrs (cadr (assq 19 (nl-canvas--cff-dict
                                    (nl-canvas--table font "CFF " at size))))))
        (when subrs
          (nl-canvas--cff-index font (+ at subrs)))))))

(defun nl-canvas--cff-load (font)
  (let* ((head (nl-canvas--table font "CFF " 0 4))
         (names (nl-canvas--cff-index font (nl-canvas--u8 head 2)))
         (tops (nl-canvas--cff-index font (nl-canvas--index-end names)))
         (strings (nl-canvas--cff-index font (nl-canvas--index-end tops)))
         (gsubrs (nl-canvas--cff-index font (nl-canvas--index-end strings)))
         (top (nl-canvas--cff-dict (nl-canvas--index-item font tops 0)))
         (cs (cadr (assq 17 top)))
         (fdarray (cadr (assq 1236 top)))
         (fdselect (cadr (assq 1237 top)))
         (type (cadr (assq 1206 top))))
    (unless (and cs (or (null type) (= type 2)))
      (nl-canvas--error 'font "unsupported CFF charstrings"))
    (nl-canvas--cff-make
     :charstrings (nl-canvas--cff-index font cs)
     :gsubrs gsubrs
     :fdselect (and fdselect (nl-canvas--read-fdselect font fdselect))
     :privates
     (if fdarray
         (let* ((index (nl-canvas--cff-index font fdarray))
                (v (make-vector (nl-canvas--index-count index) nil)))
           (dotimes (i (length v))
             (aset v i (nl-canvas--cff-private
                        font (nl-canvas--cff-dict (nl-canvas--index-item font index i)))))
           v)
       (vector (nl-canvas--cff-private font top))))))

(defun nl-canvas--read-fdselect (font pos)
  "Return (FORMAT . DATA) of the FDSelect table at POS."
  (let ((format (nl-canvas--u8 (nl-canvas--table font "CFF " pos 1) 0)))
    (cond ((= format 0)
           (cons 0 (nl-canvas--table font "CFF " (1+ pos) (nl-canvas--font-glyphs font))))
          ((= format 3)
           (let ((n (nl-canvas--u16 (nl-canvas--table font "CFF " (1+ pos) 2) 0)))
             (cons 3 (nl-canvas--table font "CFF " (+ pos 3) (+ 2 (* 3 n))))))
          (t (nl-canvas--error 'font "unsupported FDSelect")))))

(defun nl-canvas--cff-fd (cff gid)
  (let ((fds (nl-canvas--cff-fdselect cff)))
    (cond ((null fds) 0)
          ((= (car fds) 0) (aref (cdr fds) gid))
          (t (let ((s (cdr fds)) (o 0) (fd 0))
               (while (and (< (+ o 4) (length s)) (>= gid (nl-canvas--u16 s o)))
                 (setq fd (aref s (+ o 2)) o (+ o 3)))
               fd)))))

(defun nl-canvas--bias (index)
  (let ((n (if index (nl-canvas--index-count index) 0)))
    (cond ((< n 1240) 107) ((< n 33900) 1131) (t 32768))))

;; State of one charstring run.
(cl-defstruct (nl-canvas--t2 (:constructor nl-canvas--t2-make) (:copier nil))
  (stack (make-vector 96 0)) (top 0) (x 0) (y 0) (stems 0) width-seen
  contour contours (budget 100000) done)

(defun nl-canvas--t2-close (st)
  (let ((contour (nl-canvas--t2-contour st)))
    (when (cdr contour)
      (push (nreverse contour) (nl-canvas--t2-contours st))))
  (setf (nl-canvas--t2-contour st) nil))

(defun nl-canvas--t2-move (st dx dy)
  (nl-canvas--t2-close st)
  (cl-incf (nl-canvas--t2-x st) dx)
  (cl-incf (nl-canvas--t2-y st) dy)
  (setf (nl-canvas--t2-contour st)
        (list (vector (nl-canvas--t2-x st) (nl-canvas--t2-y st)))))

(defun nl-canvas--t2-line (st dx dy)
  (cl-incf (nl-canvas--t2-x st) dx)
  (cl-incf (nl-canvas--t2-y st) dy)
  (push (vector (nl-canvas--t2-x st) (nl-canvas--t2-y st)) (nl-canvas--t2-contour st)))

(defun nl-canvas--t2-curve (st dxa dya dxb dyb dxc dyc)
  (let* ((ax (+ (nl-canvas--t2-x st) dxa))
         (ay (+ (nl-canvas--t2-y st) dya))
         (bx (+ ax dxb))
         (by (+ ay dyb))
         (cx (+ bx dxc))
         (cy (+ by dyc)))
    (setf (nl-canvas--t2-x st) cx)
    (setf (nl-canvas--t2-y st) cy)
    (push (vector ax ay bx by cx cy) (nl-canvas--t2-contour st))))

(defun nl-canvas--t2-width (st expected)
  "Drop the leading width operand of the first stack clearing operator."
  (unless (nl-canvas--t2-width-seen st)
    (setf (nl-canvas--t2-width-seen st) t)
    (let ((n (nl-canvas--t2-top st)))
      (when (if (eq expected 'even) (= (% n 2) 1) (> n expected))
        (let ((s (nl-canvas--t2-stack st)) (i 1))
          (while (< i n)
            (aset s (1- i) (aref s i))
            (setq i (1+ i))))
        (setf (nl-canvas--t2-top st) (1- n))))))

(defun nl-canvas--t2-run (font cff st code local depth)
  "Interpret the Type 2 charstring CODE."
  (when (> depth 10)
    (nl-canvas--error 'font "charstring calls nest too deep"))
  (let ((i 0)
        (n (length code))
        (s (nl-canvas--t2-stack st)))
    (while (and (< i n) (not (nl-canvas--t2-done st)))
      (when (< (cl-decf (nl-canvas--t2-budget st)) 0)
        (nl-canvas--error 'font "charstring too long"))
      (let ((b (aref code i)))
        (setq i (1+ i))
        (if (or (>= b 32) (= b 28))
            (let ((v (cond ((= b 28)
                            (prog1 (nl-canvas--s16 code i) (setq i (+ i 2))))
                           ((<= b 246) (- b 139))
                           ((<= b 250)
                            (prog1 (+ (* (- b 247) 256) (aref code i) 108) (setq i (1+ i))))
                           ((<= b 254)
                            (prog1 (- (* (- 251 b) 256) (aref code i) 108) (setq i (1+ i))))
                           (t (let ((u (nl-canvas--u32b code i)))
                                (setq i (+ i 4))
                                (/ (if (>= u #x80000000) (- u #x100000000) u) 65536.0)))))
                  (top (nl-canvas--t2-top st)))
              (when (>= top 96)
                (nl-canvas--error 'font "charstring stack overflow"))
              (aset s top v)
              (setf (nl-canvas--t2-top st) (1+ top)))
          (cond
           ((or (= b 1) (= b 3) (= b 18) (= b 23)) ; stems
            (nl-canvas--t2-width st 'even)
            (cl-incf (nl-canvas--t2-stems st) (/ (nl-canvas--t2-top st) 2))
            (setf (nl-canvas--t2-top st) 0))
           ((or (= b 19) (= b 20)) ; hintmask, cntrmask
            (nl-canvas--t2-width st 'even)
            (cl-incf (nl-canvas--t2-stems st) (/ (nl-canvas--t2-top st) 2))
            (setf (nl-canvas--t2-top st) 0)
            (setq i (+ i (/ (+ (nl-canvas--t2-stems st) 7) 8))))
           ((= b 21)
            (nl-canvas--t2-width st 2)
            (nl-canvas--t2-move st (aref s 0) (aref s 1))
            (setf (nl-canvas--t2-top st) 0))
           ((or (= b 22) (= b 4))
            (nl-canvas--t2-width st 1)
            (if (= b 22)
                (nl-canvas--t2-move st (aref s 0) 0)
              (nl-canvas--t2-move st 0 (aref s 0)))
            (setf (nl-canvas--t2-top st) 0))
           ((= b 14)
            (nl-canvas--t2-width st 0)
            (nl-canvas--t2-close st)
            (setf (nl-canvas--t2-done st) t))
           ((= b 10)
            (let ((top (1- (nl-canvas--t2-top st))))
              (when (or (< top 0) (null local))
                (nl-canvas--error 'font "bad callsubr"))
              (setf (nl-canvas--t2-top st) top)
              (nl-canvas--t2-run font cff st
                                 (nl-canvas--index-cached
                                  font local (+ (truncate (aref s top)) (nl-canvas--bias local)))
                                 local (1+ depth))))
           ((= b 29)
            (let ((top (1- (nl-canvas--t2-top st)))
                  (g (nl-canvas--cff-gsubrs cff)))
              (when (< top 0) (nl-canvas--error 'font "bad callgsubr"))
              (setf (nl-canvas--t2-top st) top)
              (nl-canvas--t2-run font cff st
                                 (nl-canvas--index-cached
                                  font g (+ (truncate (aref s top)) (nl-canvas--bias g)))
                                 local (1+ depth))))
           ((= b 11) (setq i n))
           (t
            (let ((top (nl-canvas--t2-top st)))
              (if (= b 12)
                  (progn
                    (nl-canvas--t2-flex st (aref code i))
                    (setq i (1+ i)))
                (nl-canvas--t2-path st b top))
              (setf (nl-canvas--t2-top st) 0))))))))) 

(defun nl-canvas--t2-path (st op top)
  (let ((s (nl-canvas--t2-stack st))
        (k 0))
    (cond
     ((= op 5)
      (while (< (1+ k) top)
        (nl-canvas--t2-line st (aref s k) (aref s (1+ k)))
        (setq k (+ k 2))))
     ((or (= op 6) (= op 7))
      (let ((horizontal (= op 6)))
        (while (< k top)
          (if horizontal
              (nl-canvas--t2-line st (aref s k) 0)
            (nl-canvas--t2-line st 0 (aref s k)))
          (setq horizontal (not horizontal) k (1+ k)))))
     ((or (= op 8) (= op 24))
      (let ((end (if (= op 24) (- top 2) top)))
        (while (<= (+ k 6) end)
          (nl-canvas--t2-curve st (aref s k) (aref s (+ k 1)) (aref s (+ k 2))
                               (aref s (+ k 3)) (aref s (+ k 4)) (aref s (+ k 5)))
          (setq k (+ k 6)))
        (when (and (= op 24) (<= (+ k 2) top))
          (nl-canvas--t2-line st (aref s k) (aref s (1+ k))))))
     ((= op 25)
      (while (<= (+ k 2) (- top 6))
        (nl-canvas--t2-line st (aref s k) (aref s (1+ k)))
        (setq k (+ k 2)))
      (when (<= (+ k 6) top)
        (nl-canvas--t2-curve st (aref s k) (aref s (+ k 1)) (aref s (+ k 2))
                             (aref s (+ k 3)) (aref s (+ k 4)) (aref s (+ k 5)))))
     ((= op 26) ; vvcurveto
      (let ((dx1 0))
        (when (= (% top 4) 1)
          (setq dx1 (aref s 0) k 1))
        (while (<= (+ k 4) top)
          (nl-canvas--t2-curve st dx1 (aref s k) (aref s (+ k 1)) (aref s (+ k 2))
                               0 (aref s (+ k 3)))
          (setq dx1 0 k (+ k 4)))))
     ((= op 27) ; hhcurveto
      (let ((dy1 0))
        (when (= (% top 4) 1)
          (setq dy1 (aref s 0) k 1))
        (while (<= (+ k 4) top)
          (nl-canvas--t2-curve st (aref s k) dy1 (aref s (+ k 1)) (aref s (+ k 2))
                               (aref s (+ k 3)) 0)
          (setq dy1 0 k (+ k 4)))))
     ((or (= op 30) (= op 31)) ; vhcurveto, hvcurveto
      (let ((horizontal (= op 31)))
        (while (<= (+ k 4) top)
          (let ((last (if (= (- top k) 5) (aref s (+ k 4)) 0)))
            (if horizontal
                (nl-canvas--t2-curve st (aref s k) 0 (aref s (+ k 1)) (aref s (+ k 2))
                                     last (aref s (+ k 3)))
              (nl-canvas--t2-curve st 0 (aref s k) (aref s (+ k 1)) (aref s (+ k 2))
                                   (aref s (+ k 3)) last)))
          (setq horizontal (not horizontal) k (+ k 4)))))
     (t (nl-canvas--error 'font "unsupported charstring operator %d" op)))))

(defun nl-canvas--t2-flex (st op)
  (let* ((s (nl-canvas--t2-stack st))
         (a (lambda (i) (aref s i))))
    (cond
     ((= op 35)
      (nl-canvas--t2-curve st (funcall a 0) (funcall a 1) (funcall a 2) (funcall a 3)
                           (funcall a 4) (funcall a 5))
      (nl-canvas--t2-curve st (funcall a 6) (funcall a 7) (funcall a 8) (funcall a 9)
                           (funcall a 10) (funcall a 11)))
     ((= op 34)
      (nl-canvas--t2-curve st (funcall a 0) 0 (funcall a 1) (funcall a 2) (funcall a 3) 0)
      (nl-canvas--t2-curve st (funcall a 4) 0 (funcall a 5) (- (funcall a 2)) (funcall a 6) 0))
     ((= op 36)
      (nl-canvas--t2-curve st (funcall a 0) (funcall a 1) (funcall a 2) (funcall a 3)
                           (funcall a 4) 0)
      (nl-canvas--t2-curve st (funcall a 5) 0 (funcall a 6) (funcall a 7) (funcall a 8)
                           (- (+ (funcall a 1) (funcall a 3) (funcall a 7)))))
     ((= op 37)
      (let ((dx (+ (funcall a 0) (funcall a 2) (funcall a 4) (funcall a 6) (funcall a 8)))
            (dy (+ (funcall a 1) (funcall a 3) (funcall a 5) (funcall a 7) (funcall a 9))))
        (nl-canvas--t2-curve st (funcall a 0) (funcall a 1) (funcall a 2) (funcall a 3)
                             (funcall a 4) (funcall a 5))
        (nl-canvas--t2-curve st (funcall a 6) (funcall a 7) (funcall a 8) (funcall a 9)
                             (if (> (abs dx) (abs dy)) (funcall a 10) (- dx))
                             (if (> (abs dx) (abs dy)) (- dy) (funcall a 10)))))
     (t (nl-canvas--error 'font "unsupported charstring operator 12 %d" op)))))

(defun nl-canvas--cff-outline (font gid)
  (let* ((cff (nl-canvas--font-cff font))
         (st (nl-canvas--t2-make))
         (local (aref (nl-canvas--cff-privates cff) (nl-canvas--cff-fd cff gid))))
    (nl-canvas--t2-run font cff st
                       (nl-canvas--index-item font (nl-canvas--cff-charstrings cff) gid)
                       local 0)
    (nl-canvas--t2-close st)
    (nreverse (nl-canvas--t2-contours st))))

;;; Finding fonts

(defconst nl-canvas--font-names
  '((latin "DejaVuSans.ttf" "LiberationSans-Regular.ttf" "arial.ttf" "segoeui.ttf"
           "NotoSans-Regular.ttf" "calibri.ttf")
    (japanese "NotoSansCJK-Regular.ttc" "NotoSansJP-Regular.otf" "NotoSansJP-Regular.ttf"
              "YuGothR.ttc" "YuGothM.ttc" "meiryo.ttc" "msgothic.ttc"
              "BIZ-UDGothicR.ttc" "ipaexg.ttf" "ipag.ttf" "fonts-japanese-gothic.ttf"
              "NotoSansJP-VF.ttf")))

(defun nl-canvas-font-directories ()
  "Return the existing font directories of this system."
  (let ((windir (or (getenv "SystemRoot") (getenv "windir") (getenv "WINDIR")))
        (local (getenv "LOCALAPPDATA"))
        (home (getenv "HOME")))
    ;; `cl-remove-if-not' is missing from NeLisp on Windows.
    (delq
     nil
     (mapcar
      (lambda (dir) (and dir (file-directory-p dir) dir))
      (list (and home (concat home "/.fonts"))
            (and home (concat home "/.local/share/fonts"))
            "/usr/local/share/fonts"
            "/usr/share/fonts"
            (and windir (concat windir "/Fonts"))
            (and local (concat local "/Microsoft/Windows/Fonts")))))))

(defun nl-canvas--walk-fonts (dir depth found)
  "Record the font files under DIR in the table FOUND (lower-case name to path)."
  (dolist (name (condition-case nil (directory-files dir) (error nil)))
    (unless (member name '("." ".."))
      (let ((path (concat (file-name-as-directory dir) name)))
        ;; Asking the system about each of hundreds of files is slow on Windows.
        (cond ((string-match-p "\\.[^.]*\\'" name)
               (unless (gethash (downcase name) found)
                 (puthash (downcase name) path found)))
              ((and (< depth 4) (file-directory-p path))
               (nl-canvas--walk-fonts path (1+ depth) found)))))))

(defun nl-canvas--font-directly (names directories)
  "Return the first of NAMES that lies directly in one of DIRECTORIES."
  (let ((found nil))
    (dolist (name names)
      (dolist (dir directories)
        (let ((path (concat (file-name-as-directory dir) name)))
          (when (and (not found) (file-exists-p path))
            (setq found path)))))
    found))

(defun nl-canvas-find-font (kind &optional directories)
  "Return a font file for KIND (`latin' or `japanese'), or nil.
DIRECTORIES defaults to `nl-canvas-font-directories'."
  (let ((found (make-hash-table :test 'equal))
        (names (cdr (assq kind nl-canvas--font-names)))
        (directories (or directories (nl-canvas-font-directories))))
    (unless names
      (nl-canvas--error 'bad-argument "unknown font kind %S" kind))
    ;; The variable font draws its thinnest instance here, so it is only a
    ;; last resort and never taken by the shortcut.
    (or (nl-canvas--font-directly (remove "NotoSansJP-VF.ttf" names) directories)
        (progn
          (dolist (dir directories)
            (nl-canvas--walk-fonts dir 0 found))
          (cl-some (lambda (name) (gethash (downcase name) found)) names)))))

(provide 'nl-canvas-font)
;;; nl-canvas-font.el ends here
