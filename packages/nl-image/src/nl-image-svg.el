;;; nl-image-svg.el --- An SVG subset drawn with nl-canvas  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; What icons and charts use: paths and basic shapes, groups, transforms,
;; viewBox, fill and stroke with opacity, linear and radial gradients,
;; clipPath, use and symbol, text, and style sheets with element, class and
;; id selectors.  Scripts, event attributes, references outside the document
;; and entity declarations are refused.  Masks, filters, patterns and markers
;; are not drawn; gradients are padded whatever their spreadMethod.

;;; Code:

(require 'nl-image-common)
(require 'nl-image-xml)
(require 'nl-image-svg-path)
(require 'nl-image-svg-colors)
(require 'nl-canvas)

(defvar nl-image-svg-fonts nil
  "Font files for SVG text, tried in turn; nil means the fonts of nl-canvas.")

(defconst nl-image-svg--max-elements 20000
  "Largest number of elements drawn, counting each use.")

(defconst nl-image-svg--inherited
  '("fill" "stroke" "stroke-width" "fill-rule" "fill-opacity" "stroke-opacity"
    "stroke-linecap" "stroke-linejoin" "stroke-miterlimit" "stroke-dasharray"
    "stroke-dashoffset" "font-size" "font-family" "text-anchor" "color"
    "visibility" "clip-rule"))

(defconst nl-image-svg--own '("opacity" "display" "clip-path" "stop-color" "stop-opacity"))

;; WIDTH and HEIGHT of the picture, VW and VH of the current viewport in user
;; units, IDS maps ids to nodes, RULES is the style sheet.
(cl-defstruct (nl-image-svg--doc (:constructor nl-image-svg--make-doc) (:copier nil))
  width height vw vh ids rules (elements 0))

(defun nl-image-svg--attr (node name)
  (cdr (assoc name (cadr node))))

(defun nl-image-svg--href (node)
  "Return the id NODE refers to, or nil; refuse references outside."
  (let ((href (or (nl-image-svg--attr node "href") (nl-image-svg--attr node "xlink:href"))))
    (when (and href (> (length href) 0))
      (unless (= (aref href 0) ?#)
        (nl-image--error 'unsupported "external reference"))
      (substring href 1))))

(defun nl-image-svg--check-urls (value)
  "Refuse a url() in VALUE that leaves the document."
  (let ((start 0))
    (while (string-match "url[ \t\r\n]*([ \t\r\n]*['\"]?\\(.\\)" value start)
      (unless (equal (match-string 1 value) "#")
        (nl-image--error 'unsupported "external reference"))
      (setq start (match-end 0)))))

(defun nl-image-svg--declarations (text)
  "Return the alist of the CSS declarations in TEXT."
  (nl-image-svg--check-urls text)
  (let ((result nil))
    (dolist (d (split-string text ";" t))
      (when (string-match "\\`[ \t\r\n]*\\([-a-zA-Z]+\\)[ \t\r\n]*:[ \t\r\n]*\\([^!]*\\)" d)
        (let ((name (downcase (match-string 1 d)))
              (value (string-trim (match-string 2 d))))
          (push (cons name value) result))))
    (nreverse result)))

(defun nl-image-svg--sheet (text)
  "Return the rules (TAG CLASS ID SPECIFICITY . DECLARATIONS) of the sheet TEXT."
  (when (> (length text) 100000)
    (nl-image--error 'limit "style sheet too large"))
  (nl-image--spend (* 4 (length text)))
  (let ((rules nil)
        (start 0)
        (count 0))
    (setq text (replace-regexp-in-string "/\\*\\(?:[^*]\\|\\*+[^*/]\\)*\\*+/" " " text))
    (when (string-match-p "@import" text)
      (nl-image--error 'unsupported "external reference"))
    (nl-image-svg--check-urls text)
    (while (string-match "\\([^{}]*\\){\\([^{}]*\\)}" text start)
      (setq start (match-end 0))
      (let ((selectors (match-string 1 text))
            (declarations (nl-image-svg--declarations (match-string 2 text))))
        (dolist (selector (split-string selectors "," t))
          (setq selector (string-trim selector)
                count (1+ count))
          (when (> count 1000)
            (nl-image--error 'limit "too many style rules"))
          (when (string-match "\\`\\(\\*\\|[a-zA-Z][-a-zA-Z0-9]*\\)?\\([.#][-_a-zA-Z0-9]+\\)?\\'"
                              selector)
            (let* ((tag (match-string 1 selector))
                   (tag (and tag (not (equal tag "*")) tag))
                   (rest (match-string 2 selector))
                   (class (and rest (= (aref rest 0) ?.) (substring rest 1)))
                   (id (and rest (= (aref rest 0) ?#) (substring rest 1))))
              (push (cons (list tag class id (+ (if id 100 0) (if class 10 0) (if tag 1 0)))
                          declarations)
                    rules))))))
    ;; Stable sort: later rules win among equals.
    (sort (nreverse rules) (lambda (a b) (< (nth 3 (car a)) (nth 3 (car b)))))))

(defun nl-image-svg--style (doc node parent)
  "Return the style of NODE, an alist, given the style PARENT."
  (let ((own nil)
        (tag (car node))
        (classes (let ((c (nl-image-svg--attr node "class")))
                   (and c (split-string c "[ \t\r\n]+" t))))
        (id (nl-image-svg--attr node "id")))
    ;; Later entries win: attributes, then the sheet, then the style attribute.
    (dolist (a (cadr node))
      (when (or (member (car a) nl-image-svg--inherited) (member (car a) nl-image-svg--own))
        (nl-image-svg--check-urls (cdr a))
        (push a own)))
    (dolist (rule (nl-image-svg--doc-rules doc))
      (let ((sel (car rule)))
        (nl-image--spend 1)
        (when (and (or (not (nth 0 sel)) (equal (nth 0 sel) tag))
                   (or (not (nth 1 sel)) (member (nth 1 sel) classes))
                   (or (not (nth 2 sel)) (equal (nth 2 sel) id)))
          (dolist (d (cdr rule))
            (push d own)))))
    (let ((inline (nl-image-svg--attr node "style")))
      (when inline
        (dolist (d (nl-image-svg--declarations inline))
          (push d own))))
    (let ((result nil))
      (dolist (d own)
        (unless (assoc (car d) result)
          (if (equal (cdr d) "inherit")
              (let ((up (assoc (car d) parent)))
                (when up (push up result)))
            (push d result))))
      (dolist (d parent)
        (when (and (member (car d) nl-image-svg--inherited) (not (assoc (car d) result)))
          (push d result)))
      result)))

(defun nl-image-svg--get (style name)
  (cdr (assoc name style)))

(defun nl-image-svg--length (text whole &optional default)
  "Return the length TEXT in user units; percentages are of WHOLE."
  (if (and text (string-match (concat "\\`[ \t\r\n]*\\(" nl-image-svg--number-regexp
                                      "\\)\\([a-z%]*\\)")
                              text))
      (let ((v (nl-image-svg--to-number (match-string 1 text)))
            (unit (match-string 2 text)))
        (nl-image-svg--clamp
         (cond ((equal unit "%") (* v (/ whole 100.0)))
               ((equal unit "pt") (* v (/ 96.0 72)))
               ((equal unit "pc") (* v 16.0))
               ((equal unit "mm") (* v (/ 96.0 25.4)))
               ((equal unit "cm") (* v (/ 96.0 2.54)))
               ((equal unit "in") (* v 96.0))
               ((member unit '("em" "rem")) (* v 16.0))
               (t v))))
    default))

(defun nl-image-svg--opacity (text)
  (let ((v (if text (or (nl-image-svg--length text 1.0) 1.0) 1.0)))
    (max 0.0 (min 1.0 v))))

(defun nl-image-svg--color (text style)
  "Return the colour TEXT as #xRRGGBBAA, or nil when it names none."
  (let ((s (downcase (string-trim text))))
    (cond
     ((equal s "currentcolor")
      (let ((c (nl-image-svg--get style "color")))
        (if (and c (not (equal (downcase c) "currentcolor")))
            (nl-image-svg--color c style)
          #x000000ff)))
     ((equal s "transparent") 0)
     ((string-match "\\`#\\([0-9a-f]+\\)\\'" s)
      (let* ((h (match-string 1 s))
             (n (length h)))
        (cond ((memq n '(3 4))
               (let ((v 0))
                 (dotimes (i n)
                   (let ((d (string-to-number (substring h i (1+ i)) 16)))
                     (setq v (+ (* v 256) (* d 17)))))
                 (if (= n 3) (+ (* v 256) 255) v)))
              ((= n 6) (+ (* (string-to-number h 16) 256) 255))
              ((= n 8) (string-to-number h 16)))))
     ((string-match "\\`rgba?[ \t]*(\\([^)]*\\))" s)
      (let ((parts (split-string (match-string 1 s) "[ \t,/]+" t)))
        (when (memq (length parts) '(3 4))
          (let ((v 0))
            (dotimes (i 3)
              (let ((c (nl-image-svg--length (nth i parts) 255.0 0.0)))
                (setq v (+ (* v 256) (max 0 (min 255 (round c)))))))
            (+ (* v 256)
               (if (nth 3 parts)
                   (round (* 255 (nl-image-svg--opacity (nth 3 parts))))
                 255))))))
     (t (cdr (assoc s nl-image-svg--colors))))))

(defun nl-image-svg--css-color (rgba alpha)
  "Return the colour RGBA with its alpha scaled by ALPHA, as a canvas string."
  (format "#%06x%02x" (ash rgba -8) (max 0 (min 255 (round (* alpha (logand rgba 255)))))))

;;; Gradients

(defun nl-image-svg--gradient-chain (doc node)
  "Return NODE and the gradients it inherits from."
  (let ((chain (list node))
        (seen 0)
        (next node))
    (while (and next (< seen 16))
      (let ((id (nl-image-svg--href next)))
        (setq next (and id (gethash id (nl-image-svg--doc-ids doc)))
              seen (1+ seen))
        (if (and next (member (car next) '("linearGradient" "radialGradient"))
                 (not (memq next chain)))
            (push next chain)
          (setq next nil))))
    (nreverse chain)))

(defun nl-image-svg--stops (doc chain)
  "Return the stops ((OFFSET . RGBA)...) of the gradient CHAIN."
  (let ((stops nil)
        (count 0))
    (while (and chain (not stops))
      (let ((last 0.0)
            (inherited (nl-image-svg--style doc (car chain) nil)))
        (dolist (child (cddr (car chain)))
          (when (and (consp child) (equal (car child) "stop"))
            (let* ((style (nl-image-svg--style doc child inherited))
                   (offset (max last (min 1.0 (nl-image-svg--length
                                               (nl-image-svg--attr child "offset") 1.0 0.0))))
                   (color (or (nl-image-svg--color
                               (or (nl-image-svg--get style "stop-color") "black") style)
                              #x000000ff))
                   (alpha (nl-image-svg--opacity (nl-image-svg--get style "stop-opacity"))))
              (setq last offset
                    count (1+ count))
              (when (> count 200)
                (nl-image--error 'limit "too many gradient stops"))
              (push (cons offset (logior (logand color #xffffff00)
                                         (round (* alpha (logand color 255)))))
                    stops)))))
      (setq chain (cdr chain)))
    (nreverse stops)))

(defun nl-image-svg--gradient (doc node matrix bounds alpha)
  "Return (STYLE . MATRIX) to paint the gradient NODE, or nil for nothing.
MATRIX is the element's, BOUNDS its box and ALPHA the paint's opacity."
  (let* ((chain (nl-image-svg--gradient-chain doc node))
         (stops (nl-image-svg--stops doc chain))
         (attr (lambda (name)
                 (let ((c chain) (v nil))
                   (while (and c (not v))
                     (setq v (nl-image-svg--attr (car c) name)
                           c (cdr c)))
                   v)))
         (user (equal (funcall attr "gradientUnits") "userSpaceOnUse"))
         (vw (if user (nl-image-svg--doc-vw doc) 1.0))
         (vh (if user (nl-image-svg--doc-vh doc) 1.0))
         (diag (if user (/ (sqrt (+ (* vw vw) (* vh vh))) (sqrt 2.0)) 1.0))
         (coord (lambda (name default whole)
                  (nl-image-svg--length (or (funcall attr name) default) whole 0.0)))
         (m matrix))
    (unless user
      (if (and bounds (> (aref bounds 2) 0) (> (aref bounds 3) 0))
          (setq m (nl-image-svg--mul m (aref bounds 2) 0.0 0.0 (aref bounds 3)
                                     (aref bounds 0) (aref bounds 1)))
        (setq stops nil)))
    (setq m (nl-image-svg--transform m (funcall attr "gradientTransform")))
    (let* ((radial (equal (car node) "radialGradient"))
           (last (car (last stops)))
           (gradient
            (cond
             ((or (not stops) (not (cdr stops))) nil)
             (radial
              (let* ((cx (funcall coord "cx" "50%" vw))
                     (cy (funcall coord "cy" "50%" vh))
                     (r (funcall coord "r" "50%" diag))
                     (fx (if (funcall attr "fx") (funcall coord "fx" "0" vw) cx))
                     (fy (if (funcall attr "fy") (funcall coord "fy" "0" vh) cy)))
                (and (> r 0) (nl-canvas-create-radial-gradient fx fy 0 cx cy r))))
             (t
              (let ((x1 (funcall coord "x1" "0%" vw))
                    (y1 (funcall coord "y1" "0%" vh))
                    (x2 (funcall coord "x2" "100%" vw))
                    (y2 (funcall coord "y2" "0%" vh)))
                (and (or (/= x1 x2) (/= y1 y2))
                     (nl-canvas-create-linear-gradient x1 y1 x2 y2)))))))
      (cond
       (gradient
        (dolist (s stops)
          (nl-canvas-add-color-stop gradient (car s) (nl-image-svg--css-color (cdr s) alpha)))
        (cons gradient m))
       ;; One stop, or a gradient of no length, paints the last colour.
       (stops (cons (nl-image-svg--css-color (cdr last) alpha) matrix))))))

(defun nl-image-svg--paint (doc style name matrix bounds)
  "Return (STYLE . MATRIX) for the paint NAME, \"fill\" or \"stroke\", or nil."
  (let ((text (or (nl-image-svg--get style name) (if (equal name "fill") "black" "none")))
        (alpha (nl-image-svg--opacity (nl-image-svg--get style (concat name "-opacity"))))
        (done nil)
        (result nil))
    (when (string-match "\\`url([ \t]*['\"]?#\\([^)'\" \t]+\\)['\"]?[ \t]*)[ \t]*" text)
      (let ((node (gethash (match-string 1 text) (nl-image-svg--doc-ids doc))))
        (setq text (substring text (match-end 0)))
        (when (and node (member (car node) '("linearGradient" "radialGradient")))
          (setq done t
                result (nl-image-svg--gradient doc node matrix bounds alpha)))))
    (unless done
      (let ((color (and (not (equal text "none")) (not (equal text ""))
                        (nl-image-svg--color text style))))
        (when color
          (setq result (cons (nl-image-svg--css-color color alpha) matrix)))))
    result))

;;; Drawing

(defun nl-image-svg--set-matrix (canvas m)
  (nl-canvas-set-transform canvas (aref m 0) (aref m 1) (aref m 2) (aref m 3)
                           (aref m 4) (aref m 5)))

(defun nl-image-svg--cost (doc segments matrix width)
  "Spend the work of painting SEGMENTS under MATRIX with a pen WIDTH wide."
  (let ((bounds (nl-image-svg--bounds segments)))
    (when bounds
      (let* ((sx (+ (abs (aref matrix 0)) (abs (aref matrix 2))))
             (sy (+ (abs (aref matrix 1)) (abs (aref matrix 3))))
             (w (min (* (+ (aref bounds 2) width) sx) (nl-image-svg--doc-width doc)))
             (h (min (* (+ (aref bounds 3) width) sy) (nl-image-svg--doc-height doc)))
             (size (* (max sx sy) (+ (aref bounds 2) (aref bounds 3))))
             (points (* (length segments) (min 500 (max 1 (ceiling (sqrt (min size 1e9)))))))
             (rows (ash (ceiling h) -4)))
        (nl-image--spend (+ 100 (ceiling (* w h)) (* points (+ 4 rows))))))))

(defun nl-image-svg--trace (canvas segments)
  "Make SEGMENTS the current path of CANVAS."
  (nl-canvas-begin-path canvas)
  (dolist (s segments)
    (pcase (car s)
      ('M (nl-canvas-move-to canvas (nth 1 s) (nth 2 s)))
      ('L (nl-canvas-line-to canvas (nth 1 s) (nth 2 s)))
      ('C (apply #'nl-canvas-bezier-curve-to canvas (cdr s)))
      ('Z (nl-canvas-close-path canvas)))))

(defun nl-image-svg--stroke-setup (doc canvas style)
  "Set the pen of CANVAS from STYLE.  Return the line width."
  (let* ((diag (/ (sqrt (+ (expt (nl-image-svg--doc-vw doc) 2.0)
                           (expt (nl-image-svg--doc-vh doc) 2.0)))
                  (sqrt 2.0)))
         (width (nl-image-svg--length (nl-image-svg--get style "stroke-width") diag 1.0))
         (cap (nl-image-svg--get style "stroke-linecap"))
         (join (nl-image-svg--get style "stroke-linejoin"))
         (miter (nl-image-svg--length (nl-image-svg--get style "stroke-miterlimit") 1.0 4.0))
         (dash (nl-image-svg--get style "stroke-dasharray")))
    (when (> width 0)
      (nl-canvas-set-line-width canvas width))
    (nl-canvas-set-line-cap canvas (cond ((equal cap "round") 'round)
                                         ((equal cap "square") 'square)
                                         (t 'butt)))
    (nl-canvas-set-line-join canvas (cond ((equal join "round") 'round)
                                          ((equal join "bevel") 'bevel)
                                          (t 'miter)))
    (nl-canvas-set-miter-limit canvas (max 1.0 miter))
    (let ((values (and dash (not (equal dash "none")) (nl-image-svg--numbers dash))))
      (when (and values (not (cl-some (lambda (v) (< v 0)) values))
                 (> (apply #'+ values) 0.01))
        (when (> (length values) 64)
          (nl-image--error 'limit "dash list too long"))
        (nl-canvas-set-line-dash canvas values)
        (nl-canvas-set-line-dash-offset
         canvas (nl-image-svg--length (nl-image-svg--get style "stroke-dashoffset") diag 0.0))))
    width))

(defun nl-image-svg--draw-segments (doc canvas segments style matrix)
  "Fill and stroke SEGMENTS on CANVAS."
  (let ((bounds (nl-image-svg--bounds segments)))
    (when (and bounds (not (equal (nl-image-svg--get style "visibility") "hidden")))
      (let ((fill (nl-image-svg--paint doc style "fill" matrix bounds))
            (stroke (nl-image-svg--paint doc style "stroke" matrix bounds)))
        (when fill
          (nl-image-svg--cost doc segments matrix 0)
          (nl-canvas-save canvas)
          (nl-image-svg--set-matrix canvas matrix)
          (nl-image-svg--trace canvas segments)
          (nl-image-svg--set-matrix canvas (cdr fill))
          (nl-canvas-set-fill-style canvas (car fill))
          (nl-canvas-fill canvas (if (equal (nl-image-svg--get style "fill-rule") "evenodd")
                                     'evenodd
                                   'nonzero))
          (nl-canvas-restore canvas))
        (when stroke
          (nl-canvas-save canvas)
          (nl-image-svg--set-matrix canvas matrix)
          (let ((width (nl-image-svg--stroke-setup doc canvas style)))
            (when (> width 0)
              (nl-image-svg--cost doc segments matrix (* 2 width))
              (nl-image-svg--trace canvas segments)
              (nl-canvas-set-stroke-style canvas (car stroke))
              (if (stringp (car stroke))
                  (nl-canvas-stroke canvas)
                ;; The outline follows the element, the gradient its own
                ;; matrix; the public call has one matrix for both.
                (let ((polygons (nl-canvas--stroke-polygons
                                 canvas (nl-canvas--canvas-path canvas))))
                  (nl-image-svg--set-matrix canvas (cdr stroke))
                  (nl-canvas--paint canvas polygons nil (car stroke))))))
          (nl-canvas-restore canvas))))))

(defun nl-image-svg--ellipse-segments (cx cy rx ry)
  "Return the four cubic segments of an ellipse."
  (if (and (> rx 0) (> ry 0))
      (let ((kx (* rx 0.5522847498))
            (ky (* ry 0.5522847498)))
        (list (list 'M (+ cx rx) cy)
              (list 'C (+ cx rx) (+ cy ky) (+ cx kx) (+ cy ry) cx (+ cy ry))
              (list 'C (- cx kx) (+ cy ry) (- cx rx) (+ cy ky) (- cx rx) cy)
              (list 'C (- cx rx) (- cy ky) (- cx kx) (- cy ry) cx (- cy ry))
              (list 'C (+ cx kx) (- cy ry) (+ cx rx) (- cy ky) (+ cx rx) cy)
              (list 'Z)))
    nil))

(defun nl-image-svg--segments (doc node)
  "Return the outline of the shape NODE, or nil."
  (let* ((vw (nl-image-svg--doc-vw doc))
         (vh (nl-image-svg--doc-vh doc))
         (diag (/ (sqrt (+ (* vw vw) (* vh vh))) (sqrt 2.0)))
         (x (lambda (name) (nl-image-svg--length (nl-image-svg--attr node name) vw 0.0)))
         (y (lambda (name) (nl-image-svg--length (nl-image-svg--attr node name) vh 0.0))))
    (pcase (car node)
      ("path" (let ((d (nl-image-svg--attr node "d")))
                (and d (nl-image-svg--path d))))
      ("rect"
       (let* ((left (funcall x "x")) (top (funcall y "y"))
              (w (funcall x "width")) (h (funcall y "height"))
              (rx (nl-image-svg--length (nl-image-svg--attr node "rx") vw))
              (ry (nl-image-svg--length (nl-image-svg--attr node "ry") vh))
              (rx (min (/ w 2) (max 0.0 (or rx ry 0.0))))
              (ry (min (/ h 2) (max 0.0 (or ry (nl-image-svg--length
                                                 (nl-image-svg--attr node "rx") vw 0.0))))))
         (cond
          ((or (<= w 0) (<= h 0)) nil)
          ((or (= rx 0) (= ry 0))
           (list (list 'M left top) (list 'L (+ left w) top) (list 'L (+ left w) (+ top h))
                 (list 'L left (+ top h)) (list 'Z)))
          (t
           (let ((kx (* rx (- 1 0.5522847498)))
                 (ky (* ry (- 1 0.5522847498)))
                 (r (+ left w))
                 (b (+ top h)))
             (list (list 'M (+ left rx) top)
                   (list 'L (- r rx) top)
                   (list 'C (- r kx) top r (+ top ky) r (+ top ry))
                   (list 'L r (- b ry))
                   (list 'C r (- b ky) (- r kx) b (- r rx) b)
                   (list 'L (+ left rx) b)
                   (list 'C (+ left kx) b left (- b ky) left (- b ry))
                   (list 'L left (+ top ry))
                   (list 'C left (+ top ky) (+ left kx) top (+ left rx) top)
                   (list 'Z)))))))
      ("circle" (let ((r (nl-image-svg--length (nl-image-svg--attr node "r") diag 0.0)))
                  (nl-image-svg--ellipse-segments (funcall x "cx") (funcall y "cy") r r)))
      ("ellipse" (nl-image-svg--ellipse-segments (funcall x "cx") (funcall y "cy")
                                                 (funcall x "rx") (funcall y "ry")))
      ("line" (list (list 'M (funcall x "x1") (funcall y "y1"))
                    (list 'L (funcall x "x2") (funcall y "y2"))))
      ((or "polyline" "polygon")
       (let ((v (nl-image-svg--numbers (nl-image-svg--attr node "points")))
             (result nil))
         (while (cdr v)
           (push (list (if result 'L 'M) (car v) (cadr v)) result)
           (setq v (cddr v)))
         (when (and result (equal (car node) "polygon"))
           (push (list 'Z) result))
         (nreverse result))))))

(defun nl-image-svg--layer (doc)
  "Return a new transparent canvas of the size of the picture of DOC."
  (let ((w (nl-image-svg--doc-width doc))
        (h (nl-image-svg--doc-height doc)))
    (nl-image--spend (* 4 w h))
    (nl-canvas-create w h)))

(defun nl-image-svg--count (doc depth)
  (setf (nl-image-svg--doc-elements doc) (1+ (nl-image-svg--doc-elements doc)))
  (nl-image--spend 200)
  (when (or (> (nl-image-svg--doc-elements doc) nl-image-svg--max-elements) (> depth 80))
    (nl-image--error 'limit "too many elements")))

(defun nl-image-svg--clip-mask (doc id matrix bounds depth)
  "Return a canvas whose alpha is the clip path ID, or nil when there is none."
  (let ((node (gethash id (nl-image-svg--doc-ids doc))))
    (when (and node (equal (car node) "clipPath"))
      (nl-image-svg--count doc depth)
      (let ((mask (nl-image-svg--layer doc))
            (m (nl-image-svg--transform matrix (nl-image-svg--attr node "transform")))
            (base (nl-image-svg--style doc node nil)))
        (when (equal (nl-image-svg--attr node "clipPathUnits") "objectBoundingBox")
          (if bounds
              (setq m (nl-image-svg--mul m (aref bounds 2) 0.0 0.0 (aref bounds 3)
                                         (aref bounds 0) (aref bounds 1)))
            (setq m (vector 0.0 0.0 0.0 0.0 0.0 0.0))))
        (dolist (child (cddr node))
          (when (consp child)
            (let* ((style (nl-image-svg--style doc child base))
                   (cm (nl-image-svg--transform m (nl-image-svg--attr child "transform")))
                   (shape child))
              (nl-image-svg--count doc depth)
              (when (equal (car child) "use")
                (let ((ref (gethash (or (nl-image-svg--href child) "") (nl-image-svg--doc-ids doc))))
                  (when ref
                    (setq cm (nl-image-svg--mul
                              cm 1.0 0.0 0.0 1.0
                              (nl-image-svg--length (nl-image-svg--attr child "x") 1.0 0.0)
                              (nl-image-svg--length (nl-image-svg--attr child "y") 1.0 0.0))
                          cm (nl-image-svg--transform cm (nl-image-svg--attr ref "transform"))
                          shape ref))))
              (let ((segments (nl-image-svg--segments doc shape)))
                (when (and segments (not (equal (nl-image-svg--get style "display") "none")))
                  (nl-image-svg--cost doc segments cm 0)
                  (nl-canvas-save mask)
                  (nl-image-svg--set-matrix mask cm)
                  (nl-image-svg--trace mask segments)
                  (nl-canvas-set-fill-style mask "#fff")
                  (nl-canvas-fill mask (if (equal (nl-image-svg--get style "clip-rule") "evenodd")
                                           'evenodd
                                         'nonzero))
                  (nl-canvas-restore mask))))))
        ;; A clip path may itself be clipped.
        (let ((more (nl-image-svg--clip-id (nl-image-svg--style doc node nil))))
          (when (and more (not (equal more id)))
            (let ((outer (nl-image-svg--clip-mask doc more matrix bounds (1+ depth))))
              (when outer
                (nl-canvas-set-global-composite-operation mask "destination-in")
                (nl-canvas-draw-image mask outer 0 0)))))
        mask))))

(defun nl-image-svg--clip-id (style)
  (let ((v (nl-image-svg--get style "clip-path")))
    (and v (string-match "\\`url([ \t]*['\"]?#\\([^)'\" \t]+\\)" v) (match-string 1 v))))

(defun nl-image-svg--viewbox (node matrix x y width height)
  "Return (MATRIX VW . VH) mapping the viewBox of NODE into the rectangle."
  (let ((box (nl-image-svg--numbers (nl-image-svg--attr node "viewBox"))))
    (if (not (and (= (length box) 4) (> (nth 2 box) 0) (> (nth 3 box) 0)))
        (cons (nl-image-svg--mul matrix 1.0 0.0 0.0 1.0 x y) (cons width height))
      (let* ((par (or (nl-image-svg--attr node "preserveAspectRatio") "xMidYMid meet"))
             (sx (/ width (nth 2 box)))
             (sy (/ height (nth 3 box)))
             (tx x)
             (ty y))
        (unless (string-match-p "none" par)
          (let ((s (if (string-match-p "slice" par) (max sx sy) (min sx sy))))
            (setq sx s sy s)
            (let ((ex (- width (* s (nth 2 box))))
                  (ey (- height (* s (nth 3 box)))))
              (setq tx (+ tx (cond ((string-match-p "xMin" par) 0.0)
                                   ((string-match-p "xMax" par) ex)
                                   (t (/ ex 2))))
                    ty (+ ty (cond ((string-match-p "YMin" par) 0.0)
                                   ((string-match-p "YMax" par) ey)
                                   (t (/ ey 2))))))))
        (cons (nl-image-svg--mul matrix sx 0.0 0.0 sy
                                 (- tx (* sx (nth 0 box))) (- ty (* sy (nth 1 box))))
              (cons (nth 2 box) (nth 3 box)))))))

(defun nl-image-svg--group-bounds (doc node)
  "Return the box of the shapes directly in NODE, for bounding box units."
  (let ((all nil))
    (dolist (child (cddr node))
      (when (consp child)
        (let ((s (nl-image-svg--segments doc child)))
          (when s (setq all (append all s))))))
    (and all (nl-image-svg--bounds all))))

(defun nl-image-svg--children (doc canvas node style matrix depth)
  (dolist (child (cddr node))
    (when (consp child)
      (nl-image-svg--element doc canvas child style matrix (1+ depth)))))

(defun nl-image-svg--element (doc canvas node parent matrix depth &optional size)
  "Draw NODE on CANVAS.  SIZE is (WIDTH . HEIGHT) given by a use element."
  (nl-image-svg--count doc depth)
  (let ((tag (car node)))
    (cond
     ((member tag '("script" "image" "foreignObject"))
      (unless (equal tag "foreignObject")
        (nl-image--error 'unsupported "%s is refused" tag)))
     ((or (member tag '("defs" "clipPath" "linearGradient" "radialGradient" "style"
                        "title" "desc" "metadata" "mask" "marker" "pattern" "filter"))
          (and (equal tag "symbol") (not size)))
      nil)
     (t
      (let* ((style (nl-image-svg--style doc node parent))
             (m (nl-image-svg--transform matrix (nl-image-svg--attr node "transform")))
             (opacity (nl-image-svg--opacity (nl-image-svg--get style "opacity")))
             (clip (nl-image-svg--clip-id style)))
        (unless (or (equal (nl-image-svg--get style "display") "none") (= opacity 0))
          (let ((target (if (or (< opacity 1) clip) (nl-image-svg--layer doc) canvas)))
            (pcase tag
              ((or "g" "a") (nl-image-svg--children doc target node style m depth))
              ("switch"
               (let ((first (cl-find-if #'consp (cddr node))))
                 (when first
                   (nl-image-svg--element doc target first style m (1+ depth)))))
              ((or "svg" "symbol")
               (let* ((vw (nl-image-svg--doc-vw doc))
                      (vh (nl-image-svg--doc-vh doc))
                      (w (or (car size)
                             (nl-image-svg--length (nl-image-svg--attr node "width") vw vw)))
                      (h (or (cdr size)
                             (nl-image-svg--length (nl-image-svg--attr node "height") vh vh)))
                      (vx (nl-image-svg--length (nl-image-svg--attr node "x") vw 0.0))
                      (vy (nl-image-svg--length (nl-image-svg--attr node "y") vh 0.0))
                      (view (nl-image-svg--viewbox node m vx vy w h)))
                 (setf (nl-image-svg--doc-vw doc) (cadr view)
                       (nl-image-svg--doc-vh doc) (cddr view))
                 ;; A viewport inside the document hides what leaves it.
                 (nl-canvas-save target)
                 (unless (or (= depth 0) (equal (nl-image-svg--attr node "overflow") "visible"))
                   (nl-image--spend (* 2 (nl-image-svg--doc-width doc)
                                       (nl-image-svg--doc-height doc)))
                   (nl-image-svg--set-matrix target m)
                   (nl-canvas-begin-path target)
                   (nl-canvas-rect target vx vy (max 0.0 w) (max 0.0 h))
                   (nl-canvas-clip target)
                   (nl-canvas-reset-transform target))
                 (nl-image-svg--children doc target node style (car view) depth)
                 (nl-canvas-restore target)
                 (setf (nl-image-svg--doc-vw doc) vw
                       (nl-image-svg--doc-vh doc) vh)))
              ("use"
               (let* ((id (nl-image-svg--href node))
                      (ref (and id (gethash id (nl-image-svg--doc-ids doc))))
                      (vw (nl-image-svg--doc-vw doc))
                      (vh (nl-image-svg--doc-vh doc))
                      (w (nl-image-svg--length (nl-image-svg--attr node "width") vw))
                      (h (nl-image-svg--length (nl-image-svg--attr node "height") vh)))
                 (when ref
                   (nl-image-svg--element
                    doc target ref style
                    (nl-image-svg--mul
                     m 1.0 0.0 0.0 1.0
                     (nl-image-svg--length (nl-image-svg--attr node "x") vw 0.0)
                     (nl-image-svg--length (nl-image-svg--attr node "y") vh 0.0))
                    (1+ depth)
                    (and (member (car ref) '("svg" "symbol"))
                         (cons (or w vw) (or h vh)))))))
              ("text" (nl-image-svg--text doc target node style m depth))
              (_ (let ((segments (nl-image-svg--segments doc node)))
                   (when segments
                     (nl-image-svg--draw-segments doc target segments style m)))))
            (unless (eq target canvas)
              (when clip
                (let ((mask (nl-image-svg--clip-mask
                             doc clip m
                             (if (member tag '("g" "a" "svg"))
                                 (nl-image-svg--group-bounds doc node)
                               (nl-image-svg--bounds (nl-image-svg--segments doc node)))
                             (1+ depth))))
                  (when mask
                    (nl-canvas-set-global-composite-operation target "destination-in")
                    (nl-canvas-draw-image target mask 0 0))))
              (nl-image--spend (* 2 (nl-image-svg--doc-width doc) (nl-image-svg--doc-height doc)))
              (nl-canvas-save canvas)
              (nl-canvas-reset-transform canvas)
              (nl-canvas-set-global-alpha canvas opacity)
              (nl-canvas-draw-image canvas target 0 0)
              (nl-canvas-restore canvas)))))))))

;;; Text

(defun nl-image-svg--runs (doc node style x y depth)
  "Return the text runs ((TEXT STYLE X Y)...) of NODE; X or Y may be nil."
  (let ((runs nil)
        (first t))
    (when (> depth 20)
      (nl-image--error 'limit "text nested too deeply"))
    (dolist (child (cddr node))
      (cond
       ((stringp child)
        (let ((text (replace-regexp-in-string "[ \t\r\n]+" " " child)))
          (unless (equal text "")
            (push (list text style (and first x) (and first y)) runs)
            (unless (equal text " ") (setq first nil)))))
       ((equal (car child) "tspan")
        (nl-image-svg--count doc depth)
        (let ((vw (nl-image-svg--doc-vw doc))
              (vh (nl-image-svg--doc-vh doc)))
          (dolist (run (nl-image-svg--runs
                        doc child (nl-image-svg--style doc child style)
                        (or (nl-image-svg--length (nl-image-svg--attr child "x") vw)
                            (and first x))
                        (or (nl-image-svg--length (nl-image-svg--attr child "y") vh)
                            (and first y))
                        (1+ depth)))
            (push run runs)))
        (setq first nil))))
    (nreverse runs)))

(defun nl-image-svg--font (canvas style)
  "Set the font of CANVAS from STYLE.  Return the size."
  (let ((size (max 0.0 (min 2000.0 (nl-image-svg--length
                                    (nl-image-svg--get style "font-size") 16.0 16.0)))))
    (nl-canvas-set-font canvas size nl-image-svg-fonts)
    size))

(defun nl-image-svg--text (doc canvas node style matrix depth)
  "Draw the text element NODE.  Text is skipped when no font can be read."
  (let* ((vw (nl-image-svg--doc-vw doc))
         (vh (nl-image-svg--doc-vh doc))
         (runs (nl-image-svg--runs
                doc node style
                (+ (nl-image-svg--length (nl-image-svg--attr node "x") vw 0.0)
                   (nl-image-svg--length (nl-image-svg--attr node "dx") vw 0.0))
                (+ (nl-image-svg--length (nl-image-svg--attr node "y") vh 0.0)
                   (nl-image-svg--length (nl-image-svg--attr node "dy") vh 0.0))
                depth))
         (pen-x 0.0)
         (pen-y 0.0)
         (total 0))
    (when (and runs (string-prefix-p " " (caar runs)))
      (setcar (car runs) (substring (caar runs) 1)))
    (let ((tail (car (last runs))))
      (when (and tail (string-suffix-p " " (car tail)))
        (setcar tail (substring (car tail) 0 -1))))
    (condition-case err
        (progn
          (nl-canvas-save canvas)
          (nl-image-svg--set-matrix canvas matrix)
          (while runs
            ;; A chunk is a run with a position and those that follow it; the
            ;; anchor applies to the whole chunk.
            (let ((chunk (list (pop runs)))
                  (width 0.0))
              (while (and runs (not (nth 2 (car runs))) (not (nth 3 (car runs))))
                (push (pop runs) chunk))
              (setq chunk (nreverse chunk))
              (dolist (run chunk)
                (setq total (+ total (length (car run))))
                (when (> total 2000)
                  (nl-image--error 'limit "text too long"))
                (nl-image--spend (* 2000 (length (car run))))
                (nl-image-svg--font canvas (nth 1 run))
                (setq width (+ width (plist-get (nl-canvas-measure-text canvas (car run))
                                                :width))))
              (when (nth 2 (car chunk)) (setq pen-x (nth 2 (car chunk))))
              (when (nth 3 (car chunk)) (setq pen-y (nth 3 (car chunk))))
              (let ((anchor (nl-image-svg--get (nth 1 (car chunk)) "text-anchor")))
                (cond ((equal anchor "middle") (setq pen-x (- pen-x (/ width 2.0))))
                      ((equal anchor "end") (setq pen-x (- pen-x width)))))
              (dolist (run chunk)
                (let* ((st (nth 1 run))
                       (size (nl-image-svg--font canvas st))
                       (advance (plist-get (nl-canvas-measure-text canvas (car run)) :width))
                       (bounds (vector pen-x (- pen-y (* 0.8 size)) (max advance 1.0) size))
                       (fill (nl-image-svg--paint doc st "fill" matrix bounds))
                       (stroke (nl-image-svg--paint doc st "stroke" matrix bounds)))
                  (unless (equal (nl-image-svg--get st "visibility") "hidden")
                    (when (and fill (> size 0))
                      (nl-canvas-save canvas)
                      (nl-canvas-set-fill-style canvas (car fill))
                      (nl-canvas-fill-text canvas (car run) pen-x pen-y)
                      (nl-canvas-restore canvas))
                    (when (and stroke (> size 0) (stringp (car stroke)))
                      (nl-canvas-save canvas)
                      (when (> (nl-image-svg--stroke-setup doc canvas st) 0)
                        (nl-canvas-set-stroke-style canvas (car stroke))
                        (nl-canvas-stroke-text canvas (car run) pen-x pen-y))
                      (nl-canvas-restore canvas)))
                  (setq pen-x (+ pen-x advance))))))
          (nl-canvas-restore canvas))
      (nl-canvas-error
       (unless (eq (nth 1 err) 'font)
         (signal (car err) (cdr err)))
       (nl-canvas-restore canvas)))))

;;; The document

(defun nl-image-svg--index (doc node)
  "Record the ids and style sheets under NODE and refuse active content."
  (let ((id (nl-image-svg--attr node "id")))
    (when (and id (not (gethash id (nl-image-svg--doc-ids doc))))
      (puthash id node (nl-image-svg--doc-ids doc))))
  (when (equal (car node) "script")
    (nl-image--error 'unsupported "scripts are refused"))
  (dolist (a (cadr node))
    (when (and (> (length (car a)) 2) (equal (substring (car a) 0 2) "on"))
      (nl-image--error 'unsupported "scripts are refused"))
    (when (and (member (car a) '("href" "xlink:href")) (not (equal (car node) "a")))
      (nl-image-svg--href node))
    (when (equal (car a) "style")
      (nl-image-svg--check-urls (cdr a))))
  (when (equal (car node) "style")
    (setf (nl-image-svg--doc-rules doc)
          (append (nl-image-svg--doc-rules doc)
                  (nl-image-svg--sheet
                   (apply #'concat (cl-remove-if-not #'stringp (cddr node)))))))
  (dolist (child (cddr node))
    (when (consp child)
      (nl-image-svg--index doc child))))

(defun nl-image-svg--root (data)
  "Parse DATA.  Return (ROOT WIDTH . HEIGHT)."
  (let* ((root (nl-image-xml-parse data))
         (box (nl-image-svg--numbers (nl-image-svg--attr root "viewBox")))
         (boxed (and (= (length box) 4) (> (nth 2 box) 0) (> (nth 3 box) 0)))
         (bw (if boxed (nth 2 box) 300.0))
         (bh (if boxed (nth 3 box) 150.0))
         (w (nl-image-svg--length (nl-image-svg--attr root "width") bw))
         (h (nl-image-svg--length (nl-image-svg--attr root "height") bh)))
    (unless (equal (car root) "svg")
      (nl-image--error 'bad-data "the root element is not svg"))
    ;; A missing side follows the shape of the viewBox.
    (cond ((and w (not h)) (setq h (if boxed (/ (* w bh) bw) bh)))
          ((and h (not w)) (setq w (if boxed (/ (* h bw) bh) bw)))
          ((not w) (setq w bw h bh)))
    (cons root (cons (ceiling (- w 0.001)) (ceiling (- h 0.001))))))

(defun nl-image-svg-size (data)
  "Return (WIDTH . HEIGHT) of the SVG DATA."
  (cdr (nl-image-svg--root data)))

(defun nl-image-svg-decode (data)
  "Return the picture of the SVG document DATA."
  (let* ((parsed (nl-image-svg--root data))
         (root (car parsed))
         (width (cadr parsed))
         (height (cddr parsed)))
    (nl-image--check-size width height)
    (nl-image--spend (* 4 width height))
    (condition-case err
        (let ((doc (nl-image-svg--make-doc :width width :height height
                                           :vw (float width) :vh (float height)
                                           :ids (make-hash-table :test 'equal)))
              (canvas (nl-canvas-create width height)))
          (nl-image-svg--index doc root)
          (nl-image-svg--element doc canvas root nil (vector 1.0 0.0 0.0 1.0 0.0 0.0) 0
                                 (cons (float width) (float height)))
          (nl-image--make-picture
           width height
           (nl-canvas-image-data-data (nl-canvas-get-image-data canvas 0 0 width height))))
      (nl-canvas-error
       (nl-image--error (if (eq (nth 1 err) 'limit) 'limit 'bad-data) "%s" (nth 2 err))))))

(provide 'nl-image-svg)
;;; nl-image-svg.el ends here
