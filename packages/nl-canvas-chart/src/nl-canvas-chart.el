;;; nl-canvas-chart.el --- Line and bar charts on a canvas -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `nl-canvas-chart-create' describes a chart, `nl-canvas-chart-draw' draws it
;; on an `nl-canvas' canvas and `nl-canvas-chart-show' opens it in a window.
;;
;; The fixed parts (background, titles, axes, grid, labels, legend) are drawn
;; once into a second canvas of the same back end.  A later frame copies only
;; the plot area from it and draws the marks, and returns that rectangle.

;;; Code:

(require 'cl-lib)
(require 'nl-canvas)
(require 'nl-canvas-window)

;; NeLisp does not always have `float-pi'.
(defconst nl-canvas-chart--pi (* 4 (atan 1.0)))

(define-error 'nl-canvas-chart-error "nl-canvas-chart error")

(defconst nl-canvas-chart--themes
  '((light :background "#ffffff" :title "#191919" :text "#191919" :muted "#666666"
           :grid "#e8e8e8" :axis "#b4b4b4"
           :series ("#257de0" "#f47230" "#00b894" "#f2a600"
                    "#ee7fac" "#008a17" "#6a4ce2" "#ec4647"))
    (dark :background "#191919" :title "#efefef" :text "#efefef" :muted "#9c9c9c"
          :grid "#2e2e2e" :axis "#5a5a5a"
          :series ("#338ced" "#e76624" "#00a888" "#d28e05"
                   "#e24d8b" "#0aac23" "#9887ef" "#eb6263")))
  "Colours of the themes.")

(cl-defstruct (nl-canvas-chart (:constructor nl-canvas-chart--make) (:copier nil))
  type width height labels series title x-title y-title y-min y-max y-ticks
  y-format legend grid points smooth theme font-size
  (version 0)                           ; bumped by the setters
  layout                                ; (KEY . PLIST), see `--layout'
  layer                                 ; the canvas of the fixed parts
  layer-key                             ; what is drawn in it
  target                                ; the canvas of the last frame
  signature                             ; what the last frame showed
  shown)                                ; values of the last frame, vectors

;;;; Options

(defun nl-canvas-chart--error (option format &rest args)
  "Signal `nl-canvas-chart-error' about OPTION."
  (signal 'nl-canvas-chart-error
          (list (format "%s: %s" option (apply #'format format args)))))

(defun nl-canvas-chart--number-p (v)
  "Non-nil when V is a finite number of a usable size."
  (and (numberp v) (= v v) (< (abs v) 1e300)))

(defun nl-canvas-chart--color (option color)
  (condition-case nil
      (progn (nl-canvas-parse-color color) color)
    (error (nl-canvas-chart--error option "bad colour %S" color))))

(defun nl-canvas-chart--values (option values)
  "Check and copy VALUES, a list of numbers and nil."
  (unless (and (listp values)
               (cl-every (lambda (v) (or (null v) (nl-canvas-chart--number-p v)))
                         values))
    (nl-canvas-chart--error option "values must be a list of numbers or nil"))
  (copy-sequence values))

(defun nl-canvas-chart--make-series (spec index type)
  "Check the series plist SPEC number INDEX of a chart of TYPE."
  (unless (and (listp spec) (cl-evenp (length spec)))
    (nl-canvas-chart--error :series "not a plist: %S" spec))
  (cl-loop for (key _) on spec by #'cddr
           unless (memq key '(:name :values :color :type))
           do (nl-canvas-chart--error :series "unknown key %S" key))
  (let ((name (or (plist-get spec :name) (format "%d" (1+ index))))
        (color (plist-get spec :color))
        (kind (or (plist-get spec :type) type)))
    (unless (stringp name)
      (nl-canvas-chart--error :series ":name must be a string"))
    (unless (memq kind '(line bar))
      (nl-canvas-chart--error :series ":type must be line or bar, not %S" kind))
    (when color (nl-canvas-chart--color :series color))
    (when (and (not color) (>= index 8))
      (nl-canvas-chart--error :series "the ninth and later series need :color"))
    (list :name name :type kind :color color
          :values (nl-canvas-chart--values :series (plist-get spec :values)))))

(defun nl-canvas-chart--theme (theme)
  "The colour plist of THEME: light, dark or a plist over light."
  (cond ((memq theme '(light dark)) (cdr (assq theme nl-canvas-chart--themes)))
        ((and (consp theme) (cl-evenp (length theme)))
         (let ((colors (copy-sequence (cdr (assq 'light nl-canvas-chart--themes)))))
           (cl-loop for (key value) on theme by #'cddr
                    do (cond ((eq key :series)
                              (unless (consp value)
                                (nl-canvas-chart--error :theme ":series must be a list"))
                              (dolist (c value) (nl-canvas-chart--color :theme c)))
                             ((memq key '(:background :title :text :muted :grid :axis))
                              (nl-canvas-chart--color :theme value))
                             (t (nl-canvas-chart--error :theme "unknown key %S" key)))
                    do (setq colors (plist-put colors key value)))
           colors))
        (t (nl-canvas-chart--error :theme "must be light, dark or a plist"))))

(defun nl-canvas-chart-create (&rest options)
  "Return a chart described by OPTIONS.
They are :type line or bar; :width and :height; :labels, a list of strings;
:series, a list of plists (:name :values :color :type); :title, :x-title and
:y-title; :y-min, :y-max, :y-ticks and :y-format (a format string or a
function); :legend t, nil or auto; :grid, :points and :smooth; :theme light,
dark or a plist of colours; and :font-size."
  (unless (cl-evenp (length options))
    (nl-canvas-chart--error :options "not a plist"))
  (cl-loop for (key _) on options by #'cddr
           unless (memq key '(:type :width :height :labels :series :title :x-title
                              :y-title :y-min :y-max :y-ticks :y-format :legend
                              :grid :points :smooth :theme :font-size))
           do (nl-canvas-chart--error key "unknown option"))
  (cl-flet ((opt (key default)
              (if (plist-member options key) (plist-get options key) default)))
    (let ((type (opt :type 'line))
          (width (opt :width 640))
          (height (opt :height 400))
          (labels (opt :labels nil))
          (series (opt :series nil))
          (y-min (opt :y-min nil))
          (y-max (opt :y-max nil))
          (ticks (opt :y-ticks 5))
          (y-format (opt :y-format nil))
          (legend (opt :legend 'auto))
          (theme (opt :theme 'light))
          (size (opt :font-size 12)))
      (unless (memq type '(line bar))
        (nl-canvas-chart--error :type "must be line or bar, not %S" type))
      (dolist (side (list (cons :width width) (cons :height height)))
        (unless (and (integerp (cdr side)) (< 0 (cdr side) 16385))
          (nl-canvas-chart--error (car side) "must be a positive integer")))
      (unless (and (listp labels) (cl-every #'stringp labels))
        (nl-canvas-chart--error :labels "must be a list of strings"))
      (unless (listp series)
        (nl-canvas-chart--error :series "must be a list of plists"))
      (dolist (key '(:title :x-title :y-title))
        (unless (or (null (opt key nil)) (stringp (opt key nil)))
          (nl-canvas-chart--error key "must be a string")))
      (dolist (side (list (cons :y-min y-min) (cons :y-max y-max)))
        (unless (or (null (cdr side)) (nl-canvas-chart--number-p (cdr side)))
          (nl-canvas-chart--error (car side) "must be a number")))
      (when (and y-min y-max (>= y-min y-max))
        (nl-canvas-chart--error :y-min "must be below :y-max"))
      (unless (and (integerp ticks) (< 0 ticks 101))
        (nl-canvas-chart--error :y-ticks "must be an integer from 1 to 100"))
      (unless (or (null y-format) (stringp y-format) (functionp y-format))
        (nl-canvas-chart--error :y-format "must be a string or a function"))
      (unless (memq legend '(t nil auto))
        (nl-canvas-chart--error :legend "must be t, nil or auto"))
      (unless (and (numberp size) (<= 4 size 200))
        (nl-canvas-chart--error :font-size "must be a number from 4 to 200"))
      (nl-canvas-chart--make
       :type type :width width :height height
       :labels (mapcar #'copy-sequence labels)
       :series (cl-loop for spec in series for i from 0
                        collect (nl-canvas-chart--make-series spec i type))
       :title (opt :title nil) :x-title (opt :x-title nil) :y-title (opt :y-title nil)
       :y-min y-min :y-max y-max :y-ticks ticks :y-format y-format :legend legend
       :grid (and (opt :grid t) t) :points (and (opt :points nil) t)
       :smooth (and (opt :smooth nil) t)
       :theme (nl-canvas-chart--theme theme) :font-size size))))

;;;; Changing values

(defun nl-canvas-chart--find (chart series)
  "The series plist of CHART which SERIES, an index or a name, means."
  (or (if (integerp series)
          (and (>= series 0) (nth series (nl-canvas-chart-series chart)))
        (cl-find series (nl-canvas-chart-series chart)
                 :key (lambda (s) (plist-get s :name)) :test #'equal))
      (nl-canvas-chart--error :series "no series %S" series)))

(defun nl-canvas-chart--changed (chart)
  (setf (nl-canvas-chart-version chart) (1+ (nl-canvas-chart-version chart))))

(defun nl-canvas-chart-set-values (chart series values)
  "Give SERIES of CHART, an index or a name, the new VALUES."
  (let ((found (nl-canvas-chart--find chart series)))
    (plist-put found :values (nl-canvas-chart--values :values values))
    (nl-canvas-chart--changed chart)))

(defun nl-canvas-chart-add-point (chart label values &optional keep)
  "Append LABEL and one value of VALUES for each series of CHART.
With KEEP only the last KEEP points stay."
  (unless (stringp label)
    (nl-canvas-chart--error :labels "must be a string"))
  (unless (= (length (nl-canvas-chart--values :values values))
             (length (nl-canvas-chart-series chart)))
    (nl-canvas-chart--error :values "one value for each series is needed"))
  (unless (or (null keep) (and (integerp keep) (> keep 0)))
    (nl-canvas-chart--error :keep "must be a positive integer"))
  (let* ((n (nl-canvas-chart--count chart))
         (drop (if keep (max 0 (- (1+ n) keep)) 0)))
    (cl-flet ((extend (list filler last)
                (nthcdr drop (append list (make-list (- n (length list)) filler)
                                     (list last)))))
      (setf (nl-canvas-chart-labels chart)
            (extend (nl-canvas-chart-labels chart) "" (copy-sequence label)))
      (cl-loop for s in (nl-canvas-chart-series chart)
               for v in values
               do (plist-put s :values (extend (plist-get s :values) nil v)))))
  (nl-canvas-chart--changed chart))

(defun nl-canvas-chart--count (chart)
  "The number of points along the x axis."
  (apply #'max (length (nl-canvas-chart-labels chart))
         (mapcar (lambda (s) (length (plist-get s :values)))
                 (nl-canvas-chart-series chart))))

;;;; The scale

(defun nl-canvas-chart--log10 (x)
  (floor (+ (log x 10) 1e-9)))

(defun nl-canvas-chart--step (raw)
  "The smallest 1, 2 or 5 times a power of ten which is at least RAW."
  (let* ((unit (expt 10.0 (nl-canvas-chart--log10 raw)))
         (f (/ raw unit)))
    (* unit (cond ((<= f 1.000001) 1) ((<= f 2.000001) 2) ((<= f 5.000001) 5) (t 10)))))

(defun nl-canvas-chart--scale (low high wanted fixed-low fixed-high)
  "Return (MIN MAX STEP TICKS) for data from LOW to HIGH, both nil if none.
About WANTED ticks; FIXED-LOW and FIXED-HIGH are the limits the user gave."
  (let ((lo (float (or fixed-low low 0)))
        (hi (float (or fixed-high high 1))))
    (when (and fixed-low (not fixed-high) (<= hi lo))
      (setq hi (+ lo (max 1.0 (abs lo)))))
    (when (and fixed-high (not fixed-low) (>= lo hi))
      (setq lo (- hi (max 1.0 (abs hi)))))
    ;; No range to speak of: make one around the value.
    (when (or (< (- hi lo) 1e-290)
              (< (- hi lo) (* 1e-9 (max (abs lo) (abs hi)))))
      (if (< (max (abs lo) (abs hi)) 1e-290)
          (setq lo 0.0 hi 1.0)
        (let ((d (* 0.1 (max (abs lo) (abs hi)))))
          (setq lo (- lo d) hi (+ hi d)))))
    (let* ((step (nl-canvas-chart--step (/ (- hi lo) wanted)))
           (min (if fixed-low (float fixed-low) (* step (floor (+ (/ lo step) 1e-9)))))
           (max (if fixed-high (float fixed-high)
                  (* step (ceiling (- (/ hi step) 1e-9)))))
           (i (ceiling (- (/ min step) 1e-6)))
           (last (floor (+ (/ max step) 1e-6)))
           ticks)
      (while (<= i last)
        (push (* i step) ticks)
        (setq i (1+ i)))
      (list min max step (nreverse ticks)))))

(defun nl-canvas-chart--commas (text)
  "Put commas into the integer part of the number TEXT."
  (let* ((start (if (string-prefix-p "-" text) 1 0))
         (end (or (string-match-p "\\." text) (length text)))
         (head (substring text start end))
         (groups nil))
    (while (> (length head) 3)
      (push (substring head -3) groups)
      (setq head (substring head 0 -3)))
    (concat (substring text 0 start) (mapconcat #'identity (cons head groups) ",")
            (substring text end))))

(defun nl-canvas-chart--tick-text (chart value scale)
  "The label of the tick VALUE on SCALE."
  (let ((format (nl-canvas-chart-y-format chart)))
    (cond
     ((stringp format) (format format value))
     (format (format "%s" (funcall format value)))
     (t
      (let ((big (max (abs (nth 0 scale)) (abs (nth 1 scale))))
            (step (nth 2 scale)))
        (cond ((= value 0) "0")
              ((or (>= big 1e12) (< big 1e-4))
               (format (format "%%.%de"
                               (max 0 (min 10 (- (nl-canvas-chart--log10 big)
                                                 (nl-canvas-chart--log10 step)))))
                       value))
              (t (nl-canvas-chart--commas
                  (format (format "%%.%df" (max 0 (- (nl-canvas-chart--log10 step))))
                          value)))))))))

;;;; Layout

(defun nl-canvas-chart--bars-p (chart)
  (cl-some (lambda (s) (eq (plist-get s :type) 'bar)) (nl-canvas-chart-series chart)))

(defun nl-canvas-chart--color-of (chart index)
  (or (plist-get (nth index (nl-canvas-chart-series chart)) :color)
      (let ((colors (plist-get (nl-canvas-chart-theme chart) :series)))
        (nth (mod index (length colors)) colors))))

(defun nl-canvas-chart--legend (chart canvas left width)
  "Place the legend entries from LEFT in WIDTH pixels.
Return (ROWS . ENTRIES), an entry being (X ROW INDEX NAME)."
  (let ((fs (nl-canvas-chart-font-size chart))
        (x 0) (row 0) entries)
    (cl-loop for s in (nl-canvas-chart-series chart)
             for i from 0
             do (let* ((name (plist-get s :name))
                       (w (+ fs 6 (plist-get (nl-canvas-measure-text canvas name) :width))))
                  (when (and (> x 0) (> (+ x w) width))
                    (setq x 0 row (1+ row)))
                  (push (list (+ left x) row i name) entries)
                  (setq x (+ x w (round (* 1.4 fs))))))
    (cons (if entries (1+ row) 0) (nreverse entries))))

(defun nl-canvas-chart--x-positions (n left width bars inset)
  "The centres of N points in the plot from LEFT of WIDTH, and the slot size.
Bars take equal bands; lines alone reach from edge to edge, INSET pixels in."
  (cond ((= n 0) (cons (vector) width))
        ((or bars (= n 1))
         (let ((band (/ width (float n)))
               (out (make-vector n 0.0)))
           (dotimes (i n)
             (aset out i (+ left (* (+ i 0.5) band))))
           (cons out band)))
        (t (let ((slot (/ (- width (* 2.0 inset)) (1- n)))
                 (out (make-vector n 0.0)))
             (dotimes (i n)
               (aset out i (+ left inset (* i slot))))
             (cons out slot)))))

(defun nl-canvas-chart--x-labels (labels xs slot canvas width)
  "Choose the LABELS to show at XS, SLOT pixels apart, so none overlap.
Return a list of (TEXT X MAX-WIDTH) on a CANVAS WIDTH pixels wide."
  (if (null labels)
      nil
    (let* ((widths (mapcar (lambda (s) (plist-get (nl-canvas-measure-text canvas s) :width))
                           labels))
           (gap 8)
           (widest (apply #'max widths))
           (every (max 1 (ceiling (/ (+ widest gap) (float (max slot 1))))))
           (room (max 1 (- (* every slot) gap)))
           out)
      (cl-loop for text in labels
               for w in widths
               for i from 0
               when (and (= (% i every) 0) (> (length text) 0))
               do (let* ((shown (min w room))
                         (x (max (/ shown 2.0)
                                 (min (- width (/ shown 2.0)) (aref xs i)))))
                    (push (list text x room) out)))
      (nreverse out))))

(defun nl-canvas-chart--layout-for (chart canvas)
  "The plist of the places and the scale of CHART on CANVAS."
  (let ((key (list (nl-canvas-chart-version chart) (nl-canvas-width canvas)
                   (nl-canvas-height canvas)
                   (nl-canvas--state-fonts (nl-canvas--st canvas))))
        (old (nl-canvas-chart-layout chart)))
    (if (equal key (car old))
        (nth 2 old)
      ;; New values alone move no text: measuring it took most of a frame.
      (let* ((scale (nl-canvas-chart--scale-of chart))
             (needs (list scale (cdr key) (nl-canvas-chart--count chart)
                          (nl-canvas-chart-labels chart)
                          (mapcar (lambda (s) (cons (plist-get s :name) (plist-get s :type)))
                                  (nl-canvas-chart-series chart))
                          (nl-canvas-chart-title chart) (nl-canvas-chart-x-title chart)
                          (nl-canvas-chart-y-title chart) (nl-canvas-chart-y-format chart)
                          (nl-canvas-chart-legend chart) (nl-canvas-chart-font-size chart)))
             (layout (if (equal needs (nth 1 old))
                         (nth 2 old)
                       (nl-canvas-save canvas)
                       (unwind-protect
                           (progn
                             (nl-canvas-set-font canvas (nl-canvas-chart-font-size chart))
                             (nl-canvas-chart--measure chart canvas scale))
                         (nl-canvas-restore canvas)))))
        (setf (nl-canvas-chart-layout chart) (list key needs layout))
        layout))))

(defun nl-canvas-chart--scale-of (chart)
  "The scale of the values of CHART."
  (let* ((bars (nl-canvas-chart--bars-p chart))
         (all (cl-loop for s in (nl-canvas-chart-series chart)
                       nconc (delq nil (copy-sequence (plist-get s :values)))))
         (low (and all (apply #'min all)))
         (high (and all (apply #'max all))))
    (when (and bars all)
      (setq low (min 0 low) high (max 0 high)))
    (nl-canvas-chart--scale low high (nl-canvas-chart-y-ticks chart)
                            (nl-canvas-chart-y-min chart)
                            (nl-canvas-chart-y-max chart))))

(defun nl-canvas-chart--measure (chart canvas scale)
  "Compute the layout of CHART with SCALE on CANVAS, whose font is set."
  (let* ((width (nl-canvas-width canvas))
         (height (nl-canvas-height canvas))
         (fs (nl-canvas-chart-font-size chart))
         (bars (nl-canvas-chart--bars-p chart)))
    (let* ((ticks (mapcar (lambda (v) (cons v (nl-canvas-chart--tick-text chart v scale)))
                          (nth 3 scale)))
           (tick-width (apply #'max 0 (mapcar (lambda (tk)
                                                (plist-get (nl-canvas-measure-text
                                                            canvas (cdr tk))
                                                           :width))
                                              ticks)))
           (pad (round (* 0.9 fs)))
           (line (round (* 1.5 fs)))
           (title (nl-canvas-chart-title chart))
           (legend-on (pcase (nl-canvas-chart-legend chart)
                        ('auto (> (length (nl-canvas-chart-series chart)) 1))
                        (other other)))
           (left (+ pad (if (nl-canvas-chart-y-title chart) line 0) (ceiling tick-width) 8))
           (right (- width (round (* 1.5 fs))))
           (legend (if legend-on
                       (nl-canvas-chart--legend chart canvas left (- right left))
                     (cons 0 nil)))
           (title-y pad)
           (legend-y (+ pad (if title (round (* 2.0 fs)) 0)))
           (top (+ legend-y (* (car legend) line) (round (* 0.6 fs))))
           (x-title-y (- height pad))
           (bottom (- height pad
                      (if (nl-canvas-chart-x-title chart) line 0)
                      (if (nl-canvas-chart-labels chart) line 0))))
      (setq left (min left (1- width))
            right (max right (1+ left))
            top (min top (1- height))
            bottom (max bottom (1+ top)))
      (let* ((n (nl-canvas-chart--count chart))
             (labels (nl-canvas-chart-labels chart))
             (widest (apply #'max 0 (mapcar (lambda (s)
                                              (plist-get (nl-canvas-measure-text canvas s)
                                                         :width))
                                            labels)))
             (inset (max 8.0 (min (/ widest 2.0) (/ (- right left) 8.0))))
             (xs (nl-canvas-chart--x-positions n left (- right left) bars inset))
             (x-labels (nl-canvas-chart--x-labels labels (car xs) (cdr xs) canvas width))
             ;; Marks reach this far outside the plot.
             (over 7)
             (dx (max 0 (- left over)))
             (dy (max 0 (- top over))))
        (list :scale scale :ticks ticks :left left :right right :top top :bottom bottom
              :title-y title-y :legend-y legend-y :legend (cdr legend) :line line
              :x-title-y x-title-y :pad pad :xs (car xs) :slot (cdr xs) :x-labels x-labels
              :damage (list dx dy
                            (- (min width (+ right over)) dx)
                            (- (min height (+ bottom over)) dy)))))))

(defun nl-canvas-chart--y (layout value)
  "The pixel row of VALUE, a fraction."
  (let* ((scale (plist-get layout :scale))
         (f (/ (- value (nth 0 scale)) (- (nth 1 scale) (nth 0 scale))))
         (top (plist-get layout :top))
         (bottom (plist-get layout :bottom)))
    ;; Far outside values stay representable.
    (- bottom (* (max -10.0 (min 11.0 f)) (- bottom top)))))

(defun nl-canvas-chart--base (layout)
  "The value where bars and the opening animation start."
  (let ((scale (plist-get layout :scale)))
    (max (nth 0 scale) (min (nth 1 scale) 0.0))))

;;;; The fixed parts

(defun nl-canvas-chart--text (canvas text x y color size align baseline &optional max)
  (nl-canvas-set-fill-style canvas color)
  (nl-canvas-set-font canvas size)
  (nl-canvas-set-text-align canvas align)
  (nl-canvas-set-text-baseline canvas baseline)
  (nl-canvas-fill-text canvas text x y max))

(defun nl-canvas-chart--draw-fixed (chart canvas layout)
  "Draw everything of CHART but the marks on CANVAS."
  (let* ((theme (nl-canvas-chart-theme chart))
         (width (nl-canvas-width canvas))
         (height (nl-canvas-height canvas))
         (fs (nl-canvas-chart-font-size chart))
         (left (plist-get layout :left))
         (right (plist-get layout :right))
         (top (plist-get layout :top))
         (bottom (plist-get layout :bottom))
         (muted (plist-get theme :muted))
         (zero (floor (nl-canvas-chart--y layout (nl-canvas-chart--base layout)))))
    (nl-canvas-clear-rect canvas 0 0 width height)
    (nl-canvas-set-fill-style canvas (plist-get theme :background))
    (nl-canvas-fill-rect canvas 0 0 width height)
    (dolist (tick (plist-get layout :ticks))
      (let ((y (floor (nl-canvas-chart--y layout (car tick)))))
        (when (nl-canvas-chart-grid chart)
          (nl-canvas-set-fill-style canvas (plist-get theme :grid))
          (nl-canvas-fill-rect canvas left y (- right left) 1))
        (nl-canvas-chart--text canvas (cdr tick) (- left 8) y muted fs 'right 'middle)))
    (nl-canvas-set-fill-style canvas (plist-get theme :axis))
    (nl-canvas-fill-rect canvas left zero (- right left) 1)
    (nl-canvas-fill-rect canvas (1- left) top 1 (- (1+ bottom) top))
    (dolist (label (plist-get layout :x-labels))
      (nl-canvas-chart--text canvas (nth 0 label) (nth 1 label) (+ bottom 6)
                             muted fs 'center 'top (nth 2 label)))
    (when (nl-canvas-chart-title chart)
      (nl-canvas-chart--text canvas (nl-canvas-chart-title chart)
                             (plist-get layout :pad) (plist-get layout :title-y)
                             (plist-get theme :title) (* 1.35 fs) 'left 'top
                             (- width (* 2 (plist-get layout :pad)))))
    (when (nl-canvas-chart-x-title chart)
      (nl-canvas-chart--text canvas (nl-canvas-chart-x-title chart)
                             (/ (+ left right) 2.0) (plist-get layout :x-title-y)
                             muted fs 'center 'bottom (- right left)))
    (when (nl-canvas-chart-y-title chart)
      (nl-canvas-save canvas)
      (nl-canvas-translate canvas (+ (plist-get layout :pad) (/ fs 2.0))
                           (/ (+ top bottom) 2.0))
      (nl-canvas-rotate canvas (/ nl-canvas-chart--pi -2))
      (nl-canvas-chart--text canvas (nl-canvas-chart-y-title chart) 0 0
                             muted fs 'center 'middle (- bottom top))
      (nl-canvas-restore canvas))
    (dolist (entry (plist-get layout :legend))
      (cl-destructuring-bind (x row index name) entry
        (let ((y (+ (plist-get layout :legend-y) (* row (plist-get layout :line))
                    (/ fs 2.0))))
          (nl-canvas-set-fill-style canvas (nl-canvas-chart--color-of chart index))
          (if (eq (plist-get (nth index (nl-canvas-chart-series chart)) :type) 'bar)
              (nl-canvas-fill-rect canvas x (round (- y (* 0.4 fs)))
                                   (round (* 0.8 fs)) (round (* 0.8 fs)))
            (nl-canvas-fill-rect canvas x (round (- y 1)) fs 3))
          (nl-canvas-chart--text canvas name (+ x fs 6) y (plist-get theme :text)
                                 fs 'left 'middle))))))

(defun nl-canvas-chart--fixed-layer (chart canvas layout)
  "Bring the layer of the fixed parts up to date; non-nil when redrawn."
  (let ((key (list (nl-canvas-width canvas) (nl-canvas-height canvas)
                   (cl-loop for (k v) on layout by #'cddr
                            unless (memq k '(:xs :damage)) collect v)
                   (copy-sequence (nl-canvas-chart-theme chart))
                   (nl-canvas-chart-title chart) (nl-canvas-chart-x-title chart)
                   (nl-canvas-chart-y-title chart) (nl-canvas-chart-grid chart)
                   (nl-canvas-chart-font-size chart)
                   (mapcar (lambda (s) (list (plist-get s :type) (plist-get s :color)))
                           (nl-canvas-chart-series chart))
                   (nl-canvas--state-fonts (nl-canvas--st canvas))))
        (layer (nl-canvas-chart-layer chart)))
    (unless (and layer
                 (eq (not (nl-canvas--canvas-backend layer))
                     (not (nl-canvas--canvas-backend canvas)))
                 (equal key (nl-canvas-chart-layer-key chart)))
      (unless (and layer
                   (eq (not (nl-canvas--canvas-backend layer))
                       (not (nl-canvas--canvas-backend canvas)))
                   (= (nl-canvas-width layer) (nl-canvas-width canvas))
                   (= (nl-canvas-height layer) (nl-canvas-height canvas)))
        (when layer (nl-canvas--release-like layer))
        (setq layer (nl-canvas-create-like canvas (nl-canvas-width canvas)
                                           (nl-canvas-height canvas)))
        (setf (nl-canvas-chart-layer chart) layer))
      (setf (nl-canvas--state-fonts (nl-canvas--st layer))
            (nl-canvas--state-fonts (nl-canvas--st canvas)))
      (nl-canvas-chart--draw-fixed chart layer layout)
      (setf (nl-canvas-chart-layer-key chart) key)
      t)))

;;;; Marks

(defun nl-canvas-chart--displayed (chart layout from progress)
  "The values to draw, a vector for each series, PROGRESS of the way from FROM.
FROM is a list of vectors, or nil for the opening from the base line."
  (let ((base (nl-canvas-chart--base layout))
        (e (- 1.0 (expt (- 1.0 progress) 3))))
    (cl-loop for s in (nl-canvas-chart-series chart)
             for i from 0
             collect
             (let ((out (vconcat (plist-get s :values)))
                   (old (nth i from)))
               (when (< progress 1)
                 (dotimes (j (length out))
                   (let ((v (aref out j))
                         (a (or (and old (< j (length old)) (aref old j))
                                ;; A new point grows from its neighbour.
                                (and old (> (length old) 0)
                                     (aref old (1- (length old))))
                                base)))
                     (when v
                       (aset out j (+ a (* e (- v a))))))))
               out))))

(defun nl-canvas-chart--draw-bars (chart canvas layout values)
  (let* ((bars (cl-loop for s in (nl-canvas-chart-series chart)
                        for i from 0
                        when (eq (plist-get s :type) 'bar) collect i))
         (m (length bars))
         (group (* 0.76 (plist-get layout :slot)))
         (gap (if (> (/ group (max m 1)) 4) 2 0))
         (bar (max 1.0 (min 48.0 (/ (- group (* gap (1- m))) (max m 1)))))
         (total (+ (* m bar) (* gap (1- m))))
         (xs (plist-get layout :xs))
         (zero (floor (nl-canvas-chart--y layout (nl-canvas-chart--base layout)))))
    (cl-loop
     for index in bars
     for slot from 0
     do (let ((data (nth index values)))
          (nl-canvas-begin-path canvas)
          (dotimes (j (length data))
            (let ((v (aref data j)))
              (when v
                (let* ((x (+ (- (aref xs j) (/ total 2.0)) (* slot (+ bar gap))))
                       (x0 (round x))
                       (w (max 1 (- (round (+ x bar)) x0)))
                       (y (nl-canvas-chart--y layout v))
                       (r (min 4.0 (/ w 2.0))))
                  (cond ((< y zero)
                         (let ((r (min r (- zero y))))
                           (nl-canvas-round-rect canvas x0 y w (- zero y) (list r r 0 0))))
                        ((> y (1+ zero))
                         (let ((r (min r (- y zero 1))))
                           (nl-canvas-round-rect canvas x0 (1+ zero) w (- y zero 1)
                                                 (list 0 0 r r)))))))))
          (nl-canvas-set-fill-style canvas (nl-canvas-chart--color-of chart index))
          (nl-canvas-fill canvas)))))

(defun nl-canvas-chart--runs (layout data)
  "The points of DATA as runs without gaps, each a vector of (X . Y)."
  (let ((xs (plist-get layout :xs))
        run runs)
    (dotimes (j (length data))
      (let ((v (aref data j)))
        (if v
            (push (cons (aref xs j) (nl-canvas-chart--y layout v)) run)
          (when run (push (vconcat (nreverse run)) runs))
          (setq run nil))))
    (when run (push (vconcat (nreverse run)) runs))
    (nreverse runs)))

(defun nl-canvas-chart--tangents (run)
  "Slopes at the points of RUN for a monotone cubic (Fritsch and Carlson)."
  (let* ((n (length run))
         (d (make-vector (1- n) 0.0))
         (m (make-vector n 0.0)))
    (dotimes (i (1- n))
      (aset d i (/ (- (cdr (aref run (1+ i))) (cdr (aref run i)))
                   (max 1e-6 (- (car (aref run (1+ i))) (car (aref run i)))))))
    (aset m 0 (aref d 0))
    (aset m (1- n) (aref d (- n 2)))
    (dotimes (i (- n 2))
      (let ((a (aref d i)) (b (aref d (1+ i))))
        (aset m (1+ i) (if (<= (* a b) 0) 0.0 (/ (* 2.0 a b) (+ a b))))))
    m))

(defun nl-canvas-chart--trace (canvas run smooth)
  "Add the line through RUN, of two points or more, to the path."
  (nl-canvas-move-to canvas (car (aref run 0)) (cdr (aref run 0)))
  (let ((m (and smooth (nl-canvas-chart--tangents run))))
    (dotimes (i (1- (length run)))
      (let ((p (aref run i))
            (q (aref run (1+ i))))
        (if (not smooth)
            (nl-canvas-line-to canvas (car q) (cdr q))
          (let ((h (/ (- (car q) (car p)) 3.0)))
            (nl-canvas-bezier-curve-to
             canvas (+ (car p) h) (+ (cdr p) (* h (aref m i)))
             (- (car q) h) (- (cdr q) (* h (aref m (1+ i))))
             (car q) (cdr q))))))))

(defun nl-canvas-chart--dots (canvas points radius color)
  "Fill one path of circles of RADIUS at POINTS with COLOR."
  (nl-canvas-begin-path canvas)
  (dolist (p points)
    (nl-canvas-move-to canvas (+ (car p) radius) (cdr p))
    (nl-canvas-arc canvas (car p) (cdr p) radius 0 (* 2 nl-canvas-chart--pi)))
  (nl-canvas-set-fill-style canvas color)
  (nl-canvas-fill canvas))

(defun nl-canvas-chart--draw-lines (chart canvas layout values)
  (cl-loop
   for s in (nl-canvas-chart-series chart)
   for data in values
   for index from 0
   when (eq (plist-get s :type) 'line)
   do (let ((runs (nl-canvas-chart--runs layout data))
            (color (nl-canvas-chart--color-of chart index))
            dots)
        (nl-canvas-begin-path canvas)
        (dolist (run runs)
          (if (= (length run) 1)
              ;; A lone point would not show as a line.
              (push (aref run 0) dots)
            (nl-canvas-chart--trace canvas run (nl-canvas-chart-smooth chart))
            (when (nl-canvas-chart-points chart)
              (setq dots (nconc (append run nil) dots)))))
        (nl-canvas-set-stroke-style canvas color)
        (nl-canvas-set-line-width canvas 2)
        (nl-canvas-set-line-join canvas 'round)
        (nl-canvas-set-line-cap canvas 'round)
        (nl-canvas-stroke canvas)
        (when dots
          (nl-canvas-chart--dots canvas dots 6
                                 (plist-get (nl-canvas-chart-theme chart) :background))
          (nl-canvas-chart--dots canvas dots 4 color)))))

;;;; Drawing

(defun nl-canvas-chart--render (chart canvas from progress)
  "Draw CHART on CANVAS, PROGRESS of the way from the values FROM.
Return nil when nothing changed, t when all did, else (X Y WIDTH HEIGHT)."
  (let* ((progress (if (< progress 1) (max 0.0 (float progress)) 1))
         (signature (list (nl-canvas-chart-version chart)
                          (nl-canvas-width canvas) (nl-canvas-height canvas)
                          progress (and (< progress 1) from))))
    (unless (and (eq canvas (nl-canvas-chart-target chart))
                 (equal signature (nl-canvas-chart-signature chart)))
      (let* ((layout (nl-canvas-chart--layout-for chart canvas))
             (redrawn (nl-canvas-chart--fixed-layer chart canvas layout))
             (all (or redrawn (not (eq canvas (nl-canvas-chart-target chart)))))
             (damage (plist-get layout :damage))
             (area (if all
                       (list 0 0 (nl-canvas-width canvas) (nl-canvas-height canvas))
                     damage))
             (values (nl-canvas-chart--displayed chart layout from progress)))
        (nl-canvas-save canvas)
        (unwind-protect
            (cl-destructuring-bind (x y w h) area
              (nl-canvas-reset-transform canvas)
              (nl-canvas-set-global-alpha canvas 1)
              (nl-canvas-set-image-smoothing canvas nil)
              (unless (nl-canvas--copy-from canvas (nl-canvas-chart-layer chart))
                (when (< (logand (nl-canvas-parse-color
                                  (plist-get (nl-canvas-chart-theme chart) :background))
                                 255)
                         255)
                  (nl-canvas-clear-rect canvas x y w h))
                (nl-canvas-draw-image canvas (nl-canvas-chart-layer chart)
                                      x y w h x y w h))
              (nl-canvas-begin-path canvas)
              (apply #'nl-canvas-rect canvas damage)
              (nl-canvas-clip canvas)
              (nl-canvas-chart--draw-bars chart canvas layout values)
              (nl-canvas-chart--draw-lines chart canvas layout values)
              (nl-canvas-begin-path canvas))
          (nl-canvas-restore canvas))
        (setf (nl-canvas-chart-target chart) canvas
              (nl-canvas-chart-signature chart) signature
              (nl-canvas-chart-shown chart) values)
        (if all t (copy-sequence damage))))))

(defun nl-canvas-chart-draw (chart canvas &optional progress)
  "Draw CHART on CANVAS and return what changed.
The value is nil when nothing did, t when all did, else (X Y WIDTH HEIGHT).
PROGRESS from 0 to 1 draws a moment of the opening animation, in which bars
and lines grow from the base line.  CANVAS is expected to have the default
drawing state; draw on it only through this function."
  (nl-canvas-chart--render chart canvas nil (or progress 1)))

(defun nl-canvas-chart--animator (chart animate update)
  "The frame function of CHART for `nl-canvas-window-animate'.
ANIMATE is the seconds of a change or nil, UPDATE the function of `show'."
  (let ((seen (nl-canvas-chart-version chart))
        from start last)
    (lambda (canvas time)
      (when (and update (funcall update chart time))
        (nl-canvas-chart--changed chart))
      (unless (eql seen (nl-canvas-chart-version chart))
        (setq seen (nl-canvas-chart-version chart)
              from (nl-canvas-chart-shown chart)
              ;; From the frame before, so that a change in every frame
              ;; still moves.
              start (or last time)))
      (unless start (setq start time))
      (setq last time)
      (nl-canvas-chart--render
       chart canvas from
       (if animate
           (min 1.0 (/ (- time start) (* 1000.0 animate)))
         1)))))

(declare-function nl-canvas-native-create "nl-canvas-native")

(defun nl-canvas-chart--new-canvas (width height)
  "Return the fastest canvas there is for a window, WIDTH by HEIGHT."
  (let ((gpu (and (fboundp 'nl-canvas-gpu-create)
                  (funcall 'nl-canvas-gpu-create width height))))
    (cond ((and gpu (nl-canvas--canvas-backend gpu)) gpu)
          ;; An ordinary canvas where machine code can't be used.
          ((require 'nl-canvas-native nil t)
           (nl-canvas-native-create width height))
          (t (or gpu (nl-canvas-create width height))))))

(defun nl-canvas-chart-show (name chart &rest options)
  "Open CHART in a window buffer for NAME and return the buffer.
OPTIONS are :canvas, else a new one, on the GPU when nl-canvas-gpu is loaded,
in machine code when nl-canvas-native is installed; :animate, the seconds of the
opening and of value changes, 0.5 by default, nil for none; and :update, a
function (CHART TIME-MS) called before each frame which returns non-nil when
it changed values."
  (cl-loop for (key _) on options by #'cddr
           unless (memq key '(:canvas :animate :update))
           do (nl-canvas-chart--error key "unknown option"))
  (let ((canvas (or (plist-get options :canvas)
                    (nl-canvas-chart--new-canvas
                     (nl-canvas-chart-width chart)
                     (nl-canvas-chart-height chart))))
        (animate (if (plist-member options :animate) (plist-get options :animate) 0.5))
        (update (plist-get options :update)))
    (unless (or (null animate) (and (numberp animate) (> animate 0)))
      (nl-canvas-chart--error :animate "must be a positive number or nil"))
    (unless (or (null update) (functionp update))
      (nl-canvas-chart--error :update "must be a function"))
    ;; The window shows the canvas before the first frame.
    (setf (nl-canvas-chart-target chart) nil)
    (nl-canvas-chart--render chart canvas nil (if animate 0.0 1))
    (nl-canvas-window-animate name canvas
                              (nl-canvas-chart--animator chart animate update))))

(defun nl-canvas-chart-write-png (chart file)
  "Write CHART to FILE as a PNG of its width and height."
  (let ((canvas (nl-canvas-create (nl-canvas-chart-width chart)
                                  (nl-canvas-chart-height chart)))
        (target (nl-canvas-chart-target chart))
        (signature (nl-canvas-chart-signature chart))
        (shown (nl-canvas-chart-shown chart)))
    (nl-canvas-chart-draw chart canvas)
    ;; A canvas on screen is drawn completely again afterwards.
    (setf (nl-canvas-chart-target chart) (and (eq target canvas) target)
          (nl-canvas-chart-signature chart) signature
          (nl-canvas-chart-shown chart) shown)
    (nl-canvas-write-png canvas file)))

(provide 'nl-canvas-chart)
;;; nl-canvas-chart.el ends here
