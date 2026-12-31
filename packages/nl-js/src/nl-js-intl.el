;;; nl-js-intl.el --- toLocaleString of numbers and dates in en-US -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; The only locale is en-US and the only time zone UTC; the locale argument is
;; ignored.

;;; Code:

(require 'nl-js-rt)
(require 'nl-js-def)
(require 'nl-js-lib3)

(defun nl-js--option (options name default)
  (if (nl-js--objectp options)
      (let ((v (nl-js--get options name)))
        (if (eq v :undefined) default v))
    default))

(defun nl-js--digits (x)
  "Return (DIGITS . POINT) of the shortest decimal form of the positive X."
  (let* ((s (nl-js--number-to-string x))
         (e (string-search "e" s))
         (exp (if e (string-to-number (substring s (1+ e))) 0))
         (m (if e (substring s 0 e) s))
         (dot (string-search "." m))
         (digits (if dot (concat (substring m 0 dot) (substring m (1+ dot))) m))
         (point (+ (or dot (length m)) exp)))
    (while (and (> (length digits) 1) (eq (aref digits 0) ?0))
      (setq digits (substring digits 1) point (1- point)))
    (cons digits point)))

(defun nl-js--round-decimal (x min max)
  "The positive finite X as a decimal string with MIN to MAX fraction digits."
  (if (= x 0)
      (if (> min 0) (concat "0." (make-string min ?0)) "0")
    (let* ((d (nl-js--digits x))
           (digits (car d))
           (point (cdr d)))
      (when (< point 0) (setq digits (concat (make-string (- point) ?0) digits) point 0))
      (let ((keep (+ point max)))
        (if (<= (length digits) keep)
            (setq digits (concat digits (make-string (- keep (length digits)) ?0)))
          ;; Round half up on the decimal form, as ICU does.
          (let ((up (>= (aref digits keep) ?5))
                (cut (substring digits 0 keep))
                (i (1- keep)))
            (setq cut (copy-sequence cut))
            (while (and up (>= i 0))
              (if (eq (aref cut i) ?9) (aset cut i ?0) (aset cut i (1+ (aref cut i))) (setq up nil))
              (setq i (1- i)))
            (if up (setq digits (concat "1" cut) point (1+ point))
              (setq digits cut)))))
      (let ((int (if (= point 0) "0" (substring digits 0 point)))
            (frac (substring digits point)))
        (while (and (> (length frac) min) (eq (aref frac (1- (length frac))) ?0))
          (setq frac (substring frac 0 -1)))
        (if (= (length frac) 0) int (concat int "." frac))))))

(defun nl-js--group (s)
  "Put commas in the integer part of the decimal string S."
  (let* ((dot (or (string-search "." s) (length s)))
         (int (substring s 0 dot))
         (n (length int))
         (first (if (= (% n 3) 0) 3 (% n 3)))
         (out (substring int 0 (min first n)))
         (i first))
    (while (< i n)
      (setq out (concat out "," (substring int i (+ i 3))) i (+ i 3)))
    (concat out (substring s dot))))

(defun nl-js--locale-number (x options)
  (let* ((style (nl-js--option options "style" "decimal"))
         (currency (and (equal style "currency") (upcase (nl-js--to-string (nl-js--option options "currency" "")))))
         (dmin (cond (currency (if (equal currency "JPY") 0 2)) (t 0)))
         (dmax (cond (currency dmin) ((equal style "percent") 0) (t 3)))
         (min (nl-js--option options "minimumFractionDigits" nil))
         (max (nl-js--option options "maximumFractionDigits" nil)))
    (when (and currency (equal currency "")) (nl-js--type-error "Currency code is required with currency style"))
    (setq min (if min (nl-js--to-integer min) nil)
          max (if max (nl-js--to-integer max) nil))
    (unless (and (or (not min) (<= 0 min 20)) (or (not max) (<= 0 max 20)))
      (nl-js--range-error "maximumFractionDigits value is out of range"))
    (when (and min max (> min max)) (nl-js--range-error "minimumFractionDigits is greater"))
    (setq min (or min (if max (min dmin max) dmin))
          max (or max (max dmax min)))
    (when (equal style "percent") (setq x (* x 100)))
    (cond
     ((/= x x) "NaN")
     (t (let* ((negative (or (< x 0) (and (floatp x) (= x 0) (< (/ 1.0 x) 0))))
               (a (abs x))
               (body (if (= a 1.0e+INF) "∞" (nl-js--round-decimal a min max))))
          (when (and (not (= a 1.0e+INF))
                     (nl-js--truthy (nl-js--option options "useGrouping" t)))
            (setq body (nl-js--group body)))
          (cond ((equal style "percent") (setq body (concat body "%")))
                (currency (setq body (concat (cond ((equal currency "USD") "$") ((equal currency "EUR") "€")
                                                   ((equal currency "GBP") "£") ((equal currency "JPY") "¥")
                                                   (t (concat currency " ")))
                                             body))))
          (if negative (concat "-" body) body))))))

(defconst nl-js--month-names
  ["January" "February" "March" "April" "May" "June" "July" "August"
   "September" "October" "November" "December"])
(defconst nl-js--day-names
  ["Sunday" "Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday"])

(defun nl-js--short-name (name form)
  (cond ((equal form "long") name)
        ((equal form "narrow") (substring name 0 1))
        (t (substring name 0 3))))

(defun nl-js--locale-date (ms options want)
  "Format the time MS.  WANT is `date', `time' or `both' when OPTIONS name nothing."
  (when (/= ms ms) (nl-js--range-error "Invalid time value"))
  (let* ((c (nl-js--civil ms))
         (weekday (nl-js--option options "weekday" nil))
         (year (nl-js--option options "year" nil))
         (month (nl-js--option options "month" nil))
         (day (nl-js--option options "day" nil))
         (hour (nl-js--option options "hour" nil))
         (minute (nl-js--option options "minute" nil))
         (second (nl-js--option options "second" nil))
         (h12 (nl-js--truthy (nl-js--option options "hour12" t)))
         (has-date (or weekday year month day))
         (has-time (or hour minute second))
         (textual (member month '("long" "short" "narrow")))
         date time)
    (when (or (and (eq want 'date) (not has-date))
              (and (eq want 'both) (not has-date) (not has-time)))
      (setq year "numeric" month "numeric" day "numeric"))
    (when (or (and (eq want 'time) (not has-time))
              (and (eq want 'both) (not has-date) (not has-time)))
      (setq hour "numeric" minute "2-digit" second "2-digit"))
    (cl-flet ((num (n form) (if (equal form "2-digit") (format "%02d" (% n 100)) (number-to-string n))))
      (let* ((wname (and weekday (nl-js--short-name (aref nl-js--day-names (aref c 7)) weekday)))
             (y (and year (num (aref c 0) year)))
             (d (and day (num (aref c 2) day))))
        (cond
         (textual
          (let ((m (nl-js--short-name (aref nl-js--month-names (aref c 1)) month)))
            (setq date (cond (d (concat m " " d (and y (concat ", " y))))
                             (y (concat m " " y))
                             (t m)))
            (when wname (setq date (concat wname ", " date)))))
         (t
          (let* ((m (and month (num (1+ (aref c 1)) month)))
                 (parts (delq nil (list m d y))))
            (when parts (setq date (mapconcat #'identity parts "/")))
            (when wname (setq date (if date (concat wname ", " date) wname))))))
        (when (or hour minute second)
          (let* ((h (aref c 3))
                 (shown (if h12 (let ((x (% h 12))) (if (= x 0) 12 x)) h))
                 (hs (and hour (if (or (equal hour "2-digit") (not h12)) (format "%02d" shown) (number-to-string shown))))
                 (ms2 (and minute (if (or hour second) (format "%02d" (aref c 4)) (number-to-string (aref c 4)))))
                 (ss (and second (if (or hour minute) (format "%02d" (aref c 5)) (number-to-string (aref c 5))))))
            (setq time (mapconcat #'identity (delq nil (list hs ms2 ss)) ":"))
            (when (and hour h12) (setq time (concat time " " (if (< h 12) "AM" "PM")))))))
      (cond ((and date time)
             (concat date (cond ((and textual (equal month "long")) " at ")
                                ((and weekday (not (or month day year))) " ")
                                (t ", "))
                     time))
            (t (or date time))))))

(defun nl-js--init-intl ()
  ;; Intl has NumberFormat only, with the formatting of toLocaleString.
  (let ((intl (nl-js--new-object))
        (proto (nl-js--new-object)))
    (nl-js--defn proto "format" 1 (this x)
      (let ((options (nl-js--get this "__options")))
        (nl-js--utf16 (nl-js--locale-number (nl-js--to-number x) options))))
    (nl-js--defn proto "resolvedOptions" 0 (_this)
      (nl-js--new-object))
    (let ((make (lambda (&optional _locales options &rest _)
                  (let ((o (nl-js--make proto 'Object)))
                    (nl-js--define o "__options"
                                   (if (nl-js--objectp options) options :undefined)
                                   nil nil nil)
                    o))))
      (nl-js--define
       intl "NumberFormat"
       (let ((c (nl-js--closure (lambda (_this &rest a) (apply make a)) "NumberFormat" 0)))
         (aset (aref c 6) 0 (cons 'native (lambda (_new-target &rest a) (apply make a))))
         (nl-js--define c "prototype" proto nil nil nil)
         c)
       t nil t))
    (set (nl-js--global-cell "Intl") intl))
  (let ((np nl-js--number-proto))
    (nl-js--defn np "toLocaleString" 0 (this _locales options)
      (nl-js--utf16 (nl-js--locale-number
                     (cond ((numberp this) this)
                           ((and (nl-js--objectp this) (numberp (aref this 6))) (aref this 6))
                           (t (nl-js--type-error "this is not a number")))
                     options))))
  (let* ((ctor (symbol-value (nl-js--global-cell "Date")))
         (dp (nl-js--get ctor "prototype")))
    (dolist (spec '(("toLocaleString" both) ("toLocaleDateString" date) ("toLocaleTimeString" time)))
      (pcase-let ((`(,name ,want) spec))
        (let ((want want))
          (nl-js--defn dp name 0 (this _locales options)
            (unless (and (nl-js--objectp this) (eq (aref this 3) 'Date))
              (nl-js--type-error "this is not a Date object."))
            (nl-js--utf16 (nl-js--locale-date (aref this 6) options want)))))))
  (nl-js--defn nl-js--array-proto "toLocaleString" 0 (this)
    (let* ((o (nl-js--to-object this))
           (n (nl-js--to-integer (nl-js--get o "length")))
           (i 0) (total 0) parts)
      (while (< i n)
        (nl-js--tick)
        (let* ((v (nl-js--get o i))
               (s (if (memq v '(:undefined :null)) ""
                    (nl-js--to-string (funcall (nl-js--method v "toLocaleString") v)))))
          (setq total (+ total (length s) 1))
          (nl-js--check-length total)
          (push s parts))
        (setq i (1+ i)))
      (mapconcat #'identity (nreverse parts) ","))))

(provide 'nl-js-intl)
;;; nl-js-intl.el ends here
