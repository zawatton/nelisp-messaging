;;; compare.el --- Run the cases made by compare.mjs  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Load after setting `nl-jsregexp-compare-file' to a cases file.  Each case
;; prints one line in the form compare.mjs writes for node.  A case in Unicode
;; mode with surrogate pairs in its input is also run with the whole
;; characters in the input, and a difference after mapping the positions is
;; printed as a line of its own.

;;; Code:

;; The package must not ask the runtime for Unicode data: take it away.
(fmakunbound 'get-char-code-property)
;; GNU Emacs keeps this variable bound: empty it there.
(condition-case nil
    (makunbound 'char-script-table)
  (error (set 'char-script-table nil)))

(require 'nl-jsregexp)

(defun nlc--join (units)
  "Return (STRING . MAP) for UNITS with surrogate pairs joined.
MAP turns a position in UNITS into one in STRING, or nil inside a pair."
  (let ((map (make-vector (1+ (length units)) nil))
        (chars nil)
        (i 0)
        (j 0))
    (while units
      (aset map i j)
      (let ((c (car units)))
        (setq units (cdr units)
              i (1+ i))
        (when (and (nl-jsregexp--high-surrogate-p c) units
                   (nl-jsregexp--low-surrogate-p (car units)))
          (setq c (nl-jsregexp--pair-value c (car units))
                units (cdr units)
                i (1+ i)))
        (push c chars)
        (setq j (1+ j))))
    (aset map i j)
    (cons (apply #'string (nreverse chars)) map)))

(defun nlc--pair (from to map)
  "Format the positions FROM TO, translated by MAP if it is non-nil."
  (cond ((not from) "-")
        (map (format "%s,%s" (aref map from) (aref map to)))
        (t (format "%d,%d" from to))))

(defun nlc--format (re match map)
  "Format MATCH of RE with positions translated by MAP."
  (if (not match)
      "null"
    (let ((parts (list "M"))
          (k 0))
      (while (< k (length match))
        (push (nlc--pair (aref match k) (aref match (1+ k)) map) parts)
        (setq k (+ k 2)))
      (dolist (entry (nl-jsregexp-named-groups re))
        (let (from to)
          (dolist (index (cdr entry))
            (when (aref match (* 2 index))
              (setq from (aref match (* 2 index))
                    to (aref match (1+ (* 2 index))))))
          (push (format "%s=%s"
                        (mapconcat #'number-to-string
                                   (nlc--units (car entry)) ".")
                        (nlc--pair from to map))
                parts)))
      (mapconcat #'identity (nreverse parts) " "))))

(defun nlc--units (string)
  "Return the UTF-16 code units of STRING."
  (let (units)
    (dolist (c (append string nil))
      (if (> c #xffff)
          (progn (push (+ #xd800 (ash (- c #x10000) -10)) units)
                 (push (+ #xdc00 (logand (- c #x10000) #x3ff)) units))
        (push c units)))
    (nreverse units)))

(defun nlc--run (pattern flags string start map)
  "Return the result line of one case."
  (condition-case error
      (let ((re (nl-jsregexp-compile pattern flags)))
        (nlc--format re (nl-jsregexp-exec re string start 2000000) map))
    (nl-jsregexp-syntax-error "E")
    (nl-jsregexp-unsupported "U")
    (nl-jsregexp-limit "L")
    (error (format "X %S" error))))

(defun nlc (id pattern flags input start)
  "Run case ID: PATTERN, FLAGS and INPUT are lists of code units."
  (let* ((source (apply #'string pattern))
         (flag-string (apply #'string flags))
         (result (nlc--run source flag-string (apply #'string input) start nil)))
    (princ (format "%d %s\n" id result))
    (when (and (or (memq ?u flags) (memq ?v flags))
               (= start 0)
               (string-prefix-p "M" result))
      (let ((joined (nlc--join input)))
        (when (< (length (car joined)) (length input))
          (let* ((re (nl-jsregexp-compile source flag-string))
                 (units (nl-jsregexp-exec re (apply #'string input) 0))
                 (expected (nlc--format re units (cdr joined)))
                 (whole (nlc--run source flag-string (car joined) 0 nil)))
            (unless (or (equal expected whole)
                        ;; A position inside a pair has no counterpart.
                        (string-match-p "nil" expected))
              (princ (format "%d whole %s != %s\n" id whole expected)))))))))

(load nl-jsregexp-compare-file nil t)

;;; compare.el ends here
