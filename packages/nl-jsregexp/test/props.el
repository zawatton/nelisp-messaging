;;; props.el --- Property values over all code points  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Load after setting `nl-jsregexp-props-file' to a names file of props.mjs.
;; The package's lookup is asked about every code point, and each property
;; prints its ranges as props.mjs does.  \p{...} is then matched at both ends
;; of every range and just outside; a wrong answer prints a line.

;;; Code:

;; The package must not ask the runtime for Unicode data: take it away.
(fmakunbound 'get-char-code-property)
;; GNU Emacs keeps this variable bound: empty it there.
(condition-case nil
    (makunbound 'char-script-table)
  (error (set 'char-script-table nil)))

(require 'nl-jsregexp)

(defun nlp--walk (value)
  "Return a table from each result of VALUE to its ranges of code points."
  (let ((table (make-hash-table :test 'eq))
        (c 1)
        (first 0)
        (current (funcall value 0))
        next)
    (while (<= c #x110000)
      (setq next (and (< c #x110000) (funcall value c)))
      (unless (eq next current)
        (puthash current (cons (cons first (1- c)) (gethash current table)) table)
        (setq current next
              first c))
      (setq c (1+ c)))
    table))

(defun nlp--merge (ranges)
  "Sort RANGES and join those that touch."
  (let (out)
    (dolist (r (sort ranges (lambda (a b) (< (car a) (car b)))))
      (if (and out (<= (car r) (1+ (cdr (car out)))))
          (setcdr (car out) (max (cdr r) (cdr (car out))))
        (push (cons (car r) (cdr r)) out)))
    (nreverse out)))

(defun nlp--matches (re c)
  "Non-nil if RE matches the character C."
  (and (>= c 0) (< c #x110000)
       (nl-jsregexp-exec re (string c) 0)))

(defun nlp (kind &rest names)
  "Print the ranges of the values NAMES of the property KIND."
  (require 'nl-jsregexp-tables)
  (let ((table
         (nlp--walk
          (cond
           ((equal kind "gc") #'nl-jsregexp--category)
           (t (let ((runs (if (equal kind "sc") nl-jsregexp-tables-script-runs
                            nl-jsregexp-tables-extension-runs))
                    (shift (if (equal kind "sc") 8 10)))
                (lambda (c) (nl-jsregexp--run-value runs shift c))))))))
    (dolist (name names)
      (let ((leaf (nl-jsregexp--property kind name))
            ranges)
        (maphash (lambda (value list)
                   (when (cond
                          ((equal kind "gc") (memq value (cdr leaf)))
                          ((equal kind "sc") (eq value (nth 1 leaf)))
                          (t (memq (nth 1 leaf)
                                   (append (aref nl-jsregexp-tables-extension-sets
                                                 value)
                                           nil))))
                     (setq ranges (append list ranges))))
                 table)
        (setq ranges (nlp--merge ranges))
        (princ (format "%s %s %s\n" kind name
                       (mapconcat (lambda (r) (format "%d-%d" (car r) (cdr r)))
                                  ranges ",")))
        (let ((re (nl-jsregexp-compile (format "\\p{%s=%s}" kind name) "u")))
          (dolist (r ranges)
            (unless (and (nlp--matches re (car r)) (nlp--matches re (cdr r))
                         (not (nlp--matches re (1- (car r))))
                         (not (nlp--matches re (1+ (cdr r)))))
              (princ (format "%s %s wrong match at %d-%d\n"
                             kind name (car r) (cdr r))))))))))

(load nl-jsregexp-props-file nil t)

;;; props.el ends here
