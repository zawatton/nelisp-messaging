;;; nl-canvas-host-html.el --- A small tolerant reader of HTML pages  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; A canvas program needs few things from its page: the script elements, the
;; canvas and image elements, the elements that have an id and the body.  This
;; reader finds them and drops the rest.  Nesting is not kept.

;;; Code:

(require 'cl-lib)

(defconst nl-canvas-host-html--max-size (* 4 1024 1024)
  "Largest page read.")

(defun nl-canvas-host-html--entities (s)
  "Decode the common character references of the string S."
  (if (not (string-match-p "&" s))
      s
    (replace-regexp-in-string
     "&\\(#[0-9]\\{1,6\\}\\|#x[0-9a-fA-F]\\{1,6\\}\\|amp\\|lt\\|gt\\|quot\\|apos\\|nbsp\\);"
     (lambda (m)
       (let ((name (substring m 1 -1)))
         (pcase name
           ("amp" "&") ("lt" "<") ("gt" ">") ("quot" "\"") ("apos" "'")
           ("nbsp" (string #xa0))
           (_ (let ((n (if (eq (aref name 1) ?x)
                           (string-to-number (substring name 2) 16)
                         (string-to-number (substring name 1)))))
                (if (< 0 n #x110000) (string n) ""))))))
     s t t)))

(defun nl-canvas-host-html--attributes (text)
  "The attributes in TEXT as an alist (NAME . VALUE), names in lower case."
  (let ((pos 0) out)
    (while (string-match
            "[ \t\n\r\f/]*\\([^ \t\n\r\f/>=]+\\)\\(?:[ \t\n\r\f]*=[ \t\n\r\f]*\\(\"[^\"]*\"\\|'[^']*'\\|[^ \t\n\r\f>]+\\)\\)?"
            text pos)
      (setq pos (match-end 0))
      (let ((name (downcase (match-string 1 text)))
            (value (or (match-string 2 text) "")))
        (when (and (> (length value) 1) (memq (aref value 0) '(?\" ?')))
          (setq value (substring value 1 -1)))
        (unless (assoc name out)
          (push (cons name (nl-canvas-host-html--entities value)) out))))
    (nreverse out)))

(defun nl-canvas-host-html--tag-end (html pos)
  "The position of the > that closes the tag whose attributes start at POS."
  (let ((n (length html)) (quote nil) (end nil) (i pos))
    (while (and (< i n) (not end))
      (let ((c (aref html i)))
        (cond (quote (when (eq c quote) (setq quote nil)))
              ((eq c ?>) (setq end i))
              ((and (memq c '(?\" ?'))
                    (> i pos)
                    (string-match-p "=[ \t\n\r]*\\'" (substring html (max pos (- i 8)) i)))
               (setq quote c))))
      (setq i (1+ i)))
    end))

(defun nl-canvas-host-html-parse (html)
  "Read the page HTML.
Return a list of items in document order: (script ATTRIBUTES TEXT),
(element TAG ATTRIBUTES TEXT PARENT) and (body ATTRIBUTES).  Only canvases,
images and elements with an id are listed; PARENT is the number of the listed
element around one, counted from 0, or nil for none."
  (let ((pos 0) (n (length html)) (count 0) (elements 0) (depth 0) out open
        (case-fold-search t))
    (while (and (< pos n) (string-match "<\\(!--\\|/?[a-zA-Z][-a-zA-Z0-9]*\\)" html pos))
      (let ((name (match-string 1 html))
            (after (match-end 0)))
        (if (equal name "!--")
            (setq pos (if (string-match "-->" html after) (match-end 0) n))
          (if (eq (aref name 0) ?/)
              ;; Close the nearest open element of this name, if any.
              (let* ((tag (downcase (substring name 1)))
                     (at (cl-position tag open :key #'car :test #'equal)))
                (when at
                  (setq open (nthcdr (1+ at) open)
                        depth (- depth (1+ at))))
                (setq pos after))
            (let ((end (nl-canvas-host-html--tag-end html after)))
            (if (not end)
                (setq pos n)
              (let ((tag (downcase name))
                    (attrs (nl-canvas-host-html--attributes (substring html after end))))
                (setq pos (1+ end)
                      count (1+ count))
                (when (> count 50000)
                  (setq pos n))
                (cond
                 ((member tag '("script" "style" "textarea" "title"))
                  ;; Their text is taken whole, so they never stay open.
                  (let* ((close (string-match (concat "</" tag "[ \t\n\r]*>") html pos))
                         (text (substring html pos (or close n))))
                    (setq pos (if close (match-end 0) n))
                    (cond ((equal tag "script") (push (list 'script attrs text) out))
                          ((assoc "id" attrs)
                           (push (list 'element tag attrs (nl-canvas-host-html--entities text)
                                       (cl-some #'cdr open))
                                 out)
                           (setq elements (1+ elements))))))
                 ((equal tag "body") (push (list 'body attrs) out))
                 (t
                  (let (index)
                    (when (or (member tag '("canvas" "img")) (assoc "id" attrs))
                      (let ((stop (or (string-search "<" html pos) n)))
                        (push (list 'element tag attrs
                                    (nl-canvas-host-html--entities
                                     (string-trim (substring html pos (min stop (+ pos 10000)))))
                                    (cl-some #'cdr open))
                              out))
                      (setq index elements
                            elements (1+ elements)))
                    ;; Deeper than any page goes, elements are siblings.
                    (unless (or (< 500 depth)
                                (eq (aref html (1- end)) ?/)
                                (member tag '("html" "head" "body" "area" "base" "br" "col" "embed"
                                              "hr" "img" "input" "link" "meta" "source" "track" "wbr")))
                      (push (cons tag index) open)
                      (setq depth (1+ depth)))))))))))))
    (nreverse out)))

(provide 'nl-canvas-host-html)
;;; nl-canvas-host-html.el ends here
