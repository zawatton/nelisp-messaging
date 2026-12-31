;;; nl-image-xml.el --- A small XML reader for SVG  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Reads a document into nodes (TAG ATTRIBUTES . CHILDREN): TAG is a string,
;; ATTRIBUTES an alist of strings and CHILDREN nodes and strings.  Nothing is
;; loaded from outside the text: a document type with an internal subset and
;; any entity but the five of XML are refused.

;;; Code:

(require 'nl-image-common)

(defconst nl-image-xml-max-bytes (* 2 1024 1024))
(defconst nl-image-xml-max-nodes 30000)
(defconst nl-image-xml-max-depth 64)

(defun nl-image-xml--find (string needle from)
  "Return where NEEDLE starts in STRING at or after FROM, or signal an error."
  (let ((i from)
        (n (- (length string) (length needle)))
        (first (aref needle 0))
        (found nil))
    (while (and (not found) (<= i n))
      (if (and (= (aref string i) first)
               (equal (substring string i (+ i (length needle))) needle))
          (setq found i)
        (setq i (1+ i))))
    (unless found
      (nl-image--error 'bad-data "unfinished XML"))
    found))

(defun nl-image-xml--text (string)
  "Decode the UTF-8 bytes STRING and replace its character references."
  (let ((text (decode-coding-string string 'utf-8-unix))
        (parts nil)
        (start 0)
        (i 0))
    (let ((n (length text)))
      (while (< i n)
        (if (/= (aref text i) ?&)
            (setq i (1+ i))
          (let ((end (1+ i)))
            (while (and (< end n) (< (- end i) 12) (/= (aref text end) ?\;))
              (setq end (1+ end)))
            (unless (and (< end n) (= (aref text end) ?\;))
              (nl-image--error 'bad-data "bad reference"))
            (let ((name (substring text (1+ i) end))
                  (char nil))
              (setq char
                    (cond ((equal name "lt") ?<)
                          ((equal name "gt") ?>)
                          ((equal name "amp") ?&)
                          ((equal name "quot") ?\")
                          ((equal name "apos") ?')
                          ((string-match "\\`#[0-9]+\\'" name)
                           (string-to-number (substring name 1)))
                          ((string-match "\\`#x[0-9a-fA-F]+\\'" name)
                           (string-to-number (substring name 2) 16))))
              (unless (and char (> char 0) (< char #x110000)
                           (not (and (>= char #xd800) (< char #xe000))))
                (nl-image--error 'unsupported "entity %s is not allowed" name))
              (push (substring text start i) parts)
              (push (char-to-string char) parts)
              (setq i (1+ end) start i))))))
    (if parts
        (progn (push (substring text start) parts)
               (apply #'concat (nreverse parts)))
      text)))

(defsubst nl-image-xml--space-p (c)
  (or (= c ?\s) (= c ?\n) (= c ?\t) (= c ?\r)))

(defsubst nl-image-xml--name-end-p (c)
  (or (nl-image-xml--space-p c) (= c ?/) (= c ?>) (= c ?=) (= c ?<)))

(defun nl-image-xml-parse (string)
  "Return the root node of the XML document in the unibyte STRING."
  (let ((n (length string))
        (i 0)
        ;; Open elements, innermost first, as (TAG ATTRS . REVERSED-CHILDREN).
        (stack nil)
        (depth 0)
        (count 0)
        (root nil))
    (when (> n nl-image-xml-max-bytes)
      (nl-image--error 'limit "document too large"))
    (nl-image--spend n)
    (while (< i n)
      (if (/= (aref string i) ?<)
          (let ((from i))
            (while (and (< i n) (/= (aref string i) ?<))
              (setq i (1+ i)))
            (when stack
              (let ((text (nl-image-xml--text (substring string from i))))
                (push text (cddr (car stack))))))
        (when (>= (1+ i) n)
          (nl-image--error 'bad-data "unfinished XML"))
        (let ((c (aref string (1+ i))))
          (cond
           ((= c ??)
            (setq i (+ 2 (nl-image-xml--find string "?>" (+ i 2)))))
           ((= c ?!)
            (cond
             ((eql (string-match-p "<!--" (substring string i (min n (+ i 4)))) 0)
              (setq i (+ 3 (nl-image-xml--find string "-->" (+ i 4)))))
             ((equal (substring string i (min n (+ i 9))) "<![CDATA[")
              (let ((end (nl-image-xml--find string "]]>" (+ i 9))))
                (when stack
                  (push (decode-coding-string (substring string (+ i 9) end) 'utf-8-unix)
                        (cddr (car stack))))
                (setq i (+ end 3))))
             (t
              (let ((end (nl-image-xml--find string ">" i))
                    (j i))
                (while (< j end)
                  (when (= (aref string j) ?\[)
                    (nl-image--error 'unsupported "entity declarations are refused"))
                  (setq j (1+ j)))
                (setq i (1+ end))))))
           ((= c ?/)
            (let* ((end (nl-image-xml--find string ">" i))
                   (name (string-trim (substring string (+ i 2) end)))
                   (node (car stack)))
              (unless (and node (equal name (car node)))
                (nl-image--error 'bad-data "mismatched tags"))
              (setcdr (cdr node) (nreverse (cddr node)))
              (setq stack (cdr stack) depth (1- depth) i (1+ end))
              (unless stack
                (setq root node i n))))
           (t
            (let ((from (1+ i))
                  (attrs nil)
                  (open t)
                  (empty nil))
              (setq i from)
              (while (and (< i n) (not (nl-image-xml--name-end-p (aref string i))))
                (setq i (1+ i)))
              (when (= i from)
                (nl-image--error 'bad-data "bad tag"))
              (let ((tag (substring string from i)))
                (while open
                  (while (and (< i n) (nl-image-xml--space-p (aref string i)))
                    (setq i (1+ i)))
                  (when (>= i n)
                    (nl-image--error 'bad-data "unfinished tag"))
                  (cond
                   ((= (aref string i) ?>) (setq open nil i (1+ i)))
                   ((= (aref string i) ?/)
                    (unless (and (< (1+ i) n) (= (aref string (1+ i)) ?>))
                      (nl-image--error 'bad-data "bad tag"))
                    (setq open nil empty t i (+ i 2)))
                   (t
                    (let ((a i)
                          (name nil))
                      (while (and (< i n) (not (nl-image-xml--name-end-p (aref string i))))
                        (setq i (1+ i)))
                      (when (= i a)
                        (nl-image--error 'bad-data "bad attribute"))
                      (setq name (substring string a i))
                      (while (and (< i n) (nl-image-xml--space-p (aref string i)))
                        (setq i (1+ i)))
                      (unless (and (< i n) (= (aref string i) ?=))
                        (nl-image--error 'bad-data "attribute without value"))
                      (setq i (1+ i))
                      (while (and (< i n) (nl-image-xml--space-p (aref string i)))
                        (setq i (1+ i)))
                      (unless (and (< i n) (memq (aref string i) '(?\" ?')))
                        (nl-image--error 'bad-data "attribute without quotes"))
                      (let ((end (nl-image-xml--find string (char-to-string (aref string i))
                                                     (1+ i))))
                        (push (cons name (nl-image-xml--text (substring string (1+ i) end)))
                              attrs)
                        (setq i (1+ end)))
                      (nl-image--spend 20)
                      (when (> (length attrs) 100)
                        (nl-image--error 'limit "too many attributes"))))))
                (setq count (1+ count))
                (when (> count nl-image-xml-max-nodes)
                  (nl-image--error 'limit "too many elements"))
                (let ((node (cons tag (cons (nreverse attrs) nil))))
                  (when stack
                    (push node (cddr (car stack))))
                  (if empty
                      (unless stack
                        (setq root node i n))
                    (push node stack)
                    (setq depth (1+ depth))
                    (when (> depth nl-image-xml-max-depth)
                      (nl-image--error 'limit "elements nested too deeply")))))))))))
    (unless root
      (nl-image--error 'bad-data "no complete root element"))
    root))

(provide 'nl-image-xml)
;;; nl-image-xml.el ends here
