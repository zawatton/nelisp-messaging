;;; nl-jsregexp.el --- ECMAScript regular expressions  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;; Version: 0.1.0

;;; Commentary:

;; A backtracking matcher for the RegExp of ECMAScript.  See README.org.
;;
;;   (nl-jsregexp-exec (nl-jsregexp-compile "(?<=\\$)\\d+" "") "costs $15" 0)
;;     => [7 9]

;;; Code:

(require 'nl-jsregexp-common)
(require 'nl-jsregexp-parse)
(require 'nl-jsregexp-compile)

(defvar nl-jsregexp-default-step-limit 10000000
  "Steps one `nl-jsregexp-exec' may take when it is given no limit.")

(defconst nl-jsregexp--eval-depth 12000
  "Depth of Lisp evaluation allowed while compiling and matching.")

;; A compiled regexp is the vector
;;   [nl-jsregexp SOURCE FLAGS GROUPS NAMES MAIN CONTEXT REGISTERS
;;    PREFIX FIRST ANCHORED]

(defun nl-jsregexp-p (object)
  "Non-nil if OBJECT is a compiled regular expression."
  (and (vectorp object)
       (= (length object) 11)
       (eq (aref object 0) 'nl-jsregexp)))

(defun nl-jsregexp--check (re)
  "Signal an error unless RE is a compiled regular expression."
  (unless (nl-jsregexp-p re)
    (signal 'wrong-type-argument (list 'nl-jsregexp-p re))))

(defun nl-jsregexp--parse-flags (flags)
  "Return the list of characters of FLAGS, or signal a syntax error."
  (let ((i 0)
        (seen nil))
    (unless (and (stringp flags) (<= (length flags) 8))
      (signal 'nl-jsregexp-syntax-error (list "Invalid flags")))
    (while (< i (length flags))
      (let ((c (aref flags i)))
        (unless (and (memq c '(?d ?g ?i ?m ?s ?u ?v ?y)) (not (memq c seen)))
          (signal 'nl-jsregexp-syntax-error (list "Invalid flags")))
        (push c seen)
        (setq i (1+ i))))
    (when (and (memq ?u seen) (memq ?v seen))
      (signal 'nl-jsregexp-syntax-error (list "Invalid flags")))
    (nreverse seen)))

(defun nl-jsregexp-compile (source &optional flags)
  "Compile the pattern SOURCE with the string FLAGS of dgimsuvy.
Signal `nl-jsregexp-syntax-error' where JavaScript's RegExp throws a
SyntaxError, `nl-jsregexp-limit' for a pattern that is too large and
`nl-jsregexp-unsupported' for a Unicode property without a table."
  (unless (stringp source)
    (signal 'wrong-type-argument (list 'stringp source)))
  (when (> (length source) nl-jsregexp-max-source-length)
    (signal 'nl-jsregexp-limit (list "pattern too long")))
  (let* ((list (nl-jsregexp--parse-flags (or flags "")))
         (max-lisp-eval-depth (max max-lisp-eval-depth nl-jsregexp--eval-depth))
         (parsed (nl-jsregexp--parse source
                                     (and (or (memq ?u list) (memq ?v list)) t)
                                     (and (memq ?v list) t)
                                     (and (memq ?i list) t)))
         (groups (nth 1 parsed))
         (x (make-vector 10 nil))
         (built (nl-jsregexp--build (car parsed) groups list x)))
    (aset x 2 (make-vector (nth 1 built) nil))
    (aset x 3 (make-vector 96 nil))
    (vector 'nl-jsregexp (copy-sequence source) (copy-sequence (or flags ""))
            groups (nth 2 parsed) (car built) x (nth 1 built)
            (nth 2 built) (nth 3 built) (nth 4 built))))

(defun nl-jsregexp-source (re)
  "Return the pattern RE was compiled from."
  (nl-jsregexp--check re)
  (aref re 1))

(defun nl-jsregexp-flags (re)
  "Return the flags RE was compiled with."
  (nl-jsregexp--check re)
  (aref re 2))

(defun nl-jsregexp-group-count (re)
  "Return the number of capture groups of RE."
  (nl-jsregexp--check re)
  (aref re 3))

(defun nl-jsregexp-named-groups (re)
  "Return the group names of RE as a list of (NAME INDEX...).
The names are in the order of their first appearance.  A name has several
indices if it is used in different alternatives."
  (nl-jsregexp--check re)
  (mapcar #'copy-sequence (aref re 4)))

(defun nl-jsregexp-group-names (re)
  "Return a vector with the name, or nil, of each capture group of RE.
Element 0 is for group 1."
  (nl-jsregexp--check re)
  (let ((names (make-vector (aref re 3) nil)))
    (dolist (entry (aref re 4))
      (dolist (index (cdr entry))
        (aset names (1- index) (car entry))))
    names))

(defun nl-jsregexp--attempt (re x i)
  "Try the compiled RE with context X at I.  Return the match vector or nil."
  (let ((regs (aref x 2)))
    (fillarray regs nil)
    (aset x 4 0)
    (when (> (length regs) 32)
      (nl-jsregexp--spend x (ash (length regs) -5)))
    (nl-jsregexp--spend x 1)
    (when (nl-jsregexp--run x (aref re 5) i 0)
      (let* ((n (* 2 (1+ (aref re 3))))
             (result (make-vector n nil))
             (k 2))
        (aset result 0 i)
        (aset result 1 (aref x 9))
        (while (< k n)
          (aset result k (aref regs k))
          (setq k (1+ k)))
        result))))

(defun nl-jsregexp--search (re x start)
  "Search for the compiled RE with context X from START."
  (let* ((s (aref x 0))
         (len (aref x 1))
         (flags (aref re 2))
         (unicode (and (or (seq-position flags ?u) (seq-position flags ?v)) t))
         (prefix (aref re 8))
         (first (aref re 9))
         (i start)
         (found nil))
    (cond
     ((seq-position flags ?y)
      (nl-jsregexp--attempt re x i))
     ((aref re 10)
      (and (= i 0) (nl-jsregexp--attempt re x 0)))
     ;; A unibyte string is searched as Latin-1 only for an ASCII prefix.
     ((and prefix (or (multibyte-string-p s)
                      (= (string-bytes prefix) (length prefix))))
      (while (and (not found) i (setq i (string-search prefix s i)))
        (setq found (nl-jsregexp--attempt re x i)
              i (and (< i len) (1+ i))))
      found)
     (first
      (let ((test (aref first 0))
            (table (aref first 1))
            (boundary (aref first 2))
            c v)
        (while (and (not found) (< i len))
          (setq c (aref s i))
          (if (< c 128)
              (progn
                (setq v (aref table c))
                (when (and (if v (eq v t) (funcall test c))
                           (not (and boundary (> i 0)
                                     (nl-jsregexp--word-char-p (aref s (1- i))))))
                  (setq found (nl-jsregexp--attempt re x i)))
                (setq i (1+ i)))
            (let ((w 1))
              (when (and unicode (= (nl-jsregexp--width-at s i len) 2))
                (setq c (nl-jsregexp--pair-value c (aref s (1+ i)))
                      w 2))
              ;; A whole astral character starts two code units.
              (when (or (and (not unicode) (> c #xffff)) (funcall test c))
                (setq found (nl-jsregexp--attempt re x i)))
              (setq i (+ i w))))))
      found)
     (t
      (while (and (not found) i)
        (setq found (nl-jsregexp--attempt re x i)
              i (and (< i len)
                     (+ i (if unicode (nl-jsregexp--width-at s i len) 1)))))
      found))))

(defun nl-jsregexp-exec (re string start &optional step-limit)
  "Match the compiled regexp RE against STRING from the position START.
Without the y flag the first match at or after START is found; with it
the match must begin at START.  Return nil, or a vector [START0 END0
START1 END1 ...] with nil for groups that took no part.  Positions count
the elements of STRING.  Signal `nl-jsregexp-limit' after STEP-LIMIT
steps, or `nl-jsregexp-default-step-limit' of them."
  (nl-jsregexp--check re)
  (unless (stringp string)
    (signal 'wrong-type-argument (list 'stringp string)))
  (unless (integerp start)
    (signal 'wrong-type-argument (list 'integerp start)))
  (let ((len (length string))
        (x (aref re 6))
        (flags (aref re 2))
        (max-lisp-eval-depth (max max-lisp-eval-depth nl-jsregexp--eval-depth)))
    (setq start (max start 0))
    (when (<= start len)
      ;; In Unicode mode a position inside a pair means the pair.
      (when (and (or (seq-position flags ?u) (seq-position flags ?v))
                 (> start 0) (< start len)
                 (= (nl-jsregexp--width-before string (1+ start)) 2))
        (setq start (1- start)))
      (aset x 0 string)
      (aset x 1 len)
      (aset x 7 (or step-limit nl-jsregexp-default-step-limit))
      (unwind-protect
          (nl-jsregexp--search re x start)
        ;; Keep neither the string nor a large stack.
        (aset x 0 nil)
        (when (> (length (aref x 3)) 3000)
          (aset x 3 (make-vector 96 nil)))))))

(provide 'nl-jsregexp)
;;; nl-jsregexp.el ends here
