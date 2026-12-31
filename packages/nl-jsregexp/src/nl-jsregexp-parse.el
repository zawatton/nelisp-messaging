;;; nl-jsregexp-parse.el --- ECMAScript pattern parser  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The grammar of ECMA-262 (2024) patterns with the leniency of Annex B
;; without the u flag, and duplicate group names in different alternatives.
;;
;; The tree made here has these nodes: an integer is a literal character;
;; (seq NODE...), (alt NODE...), (cap INDEX NODE), (rep NODE MIN MAX GREEDY
;; FIRST END) where FIRST and END bound the groups inside NODE, (look BEHIND
;; NEGATE NODE), (ref NIL NAME) or (ref INDICES), (set NEGATE CLASS),
;; (vset NEGATE CLASS), (any), (bol), (eol), (wb NEGATE).  CLASS is
;; (ranges (LO . HI)...), (gc CATEGORY...), (str STRING...), (or CLASS...),
;; (and CLASS...), (diff CLASS...) or (not CLASS); a STRING is a list of
;; characters.

;;; Code:

(require 'nl-jsregexp-common)
(require 'nl-jsregexp-unicode)

(defvar nl-jsregexp--src nil "The pattern as a vector of code points.")
(defvar nl-jsregexp--len 0 "Length of `nl-jsregexp--src'.")
(defvar nl-jsregexp--pos 0 "Parser position in `nl-jsregexp--src'.")
(defvar nl-jsregexp--u nil "Non-nil in Unicode mode (flag u or v).")
(defvar nl-jsregexp--v nil "Non-nil with flag v.")
(defvar nl-jsregexp--i nil "Non-nil with flag i.")
(defvar nl-jsregexp--named nil "Non-nil if \\k must name a group.")
(defvar nl-jsregexp--total 0 "Number of capture groups in the whole pattern.")
(defvar nl-jsregexp--next-group 1 "Index of the next capture group.")
(defvar nl-jsregexp--names nil "Entries (NAME (INDEX . PATH)...), newest first.")
(defvar nl-jsregexp--path nil "List of (DISJUNCTION . ALTERNATIVE) around.")
(defvar nl-jsregexp--disjunctions 0 "Number of disjunctions seen.")
(defvar nl-jsregexp--depth 0 "Current nesting of groups and classes.")
(defvar nl-jsregexp--look-depth 0 "Current nesting of lookarounds.")
(defvar nl-jsregexp--refs nil "The named back reference nodes.")

(defun nl-jsregexp--fail (format &rest args)
  "Signal `nl-jsregexp-syntax-error' with FORMAT and ARGS."
  (signal 'nl-jsregexp-syntax-error (list (apply #'format format args))))

(defun nl-jsregexp--peek (&optional k)
  "Return the character K places ahead, or -1 at the end."
  (let ((p (+ nl-jsregexp--pos (or k 0))))
    (if (< p nl-jsregexp--len) (aref nl-jsregexp--src p) -1)))

(defun nl-jsregexp--eat (c)
  "Consume the character C if it is next and return non-nil."
  (when (eq (nl-jsregexp--peek) c)
    (setq nl-jsregexp--pos (1+ nl-jsregexp--pos))
    t))

(defun nl-jsregexp--next ()
  "Consume and return the next character."
  (let ((c (nl-jsregexp--peek)))
    (setq nl-jsregexp--pos (1+ nl-jsregexp--pos))
    c))

(defun nl-jsregexp--points (source)
  "Return SOURCE as a vector of code points, joining surrogate pairs."
  (let* ((n (length source))
         (v (make-vector n 0))
         (i 0)
         (j 0))
    (while (< i n)
      (let ((c (aref source i)))
        (when (and (nl-jsregexp--high-surrogate-p c) (< (1+ i) n)
                   (nl-jsregexp--low-surrogate-p (aref source (1+ i))))
          (setq i (1+ i)
                c (nl-jsregexp--pair-value c (aref source i))))
        (aset v j c)
        (setq i (1+ i)
              j (1+ j))))
    (if (= j n) v
      (let ((w (make-vector j 0)))
        (while (> j 0)
          (setq j (1- j))
          (aset w j (aref v j)))
        w))))

(defun nl-jsregexp--prescan ()
  "Count the capture groups and notice group names before parsing."
  (let ((i 0)
        (class 0)
        (count 0)
        (named nil))
    (while (< i nl-jsregexp--len)
      (let ((c (aref nl-jsregexp--src i)))
        (cond
         ((eq c ?\\) (setq i (1+ i)))
         ((eq c ?\[) (when (or (= class 0) nl-jsregexp--v)
                       (setq class (1+ class))))
         ((eq c ?\]) (when (> class 0) (setq class (1- class))))
         ((and (eq c ?\() (= class 0))
          (if (not (and (< (1+ i) nl-jsregexp--len)
                        (eq (aref nl-jsregexp--src (1+ i)) ??)))
              (setq count (1+ count))
            (when (and (< (+ i 3) nl-jsregexp--len)
                       (eq (aref nl-jsregexp--src (+ i 2)) ?<)
                       (not (memq (aref nl-jsregexp--src (+ i 3)) '(?= ?!))))
              (setq count (1+ count)
                    named t)))))
        (setq i (1+ i))))
    (when (> count nl-jsregexp-max-groups)
      (signal 'nl-jsregexp-limit (list "too many capture groups")))
    (setq nl-jsregexp--total count
          nl-jsregexp--named (or nl-jsregexp--u named))))

;;; Numbers and escapes

(defun nl-jsregexp--hex-value (c)
  "Return the value of the hexadecimal digit C, or nil."
  (cond ((and (>= c ?0) (<= c ?9)) (- c ?0))
        ((and (>= c ?a) (<= c ?f)) (- c 87))
        ((and (>= c ?A) (<= c ?F)) (- c 55))))

(defun nl-jsregexp--hex (count)
  "Consume exactly COUNT hexadecimal digits and return their value, or nil."
  (let ((k 0)
        (value 0))
    (while (and value (< k count))
      (let ((d (nl-jsregexp--hex-value (nl-jsregexp--peek k))))
        (setq value (and d (+ (* value 16) d))
              k (1+ k))))
    (when value (setq nl-jsregexp--pos (+ nl-jsregexp--pos count)))
    value))

(defun nl-jsregexp--unicode-escape (unicode)
  "Parse what follows \\u.  Return the character, or nil if it is no escape.
Use the Unicode mode syntax if UNICODE is non-nil."
  (if (and unicode (eq (nl-jsregexp--peek) ?{))
      (let ((start nl-jsregexp--pos)
            (value 0)
            (digits 0)
            d)
        (setq nl-jsregexp--pos (1+ nl-jsregexp--pos))
        (while (setq d (nl-jsregexp--hex-value (nl-jsregexp--peek)))
          (setq value (min #x110000 (+ (* value 16) d))
                digits (1+ digits)
                nl-jsregexp--pos (1+ nl-jsregexp--pos)))
        (if (and (> digits 0) (<= value #x10ffff) (nl-jsregexp--eat ?}))
            value
          (setq nl-jsregexp--pos start)
          nil))
    (let ((value (nl-jsregexp--hex 4)))
      (when (and unicode value (nl-jsregexp--high-surrogate-p value)
                 (eq (nl-jsregexp--peek) ?\\) (eq (nl-jsregexp--peek 1) ?u))
        (let ((start nl-jsregexp--pos))
          (setq nl-jsregexp--pos (+ nl-jsregexp--pos 2))
          (let ((low (nl-jsregexp--hex 4)))
            (if (and low (nl-jsregexp--low-surrogate-p low))
                (setq value (nl-jsregexp--pair-value value low))
              (setq nl-jsregexp--pos start)))))
      value)))

(defun nl-jsregexp--octal (first)
  "Parse the legacy octal escape that starts with the digit FIRST."
  (let ((value (- first ?0))
        (more (if (<= first ?3) 2 1)))
    (while (and (> more 0) (>= (nl-jsregexp--peek) ?0) (<= (nl-jsregexp--peek) ?7))
      (setq value (+ (* value 8) (- (nl-jsregexp--next) ?0))
            more (1- more)))
    value))

(defun nl-jsregexp--ascii-letter-p (c)
  "Non-nil if C is an ASCII letter."
  (or (and (>= c ?a) (<= c ?z)) (and (>= c ?A) (<= c ?Z))))

(defun nl-jsregexp--character-escape (in-class)
  "Parse a character escape after the backslash and return the character.
IN-CLASS is non-nil inside a class."
  (let ((c (nl-jsregexp--next)))
    (cond
     ((eq c -1) (nl-jsregexp--fail "\\ at end of pattern"))
     ((eq c ?t) 9)
     ((eq c ?n) 10)
     ((eq c ?v) 11)
     ((eq c ?f) 12)
     ((eq c ?r) 13)
     ((eq c ?c)
      (let ((d (nl-jsregexp--peek)))
        (cond
         ((or (nl-jsregexp--ascii-letter-p d)
              (and in-class (not nl-jsregexp--u)
                   (or (and (>= d ?0) (<= d ?9)) (eq d ?_))))
          (setq nl-jsregexp--pos (1+ nl-jsregexp--pos))
          (% d 32))
         (nl-jsregexp--u (nl-jsregexp--fail "Invalid unicode escape"))
         ;; The backslash stands for itself and c is read again.
         (t (setq nl-jsregexp--pos (1- nl-jsregexp--pos))
            ?\\))))
     ((and (>= c ?0) (<= c ?9))
      (cond
       ((and (eq c ?0) (not (and (>= (nl-jsregexp--peek) ?0)
                                 (<= (nl-jsregexp--peek) ?9))))
        0)
       (nl-jsregexp--u (nl-jsregexp--fail "Invalid decimal escape"))
       ((>= c ?8) c)
       (t (nl-jsregexp--octal c))))
     ((eq c ?x)
      (or (nl-jsregexp--hex 2)
          (if nl-jsregexp--u (nl-jsregexp--fail "Invalid escape") ?x)))
     ((eq c ?u)
      (or (nl-jsregexp--unicode-escape nl-jsregexp--u)
          (if nl-jsregexp--u (nl-jsregexp--fail "Invalid Unicode escape") ?u)))
     (nl-jsregexp--u
      (if (or (memq c '(?^ ?$ ?\\ ?. ?* ?+ ?? ?\( ?\) ?\[ ?\] ?{ ?} ?| ?/))
              (and in-class (eq c ?-)))
          c
        (nl-jsregexp--fail "Invalid escape")))
     ((and nl-jsregexp--named (eq c ?k)) (nl-jsregexp--fail "Invalid escape"))
     (t c))))

(defun nl-jsregexp--word-class ()
  "Return the class of \\w under the current flags."
  (if (and nl-jsregexp--u nl-jsregexp--i)
      '(ranges (48 . 57) (65 . 90) (95 . 95) (97 . 122) (383 . 383) (8490 . 8490))
    '(ranges (48 . 57) (65 . 90) (95 . 95) (97 . 122))))

(defconst nl-jsregexp--digit-class '(ranges (48 . 57))
  "The class of \\d.")

(defconst nl-jsregexp--space-class
  '(ranges (9 . 13) (32 . 32) (160 . 160) (5760 . 5760) (8192 . 8202)
           (8232 . 8233) (8239 . 8239) (8287 . 8287) (12288 . 12288)
           (65279 . 65279))
  "The class of \\s: white space and line terminators.")

(defun nl-jsregexp--property-name ()
  "Read a property name or value inside \\p{...}."
  (let ((chars nil)
        (c (nl-jsregexp--peek)))
    (while (or (nl-jsregexp--ascii-letter-p c) (eq c ?_)
               (and (>= c ?0) (<= c ?9)))
      (push c chars)
      (setq nl-jsregexp--pos (1+ nl-jsregexp--pos)
            c (nl-jsregexp--peek)))
    (concat (nreverse chars))))

(defun nl-jsregexp--property-escape (negate)
  "Parse {...} after \\p, or after \\P if NEGATE is non-nil.  Return a class."
  (unless (nl-jsregexp--eat ?{)
    (nl-jsregexp--fail "Invalid property name"))
  (let ((name (nl-jsregexp--property-name))
        value leaf)
    (when (nl-jsregexp--eat ?=)
      (setq value (nl-jsregexp--property-name))
      (when (equal value "") (nl-jsregexp--fail "Invalid property name")))
    (unless (nl-jsregexp--eat ?})
      (nl-jsregexp--fail "Invalid property name"))
    (when (and (not value) (member name nl-jsregexp--string-properties))
      (if (or negate (not nl-jsregexp--v))
          (nl-jsregexp--fail "Invalid property name")
        (signal 'nl-jsregexp-unsupported
                (list (format "no Unicode table for \\p{%s}" name)))))
    (setq leaf (or (nl-jsregexp--property name value)
                   (nl-jsregexp--fail "Invalid property name")))
    (if negate (list 'not leaf) leaf)))

(defun nl-jsregexp--class-escape-leaf (c)
  "If C after a backslash names a class, consume it and return the class."
  (cond
   ((memq c '(?d ?D ?s ?S ?w ?W))
    (setq nl-jsregexp--pos (1+ nl-jsregexp--pos))
    (let ((leaf (cond ((memq c '(?d ?D)) nl-jsregexp--digit-class)
                      ((memq c '(?s ?S)) nl-jsregexp--space-class)
                      (t (nl-jsregexp--word-class)))))
      (if (memq c '(?D ?S ?W)) (list 'not leaf) leaf)))
   ((and nl-jsregexp--u (memq c '(?p ?P)))
    (setq nl-jsregexp--pos (1+ nl-jsregexp--pos))
    (nl-jsregexp--property-escape (eq c ?P)))))

;;; Classes

(defun nl-jsregexp--class ()
  "Parse a class after [ without the v flag."
  (let ((negate (nl-jsregexp--eat ?^))
        (tokens nil)
        (ranges nil)
        (leaves nil)
        c)
    (while (not (eq (setq c (nl-jsregexp--next)) ?\]))
      (cond
       ((eq c -1) (nl-jsregexp--fail "Unterminated character class"))
       ((eq c ?-) (push 'dash tokens))
       ((eq c ?\\)
        (let ((d (nl-jsregexp--peek))
              leaf)
          (cond
           ((setq leaf (nl-jsregexp--class-escape-leaf d)) (push leaf tokens))
           ((eq d ?b) (setq nl-jsregexp--pos (1+ nl-jsregexp--pos)) (push 8 tokens))
           (t (push (nl-jsregexp--character-escape t) tokens)))))
       ((and (> c #xffff) (not nl-jsregexp--u))
        ;; Two code units, and the whole character for strings that hold it so.
        (push (+ #xd800 (ash (- c #x10000) -10)) tokens)
        (push (+ #xdc00 (logand (- c #x10000) #x3ff)) tokens)
        (push (cons c c) ranges))
       (t (push c tokens))))
    (setq tokens (nreverse tokens))
    (while tokens
      (let ((a (car tokens)))
        (if (and (eq (nth 1 tokens) 'dash) (cddr tokens))
            (let ((b (nth 2 tokens)))
              (when (eq a 'dash) (setq a ?-))
              (when (eq b 'dash) (setq b ?-))
              (if (and (integerp a) (integerp b))
                  (if (> a b)
                      (nl-jsregexp--fail "Range out of order in character class")
                    (push (cons a b) ranges))
                (when nl-jsregexp--u (nl-jsregexp--fail "Invalid character class"))
                (dolist (x (list a ?- b))
                  (if (integerp x) (push (cons x x) ranges) (push x leaves))))
              (setq tokens (nthcdr 3 tokens)))
          (when (eq a 'dash) (setq a ?-))
          (if (integerp a) (push (cons a a) ranges) (push a leaves))
          (setq tokens (cdr tokens)))))
    (list 'set negate (cons 'or (cons (cons 'ranges ranges) leaves)))))

(defun nl-jsregexp--set-character ()
  "Parse one ClassSetCharacter of the v flag and return it."
  (let ((c (nl-jsregexp--next)))
    (cond
     ((eq c -1) (nl-jsregexp--fail "Unterminated character class"))
     ((eq c ?\\)
      (let ((d (nl-jsregexp--peek)))
        (cond
         ((eq d ?b) (setq nl-jsregexp--pos (1+ nl-jsregexp--pos)) 8)
         ((memq d '(?& ?- ?! ?# ?% ?, ?: ?\; ?< ?= ?> ?@ ?` ?~))
          (setq nl-jsregexp--pos (1+ nl-jsregexp--pos))
          d)
         (t (nl-jsregexp--character-escape nil)))))
     ((memq c '(?\( ?\) ?\[ ?\] ?{ ?} ?/ ?- ?|))
      (nl-jsregexp--fail "Invalid character in character class"))
     ((and (memq c '(?& ?! ?# ?$ ?% ?* ?+ ?, ?. ?: ?\; ?< ?= ?> ?? ?@ ?^ ?` ?~))
           (eq (nl-jsregexp--peek) c))
      (nl-jsregexp--fail "Invalid set operation in character class"))
     (t c))))

(defun nl-jsregexp--class-strings ()
  "Parse {...} after \\q."
  (unless (nl-jsregexp--eat ?{)
    (nl-jsregexp--fail "Invalid escape"))
  (let ((strings nil)
        (chars nil))
    (while (not (nl-jsregexp--eat ?}))
      (if (nl-jsregexp--eat ?|)
          (progn (push (nreverse chars) strings)
                 (setq chars nil))
        (push (nl-jsregexp--set-character) chars)))
    (push (nreverse chars) strings)
    (cons 'str (nreverse strings))))

(defun nl-jsregexp--set-operand ()
  "Parse one operand of a v class.  Return a character or a class."
  (let ((c (nl-jsregexp--peek)))
    (cond
     ((eq c ?\[)
      (setq nl-jsregexp--pos (1+ nl-jsregexp--pos))
      (nl-jsregexp--set-class))
     ((and (eq c ?\\) (eq (nl-jsregexp--peek 1) ?q))
      (setq nl-jsregexp--pos (+ nl-jsregexp--pos 2))
      (nl-jsregexp--class-strings))
     ((eq c ?\\)
      (setq nl-jsregexp--pos (1+ nl-jsregexp--pos))
      (or (nl-jsregexp--class-escape-leaf (nl-jsregexp--peek))
          (progn (setq nl-jsregexp--pos (1- nl-jsregexp--pos))
                 (nl-jsregexp--set-character))))
     (t (nl-jsregexp--set-character)))))

(defun nl-jsregexp--may-contain-strings (class)
  "Non-nil if the v class CLASS may hold a string that is not one character."
  (pcase (car class)
    ('str (let (found)
            (dolist (s (cdr class))
              (unless (and s (null (cdr s))) (setq found t)))
            found))
    ('or (let (found)
           (dolist (x (cdr class))
             (when (nl-jsregexp--may-contain-strings x) (setq found t)))
           found))
    ('and (let ((all t))
            (dolist (x (cdr class))
              (unless (nl-jsregexp--may-contain-strings x) (setq all nil)))
            all))
    ('diff (nl-jsregexp--may-contain-strings (nth 1 class)))))

(defun nl-jsregexp--operand-class (x)
  "Return the operand X as a class."
  (if (integerp x) (list 'ranges (cons x x)) x))

(defun nl-jsregexp--set-body ()
  "Parse the inside of a v class up to and including ]."
  (if (nl-jsregexp--eat ?\])
      (list 'or)
    (let ((x (nl-jsregexp--set-operand))
          (operator nil)
          (items nil))
      (if (and (memq (nl-jsregexp--peek) '(?& ?-))
               (eq (nl-jsregexp--peek 1) (nl-jsregexp--peek)))
          (progn
            (setq operator (nl-jsregexp--peek))
            (push (nl-jsregexp--operand-class x) items)
            (while (not (nl-jsregexp--eat ?\]))
              (unless (and (eq (nl-jsregexp--peek) operator)
                           (eq (nl-jsregexp--peek 1) operator))
                (nl-jsregexp--fail "Invalid set operation in character class"))
              (setq nl-jsregexp--pos (+ nl-jsregexp--pos 2))
              (when (and (eq operator ?&) (eq (nl-jsregexp--peek) ?&))
                (nl-jsregexp--fail "Invalid character in character class"))
              (push (nl-jsregexp--operand-class (nl-jsregexp--set-operand)) items))
            (cons (if (eq operator ?&) 'and 'diff) (nreverse items)))
        (while x
          (if (and (integerp x) (eq (nl-jsregexp--peek) ?-)
                   (not (eq (nl-jsregexp--peek 1) ?-)))
              (progn
                (setq nl-jsregexp--pos (1+ nl-jsregexp--pos))
                (let ((y (nl-jsregexp--set-operand)))
                  (unless (integerp y)
                    (nl-jsregexp--fail "Invalid character class"))
                  (when (> x y)
                    (nl-jsregexp--fail "Range out of order in character class"))
                  (push (list 'ranges (cons x y)) items)))
            (push (nl-jsregexp--operand-class x) items))
          (cond
           ((nl-jsregexp--eat ?\]) (setq x nil))
           ((and (memq (nl-jsregexp--peek) '(?& ?-))
                 (eq (nl-jsregexp--peek 1) (nl-jsregexp--peek)))
            (nl-jsregexp--fail "Invalid set operation in character class"))
           (t (setq x (nl-jsregexp--set-operand)))))
        (cons 'or (nreverse items))))))

(defun nl-jsregexp--set-class ()
  "Parse a class after [ with the v flag."
  (nl-jsregexp--descend)
  (let* ((negate (nl-jsregexp--eat ?^))
         (class (nl-jsregexp--set-body)))
    (setq nl-jsregexp--depth (1- nl-jsregexp--depth))
    (if (not negate)
        class
      (when (nl-jsregexp--may-contain-strings class)
        (nl-jsregexp--fail "Negated character class may contain strings"))
      (list 'not class))))

;;; Group names

(defun nl-jsregexp--id-start-p (c)
  "Non-nil if C may start a group name."
  (cond
   ((< c 128) (or (nl-jsregexp--ascii-letter-p c) (eq c ?$) (eq c ?_)))
   ((memq c '(#x1885 #x1886 #x2118 #x212e #x309b #x309c)) t)
   ((eq c #x2e2f) nil)
   (t (and (memq (get-char-code-property c 'general-category)
                 '(Lu Ll Lt Lm Lo Nl))
           t))))

(defun nl-jsregexp--id-continue-p (c)
  "Non-nil if C may continue a group name."
  (or (nl-jsregexp--id-start-p c)
      (and (>= c ?0) (<= c ?9))
      (and (>= c 128)
           (or (memq c '(#xb7 #x387 #x19da #x200c #x200d #x30fb #xff65))
               (and (>= c #x1369) (<= c #x1371))
               (and (memq (get-char-code-property c 'general-category)
                          '(Mn Mc Nd Pc))
                    t)))))

(defun nl-jsregexp--group-name ()
  "Parse a group name after < up to and including >."
  (let ((chars nil))
    (while (not (and chars (nl-jsregexp--eat ?>)))
      (let ((c (nl-jsregexp--next)))
        (when (and (eq c ?\\) (nl-jsregexp--eat ?u))
          (setq c (or (nl-jsregexp--unicode-escape t) -1)))
        (unless (and (>= c 0)
                     (if chars (nl-jsregexp--id-continue-p c)
                       (nl-jsregexp--id-start-p c)))
          (nl-jsregexp--fail "Invalid capture group name"))
        (push c chars)))
    (concat (nreverse chars))))

(defun nl-jsregexp--exclusive-p (a b)
  "Non-nil if the paths A and B lie in different alternatives somewhere."
  (let (found)
    (dolist (step a)
      (let ((other (assq (car step) b)))
        (when (and other (not (eq (cdr other) (cdr step))))
          (setq found t))))
    found))

(defun nl-jsregexp--add-name (name index)
  "Record that the group INDEX is called NAME."
  (let ((entry (assoc name nl-jsregexp--names)))
    (if (not entry)
        (push (list name (cons index nl-jsregexp--path)) nl-jsregexp--names)
      (dolist (other (cdr entry))
        (unless (nl-jsregexp--exclusive-p nl-jsregexp--path (cdr other))
          (nl-jsregexp--fail "Duplicate capture group name")))
      (setcdr entry (cons (cons index nl-jsregexp--path) (cdr entry))))))

;;; Terms

(defun nl-jsregexp--descend ()
  "Enter one level of nesting."
  (setq nl-jsregexp--depth (1+ nl-jsregexp--depth))
  (when (> nl-jsregexp--depth nl-jsregexp-max-depth)
    (signal 'nl-jsregexp-limit (list "pattern nested too deeply"))))

(defun nl-jsregexp--group-body ()
  "Parse a disjunction and the closing parenthesis."
  (nl-jsregexp--descend)
  (let ((node (nl-jsregexp--disjunction)))
    (unless (nl-jsregexp--eat ?\))
      (nl-jsregexp--fail "Unterminated group"))
    (setq nl-jsregexp--depth (1- nl-jsregexp--depth))
    node))

(defun nl-jsregexp--look (behind negate)
  "Parse the body of a lookaround; BEHIND and NEGATE say which."
  (setq nl-jsregexp--look-depth (1+ nl-jsregexp--look-depth))
  (when (> nl-jsregexp--look-depth nl-jsregexp-max-look-depth)
    (signal 'nl-jsregexp-limit (list "lookarounds nested too deeply")))
  (let ((body (nl-jsregexp--group-body)))
    (setq nl-jsregexp--look-depth (1- nl-jsregexp--look-depth))
    (list 'look behind negate body)))

(defun nl-jsregexp--group ()
  "Parse a group after (.  Return (NODE . QUANTIFIABLE)."
  (if (not (nl-jsregexp--eat ??))
      (let ((index nl-jsregexp--next-group))
        (setq nl-jsregexp--next-group (1+ index))
        (cons (list 'cap index (nl-jsregexp--group-body)) t))
    (let ((c (nl-jsregexp--next)))
      (cond
       ((eq c ?:) (cons (nl-jsregexp--group-body) t))
       ((memq c '(?= ?!))
        (cons (nl-jsregexp--look nil (eq c ?!)) (not nl-jsregexp--u)))
       ((and (eq c ?<) (memq (nl-jsregexp--peek) '(?= ?!)))
        (cons (nl-jsregexp--look t (eq (nl-jsregexp--next) ?!)) nil))
       ((eq c ?<)
        (let ((name (nl-jsregexp--group-name))
              (index nl-jsregexp--next-group))
          (setq nl-jsregexp--next-group (1+ index))
          (nl-jsregexp--add-name name index)
          (cons (list 'cap index (nl-jsregexp--group-body)) t)))
       (t (nl-jsregexp--fail "Invalid group"))))))

(defun nl-jsregexp--digits ()
  "Consume decimal digits and return them without leading zeros, or nil."
  (let ((chars nil)
        (any nil))
    (while (and (>= (nl-jsregexp--peek) ?0) (<= (nl-jsregexp--peek) ?9))
      (setq any t)
      (let ((c (nl-jsregexp--next)))
        (unless (and (eq c ?0) (null chars))
          (push c chars))))
    (and any (concat (nreverse chars)))))

(defun nl-jsregexp--count (digits)
  "Return the repetition count written DIGITS, capped as V8 caps it."
  (cond ((equal digits "") 0)
        ((> (length digits) 10) #x7fffffff)
        (t (min (string-to-number digits) #x7fffffff))))

(defun nl-jsregexp--braces ()
  "Try to consume a {n}, {n,} or {n,m} quantifier.
Return (MIN . MAX), or nil and consume nothing."
  (let ((start nl-jsregexp--pos)
        low high result)
    (when (and (nl-jsregexp--eat ?{) (setq low (nl-jsregexp--digits)))
      (if (nl-jsregexp--eat ?,)
          (setq high (nl-jsregexp--digits))
        (setq high low))
      (when (nl-jsregexp--eat ?})
        (setq low (nl-jsregexp--count low)
              high (if high (nl-jsregexp--count high) nl-jsregexp-infinity))
        (when (< high low)
          (nl-jsregexp--fail "numbers out of order in {} quantifier"))
        (setq result (cons low high))))
    (unless result (setq nl-jsregexp--pos start))
    result))

(defun nl-jsregexp--quantifier ()
  "Consume a quantifier if one is next and return (MIN . MAX)."
  (let ((c (nl-jsregexp--peek)))
    (cond ((eq c ?*) (nl-jsregexp--next) (cons 0 nl-jsregexp-infinity))
          ((eq c ?+) (nl-jsregexp--next) (cons 1 nl-jsregexp-infinity))
          ((eq c ??) (nl-jsregexp--next) (cons 0 1))
          ((eq c ?{) (nl-jsregexp--braces)))))

(defun nl-jsregexp--atom-escape ()
  "Parse an escape outside a class, after the backslash.
Return (NODE . QUANTIFIABLE)."
  (let ((c (nl-jsregexp--peek))
        leaf)
    (cond
     ((memq c '(?b ?B))
      (nl-jsregexp--next)
      (cons (list 'wb (eq c ?B)) nil))
     ((setq leaf (nl-jsregexp--class-escape-leaf c))
      (cons (list (if nl-jsregexp--v 'vset 'set) nil leaf) t))
     ((and (eq c ?k) nl-jsregexp--named)
      (nl-jsregexp--next)
      (unless (nl-jsregexp--eat ?<)
        (nl-jsregexp--fail "Invalid named reference"))
      (let ((node (list 'ref nil (nl-jsregexp--group-name))))
        (push node nl-jsregexp--refs)
        (cons node t)))
     ((and (>= c ?1) (<= c ?9))
      (let* ((start nl-jsregexp--pos)
             (n (nl-jsregexp--count (nl-jsregexp--digits))))
        (cond
         ((<= n nl-jsregexp--total) (cons (list 'ref (list n)) t))
         (nl-jsregexp--u (nl-jsregexp--fail "Invalid escape"))
         (t (setq nl-jsregexp--pos start)
            (cons (nl-jsregexp--character-escape nil) t)))))
     (t (cons (nl-jsregexp--character-escape nil) t)))))

(defun nl-jsregexp--term ()
  "Parse one term without its quantifier.  Return (NODE . QUANTIFIABLE)."
  (let ((c (nl-jsregexp--next)))
    (cond
     ((eq c ?^) (cons '(bol) nil))
     ((eq c ?$) (cons '(eol) nil))
     ((eq c ?\\) (nl-jsregexp--atom-escape))
     ((eq c ?\() (nl-jsregexp--group))
     ((eq c ?.) (cons '(any) t))
     ((eq c ?\[)
      (cons (if nl-jsregexp--v
                (list 'vset nil (nl-jsregexp--set-class))
              (nl-jsregexp--class))
            t))
     ((memq c '(?* ?+ ??)) (nl-jsregexp--fail "Nothing to repeat"))
     ((eq c ?{)
      (when nl-jsregexp--u (nl-jsregexp--fail "Lone quantifier brackets"))
      (setq nl-jsregexp--pos (1- nl-jsregexp--pos))
      (when (nl-jsregexp--braces) (nl-jsregexp--fail "Nothing to repeat"))
      (setq nl-jsregexp--pos (1+ nl-jsregexp--pos))
      (cons c t))
     ((and nl-jsregexp--u (memq c '(?} ?\])))
      (nl-jsregexp--fail "Lone quantifier brackets"))
     (t (cons c t)))))

(defun nl-jsregexp--alternative ()
  "Parse terms up to |, ) or the end."
  (let ((nodes nil))
    (while (not (memq (nl-jsregexp--peek) '(-1 ?| ?\))))
      (let* ((first nl-jsregexp--next-group)
             (term (nl-jsregexp--term))
             (node (car term))
             q)
        (when (and (integerp node) (> node #xffff) (not nl-jsregexp--u))
          (push (+ #xd800 (ash (- node #x10000) -10)) nodes)
          (setq node (+ #xdc00 (logand (- node #x10000) #x3ff))))
        (when (setq q (nl-jsregexp--quantifier))
          (unless (cdr term) (nl-jsregexp--fail "Nothing to repeat"))
          (setq node (list 'rep node (car q) (cdr q)
                           (not (nl-jsregexp--eat ??))
                           first nl-jsregexp--next-group)))
        (push node nodes)))
    (cons 'seq (nreverse nodes))))

(defun nl-jsregexp--disjunction ()
  "Parse alternatives separated by |."
  (setq nl-jsregexp--disjunctions (1+ nl-jsregexp--disjunctions))
  (let* ((step (cons nl-jsregexp--disjunctions 0))
         (nl-jsregexp--path (cons step nl-jsregexp--path))
         (alternatives (list (nl-jsregexp--alternative))))
    (while (nl-jsregexp--eat ?|)
      ;; A fresh list, as recorded names keep the old one.
      (setq step (cons (car step) (1+ (cdr step)))
            nl-jsregexp--path (cons step (cdr nl-jsregexp--path)))
      (push (nl-jsregexp--alternative) alternatives))
    (if (cdr alternatives)
        (cons 'alt (nreverse alternatives))
      (car alternatives))))

(defun nl-jsregexp--parse (source unicode unicode-sets ignore-case)
  "Parse the pattern SOURCE.
UNICODE, UNICODE-SETS and IGNORE-CASE say which of the u or v, v and i
flags are set.  Return (TREE GROUP-COUNT NAMES), where NAMES lists
\(NAME INDEX...) in the order of first appearance."
  (let* ((nl-jsregexp--src (nl-jsregexp--points source))
         (nl-jsregexp--len (length nl-jsregexp--src))
         (nl-jsregexp--pos 0)
         (nl-jsregexp--u unicode)
         (nl-jsregexp--v unicode-sets)
         (nl-jsregexp--i ignore-case)
         (nl-jsregexp--named nil)
         (nl-jsregexp--total 0)
         (nl-jsregexp--next-group 1)
         (nl-jsregexp--names nil)
         (nl-jsregexp--path nil)
         (nl-jsregexp--disjunctions 0)
         (nl-jsregexp--depth 0)
         (nl-jsregexp--look-depth 0)
         (nl-jsregexp--refs nil)
         tree names)
    (nl-jsregexp--prescan)
    (setq tree (nl-jsregexp--disjunction))
    (when (< nl-jsregexp--pos nl-jsregexp--len)
      (nl-jsregexp--fail "Unmatched ')'"))
    (dolist (entry nl-jsregexp--names)
      (let (indices)
        (dolist (x (cdr entry))
          (push (car x) indices))
        (push (cons (car entry) indices) names)))
    (dolist (node nl-jsregexp--refs)
      (let ((entry (assoc (nth 2 node) names)))
        (unless entry (nl-jsregexp--fail "Invalid named capture referenced"))
        (setcar (cdr node) (cdr entry))))
    (list tree (1- nl-jsregexp--next-group) names)))

(provide 'nl-jsregexp-parse)
;;; nl-jsregexp-parse.el ends here
