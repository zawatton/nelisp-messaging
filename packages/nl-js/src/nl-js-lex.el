;;; nl-js-lex.el --- tokenizer of nl-js -*- lexical-binding: t; -*-

;; A token is [TYPE VALUE START END NEWLINE-BEFORE].  TYPE is one of
;; num str id punct tmpl regex priv eof.

;;; Code:

(require 'nl-js-rt)

(defun nl-js--utf16 (s)
  "Split astral characters of S into surrogate pairs."
  (if (not (string-match-p "[^\u0000-\uffff]" s)) s
    (let (out)
      (dolist (c (append s nil))
        (if (< c #x10000) (push c out)
          (push (+ #xd800 (ash (- c #x10000) -10)) out)
          (push (+ #xdc00 (logand (- c #x10000) #x3ff)) out)))
      (concat (nreverse out)))))

(defconst nl-js--high-surrogates (string ?\[ #xd800 ?- #xdbff ?\])
  "Regexp of the first halves of surrogate pairs.
Not written as a literal: a compiled file does not carry such characters
into another runtime.")

(defun nl-js--from-utf16 (s)
  "Join surrogate pairs of S."
  (if (not (string-match-p nl-js--high-surrogates s)) s
    (let ((i 0) (n (length s)) out)
      (while (< i n)
        (let ((c (aref s i)))
          (if (and (>= c #xd800) (< c #xdc00) (< (1+ i) n)
                   (>= (aref s (1+ i)) #xdc00) (< (aref s (1+ i)) #xe000))
              (progn (push (+ #x10000 (ash (- c #xd800) 10) (- (aref s (1+ i)) #xdc00)) out)
                     (setq i (+ i 2)))
            (push c out)
            (setq i (1+ i)))))
      (concat (nreverse out)))))

(defun nl-js--syntax-error (fmt &rest args)
  (nl-js--throw-error "SyntaxError" "%s" (apply #'format fmt args)))

(defvar nl-js--src "")
(defvar nl-js--pos 0)
(defvar nl-js--legacy nil "Non-nil if the token being read has a legacy octal form.")

(defsubst nl-js--ch (&optional offset)
  (let ((i (+ nl-js--pos (or offset 0))))
    (if (< i (length nl-js--src)) (aref nl-js--src i) 0)))

(defconst nl-js--letter-ranges
  [#xaa #xaa #xb5 #xb5 #xba #xba #x2b0 #x2c1 #x370 #x3ff #x400 #x52f
   #x5d0 #x5ea #x620 #x64a #x671 #x6d3 #x904 #x939 #x958 #x961
   #xe01 #xe30 #x3041 #x3096 #x309d #x309f #x30a1 #x30fa #x30fc #x30ff
   #x3400 #x4dbf #x4e00 #x9fff #xac00 #xd7a3 #xff66 #xff9d
   ;; Above U+FFFF: ancient scripts, mathematical letters, ideographs.
   #x10000 #x100fa #x1d400 #x1d7cb #x20000 #x2a6df #x2a700 #x2ebe0 #x30000 #x323af]
  "Pairs of letters without case, used where Unicode properties are missing.")

(defconst nl-js--mark-ranges
  [#x300 #x36f #x64b #x669 #x93a #x94f #x962 #x963 #x966 #x96f #xe31 #xe3a
   #xe47 #xe4e #xe50 #xe59 #x3099 #x309a #xff10 #xff19 #x1d7ce #x1d7ff]
  "Pairs of marks and digits, used where Unicode properties are missing.")

(defun nl-js--in-ranges-p (c ranges)
  (let ((i 0) (found nil))
    (while (and (not found) (< i (length ranges)))
      (when (and (>= c (aref ranges i)) (<= c (aref ranges (1+ i))))
        (setq found t))
      (setq i (+ i 2)))
    found))

(defun nl-js--category (c)
  "The general category of C, approximated on a plain NeLisp."
  (cond ((fboundp 'get-char-code-property)
         (get-char-code-property c 'general-category))
        ((nl-js--in-ranges-p c nl-js--letter-ranges) 'Lo)
        ((nl-js--in-ranges-p c nl-js--mark-ranges) 'Mn)
        ((/= (upcase c) (downcase c)) 'Ll)
        (t 'So)))

(defun nl-js--id-start-p (c)
  (or (and (>= c ?a) (<= c ?z)) (and (>= c ?A) (<= c ?Z)) (eq c ?$) (eq c ?_)
      (and (> c 127) (not (memq c '(#x2028 #x2029 #xa0 #xfeff)))
           (or (memq (nl-js--category c) '(Lu Ll Lt Lm Lo Nl))
               ;; Other_ID_Start.
               (memq c '(#x1885 #x1886 #x2118 #x212e #x309b #x309c))))))

(defun nl-js--id-part-p (c)
  (or (nl-js--id-start-p c) (and (>= c ?0) (<= c ?9)) (memq c '(#x200c #x200d #xb7 #x387 #x19da))
      (and (>= c #x1369) (<= c #x1371))
      (and (> c 127) (memq (nl-js--category c) '(Mn Mc Nd Pc)))))

(defun nl-js--skip ()
  "Skip blanks and comments; return non-nil if a line break was crossed."
  (let (nl (more t))
    (while more
      (let ((c (nl-js--ch)))
        (cond
         ((memq c '(?\s ?\t ?\v ?\f #xa0 #xfeff #x3000)) (setq nl-js--pos (1+ nl-js--pos)))
         ((memq c '(?\n ?\r #x2028 #x2029)) (setq nl t nl-js--pos (1+ nl-js--pos)))
         ((and (eq c ?/) (eq (nl-js--ch 1) ?/))
          (while (not (memq (nl-js--ch) '(0 ?\n ?\r #x2028 #x2029))) (setq nl-js--pos (1+ nl-js--pos))))
         ((and (eq c ?/) (eq (nl-js--ch 1) ?*))
          (setq nl-js--pos (+ nl-js--pos 2))
          (while (not (and (eq (nl-js--ch) ?*) (eq (nl-js--ch 1) ?/)))
            (when (>= nl-js--pos (length nl-js--src)) (nl-js--syntax-error "Unterminated comment"))
            (when (memq (nl-js--ch) '(?\n ?\r #x2028 #x2029)) (setq nl t))
            (setq nl-js--pos (1+ nl-js--pos)))
          (setq nl-js--pos (+ nl-js--pos 2)))
         (t (setq more nil)))))
    nl))

(defun nl-js--hex (n)
  (let* ((end (+ nl-js--pos n))
         (v (and (<= end (length nl-js--src))
                 (nl-js--parse-digits (substring nl-js--src nl-js--pos end) 16))))
    (unless v (nl-js--syntax-error "Invalid hexadecimal escape sequence"))
    (setq nl-js--pos end)
    v))

(defun nl-js--code-here (c)
  "The code point at the current position, whose first code unit is C.
A letter above U+FFFF is two code units in the source."
  (if (and (>= c #xd800) (< c #xdc00))
      (let ((low (nl-js--ch 1)))
        (if (and (>= low #xdc00) (< low #xe000))
            (+ #x10000 (ash (- c #xd800) 10) (- low #xdc00))
          c))
    c))

(defun nl-js--push-units (c units)
  "Push the UTF-16 code units of the code point C on the list UNITS."
  (if (< c #x10000) (cons c units)
    (cons (+ #xdc00 (logand (- c #x10000) #x3ff))
          (cons (+ #xd800 (ash (- c #x10000) -10)) units))))

(defun nl-js--unicode-escape ()
  "Read the part of a \\u escape after the u; return a code point."
  (if (eq (nl-js--ch) ?{)
      (let (v)
        (setq nl-js--pos (1+ nl-js--pos))
        (let ((end (string-search "}" nl-js--src nl-js--pos)))
          (unless end (nl-js--syntax-error "Invalid Unicode escape sequence"))
          (setq v (nl-js--parse-digits (substring nl-js--src nl-js--pos end) 16))
          (unless (and v (<= v #x10ffff)) (nl-js--syntax-error "Undefined Unicode code-point"))
          (setq nl-js--pos (1+ end)))
        v)
    (nl-js--hex 4)))

(defun nl-js--escape (template)
  "Read an escape after a backslash; return a string or nil if invalid."
  (let ((c (nl-js--ch)))
    (setq nl-js--pos (1+ nl-js--pos))
    (cond ((eq c ?n) "\n") ((eq c ?t) "\t") ((eq c ?r) "\r") ((eq c ?b) "\b")
          ((eq c ?f) "\f") ((eq c ?v) "\v")
          ((eq c ?x) (string (nl-js--hex 2)))
          ((eq c ?u) (nl-js--utf16 (string (nl-js--unicode-escape))))
          ((memq c '(?\n #x2028 #x2029)) "")
          ((eq c ?\r) (when (eq (nl-js--ch) ?\n) (setq nl-js--pos (1+ nl-js--pos))) "")
          ((and (memq c '(?8 ?9)) (not template)) (setq nl-js--legacy t) (string c))
          ((and (memq c '(?8 ?9)) template)
           (nl-js--syntax-error "\\8 and \\9 are not allowed in template strings"))
          ((and (>= c ?0) (<= c ?7))
           (if (and (eq c ?0) (not (and (>= (nl-js--ch) ?0) (<= (nl-js--ch) ?9)))) (string 0)
             (setq nl-js--legacy t)
             (when template (nl-js--syntax-error "Octal escape sequences are not allowed in template strings"))
             (let ((v (- c ?0)))
               (while (and (>= (nl-js--ch) ?0) (<= (nl-js--ch) ?7) (< (* v 8) 256))
                 (setq v (+ (* v 8) (- (nl-js--ch) ?0)) nl-js--pos (1+ nl-js--pos)))
               (string v))))
          (t (string c)))))

(defun nl-js--read-string (quote)
  (setq nl-js--pos (1+ nl-js--pos))
  (let (parts (start nl-js--pos))
    (while (not (eq (nl-js--ch) quote))
      (let ((c (nl-js--ch)))
        (cond ((or (>= nl-js--pos (length nl-js--src)) (memq c '(?\n ?\r)))
               (nl-js--syntax-error "Invalid or unterminated string"))
              ((eq c ?\\)
               (push (substring nl-js--src start nl-js--pos) parts)
               (setq nl-js--pos (1+ nl-js--pos))
               (push (nl-js--escape nil) parts)
               (setq start nl-js--pos))
              (t (setq nl-js--pos (1+ nl-js--pos))))))
    (push (substring nl-js--src start nl-js--pos) parts)
    (setq nl-js--pos (1+ nl-js--pos))
    (apply #'concat (nreverse parts))))

(defun nl-js--read-template ()
  "Read a template; return (COOKED RAW EXPRESSION-TOKEN-VECTORS)."
  (setq nl-js--pos (1+ nl-js--pos))
  (let (cooked raws exprs parts (start nl-js--pos) (rawstart nl-js--pos) (more t))
    (cl-flet ((flush () (push (substring nl-js--src start nl-js--pos) parts))
              (finish ()
                (push (apply #'concat (nreverse parts)) cooked)
                (push (replace-regexp-in-string "\r\n?" "\n" (substring nl-js--src rawstart nl-js--pos) t t) raws)
                (setq parts nil)))
      (while more
        (let ((c (nl-js--ch)))
          (cond ((>= nl-js--pos (length nl-js--src)) (nl-js--syntax-error "Unterminated template literal"))
                ((eq c ?`) (flush) (finish) (setq nl-js--pos (1+ nl-js--pos) more nil))
                ((eq c ?\\)
                 (flush) (setq nl-js--pos (1+ nl-js--pos))
                 (push (nl-js--escape t) parts)
                 (setq start nl-js--pos))
                ((and (eq c ?$) (eq (nl-js--ch 1) ?{))
                 (flush) (finish)
                 (setq nl-js--pos (+ nl-js--pos 2))
                 (push (nl-js--lex-until t) exprs)
                 (setq start nl-js--pos rawstart nl-js--pos))
                ((eq c ?\r)
                 (flush) (push "\n" parts)
                 (setq nl-js--pos (+ nl-js--pos (if (eq (nl-js--ch 1) ?\n) 2 1)) start nl-js--pos))
                (t (setq nl-js--pos (1+ nl-js--pos)))))))
    (list (nreverse cooked) (nreverse raws) (nreverse exprs))))

(defun nl-js--read-regex ()
  (setq nl-js--pos (1+ nl-js--pos))
  (let ((start nl-js--pos) (class nil) (more t) body)
    (while more
      (let ((c (nl-js--ch)))
        (cond ((memq c '(0 ?\n ?\r)) (nl-js--syntax-error "Invalid regular expression: missing /"))
              ((eq c ?\\) (setq nl-js--pos (+ nl-js--pos 2)))
              (t (cond ((eq c ?\[) (setq class t))
                       ((eq c ?\]) (setq class nil))
                       ((and (eq c ?/) (not class)) (setq more nil)))
                 (setq nl-js--pos (1+ nl-js--pos))))))
    (setq body (substring nl-js--src start (1- nl-js--pos)) start nl-js--pos)
    (while (nl-js--id-part-p (nl-js--ch)) (setq nl-js--pos (1+ nl-js--pos)))
    (cons body (substring nl-js--src start nl-js--pos))))

(defun nl-js--legacy-p (tok)
  "Non-nil if the number or string TOK uses a form strict code refuses."
  (> (length tok) 5))

(defun nl-js--check-separators (text)
  (when (string-match-p "__\\|_\\'\\|\\`_\\|\\`0[0-9]*_\\|_[.eE]\\|[.eE+-]_" text)
    (nl-js--syntax-error "Numeric separators are not allowed here")))

(defun nl-js--read-number ()
  (let ((start nl-js--pos) value)
    (if (and (eq (nl-js--ch) ?0) (memq (nl-js--ch 1) '(?x ?X ?o ?O ?b ?B)))
        (let ((radix (cdr (assq (downcase (nl-js--ch 1)) '((?x . 16) (?o . 8) (?b . 2))))))
          (setq nl-js--pos (+ nl-js--pos 2) start nl-js--pos)
          (while (nl-js--id-part-p (nl-js--ch)) (setq nl-js--pos (1+ nl-js--pos)))
          (let ((text (substring nl-js--src start nl-js--pos)))
            (when (string-match-p "__\\|_\\'\\|\\`_" text)
              (nl-js--syntax-error "Numeric separators are not allowed here"))
            (setq value (nl-js--parse-digits (replace-regexp-in-string "_" "" text) radix))))
      (cl-flet ((digits () (while (or (and (>= (nl-js--ch) ?0) (<= (nl-js--ch) ?9)) (eq (nl-js--ch) ?_))
                             (setq nl-js--pos (1+ nl-js--pos)))))
        (digits)
        (when (eq (nl-js--ch) ?.) (setq nl-js--pos (1+ nl-js--pos)) (digits))
        (when (memq (nl-js--ch) '(?e ?E))
          (setq nl-js--pos (1+ nl-js--pos))
          (when (memq (nl-js--ch) '(?+ ?-)) (setq nl-js--pos (1+ nl-js--pos)))
          (digits)))
      (let ((text (substring nl-js--src start nl-js--pos)))
        (nl-js--check-separators text)
        (setq text (replace-regexp-in-string "_" "" text))
        (setq value (cond ((string-match-p "\\`0[0-7]+\\'" text) (nl-js--parse-digits text 8))
                          ((string-match-p "\\`\\([0-9]+\\(\\.[0-9]*\\)?\\|\\.[0-9]+\\)\\([eE][+-]?[0-9]+\\)?\\'" text)
                           (nl-js--decimal-value text))))))
    (when (eq (nl-js--ch) ?n) (nl-js--syntax-error "BigInt is not supported"))
    (when (or (not value) (nl-js--id-part-p (nl-js--ch))) (nl-js--syntax-error "Invalid or unexpected token"))
    value))

(defconst nl-js--puncts
  '((">>>=") ("===" "!==" ">>>" "**=" "<<=" ">>=" "&&=" "||=" "??=" "...")
    ("=>" "==" "!=" "<=" ">=" "&&" "||" "??" "?." "++" "--" "+=" "-=" "*=" "/=" "%=" "&=" "|=" "^=" "<<" ">>" "**")
    ("{" "}" "(" ")" "[" "]" ";" "," "<" ">" "+" "-" "*" "/" "%" "&" "|" "^" "!" "~" "?" ":" "=" "." "@")))

(defun nl-js--regex-allowed (prev)
  (or (null prev)
      (let ((type (aref prev 0)) (v (aref prev 1)))
        (cond ((eq type 'punct) (not (member v '(")" "]" "}" "++" "--"))))
              ((eq type 'id) (member v '("return" "typeof" "instanceof" "in" "of" "new" "delete" "void" "throw" "case" "do" "else" "yield" "await")))
              (t nil)))))

(defun nl-js--lex-until (in-template)
  "Tokenize from `nl-js--pos'.  With IN-TEMPLATE stop after the closing brace."
  (let (tokens prev (depth 0) (more t))
    (while more
      (let* ((nl (nl-js--skip))
             (start nl-js--pos)
             (c (nl-js--ch))
             type value)
        (setq nl-js--legacy nil)
        (cond
         ((>= nl-js--pos (length nl-js--src))
          (when in-template (nl-js--syntax-error "Unterminated template expression"))
          (setq type 'eof value "" more nil))
         ((or (nl-js--id-start-p (nl-js--code-here c)) (eq c ?\\) (eq c ?#))
          (let ((priv (eq c ?#)) name escaped)
            (when priv (setq nl-js--pos (1+ nl-js--pos)))
            (let (chars (go t))
              (while go
                (setq c (nl-js--ch))
                (setq c (nl-js--code-here c))
                (cond ((eq c ?\\)
                       (unless (eq (nl-js--ch 1) ?u) (nl-js--syntax-error "Invalid or unexpected token"))
                       (setq nl-js--pos (+ nl-js--pos 2) escaped t)
                       (let ((u (nl-js--unicode-escape)))
                         (unless (if chars (nl-js--id-part-p u) (nl-js--id-start-p u))
                           (nl-js--syntax-error "Invalid Unicode escape sequence"))
                         (setq chars (nl-js--push-units u chars))))
                      ((if chars (nl-js--id-part-p c) (nl-js--id-start-p c))
                       (setq chars (nl-js--push-units c chars)
                             nl-js--pos (+ nl-js--pos (if (> c #xffff) 2 1))))
                      (t (setq go nil))))
              (unless chars (nl-js--syntax-error "Invalid or unexpected token"))
              (setq name (concat (nreverse chars))))
            (setq type (cond (priv 'priv) (escaped 'escid) (t 'id)) value name)))
         ((or (and (>= c ?0) (<= c ?9)) (and (eq c ?.) (let ((d (nl-js--ch 1))) (and (>= d ?0) (<= d ?9)))))
          (setq type 'num value (nl-js--read-number)))
         ((memq c '(?\" ?\')) (setq type 'str value (nl-js--read-string c)))
         ((eq c ?`) (setq type 'tmpl value (nl-js--read-template)))
         ((and (eq c ?/) (nl-js--regex-allowed prev)) (setq type 'regex value (nl-js--read-regex)))
         (t
          (let ((tables nl-js--puncts) (len 4))
            (while (and tables (not value))
              (when (<= (+ nl-js--pos len) (length nl-js--src))
                (setq value (car (member (substring nl-js--src nl-js--pos (+ nl-js--pos len)) (car tables)))))
              (setq tables (cdr tables) len (1- len))))
          (unless value (nl-js--syntax-error "Invalid or unexpected token"))
          ;; "?.5" is a conditional followed by a number.
          (when (and (equal value "?.") (let ((d (nl-js--ch 2))) (and (>= d ?0) (<= d ?9))))
            (setq value "?"))
          (setq type 'punct nl-js--pos (+ nl-js--pos (length value)))
          (when in-template
            (cond ((equal value "{") (setq depth (1+ depth)))
                  ((equal value "}")
                   (if (= depth 0) (setq type 'eof more nil) (setq depth (1- depth))))))))
        (when (and (eq type 'num) (eq c ?0) (> (- nl-js--pos start) 1)
                   (let ((d (aref nl-js--src (1+ start)))) (and (>= d ?0) (<= d ?9))))
          (setq nl-js--legacy t))
        (setq prev (if (and nl-js--legacy (memq type '(num str)))
                       (vector type value start nl-js--pos nl t)
                     (vector type value start nl-js--pos nl)))
        (push prev tokens)))
    (vconcat (nreverse tokens))))

(defun nl-js--tokenize (source)
  (let ((nl-js--src source) (nl-js--pos 0))
    (when (string-prefix-p "#!" source)
      (setq nl-js--pos (or (string-search "\n" source) (length source))))
    (nl-js--lex-until nil)))

(provide 'nl-js-lex)
;;; nl-js-lex.el ends here
