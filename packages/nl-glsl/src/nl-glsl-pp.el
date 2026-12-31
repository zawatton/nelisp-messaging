;;; nl-glsl-pp.el --- GLSL tokens and preprocessor -*- lexical-binding: t; -*-

;; This file is part of nl-glsl.

;; nl-glsl is free software: you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by the
;; Free Software Foundation, either version 3 of the License, or (at your
;; option) any later version.
;;
;; nl-glsl is distributed in the hope that it will be useful, but WITHOUT
;; ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
;; FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License
;; for more details.
;;
;; You should have received a copy of the GNU General Public License along
;; with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; A token is a vector [KIND TEXT LINE BOL SPACE HIDE] where KIND is `id',
;; `num' or `punct'.  `nl-glsl--preprocess' returns the tokens of a source
;; after the preprocessor, with its version and extensions.

;;; Code:

(require 'nl-glsl-types)

(defsubst nl-glsl--kind (tok) "Kind of TOK." (aref tok 0))
(defsubst nl-glsl--text (tok) "Text of TOK." (aref tok 1))
(defsubst nl-glsl--line (tok) "Line of TOK." (aref tok 2))

(defconst nl-glsl--puncts
  '("<<=" ">>=" "++" "--" "<=" ">=" "==" "!=" "&&" "||" "^^" "+=" "-=" "*="
    "/=" "%=" "<<" ">>" "&=" "|=" "^=" "##"
    "(" ")" "[" "]" "{" "}" "." "," ";" ":" "?" "+" "-" "*" "/" "%" "<" ">"
    "=" "!" "~" "&" "|" "^" "#")
  "Operators, longest first.")

(defsubst nl-glsl--digit-p (c) "Non-nil if C is a digit." (and (>= c ?0) (<= c ?9)))

(defsubst nl-glsl--letter-p (c)
  "Non-nil if C may start an identifier."
  (or (and (>= c ?a) (<= c ?z)) (and (>= c ?A) (<= c ?Z)) (= c ?_)))

(defun nl-glsl--lex (source continuation)
  "Split SOURCE into a list of tokens.
CONTINUATION non-nil allows a backslash at the end of a line."
  (unless (stringp source) (nl-glsl--fail 0 "'' : source is not a string"))
  (when (> (length source) nl-glsl--max-source)
    (nl-glsl--fail 0 "'' : source is too large"))
  (let ((i 0) (n (length source)) (line 1) (bol t) (space nil) (out nil) (count 0)
        (pending 0))
    (while (< i n)
      (let ((c (aref source i)))
        (cond
         ((= c ?\n)
          (setq line (+ line 1 pending) pending 0 bol t space nil i (1+ i)))
         ((or (= c ?\s) (= c ?\t) (= c ?\r) (= c ?\v) (= c ?\f))
          (setq space t i (1+ i)))
         ((and (= c ?\\) (< (1+ i) n)
               (or (= (aref source (1+ i)) ?\n)
                   (and (= (aref source (1+ i)) ?\r) (< (+ i 2) n)
                        (= (aref source (+ i 2)) ?\n))))
          (unless continuation
            (nl-glsl--fail line "'line continuation' : not supported for this version"))
          ;; The line count catches up at the end of the logical line.
          (setq pending (1+ pending)
                i (+ i (if (= (aref source (1+ i)) ?\r) 3 2))))
         ((and (= c ?/) (< (1+ i) n) (= (aref source (1+ i)) ?/))
          (while (and (< i n) (/= (aref source i) ?\n)) (setq i (1+ i)))
          (setq space t))
         ((and (= c ?/) (< (1+ i) n) (= (aref source (1+ i)) ?*))
          (setq i (+ i 2))
          (let ((done nil))
            (while (not done)
              (cond ((>= i n) (nl-glsl--fail line "'comment' : unterminated comment"))
                    ((and (= (aref source i) ?*) (< (1+ i) n) (= (aref source (1+ i)) ?/))
                     (setq i (+ i 2) done t))
                    (t (when (= (aref source i) ?\n) (setq line (1+ line)))
                       (setq i (1+ i))))))
          (setq space t))
         (t
          (let ((start i) (kind nil) (text nil))
            (cond
             ((nl-glsl--letter-p c)
              (while (and (< i n) (let ((d (aref source i)))
                                    (or (nl-glsl--letter-p d) (nl-glsl--digit-p d))))
                (setq i (1+ i)))
              (when (> (- i start) 1024)
                (nl-glsl--fail line "'' : name is too long"))
              (setq kind 'id))
             ((or (nl-glsl--digit-p c)
                  (and (= c ?.) (< (1+ i) n) (nl-glsl--digit-p (aref source (1+ i)))))
              (let ((more t))
                (while (and more (< i n))
                  (let ((d (aref source i)))
                    (cond ((and (or (= d ?e) (= d ?E)) (< (1+ i) n)
                                (memq (aref source (1+ i)) '(?+ ?-))
                                (not (and (> (- i start) 1) (memq (aref source (1+ start)) '(?x ?X)))))
                           (setq i (+ i 2)))
                          ((or (nl-glsl--letter-p d) (nl-glsl--digit-p d) (= d ?.))
                           (setq i (1+ i)))
                          (t (setq more nil))))))
              (when (> (- i start) 256)
                (nl-glsl--fail line "'' : number is too long"))
              (setq kind 'num))
             (t
              (let ((list nl-glsl--puncts))
                (while (and list (not text))
                  (let ((p (car list)))
                    (when (and (<= (+ i (length p)) n)
                               (= (aref p 0) c)
                               (string= p (substring source i (+ i (length p)))))
                      (setq text p i (+ i (length p)))))
                  (setq list (cdr list))))
              (unless text
                (nl-glsl--fail line "'%s' : unexpected character" (string c)))
              (setq kind 'punct)))
            (setq count (1+ count))
            (when (> count nl-glsl--max-tokens)
              (nl-glsl--fail line "'' : too many tokens"))
            (push (vector kind (or text (substring source start i)) line bol space nil) out)
            (setq bol nil space nil))))))
    (nreverse out)))

;;; Preprocessor

(defvar nl-glsl--macros nil "Table of macros: name to [PARAMS BODY FUNCTIONP].")
(defvar nl-glsl--budget 0 "Remaining tokens the preprocessor may produce.")
(defvar nl-glsl--line-offset 0 "Difference made by #line.")
(defvar nl-glsl--version 100 "Version of the source being preprocessed.")

(defun nl-glsl--charge (n line)
  "Count N tokens of work, failing at LINE when the budget is spent."
  (setq nl-glsl--budget (- nl-glsl--budget n))
  (when (< nl-glsl--budget 0)
    (nl-glsl--fail line "'macro' : expansion is too large")))

(defun nl-glsl--punct-p (tok text)
  "Non-nil if TOK is the operator TEXT."
  (and tok (eq (aref tok 0) 'punct) (string= (aref tok 1) text)))

(defun nl-glsl--copy (tok line hide)
  "Copy TOK to LINE, adding the names of HIDE to its hidden macros."
  (let ((new (copy-sequence tok)))
    (aset new 2 line)
    (aset new 3 nil)
    (aset new 5 (append hide (aref tok 5)))
    new))

(defun nl-glsl--collect-args (tokens name line)
  "Read the arguments of the macro NAME from TOKENS, which start at `('.
Return (ARGS . REST).  LINE is for messages."
  (let ((depth 0) (args nil) (cur nil) (done nil))
    (setq tokens (cdr tokens))
    (while (not done)
      (let ((tok (car tokens)))
        (unless tok (nl-glsl--fail line "'%s' : unterminated macro call" name))
        (when (and (aref tok 3) (nl-glsl--punct-p tok "#"))
          (nl-glsl--fail (aref tok 2) "'#' : directive inside a macro call"))
        (setq tokens (cdr tokens))
        (nl-glsl--charge 1 line)
        (cond ((and (nl-glsl--punct-p tok ")") (= depth 0))
               (push (nreverse cur) args) (setq done t))
              ((and (nl-glsl--punct-p tok ",") (= depth 0))
               (push (nreverse cur) args) (setq cur nil))
              (t (cond ((nl-glsl--punct-p tok "(")
                        (setq depth (1+ depth))
                        (when (> depth nl-glsl--max-nesting)
                          (nl-glsl--fail line "'%s' : macro call nested too deeply" name)))
                       ((nl-glsl--punct-p tok ")") (setq depth (1- depth))))
                 (push tok cur)))))
    (cons (nreverse args) tokens)))

(defun nl-glsl--expand-one (tok tokens depth)
  "Try to expand the macro named by TOK, followed by TOKENS.
Return the new token list, or nil if TOK is not expanded.  DEPTH counts
nested argument expansions."
  (let* ((name (aref tok 1))
         (line (aref tok 2))
         (m (and (eq (aref tok 0) 'id)
                 (not (member name (aref tok 5)))
                 (gethash name nl-glsl--macros))))
    (cond
     ((and (eq (aref tok 0) 'id) (string= name "__LINE__"))
      (cons (vector 'num (number-to-string (+ line nl-glsl--line-offset)) line nil t nil) tokens))
     ((not m) nil)
     ((not (aref m 2))
      (nl-glsl--charge (1+ (length (aref m 1))) line)
      (let ((hide (cons name (aref tok 5))) (body nil))
        (dolist (b (aref m 1)) (push (nl-glsl--copy b line hide) body))
        (append (nreverse body) tokens)))
     ((not (nl-glsl--punct-p (car tokens) "(")) nil)
     (t
      (let* ((got (nl-glsl--collect-args tokens name line))
             (args (car got))
             (params (aref m 0))
             (hide (cons name (aref tok 5)))
             (body nil)
             (expanded (make-hash-table :test 'equal)))
        (when (and (null params) (equal args '(nil))) (setq args nil))
        (unless (= (length args) (length params))
          (nl-glsl--fail line "'%s' : wrong number of macro arguments" name))
        (when (> depth 32)
          (nl-glsl--fail line "'%s' : macro arguments nested too deeply" name))
        (dolist (b (aref m 1))
          (let ((p (and (eq (aref b 0) 'id) (member (aref b 1) params))))
            (if (not p)
                (progn (nl-glsl--charge 1 line)
                       (push (nl-glsl--copy b line hide) body))
              (let* ((k (- (length params) (length p)))
                     (val (or (gethash k expanded)
                              (puthash k (cons t (nl-glsl--expand-list (nth k args) (1+ depth)))
                                       expanded))))
                (nl-glsl--charge (length (cdr val)) line)
                (dolist (a (cdr val))
                  (push (nl-glsl--copy a line (list name)) body))))))
        (append (nreverse body) (cdr got)))))))

(defun nl-glsl--expand-list (tokens depth)
  "Expand every macro in TOKENS.  DEPTH counts nested argument expansions."
  (let ((out nil))
    (while tokens
      (let* ((tok (car tokens))
             (new (nl-glsl--expand-one tok (cdr tokens) depth)))
        (if new
            (setq tokens new)
          ;; An expansion may be empty, which also returns nil.
          (if (nl-glsl--vanishes-p tok (cdr tokens))
              (setq tokens (cdr tokens))
            (nl-glsl--charge 1 (aref tok 2))
            (push tok out)
            (setq tokens (cdr tokens))))))
    (nreverse out)))

(defun nl-glsl--vanishes-p (tok rest)
  "Non-nil if TOK, followed by REST, expanded to nothing at all."
  (let ((m (and (eq (aref tok 0) 'id) (not (member (aref tok 1) (aref tok 5)))
                (gethash (aref tok 1) nl-glsl--macros))))
    (and m (null (aref m 1)) (or (not (aref m 2)) (nl-glsl--punct-p (car rest) "(")))))

(defun nl-glsl--check-macro-name (name line)
  "Fail at LINE if NAME may not be defined."
  (when (or (string-prefix-p "GL_" name) (string= name "defined")
            (member name '("__LINE__" "__FILE__" "__VERSION__")))
    (nl-glsl--fail line "'#define' : names beginning with \"GL_\" can't be (un)defined: %s" name))
  (when (string-match-p "__" name)
    (nl-glsl--fail line "'#define' : names containing consecutive underscores are reserved: %s" name)))

(defun nl-glsl--define (args line)
  "Handle #define with the tokens ARGS at LINE."
  (let ((name (car args)))
    (unless (and name (eq (aref name 0) 'id))
      (nl-glsl--fail line "'#define' : must be followed by a macro name"))
    (setq args (cdr args))
    (let ((params nil) (fun nil))
      (when (and (nl-glsl--punct-p (car args) "(") (not (aref (car args) 4)))
        (setq fun t args (cdr args))
        (let ((want t))
          (while (not (nl-glsl--punct-p (car args) ")"))
            (let ((p (car args)))
              (cond ((and want p (eq (aref p 0) 'id))
                     (when (member (aref p 1) params)
                       (nl-glsl--fail line "'#define' : duplicate macro parameter"))
                     (push (aref p 1) params) (setq want nil))
                    ((and (not want) (nl-glsl--punct-p p ",")) (setq want t))
                    (t (nl-glsl--fail line "'#define' : bad macro parameter list")))
              (setq args (cdr args))))
          (when (and want params) (nl-glsl--fail line "'#define' : bad macro parameter list")))
        (setq args (cdr args) params (nreverse params)))
      (dolist (tok args)
        (when (nl-glsl--punct-p tok "##")
          (nl-glsl--fail line "'token pasting (##)' : not supported with this profile")))
      (let* ((text (aref name 1))
             (old (gethash text nl-glsl--macros))
             (new (vector params args fun)))
        (nl-glsl--check-macro-name text line)
        (when (and old
                   (not (and (eq (aref old 2) fun) (equal (aref old 0) params)
                             (equal (mapcar #'nl-glsl--text (aref old 1))
                                    (mapcar #'nl-glsl--text args)))))
          (nl-glsl--fail line "'#define' : macro redefined: %s" text))
        (puthash text new nl-glsl--macros)))))

(defun nl-glsl--number-value (text line)
  "Return the integer of TEXT, a number in a directive at LINE."
  (let ((u (and (>= nl-glsl--version 300) (string-match "\\(.*[0-9a-fA-F]\\)[uU]\\'" text)
                (match-string 1 text))))
    (when u (setq text u)))
  (let (v)
    (cond ((string-match "\\`0[xX]\\([0-9a-fA-F]+\\)\\'" text)
           (setq v (string-to-number (match-string 1 text) 16)))
          ((string-match "\\`0[0-7]*\\'" text) (setq v (string-to-number text 8)))
          ((string-match "\\`[1-9][0-9]*\\'" text) (setq v (string-to-number text)))
          (t (nl-glsl--fail line "'%s' : bad number in preprocessor expression" text)))
    (unless (and (integerp v) (<= v #xffffffff))
      (nl-glsl--fail line "'%s' : integer is too large" text))
    v))

(defconst nl-glsl--pp-levels
  '(("||") ("&&") ("|") ("^") ("&") ("==" "!=") ("<" ">" "<=" ">=")
    ("<<" ">>") ("+" "-") ("*" "/" "%"))
  "Binary operators of #if, weakest first.")

(defvar nl-glsl--pp-toks nil "Tokens left of a #if expression.")

(defun nl-glsl--pp-binary (level line eval depth)
  "Evaluate operators of LEVEL and above, at LINE.
EVAL and DEPTH are as in `nl-glsl--pp-unary'."
  (if (>= level (length nl-glsl--pp-levels))
      (nl-glsl--pp-unary line eval depth)
    (let ((ops (nth level nl-glsl--pp-levels))
          (a (nl-glsl--pp-binary (1+ level) line eval depth))
          tok)
      (while (and (setq tok (car nl-glsl--pp-toks))
                  (eq (aref tok 0) 'punct)
                  (member (aref tok 1) ops))
        (setq nl-glsl--pp-toks (cdr nl-glsl--pp-toks))
        (let* ((op (aref tok 1))
               (skip (or (and (string= op "&&") (= a 0)) (and (string= op "||") (/= a 0))))
               (b (nl-glsl--pp-binary (1+ level) line (and eval (not skip)) depth)))
          (setq a (nl-glsl--pp-apply op a b line eval))))
      a)))

(defun nl-glsl--pp-apply (op a b line eval)
  "Apply the operator OP to A and B at LINE; EVAL nil suppresses errors."
  (let ((r (pcase op
             ("||" (if (or (/= a 0) (/= b 0)) 1 0))
             ("&&" (if (and (/= a 0) (/= b 0)) 1 0))
             ("|" (logior a b)) ("^" (logxor a b)) ("&" (logand a b))
             ("==" (if (= a b) 1 0)) ("!=" (if (/= a b) 1 0))
             ("<" (if (< a b) 1 0)) (">" (if (> a b) 1 0))
             ("<=" (if (<= a b) 1 0)) (">=" (if (>= a b) 1 0))
             ("<<" (ash a (max 0 (min b 31)))) (">>" (ash a (- (max 0 (min b 31)))))
             ("+" (+ a b)) ("-" (- a b)) ("*" (* a b))
             (_ (cond ((/= b 0) (if (string= op "/") (/ a b) (% a b)))
                      (eval (nl-glsl--fail line "'preprocessor evaluation' : division by 0"))
                      (t 0))))))
    (- (logand (+ r #x80000000) #xffffffff) #x80000000)))

(defun nl-glsl--pp-unary (line eval depth)
  "Evaluate a unary expression of #if at LINE.
EVAL nil means the value is not used.  DEPTH limits nesting."
  (when (> depth 64) (nl-glsl--fail line "'preprocessor evaluation' : expression too deep"))
  (let ((tok (car nl-glsl--pp-toks)))
    (unless tok (nl-glsl--fail line "'preprocessor evaluation' : missing operand"))
    (setq nl-glsl--pp-toks (cdr nl-glsl--pp-toks))
    (pcase (aref tok 0)
      ('num (nl-glsl--number-value (aref tok 1) line))
      ('id (if eval
               (nl-glsl--fail line "'preprocessor evaluation' : undefined macro in expression %s"
                              (aref tok 1))
             0))
      (_ (pcase (aref tok 1)
           ("+" (nl-glsl--pp-unary line eval (1+ depth)))
           ("-" (- (nl-glsl--pp-unary line eval (1+ depth))))
           ("~" (lognot (nl-glsl--pp-unary line eval (1+ depth))))
           ("!" (if (= (nl-glsl--pp-unary line eval (1+ depth)) 0) 1 0))
           ("(" (let ((v (let ((nl-glsl--pp-depth (1+ depth)))
                           (nl-glsl--pp-binary 0 line eval nl-glsl--pp-depth))))
                  (unless (nl-glsl--punct-p (car nl-glsl--pp-toks) ")")
                    (nl-glsl--fail line "'preprocessor evaluation' : expected )"))
                  (setq nl-glsl--pp-toks (cdr nl-glsl--pp-toks))
                  v))
           (_ (nl-glsl--fail line "'%s' : bad preprocessor expression" (aref tok 1))))))))

(defvar nl-glsl--pp-depth 0 "Nesting of parentheses in #if.")

(defun nl-glsl--condition (args line)
  "Return non-nil if the #if expression ARGS at LINE holds."
  (let ((list nil))
    ;; `defined' is applied before macros are expanded.
    (while args
      (let ((tok (pop args)))
        (if (not (and (eq (aref tok 0) 'id) (string= (aref tok 1) "defined")))
            (push tok list)
          (let ((paren (nl-glsl--punct-p (car args) "(")) name)
            (when paren (pop args))
            (setq name (pop args))
            (unless (and name (eq (aref name 0) 'id))
              (nl-glsl--fail line "'defined' : expected a macro name"))
            (when paren
              (unless (nl-glsl--punct-p (pop args) ")")
                (nl-glsl--fail line "'defined' : expected )")))
            (push (vector 'num (if (or (gethash (aref name 1) nl-glsl--macros)
                                       (member (aref name 1) '("__LINE__")))
                                   "1" "0")
                          line nil t nil)
                  list)))))
    (let* ((nl-glsl--pp-toks (nl-glsl--expand-list (nreverse list) 0))
           (v (nl-glsl--pp-binary 0 line t 0)))
      (when nl-glsl--pp-toks
        (nl-glsl--fail line "'preprocessor evaluation' : unexpected tokens"))
      (/= v 0))))

(defun nl-glsl--extension (args line extensions)
  "Handle #extension ARGS at LINE, adding to EXTENSIONS; return the new list."
  (unless (and (= (length args) 3) (eq (aref (nth 0 args) 0) 'id)
               (nl-glsl--punct-p (nth 1 args) ":") (eq (aref (nth 2 args) 0) 'id))
    (nl-glsl--fail line "'#extension' : expected name : behavior"))
  (let ((name (aref (nth 0 args) 1))
        (behavior (aref (nth 2 args) 1)))
    (unless (member behavior '("require" "enable" "warn" "disable"))
      (nl-glsl--fail line "'#extension' : behavior '%s' is not recognized" behavior))
    (cond ((string= name "all")
           (when (member behavior '("require" "enable"))
             (nl-glsl--fail line "'#extension' : extension 'all' cannot have 'require' or 'enable' behavior"))
           (if (string= behavior "disable") nil extensions))
          ((string= name "GL_OES_standard_derivatives")
           (if (string= behavior "disable") (delete name extensions)
             (cons name extensions)))
          ((string= behavior "require")
           (nl-glsl--fail line "'#extension' : extension not supported: %s" name))
          (t extensions))))

(defun nl-glsl--preprocess (source stage)
  "Preprocess SOURCE of STAGE.
Return (VERSION TOKENS EXTENSIONS)."
  (let* ((nl-glsl--version
          (if (and (stringp source)
                   (string-match "\\`[ \t\r\n]*\\(?:\\(?://[^\n]*\n\\|/\\*\\(?:[^*]\\|\\*+[^*/]\\)*\\*+/\\)[ \t\r\n]*\\)*#[ \t]*version[ \t]+300[ \t]+es" source))
              300 100))
         (tokens (nl-glsl--lex source (>= nl-glsl--version 300)))
         (nl-glsl--macros (make-hash-table :test 'equal))
         (nl-glsl--budget (* 4 nl-glsl--max-tokens))
         (nl-glsl--line-offset 0)
         (out nil) (count 0) (stack nil) (live t) (first t) (code nil)
         (extensions nil))
    (cl-flet ((object (name text)
                (puthash name (vector nil (list (vector 'num text 0 nil t nil)) nil)
                         nl-glsl--macros)))
      (object "GL_ES" "1")
      (object "__VERSION__" (number-to-string nl-glsl--version))
      (object "__FILE__" "0")
      (object "GL_OES_standard_derivatives" "1")
      (when (or (eq stage 'fragment) (>= nl-glsl--version 300))
        (object "GL_FRAGMENT_PRECISION_HIGH" "1")))
    (while tokens
      (let ((tok (car tokens)))
        (cond
         ((and (aref tok 3) (nl-glsl--punct-p tok "#"))
          (let ((args nil) (line (aref tok 2)) name)
            (setq tokens (cdr tokens))
            (while (and tokens (not (aref (car tokens) 3)))
              (push (car tokens) args)
              (setq tokens (cdr tokens)))
            (setq args (nreverse args))
            (nl-glsl--charge (1+ (length args)) line)
            (setq name (and args (aref (car args) 1)) args (cdr args))
            (pcase name
              ((or "if" "ifdef" "ifndef")
               (let ((val (and live
                               (if (string= name "if")
                                   (nl-glsl--condition args (+ line nl-glsl--line-offset))
                                 (unless (and args (eq (aref (car args) 0) 'id) (null (cdr args)))
                                   (nl-glsl--fail line "'#%s' : expected one macro name" name))
                                 (eq (not (gethash (aref (car args) 1) nl-glsl--macros))
                                     (string= name "ifndef"))))))
                 ;; [OUTER-LIVE TAKEN SEEN-ELSE]
                 (push (vector live val nil) stack)
                 (when (> (length stack) nl-glsl--max-nesting)
                   (nl-glsl--fail line "'#if' : nested too deeply"))
                 (setq live (and live val))))
              ((or "elif" "else")
               (let ((top (car stack)))
                 (unless top (nl-glsl--fail line "'#%s' : without #if" name))
                 (when (aref top 2) (nl-glsl--fail line "'#%s' : after #else" name))
                 (when (string= name "else")
                   (when (and args (aref top 0))
                     (nl-glsl--fail line "'#else' : unexpected tokens"))
                   (aset top 2 t))
                 (cond ((or (not (aref top 0)) (aref top 1)) (setq live nil))
                       (t (setq live (or (string= name "else")
                                         (nl-glsl--condition args (+ line nl-glsl--line-offset))))
                          (aset top 1 live)))))
              ("endif"
               (unless stack (nl-glsl--fail line "'#endif' : without #if"))
               (when (and args (aref (car stack) 0))
                 (nl-glsl--fail line "'#endif' : unexpected tokens"))
               (setq live (aref (pop stack) 0)))
              ((guard (not live)) nil)
              ((guard (null name)) nil)
              ("define" (nl-glsl--define args line))
              ("undef"
               (unless (and args (null (cdr args)) (eq (aref (car args) 0) 'id))
                 (nl-glsl--fail line "'#undef' : expected one macro name"))
               (nl-glsl--check-macro-name (aref (car args) 1) line)
               (remhash (aref (car args) 1) nl-glsl--macros))
              ("error"
               (nl-glsl--fail (+ line nl-glsl--line-offset) "'#error' : %s"
                              (mapconcat #'nl-glsl--text args " ")))
              ("pragma" nil)
              ("extension"
               (when code
                 (nl-glsl--fail line "'#extension' : must occur before any non-preprocessor token"))
               (setq extensions (nl-glsl--extension args line extensions)))
              ("version"
               (unless first (nl-glsl--fail line "'#version' : must occur first"))
               (unless (or (and (= (length args) 1) (string= (aref (car args) 1) "100"))
                           (and (= (length args) 2) (string= (aref (car args) 1) "300")
                                (string= (aref (nth 1 args) 1) "es")))
                 (nl-glsl--fail line "'#version' : version not supported")))
              ("line"
               (let ((list (nl-glsl--expand-list args 0)))
                 (unless (and list (<= (length list) 2)
                              (eq (aref (car list) 0) 'num)
                              (or (null (cdr list)) (eq (aref (nth 1 list) 0) 'num)))
                   (nl-glsl--fail line "'#line' : expected line and optional string numbers"))
                 (setq nl-glsl--line-offset
                       (- (+ (nl-glsl--number-value (aref (car list) 1) line)
                             (if (>= nl-glsl--version 300) 0 1))
                          (1+ line)))))
              (_ (nl-glsl--fail line "'#%s' : invalid directive" name)))
            (setq first nil)))
         ((not live) (setq tokens (cdr tokens)))
         (t
          (let ((new (nl-glsl--expand-one tok (cdr tokens) 0)))
            (setq first nil)
            (cond (new (setq tokens new code t))
                  ((nl-glsl--vanishes-p tok (cdr tokens)) (setq tokens (cdr tokens)))
                  (t (setq tokens (cdr tokens) code t count (1+ count))
                     (when (> count nl-glsl--max-tokens)
                       (nl-glsl--fail (aref tok 2) "'' : too many tokens"))
                     (let ((copy (copy-sequence tok)))
                       (aset copy 2 (+ (aref tok 2) nl-glsl--line-offset))
                       (push copy out)))))))))
    (when stack (nl-glsl--fail 0 "'#if' : missing #endif"))
    (list nl-glsl--version (nreverse out) extensions)))

(provide 'nl-glsl-pp)
;;; nl-glsl-pp.el ends here
