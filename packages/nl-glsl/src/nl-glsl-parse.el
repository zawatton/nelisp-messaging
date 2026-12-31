;;; nl-glsl-parse.el --- GLSL ES parser -*- lexical-binding: t; -*-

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

;; Recursive descent over the preprocessed tokens.  Every node is a list
;; whose first element names it and whose second is its line.

;;; Code:

(require 'nl-glsl-types)
(require 'nl-glsl-pp)

(defvar nl-glsl--toks nil "Tokens not yet parsed.")
(defvar nl-glsl--last-line 1 "Line of the last token taken.")
(defvar nl-glsl--es3 nil "Non-nil in a 3.00 source.")
(defvar nl-glsl--nest 0 "Current nesting.")
(defvar nl-glsl--ops 0 "Operators in the expression being parsed.")
(defvar nl-glsl--type-names nil "Stack of scopes: alists of name to struct flag.")

(defconst nl-glsl--type-words
  '("void" "float" "int" "bool" "vec2" "vec3" "vec4" "ivec2" "ivec3" "ivec4"
    "bvec2" "bvec3" "bvec4" "mat2" "mat3" "mat4" "sampler2D" "samplerCube"))

(defconst nl-glsl--type-words-3
  (append '("uint" "uvec2" "uvec3" "uvec4" "mat2x2" "mat3x3" "mat4x4"
            "mat2x3" "mat2x4" "mat3x2" "mat3x4" "mat4x2" "mat4x3")
          (mapcar #'symbol-name (cddr nl-glsl--sampler-types))))

(defconst nl-glsl--keywords
  '("attribute" "const" "uniform" "varying" "break" "continue" "do" "for"
    "while" "if" "else" "in" "out" "inout" "true" "false" "lowp" "mediump"
    "highp" "precision" "invariant" "discard" "return" "struct"))

(defconst nl-glsl--reserved
  '("asm" "class" "union" "enum" "typedef" "template" "this" "packed" "goto"
    "switch" "default" "inline" "noinline" "volatile" "public" "static"
    "extern" "external" "interface" "flat" "long" "short" "double" "half"
    "fixed" "unsigned" "superp" "input" "output" "hvec2" "hvec3" "hvec4"
    "dvec2" "dvec3" "dvec4" "fvec2" "fvec3" "fvec4" "sampler1D" "sampler3D"
    "sampler1DShadow" "sampler2DShadow" "sampler2DRect" "sampler3DRect"
    "sampler2DRectShadow" "sizeof" "cast" "namespace" "using")
  "Words reserved by GLSL ES 1.00.")

(defconst nl-glsl--reserved-3
  '("attribute" "varying" "coherent" "restrict" "readonly"
    "writeonly" "resource" "atomic_uint" "noperspective" "patch" "sample"
    "subroutine" "common" "partition" "active" "filter" "image1D" "image2D"
    "asm" "class" "union" "enum" "typedef" "template" "this" "goto" "inline"
    "noinline" "volatile" "public" "static" "extern" "external" "interface"
    "long" "short" "double" "half" "fixed" "unsigned" "superp" "input"
    "output" "hvec2" "hvec3" "hvec4" "dvec2" "dvec3" "dvec4" "fvec2" "fvec3"
    "fvec4" "sampler1D" "sampler1DShadow" "sampler2DRect" "sizeof" "cast"
    "namespace" "using")
  "Words that a 3.00 source may not use.")

(defun nl-glsl--peek (&optional n)
  "Return the Nth token ahead, default the next."
  (nth (or n 0) nl-glsl--toks))

(defun nl-glsl--cur-line ()
  "Line of the next token."
  (if nl-glsl--toks (aref (car nl-glsl--toks) 2) nl-glsl--last-line))

(defun nl-glsl--next ()
  "Take the next token."
  (let ((tok (car nl-glsl--toks)))
    (unless tok
      (nl-glsl--fail nl-glsl--last-line "'' : syntax error: unexpected end of source"))
    (setq nl-glsl--toks (cdr nl-glsl--toks) nl-glsl--last-line (aref tok 2))
    tok))

(defun nl-glsl--is (text &optional n)
  "Non-nil if the Nth token ahead is TEXT."
  (let ((tok (if n (nth n nl-glsl--toks) (car nl-glsl--toks))))
    (and tok (not (eq (aref tok 0) 'num)) (string= (aref tok 1) text))))

(defun nl-glsl--accept (text)
  "Take the next token if it is TEXT."
  (when (nl-glsl--is text) (nl-glsl--next)))

(defun nl-glsl--syntax (&optional what)
  "Signal a syntax error at the next token, saying WHAT was expected."
  (let ((tok (car nl-glsl--toks)))
    (nl-glsl--fail (nl-glsl--cur-line) "'%s' : syntax error%s"
                   (if tok (aref tok 1) "")
                   (if what (format ": expected %s" what) ""))))

(defun nl-glsl--expect (text)
  "Take the next token, which must be TEXT."
  (unless (nl-glsl--is text) (nl-glsl--syntax text))
  (nl-glsl--next))

(defmacro nl-glsl--nested (&rest body)
  "Run BODY one level deeper."
  `(let ((nl-glsl--nest (1+ nl-glsl--nest)))
     (when (> nl-glsl--nest nl-glsl--max-nesting)
       (nl-glsl--fail (nl-glsl--cur-line) "'' : nested too deeply"))
     ,@body))

(defun nl-glsl--count-op ()
  "Count one operator of the current expression."
  (setq nl-glsl--ops (1+ nl-glsl--ops))
  (when (> nl-glsl--ops nl-glsl--max-depth)
    (nl-glsl--fail (nl-glsl--cur-line) "'' : expression is too complex")))

;;; Names

(defun nl-glsl--basic-word-p (text)
  "Non-nil if TEXT names a basic type."
  (or (member text nl-glsl--type-words)
      (and nl-glsl--es3 (member text nl-glsl--type-words-3))))

(defun nl-glsl--struct-name-p (name)
  "Non-nil if NAME is a structure in the current scopes."
  (let ((scopes nl-glsl--type-names) (found nil))
    (while (and scopes (not found))
      (setq found (assoc name (car scopes)) scopes (cdr scopes)))
    (cdr found)))

(defun nl-glsl--note-name (name structp)
  "Record in the current scope that NAME is a structure or not (STRUCTP)."
  (push (cons name structp) (car nl-glsl--type-names)))

(defmacro nl-glsl--scoped (&rest body)
  "Run BODY in a new scope."
  `(let ((nl-glsl--type-names (cons nil nl-glsl--type-names)))
     ,@body))

(defun nl-glsl--name (&optional what)
  "Take an identifier that is not a keyword; WHAT describes it."
  (let* ((tok (car nl-glsl--toks))
         (text (and tok (eq (aref tok 0) 'id) (aref tok 1))))
    (unless text (nl-glsl--syntax (or what "a name")))
    (when (or (nl-glsl--basic-word-p text)
              (and (member text nl-glsl--keywords)
                   (not (and nl-glsl--es3 (member text '("attribute" "varying"))))))
      (nl-glsl--syntax (or what "a name")))
    (when (and nl-glsl--es3 (member text '("switch" "case" "default" "flat" "smooth" "centroid")))
      (nl-glsl--syntax (or what "a name")))
    (when (or (member text (if nl-glsl--es3 nl-glsl--reserved-3 nl-glsl--reserved))
              (and nl-glsl--es3 (member text '("layout"))))
      (nl-glsl--fail (aref tok 2) "'%s' : Reserved word." text))
    (nl-glsl--next)
    text))

;;; Qualifiers and types

(defun nl-glsl--qualifiers ()
  "Parse qualifiers; return a plist."
  (let ((quals nil) (more t) tok)
    (while (and more (setq tok (car nl-glsl--toks)) (eq (aref tok 0) 'id))
      (let* ((text (aref tok 1))
             (line (aref tok 2))
             (key nil) (val nil) (rank 0))
        (cond
         ((string= text "invariant") (setq key :invariant val t rank 1))
         ((and nl-glsl--es3 (string= text "layout")) (setq key :layout rank 2))
         ((and nl-glsl--es3 (member text '("flat" "smooth" "centroid")))
          (setq key (if (string= text "centroid") :centroid :interp) val (intern text) rank 3))
         ((member text '("const" "uniform")) (setq key :storage val (intern text) rank 4))
         ((and (not nl-glsl--es3) (member text '("attribute" "varying")))
          (setq key :storage val (intern text) rank 4))
         ((member text '("in" "out" "inout")) (setq key :storage val (intern text) rank 4))
         ((member text '("lowp" "mediump" "highp"))
          (setq key :precision val (intern text) rank 5))
         (t (setq more nil)))
        (when more
          (nl-glsl--next)
          (when (and (plist-get quals key)
                     (not (and (eq val 'in) (eq (plist-get quals :storage) 'const))))
            (nl-glsl--fail line "'%s' : repeated qualifier" text))
          ;; 1.00 fixes the order: invariant, storage, precision.
          (when (and (not nl-glsl--es3) (> (or (plist-get quals :rank) 0) rank)
                     ;; const in precision
                     (not (and (eq val 'in) (eq (plist-get quals :storage) 'const))))
            (nl-glsl--fail line "'%s' : syntax error: qualifiers out of order" text))
          (when (eq key :layout)
            (setq quals (nl-glsl--layout quals line)))
          ;; `const in' keeps both.
          (cond
           ((eq key :layout))
           ((and (eq key :storage) (eq val 'in) (eq (plist-get quals :storage) 'const))
            (setq quals (plist-put quals :const-in t)))
           (t (setq quals (plist-put quals key val))))
          (setq quals (plist-put quals :rank rank)))))
    ;; `const in' was caught above only when the repeat check allowed it.
    quals))

(defun nl-glsl--layout (quals line)
  "Parse the list after `layout' at LINE into the plist QUALS."
  (nl-glsl--expect "(")
  (while (progn
           (let* ((tok (nl-glsl--next))
                  (name (aref tok 1)))
             (cond
              ((string= name "location")
               (nl-glsl--expect "=")
               (let ((num (nl-glsl--next)))
                 (unless (and (eq (aref num 0) 'num) (string-match-p "\\`[0-9]+\\'" (aref num 1)))
                   (nl-glsl--fail line "'location' : expected a number"))
                 (setq quals (plist-put quals :location (string-to-number (aref num 1))))))
              ((member name '("std140" "shared" "packed"))
               (setq quals (plist-put quals :packing (intern name))))
              ((member name '("row_major" "column_major"))
               (setq quals (plist-put quals :row-major (string= name "row_major"))))
              (t (nl-glsl--fail line "'%s' : invalid layout qualifier" name))))
           (nl-glsl--accept ",")))
  (nl-glsl--expect ")")
  quals)

(defun nl-glsl--type-start-p (&optional n)
  "Non-nil if the Nth token ahead begins a type."
  (let ((tok (nth (or n 0) nl-glsl--toks)))
    (and tok (eq (aref tok 0) 'id)
         (or (string= (aref tok 1) "struct")
             (nl-glsl--basic-word-p (aref tok 1))
             (nl-glsl--struct-name-p (aref tok 1))))))

(defun nl-glsl--type-spec ()
  "Parse a type specifier, with the array size a 3.00 source may give it."
  (let ((type (nl-glsl--type-name-spec)))
    (if (and nl-glsl--es3 (nl-glsl--is "["))
        (let ((size (car (nl-glsl--array-suffix))))
          (when (nl-glsl--is "[")
            (nl-glsl--fail (nl-glsl--cur-line) "'[]' : cannot declare arrays of arrays"))
          (list 'array-spec type size))
      type)))

(defun nl-glsl--type-name-spec ()
  "Parse a type specifier without an array size."
  (let ((tok (car nl-glsl--toks)))
    (cond
     ((nl-glsl--accept "struct") (nl-glsl--struct-spec (aref tok 2)))
     ((and tok (eq (aref tok 0) 'id) (nl-glsl--basic-word-p (aref tok 1)))
      (nl-glsl--next)
      (pcase (aref tok 1)
        ("mat2x2" 'mat2) ("mat3x3" 'mat3) ("mat4x4" 'mat4) (name (intern name))))
     ((and tok (eq (aref tok 0) 'id) (nl-glsl--struct-name-p (aref tok 1)))
      (nl-glsl--next)
      (list 'named (aref tok 1)))
     (t (nl-glsl--syntax "a type")))))

(defun nl-glsl--struct-spec (line)
  "Parse what follows `struct' at LINE."
  (nl-glsl--nested
   (let ((name (and (not (nl-glsl--is "{")) (nl-glsl--name "a structure name")))
         (members nil) (count 0))
     (nl-glsl--expect "{")
     (while (not (nl-glsl--is "}"))
       (let* ((quals (nl-glsl--qualifiers))
              (type (nl-glsl--type-spec)))
         (when (or (plist-get quals :storage) (plist-get quals :invariant))
           (nl-glsl--fail (nl-glsl--cur-line) "'struct' : member may not have a storage qualifier"))
         (when (eq (car-safe type) 'struct-spec)
           (nl-glsl--fail (nth 1 type) "'struct' : embedded structure definitions are not supported"))
         (while (progn
                  (let ((mline (nl-glsl--cur-line))
                        (member (nl-glsl--name "a member name"))
                        (size nil))
                    (when (nl-glsl--accept "[")
                      (setq size (nl-glsl--conditional))
                      (nl-glsl--expect "]"))
                    (setq count (1+ count))
                    (when (> count 1024)
                      (nl-glsl--fail mline "'struct' : too many members"))
                    (push (list (plist-get quals :precision) type member size mline) members))
                  (nl-glsl--accept ",")))
         (nl-glsl--expect ";")))
     (nl-glsl--expect "}")
     (unless members (nl-glsl--fail line "'struct' : empty structure"))
     (when name (nl-glsl--note-name name t))
     (list 'struct-spec line name (nreverse members)))))

;;; Expressions

(defconst nl-glsl--binary-levels
  '(("||") ("^^") ("&&") ("|") ("^") ("&") ("==" "!=") ("<" ">" "<=" ">=")
    ("<<" ">>") ("+" "-") ("*" "/" "%")))

(defconst nl-glsl--precedence
  (let ((table (make-hash-table :test 'equal)) (level 0))
    (dolist (ops nl-glsl--binary-levels table)
      (setq level (1+ level))
      (dolist (op ops) (puthash op level table)))))

(defun nl-glsl--expression ()
  "Parse an expression, commas included."
  (let ((e (nl-glsl--assignment)))
    (while (nl-glsl--is ",")
      (let ((line (aref (nl-glsl--next) 2)))
        (nl-glsl--count-op)
        (setq e (list 'comma line e (nl-glsl--assignment)))))
    e))

(defun nl-glsl--assignment ()
  "Parse an assignment expression."
  (nl-glsl--nested
   (let ((e (nl-glsl--conditional))
         (tok (car nl-glsl--toks)))
     (if (and tok (eq (aref tok 0) 'punct)
              (member (aref tok 1) '("=" "+=" "-=" "*=" "/=" "%=" "<<=" ">>=" "&=" "|=" "^=")))
         (progn (nl-glsl--next)
                (nl-glsl--count-op)
                (when (and (not nl-glsl--es3)
                           (member (aref tok 1) '("%=" "<<=" ">>=" "&=" "|=" "^=")))
                  (nl-glsl--fail (aref tok 2) "'%s' : reserved operator" (aref tok 1)))
                (list 'asg (aref tok 2) (aref tok 1) e (nl-glsl--assignment)))
       e))))

(defun nl-glsl--conditional ()
  "Parse a conditional expression."
  (let ((c (nl-glsl--binary 1)))
    (if (nl-glsl--is "?")
        (let ((line (aref (nl-glsl--next) 2)))
          (nl-glsl--count-op)
          (nl-glsl--nested
           (let ((a (nl-glsl--expression)))
             (nl-glsl--expect ":")
             (list 'cond line c a (nl-glsl--assignment)))))
      c)))

(defun nl-glsl--binary (min)
  "Parse binary operators of precedence MIN or higher."
  (let ((e (nl-glsl--unary))
        (more t))
    (while more
      (let* ((tok (car nl-glsl--toks))
             (prec (and tok (eq (aref tok 0) 'punct)
                        (gethash (aref tok 1) nl-glsl--precedence))))
        (if (not (and prec (>= prec min)))
            (setq more nil)
          (nl-glsl--next)
          (nl-glsl--count-op)
          (when (and (not nl-glsl--es3) (member (aref tok 1) '("%" "<<" ">>" "&" "|" "^")))
            (nl-glsl--fail (aref tok 2) "'%s' : reserved operator" (aref tok 1)))
          (setq e (list 'bin (aref tok 2) (aref tok 1) e (nl-glsl--binary (1+ prec)))))))
    e))

(defun nl-glsl--unary ()
  "Parse a prefix expression."
  (let ((tok (car nl-glsl--toks)))
    (if (and tok (eq (aref tok 0) 'punct) (member (aref tok 1) '("+" "-" "!" "~" "++" "--")))
        (nl-glsl--nested
         (nl-glsl--next)
         (nl-glsl--count-op)
         (when (and (not nl-glsl--es3) (string= (aref tok 1) "~"))
           (nl-glsl--fail (aref tok 2) "'~' : reserved operator"))
         (list (if (member (aref tok 1) '("++" "--")) 'pre 'un)
               (aref tok 2) (aref tok 1) (nl-glsl--unary)))
      (nl-glsl--postfix))))

(defun nl-glsl--arguments ()
  "Parse a parenthesized argument list after its `('."
  (let ((args nil))
    (cond ((nl-glsl--accept ")"))
          ((and (nl-glsl--is "void") (nl-glsl--is ")" 1))
           (nl-glsl--next) (nl-glsl--next))
          (t (push (nl-glsl--assignment) args)
             (while (nl-glsl--accept ",")
               (push (nl-glsl--assignment) args)
               (when (> (length args) 256)
                 (nl-glsl--fail (nl-glsl--cur-line) "'' : too many arguments")))
             (nl-glsl--expect ")")))
    (nreverse args)))

(defun nl-glsl--primary ()
  "Parse a primary expression or a call."
  (let ((tok (car nl-glsl--toks)))
    (unless tok (nl-glsl--syntax))
    (let ((text (aref tok 1)) (line (aref tok 2)))
      (pcase (aref tok 0)
        ('num (nl-glsl--next) (list 'num line text))
        ('punct
         (unless (string= text "(") (nl-glsl--syntax))
         (nl-glsl--next)
         (nl-glsl--nested
          (let ((e (nl-glsl--expression)))
            (nl-glsl--expect ")")
            e)))
        (_
         (cond
          ((or (string= text "true") (string= text "false"))
           (nl-glsl--next)
           (list 'bool line (string= text "true")))
          ((nl-glsl--type-start-p)
           (when (string= text "struct") (nl-glsl--syntax))
           (let ((type (nl-glsl--type-spec)))
             (nl-glsl--expect "(")
             (list 'call line type (nl-glsl--arguments))))
          (t (let ((name (nl-glsl--name)))
               (if (nl-glsl--accept "(")
                   (list 'call line name (nl-glsl--arguments))
                 (list 'id line name))))))))))

(defun nl-glsl--postfix ()
  "Parse a postfix expression."
  (let ((e (nl-glsl--primary))
        (more t))
    (while more
      (let ((tok (car nl-glsl--toks)))
        (cond
         ((nl-glsl--is "[")
          (nl-glsl--next)
          (nl-glsl--count-op)
          (nl-glsl--nested
           (setq e (list 'index (aref tok 2) e (nl-glsl--expression)))
           (nl-glsl--expect "]")))
         ((nl-glsl--is ".")
          (nl-glsl--next)
          (nl-glsl--count-op)
          (let* ((ntok (nl-glsl--next))
                 (name (aref ntok 1)))
            (unless (eq (aref ntok 0) 'id) (nl-glsl--fail (aref ntok 2) "'%s' : syntax error" name))
            (if (nl-glsl--accept "(")
                (setq e (list 'method (aref tok 2) e name (nl-glsl--arguments)))
              (setq e (list 'field (aref tok 2) e name)))))
         ((or (nl-glsl--is "++") (nl-glsl--is "--"))
          (nl-glsl--next)
          (nl-glsl--count-op)
          (setq e (list 'post (aref tok 2) (aref tok 1) e)))
         (t (setq more nil)))))
    e))

(defun nl-glsl--full-expression ()
  "Parse a complete expression."
  (setq nl-glsl--ops 0)
  (nl-glsl--expression))

;;; Declarations and statements

(defun nl-glsl--array-suffix ()
  "Parse an optional [SIZE]; return (SIZE) or nil.
SIZE is `unsized' for the [] a 3.00 source may write."
  (when (nl-glsl--accept "[")
    (cond
     ((nl-glsl--accept "]")
      (unless nl-glsl--es3
        (nl-glsl--fail (nl-glsl--cur-line) "'[]' : array size is required"))
      (list 'unsized))
     (t (let ((size (nl-glsl--full-expression)))
          (nl-glsl--expect "]")
          (list size))))))

(defun nl-glsl--declarators (line first)
  "Parse declarators at LINE; FIRST is the name already taken, or nil."
  (let ((out nil) (name first) (count 0))
    (while (progn
             (let ((dline (if name line (nl-glsl--cur-line))))
               (unless name (setq name (nl-glsl--name)))
               (let* ((size (nl-glsl--array-suffix))
                      (init (when (nl-glsl--accept "=")
                              (setq nl-glsl--ops 0)
                              (nl-glsl--assignment))))
                 (nl-glsl--note-name name nil)
                 (push (list dline name (car size) init (and size t)) out)
                 (setq name nil count (1+ count))
                 (when (> count 1024)
                   (nl-glsl--fail dline "'' : too many declarators"))))
             (nl-glsl--accept ",")))
    (nreverse out)))

(defun nl-glsl--precision (line)
  "Parse what follows `precision' at LINE."
  (let ((q (nl-glsl--next)))
    (unless (member (aref q 1) '("lowp" "mediump" "highp"))
      (nl-glsl--fail line "'%s' : syntax error: expected a precision" (aref q 1)))
    (let ((type (nl-glsl--type-spec)))
      (nl-glsl--expect ";")
      (list 'precision line (intern (aref q 1)) type))))

(defun nl-glsl--declaration-p ()
  "Non-nil if a declaration starts here."
  (let ((tok (car nl-glsl--toks)))
    (and tok (eq (aref tok 0) 'id)
         (or (member (aref tok 1) '("const" "uniform" "invariant" "lowp" "mediump"
                                    "highp" "in" "out" "inout" "struct"))
             (and (not nl-glsl--es3) (member (aref tok 1) '("attribute" "varying")))
             (and nl-glsl--es3 (member (aref tok 1) '("layout" "flat" "smooth" "centroid")))
             (and (nl-glsl--type-start-p) (not (nl-glsl--is "(" 1)))))))

(defun nl-glsl--declaration ()
  "Parse a declaration statement, not a function."
  (let* ((line (nl-glsl--cur-line))
         (quals (nl-glsl--qualifiers))
         (type (nl-glsl--type-spec)))
    (if (nl-glsl--accept ";")
        (list 'decl line quals type nil)
      (let ((decls (nl-glsl--declarators line nil)))
        (nl-glsl--expect ";")
        (list 'decl line quals type decls)))))

(defun nl-glsl--condition-clause ()
  "Parse a loop condition: an expression or a declaration with initializer."
  (if (and (nl-glsl--declaration-p))
      (let* ((line (nl-glsl--cur-line))
             (quals (nl-glsl--qualifiers))
             (type (nl-glsl--type-spec))
             (name (nl-glsl--name)))
        (nl-glsl--expect "=")
        (setq nl-glsl--ops 0)
        (let ((init (nl-glsl--assignment)))
          (nl-glsl--note-name name nil)
          (list 'conddecl line quals type name init)))
    (nl-glsl--full-expression)))

(defun nl-glsl--parse-block (line)
  "Parse the statements of a block after its `{' at LINE."
  (let ((out nil))
    (while (not (nl-glsl--is "}"))
      (unless nl-glsl--toks (nl-glsl--syntax "}"))
      (push (nl-glsl--parse-statement) out))
    (nl-glsl--next)
    (list 'block line (nreverse out))))

(defun nl-glsl--parse-statement ()
  "Parse one statement."
  (nl-glsl--nested
   (let ((tok (car nl-glsl--toks)))
     (unless tok (nl-glsl--syntax))
     (let ((line (aref tok 2)))
       (pcase (and (not (eq (aref tok 0) 'num)) (aref tok 1))
         ("{" (nl-glsl--next) (nl-glsl--scoped (nl-glsl--parse-block line)))
         (";" (nl-glsl--next) (list 'empty line))
         ("if"
          (nl-glsl--next)
          (nl-glsl--expect "(")
          (let ((c (nl-glsl--full-expression)))
            (nl-glsl--expect ")")
            (let* ((a (nl-glsl--scoped (nl-glsl--parse-statement)))
                   (b (when (nl-glsl--accept "else")
                        (nl-glsl--scoped (nl-glsl--parse-statement)))))
              (list 'if line c a b))))
         ("for"
          (nl-glsl--next)
          (nl-glsl--expect "(")
          (nl-glsl--scoped
           (let* ((init (cond ((nl-glsl--accept ";") nil)
                              ((nl-glsl--declaration-p) (nl-glsl--declaration))
                              (t (let ((e (nl-glsl--full-expression)))
                                   (nl-glsl--expect ";")
                                   (list 'expr line e)))))
                  (c (unless (nl-glsl--is ";") (nl-glsl--condition-clause)))
                  (_ (nl-glsl--expect ";"))
                  (step (unless (nl-glsl--is ")") (nl-glsl--full-expression)))
                  (_ (nl-glsl--expect ")")))
             (list 'for line init c step (nl-glsl--scoped (nl-glsl--parse-statement))))))
         ("while"
          (nl-glsl--next)
          (nl-glsl--expect "(")
          (nl-glsl--scoped
           (let ((c (nl-glsl--condition-clause)))
             (nl-glsl--expect ")")
             (list 'while line c (nl-glsl--scoped (nl-glsl--parse-statement))))))
         ("do"
          (nl-glsl--next)
          (let ((body (nl-glsl--scoped (nl-glsl--parse-statement))))
            (nl-glsl--expect "while")
            (nl-glsl--expect "(")
            (let ((c (nl-glsl--full-expression)))
              (nl-glsl--expect ")")
              (nl-glsl--expect ";")
              (list 'do line body c))))
         ("return"
          (nl-glsl--next)
          (if (nl-glsl--accept ";")
              (list 'return line nil)
            (let ((e (nl-glsl--full-expression)))
              (nl-glsl--expect ";")
              (list 'return line e))))
         ((and word (or "break" "continue" "discard"))
          (nl-glsl--next)
          (nl-glsl--expect ";")
          (list (intern word) line))
         ((and "switch" (guard nl-glsl--es3))
          (nl-glsl--next)
          (nl-glsl--expect "(")
          (let ((value (nl-glsl--full-expression)))
            (nl-glsl--expect ")")
            (nl-glsl--expect "{")
            (nl-glsl--scoped (nl-glsl--switch-body line value))))
         ("precision" (nl-glsl--next) (nl-glsl--precision line))
         (_ (if (nl-glsl--declaration-p)
                (nl-glsl--declaration)
              (let ((e (nl-glsl--full-expression)))
                (nl-glsl--expect ";")
                (list 'expr line e)))))))))

(defun nl-glsl--switch-body (line value)
  "Parse the body of the switch at LINE on VALUE, after its `{'.
The items are (case LINE EXPR), (default LINE) and statements."
  (let ((out nil))
    (while (not (nl-glsl--is "}"))
      (unless nl-glsl--toks (nl-glsl--syntax "}"))
      (let ((at (nl-glsl--cur-line)))
        (cond
         ((nl-glsl--accept "case")
          (let ((e (nl-glsl--full-expression)))
            (nl-glsl--expect ":")
            (push (list 'case at e) out)))
         ((nl-glsl--accept "default")
          (nl-glsl--expect ":")
          (push (list 'default at) out))
         (t (push (nl-glsl--parse-statement) out)))))
    (nl-glsl--next)
    (list 'switch line value (nreverse out))))

(defun nl-glsl--parameters ()
  "Parse the parameters of a function after its `('."
  (let ((out nil) (count 0))
    (cond
     ((nl-glsl--accept ")"))
     ((and (nl-glsl--is "void") (nl-glsl--is ")" 1)) (nl-glsl--next) (nl-glsl--next))
     (t
      (while (progn
               (let* ((line (nl-glsl--cur-line))
                      (quals (nl-glsl--qualifiers))
                      (type (nl-glsl--type-spec))
                      (size nil)
                      (name (and (not (nl-glsl--is ",")) (not (nl-glsl--is ")"))
                                 (not (nl-glsl--is "["))
                                 (nl-glsl--name))))
                 (setq size (nl-glsl--array-suffix))
                 (when (eq (car-safe type) 'struct-spec)
                   (nl-glsl--fail line "'struct' : cannot be defined in a parameter list"))
                 (when name (nl-glsl--note-name name nil))
                 (setq count (1+ count))
                 (when (> count 64) (nl-glsl--fail line "'' : too many parameters"))
                 (push (list quals type name (car size) line) out))
               (nl-glsl--accept ",")))
      (nl-glsl--expect ")")))
    (nreverse out)))

(defun nl-glsl--block-follows-p (quals)
  "Non-nil if QUALS are followed by a uniform block or a default layout."
  (and nl-glsl--es3 (eq (plist-get quals :storage) 'uniform)
       (or (nl-glsl--is ";")
           (and (nl-glsl--peek) (eq (aref (nl-glsl--peek) 0) 'id) (nl-glsl--is "{" 1)))))

(defun nl-glsl--interface-block (line quals)
  "Parse the uniform block at LINE with QUALS, or `layout(...) uniform;'."
  (if (nl-glsl--accept ";")
      (list 'default-layout line quals)
    (let* ((name (nl-glsl--name "a block name"))
           (members (nl-glsl--block-members line))
           (instance nil) (size nil))
      (unless (nl-glsl--is ";")
        (setq instance (nl-glsl--name "an instance name"))
        (setq size (car (nl-glsl--array-suffix))))
      (nl-glsl--expect ";")
      (list 'uniform-block line quals name members instance size))))

(defun nl-glsl--block-members (line)
  "Parse the members of a uniform block at LINE, braces included.
Return a list of (QUALS TYPE NAME SIZE LINE)."
  (nl-glsl--expect "{")
  (let ((members nil) (count 0))
    (while (not (nl-glsl--is "}"))
      (let* ((quals (nl-glsl--qualifiers))
             (type (nl-glsl--type-spec)))
        (when (eq (car-safe type) 'struct-spec)
          (nl-glsl--fail (nth 1 type) "'struct' : embedded structure definitions are not supported"))
        (while (progn
                 (let ((mline (nl-glsl--cur-line))
                       (member (nl-glsl--name "a member name")))
                   (setq count (1+ count))
                   (when (> count 1024)
                     (nl-glsl--fail mline "'uniform' : too many members"))
                   (push (list quals type member (car (nl-glsl--array-suffix)) mline) members))
                 (nl-glsl--accept ",")))
        (nl-glsl--expect ";")))
    (nl-glsl--next)
    (unless members (nl-glsl--fail line "'uniform' : empty block"))
    (nreverse members)))

(defun nl-glsl--external ()
  "Parse one declaration of the translation unit."
  (let ((line (nl-glsl--cur-line)))
    (cond
     ((nl-glsl--accept "precision") (nl-glsl--precision line))
     ((and (nl-glsl--is "invariant")
           (nl-glsl--peek 1) (not (nl-glsl--type-start-p 1))
           (eq (aref (nl-glsl--peek 1) 0) 'id)
           (not (member (aref (nl-glsl--peek 1) 1)
                        '("varying" "out" "in" "lowp" "mediump" "highp" "flat" "smooth" "centroid" "layout"))))
      (nl-glsl--next)
      (let ((names (list (nl-glsl--name))))
        (while (nl-glsl--accept ",") (push (nl-glsl--name) names))
        (nl-glsl--expect ";")
        (list 'invariant line (nreverse names))))
     ((nl-glsl--accept ";")
      (if nl-glsl--es3 (list 'empty line)
        (nl-glsl--fail line "';' : syntax error: empty declaration")))
     (t
      (let* ((quals (nl-glsl--qualifiers))
             (type (and (not (nl-glsl--block-follows-p quals)) (nl-glsl--type-spec))))
        (cond
         ((not type) (nl-glsl--interface-block line quals))

         ((nl-glsl--accept ";") (list 'decl line quals type nil))
         (t
          (let* ((nline (nl-glsl--cur-line))
                 (name (nl-glsl--name)))
            (if (not (nl-glsl--accept "("))
                (let ((decls (nl-glsl--declarators nline name)))
                  (nl-glsl--expect ";")
                  (list 'decl line quals type decls))
              (nl-glsl--note-name name nil)
              (nl-glsl--scoped
               (let ((params (nl-glsl--parameters)))
                 (cond ((nl-glsl--accept ";")
                        (list 'function nline quals type name params nil))
                       (t (let ((bline (nl-glsl--cur-line)))
                            (nl-glsl--expect "{")
                            (list 'function nline quals type name params
                                  (nl-glsl--parse-block bline))))))))))))))))

(defun nl-glsl--parse (tokens es3)
  "Parse TOKENS; ES3 non-nil for a 3.00 source.  Return the declarations."
  (let ((nl-glsl--toks tokens)
        (nl-glsl--es3 es3)
        (nl-glsl--nest 0)
        (nl-glsl--ops 0)
        (nl-glsl--last-line 1)
        (nl-glsl--type-names (list nil))
        (out nil) (count 0))
    (while nl-glsl--toks
      (push (nl-glsl--external) out)
      (setq count (1+ count))
      (when (> count 4096)
        (nl-glsl--fail (nl-glsl--cur-line) "'' : too many declarations")))
    (nreverse out)))

(provide 'nl-glsl-parse)
;;; nl-glsl-parse.el ends here
