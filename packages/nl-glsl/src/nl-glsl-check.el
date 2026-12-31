;;; nl-glsl-check.el --- type checker, AST to typed form -*- lexical-binding: t; -*-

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

;; Turns the tree of nl-glsl-parse.el into the form of nl-glsl-ir.el and
;; enforces the rules of GLSL ES.

;;; Code:

(require 'cl-lib)
(require 'nl-glsl-types)
(require 'nl-glsl-ir)
(require 'nl-glsl-builtins)
(require 'nl-glsl-lisp)

(defvar nl-glsl--stage nil "`vertex' or `fragment'.")
(defvar nl-glsl--ver 100 "Version of the source.")
(defvar nl-glsl--exts nil "Enabled extensions.")
(defvar nl-glsl--scopes nil "Hash tables, innermost first.")
(defvar nl-glsl--precisions nil "Stack of alists of default precisions.")
(defvar nl-glsl--function nil "Function being checked.")
(defvar nl-glsl--loops 0 "Number of loops around the statement.")
(defvar nl-glsl--globals nil "Global variables, newest first.")
(defvar nl-glsl--inits nil "Initial values of globals.")
(defvar nl-glsl--functions nil "Functions, newest first.")
(defvar nl-glsl--struct-count 0 "Structures declared so far.")

(defun nl-glsl--err (line token fmt &rest args)
  "Fail at LINE about TOKEN with a message made from FMT and ARGS."
  (nl-glsl--fail line "'%s' : %s" token (apply #'format fmt args)))

;;; Scopes

(defmacro nl-glsl--in-scope (&rest body)
  "Run BODY in a new scope."
  `(let ((nl-glsl--scopes (cons (make-hash-table :test 'equal) nl-glsl--scopes))
         (nl-glsl--precisions (cons nil nl-glsl--precisions)))
     ,@body))

(defun nl-glsl--lookup (name)
  "Return what NAME means: (var . V), (funcs . LIST), (type . T) or nil."
  (let ((scopes nl-glsl--scopes) (found nil))
    (while (and scopes (not found))
      (setq found (gethash name (car scopes)) scopes (cdr scopes)))
    found))

(defun nl-glsl--check-name (name line)
  "Fail at LINE if NAME may not be declared."
  (when (string-prefix-p "gl_" name)
    (nl-glsl--err line name "identifiers starting with \"gl_\" are reserved"))
  (when (string-match-p "__" name)
    (when (< nl-glsl--ver 300)
      (nl-glsl--err line name "identifiers containing consecutive underscores are reserved"))))

(defun nl-glsl--declare (name entry line)
  "Enter NAME as ENTRY in the current scope; LINE is for messages."
  (nl-glsl--check-name name line)
  (when (gethash name (car nl-glsl--scopes))
    (nl-glsl--err line name "redefinition"))
  (puthash name entry (car nl-glsl--scopes)))

;;; Precision

(defun nl-glsl--precision-key (type)
  "Return the type whose default precision TYPE uses, or nil."
  (pcase type
    (`(array ,elt ,_) (nl-glsl--precision-key elt))
    (_ (pcase (nl-glsl--base type)
         ('float 'float) ((or 'int 'uint) 'int)
         ((and s (or 'sampler2D 'samplerCube)) s)))))

(defun nl-glsl--default-precision (key)
  "Return the default precision of KEY in the current scope."
  (let ((stack nl-glsl--precisions) (found nil))
    (while (and stack (not found))
      (setq found (cdr (assq key (car stack))) stack (cdr stack)))
    found))

(defun nl-glsl--effective-precision (type qualifier line)
  "Return the precision of a declaration of TYPE with QUALIFIER at LINE."
  (let ((key (nl-glsl--precision-key type)))
    (cond (qualifier
           (unless key
             (nl-glsl--err line qualifier "illegal type for a precision qualifier"))
           qualifier)
          (key (or (nl-glsl--default-precision key)
                   (nl-glsl--err line (nl-glsl--type-name type)
                                 "No precision specified"))))))

;;; Types and constants

(defun nl-glsl--array-length (ast line)
  "Return the value of the array size expression AST at LINE."
  (let ((e (nl-glsl--rvalue ast)))
    (unless (and (eq (car e) 'const) (memq (nl-glsl--ty e) '(int uint)))
      (nl-glsl--err line "[]" "array size must be a constant integer expression"))
    (let ((n (aref (nth 2 e) 0)))
      (unless (> n 0)
        (nl-glsl--err line "[]" "array size must be a positive integer"))
      (unless (<= n nl-glsl--max-type-size)
        (nl-glsl--err line "[]" "array size is too large"))
      n)))

(defun nl-glsl--array-of (type size line)
  "Return TYPE as an array of SIZE, an expression, or TYPE if SIZE is nil."
  (if (not size) type
    (when (eq type 'void) (nl-glsl--err line "void" "cannot declare arrays of void"))
    (let ((n (nl-glsl--array-length size line)))
      (when (> (* n (max 1 (nl-glsl--size type))) nl-glsl--max-type-size)
        (nl-glsl--err line "[]" "array is too large"))
      (list 'array type n))))

(defun nl-glsl--resolve-type (spec line)
  "Return the type named by the parsed SPEC at LINE, declaring structures."
  (pcase spec
    (`(named ,name)
     (let ((entry (nl-glsl--lookup name)))
       (unless (eq (car entry) 'type)
         (nl-glsl--err line name "undeclared type"))
       (cdr entry)))
    (`(struct-spec ,sline ,name ,members)
     (let ((fields nil) (size 0))
       (dolist (m members)
         (pcase-let ((`(,precision ,mspec ,mname ,msize ,mline) m))
           (let ((mtype (nl-glsl--resolve-type mspec mline)))
             (when (eq mtype 'void) (nl-glsl--err mline mname "illegal use of type 'void'"))
             (setq mtype (nl-glsl--array-of mtype msize mline))
             (nl-glsl--effective-precision mtype precision mline)
             (nl-glsl--check-name mname mline)
             (when (assoc mname fields) (nl-glsl--err mline mname "duplicate member name"))
             (push (cons mname mtype) fields)
             (setq size (+ size (nl-glsl--size mtype)))
             (when (> size nl-glsl--max-type-size)
               (nl-glsl--err mline mname "structure is too large")))))
       (setq nl-glsl--struct-count (1+ nl-glsl--struct-count))
       (let ((type (list 'struct name (nreverse fields) nl-glsl--struct-count)))
         (when name (nl-glsl--declare name (cons 'type type) sline))
         type)))
    (_ spec)))

(defun nl-glsl--const (type &rest values)
  "Make a constant of TYPE from the scalars VALUES."
  (list 'const type (vconcat values)))

(defun nl-glsl--fold (node)
  "Evaluate NODE, whose operands are constant, into a constant."
  (list 'const (nl-glsl--ty node) (nl-glsl--eval-constant node)))

(defun nl-glsl--maybe-fold (node &rest operands)
  "Fold NODE if all OPERANDS are constants."
  (if (cl-every (lambda (e) (eq (car e) 'const)) operands)
      (nl-glsl--fold node)
    node))

;;; Numbers

(defun nl-glsl--number (line text)
  "Return the constant written TEXT at LINE."
  (cond
   ((string-match "\\`\\(0[xX][0-9a-fA-F]+\\|[0-9]+\\)\\([uU]?\\)\\'" text)
    (let* ((digits (match-string 1 text))
           (unsigned (not (string= (match-string 2 text) "")))
           (value (cond ((string-match "\\`0[xX]" digits)
                         (nl-glsl--parse-int (substring digits 2) 16 line))
                        ((and (> (length digits) 1) (= (aref digits 0) ?0))
                         (nl-glsl--parse-int (substring digits 1) 8 line))
                        (t (nl-glsl--parse-int digits 10 line)))))
      (when (and unsigned (< nl-glsl--ver 300))
        (nl-glsl--err line text "syntax error"))
      (if unsigned (nl-glsl--const 'uint value)
        (nl-glsl--const 'int (if (> value #x7fffffff) (- value #x100000000) value)))))
   ((string-match "\\`\\(\\(?:[0-9]+\\(?:\\.[0-9]*\\)?\\|\\.[0-9]+\\)\\(?:[eE][+-]?[0-9]+\\)?\\)\\([fF]?\\)\\'" text)
    (let ((body (match-string 1 text))
          (suffix (match-string 2 text)))
      (when (and (not (string= suffix "")) (< nl-glsl--ver 300))
        (nl-glsl--err line text "floating-point suffix not supported for this version"))
      (nl-glsl--const 'float (nl-glsl--parse-float body))))
   (t (nl-glsl--err line text "bad numeric constant"))))

(defun nl-glsl--parse-int (digits radix line)
  "Return the integer written DIGITS in RADIX at LINE."
  (let ((v 0))
    (dotimes (i (length digits))
      (let* ((c (aref digits i))
             (d (cond ((<= c ?9) (- c ?0)) ((<= c ?F) (- c 55)) (t (- c 87)))))
        (unless (< d radix) (nl-glsl--err line digits "bad digit in constant"))
        (setq v (+ (* v radix) d))
        (when (> v #xffffffff) (nl-glsl--err line digits "numeric constant too big"))))
    v))

(defun nl-glsl--parse-float (body)
  "Return the float written BODY, a decimal literal."
  (string-match "\\`\\([0-9]*\\)\\(?:\\.\\([0-9]*\\)\\)?\\(?:[eE]\\([+-]?[0-9]+\\)\\)?\\'" body)
  (let ((int (match-string 1 body))
        (frac (match-string 2 body))
        (exp (match-string 3 body)))
    (float (string-to-number
            (concat (if (string= int "") "0" int) "."
                    (if (or (null frac) (string= frac "")) "0" frac)
                    (if exp (concat "e" exp) ""))))))

;;; Expressions

(defun nl-glsl--reference (var line)
  "Return the expression for a use of VAR at LINE."
  (ignore line)
  (setf (nl-glsl-var-used var) t)
  (if (eq (nl-glsl-var-storage var) 'const)
      (list 'const (nl-glsl-var-type var) (nl-glsl-var-value var))
    (when (and nl-glsl--function
               (not (memq (nl-glsl-var-storage var) '(param local))))
      (cl-pushnew var (nl-glsl-function-globals nl-glsl--function)))
    (list 'var (nl-glsl-var-type var) var)))

(defun nl-glsl--rvalue (ast)
  "Check the expression AST and return it typed."
  (pcase ast
    (`(num ,line ,text) (nl-glsl--number line text))
    (`(bool ,_ ,v) (nl-glsl--const 'bool v))
    (`(id ,line ,name)
     (let ((entry (nl-glsl--lookup name)))
       (unless (eq (car entry) 'var)
         (nl-glsl--err line name "undeclared identifier"))
       (nl-glsl--reference (cdr entry) line)))
    (`(call ,line ,what ,args) (nl-glsl--call line what args))
    (`(index ,line ,e ,i) (nl-glsl--index line (nl-glsl--rvalue e) (nl-glsl--rvalue i)))
    (`(field ,line ,e ,name) (nl-glsl--field line (nl-glsl--rvalue e) name))
    (`(method ,line ,e ,name ,args)
     (let ((v (nl-glsl--rvalue e)))
       (unless (and (>= nl-glsl--ver 300) (string= name "length") (null args)
                    (nl-glsl--array-p (nl-glsl--ty v)))
         (nl-glsl--err line name "no such method"))
       (nl-glsl--const 'int (nth 2 (nl-glsl--ty v)))))
    (`(un ,line ,op ,e) (nl-glsl--unary-op line op (nl-glsl--rvalue e)))
    (`(pre ,line ,op ,e) (nl-glsl--increment line op e 'preinc))
    (`(post ,line ,op ,e) (nl-glsl--increment line op e 'postinc))
    (`(bin ,line ,op ,a ,b)
     (nl-glsl--binary-op line op (nl-glsl--rvalue a) (nl-glsl--rvalue b)))
    (`(cond ,line ,c ,a ,b) (nl-glsl--ternary line c a b))
    (`(asg ,line ,op ,lv ,e) (nl-glsl--assign line op lv e))
    (`(comma ,_ ,a ,b)
     (let ((x (nl-glsl--rvalue a)) (y (nl-glsl--rvalue b)))
       (list 'seq (nl-glsl--ty y) x y)))))

(defun nl-glsl--mismatch (line op a b)
  "Report that OP at LINE cannot combine the types of A and B."
  (nl-glsl--err line op "wrong operand types: no operation '%s' exists that takes a left-hand operand of type '%s' and a right operand of type '%s'"
                op (nl-glsl--type-name (nl-glsl--ty a)) (nl-glsl--type-name (nl-glsl--ty b))))

(defun nl-glsl--arith-type (line op a b)
  "Return (TYPE . LINEAR) for the arithmetic OP on A and B at LINE."
  (let* ((ta (nl-glsl--ty a)) (tb (nl-glsl--ty b))
         (ba (nl-glsl--base ta)) (bb (nl-glsl--base tb)))
    (unless (and (memq ba '(float int uint)) (eq ba bb)) (nl-glsl--mismatch line op a b))
    (cond
     ((and (string= op "*")
           (or (and (nl-glsl--matrix-p ta) (not (nl-glsl--scalar-p tb)))
               (and (nl-glsl--matrix-p tb) (not (nl-glsl--scalar-p ta)))))
      (unless (= (if (nl-glsl--matrix-p ta) (nl-glsl--cols ta) (nl-glsl--rows ta))
                 (nl-glsl--rows tb))
        (nl-glsl--mismatch line op a b))
      (cons (cond ((nl-glsl--vector-p ta) ta) ((nl-glsl--vector-p tb) tb) (t ta)) t))
     ((eq ta tb) (list ta))
     ((nl-glsl--scalar-p ta) (list tb))
     ((nl-glsl--scalar-p tb) (list ta))
     (t (nl-glsl--mismatch line op a b)))))

(defun nl-glsl--binary-op (line op a b)
  "Type the binary operator OP at LINE applied to A and B."
  (let ((ta (nl-glsl--ty a)) (tb (nl-glsl--ty b)) node)
    (setq node
          (pcase op
            ((or "+" "-" "*" "/")
             (let ((r (nl-glsl--arith-type line op a b)))
               (if (cdr r)
                   (list 'matmul (car r) a b)
                 (list 'arith (car r) op a b))))
            ("%" (unless (memq (nl-glsl--base ta) '(int uint)) (nl-glsl--mismatch line op a b))
             (list 'arith (car (nl-glsl--arith-type line op a b)) op a b))
            ((or "&" "|" "^")
             (unless (memq (nl-glsl--base ta) '(int uint)) (nl-glsl--mismatch line op a b))
             (list 'arith (car (nl-glsl--arith-type line op a b)) op a b))
            ((or "<<" ">>")
             (unless (and (memq (nl-glsl--base ta) '(int uint)) (memq (nl-glsl--base tb) '(int uint))
                          (or (nl-glsl--scalar-p tb)
                              (and (nl-glsl--vector-p ta) (= (nl-glsl--size ta) (nl-glsl--size tb)))))
               (nl-glsl--mismatch line op a b))
             (list 'arith ta op a b))
            ((or "<" ">" "<=" ">=")
             (unless (and (eq ta tb) (memq ta '(float int uint))) (nl-glsl--mismatch line op a b))
             (list 'compare 'bool op a b))
            ((or "==" "!=")
             (unless (equal ta tb) (nl-glsl--mismatch line op a b))
             (when (or (eq ta 'void)
                       (nl-glsl--contains ta #'nl-glsl--sampler-p)
                       (and (< nl-glsl--ver 300) (nl-glsl--contains ta #'nl-glsl--array-p)))
               (nl-glsl--mismatch line op a b))
             (list (if (string= op "==") 'equal 'nequal) 'bool a b))
            (_
             (unless (and (eq ta 'bool) (eq tb 'bool)) (nl-glsl--mismatch line op a b))
             (list (pcase op ("&&" 'and) ("||" 'or) (_ 'xor)) 'bool a b))))
    (nl-glsl--maybe-fold node a b)))

(defun nl-glsl--unary-op (line op e)
  "Type the unary operator OP at LINE applied to E."
  (let ((type (nl-glsl--ty e)))
    (pcase op
      ((or "-" "+")
       (unless (memq (nl-glsl--base type) '(float int uint))
         (nl-glsl--err line op "wrong operand type '%s'" (nl-glsl--type-name type)))
       (if (string= op "+") e (nl-glsl--maybe-fold (list 'neg type e) e)))
      ("!" (unless (eq type 'bool)
             (nl-glsl--err line op "wrong operand type '%s'" (nl-glsl--type-name type)))
       (nl-glsl--maybe-fold (list 'not type e) e))
      (_ (unless (memq (nl-glsl--base type) '(int uint))
           (nl-glsl--err line op "wrong operand type '%s'" (nl-glsl--type-name type)))
         (nl-glsl--maybe-fold (list 'bitnot type e) e)))))

(defun nl-glsl--ternary (line c a b)
  "Type C ? A : B at LINE."
  (let ((c (nl-glsl--rvalue c)) (a (nl-glsl--rvalue a)) (b (nl-glsl--rvalue b)))
    (unless (eq (nl-glsl--ty c) 'bool)
      (nl-glsl--err line "?:" "boolean expression expected"))
    (let ((ta (nl-glsl--ty a)))
      (unless (equal ta (nl-glsl--ty b)) (nl-glsl--mismatch line ":" a b))
      (when (or (eq ta 'void) (nl-glsl--array-p ta) (nl-glsl--contains ta #'nl-glsl--sampler-p)
                (and (< nl-glsl--ver 300) (nl-glsl--contains ta #'nl-glsl--array-p)))
        (nl-glsl--mismatch line ":" a b))
      (nl-glsl--maybe-fold (list 'cond ta c a b) c a b))))

(defun nl-glsl--place (line op ast)
  "Check that AST may be written with OP at LINE, and return it typed."
  (let ((e (nl-glsl--rvalue ast)))
    (nl-glsl--check-writable line op e)
    e))

(defun nl-glsl--check-writable (line op e)
  "Fail at LINE unless OP may write the expression E."
  (pcase e
    (`(var ,_ ,var)
     (let ((storage (nl-glsl-var-storage var)))
       (when (or (memq storage '(uniform attribute builtin-in))
                 (and (eq storage 'varying) (eq nl-glsl--stage 'fragment))
                 (nl-glsl-var-readonly var)
                 (nl-glsl--contains (nl-glsl-var-type var) #'nl-glsl--sampler-p))
         (nl-glsl--err line op "l-value required (can't modify \"%s\")" (nl-glsl-var-name var)))
       (setf (nl-glsl-var-written var) t)))
    (`(swizzle ,_ ,inner ,indices)
     (unless (= (length indices) (length (cl-remove-duplicates indices)))
       (nl-glsl--err line op "l-value of swizzle cannot have duplicate components"))
     (nl-glsl--check-writable line op inner))
    (`(member ,_ ,inner ,_) (nl-glsl--check-writable line op inner))
    (`(index ,_ ,inner ,_) (nl-glsl--check-writable line op inner))
    (_ (nl-glsl--err line op "l-value required"))))

(defun nl-glsl--increment (line op ast kind)
  "Type the increment OP of AST at LINE; KIND is `preinc' or `postinc'."
  (let ((e (nl-glsl--place line op ast)))
    (unless (memq (nl-glsl--base (nl-glsl--ty e)) '(float int uint))
      (nl-glsl--err line op "wrong operand type '%s'" (nl-glsl--type-name (nl-glsl--ty e))))
    (list kind (nl-glsl--ty e) e (if (string= op "++") 1 -1))))

(defun nl-glsl--assign (line op lv ast)
  "Type the assignment of AST to LV with operator OP at LINE."
  (let* ((place (nl-glsl--place line op lv))
         (e (nl-glsl--rvalue ast))
         (type (nl-glsl--ty place)))
    (if (string= op "=")
        (progn
          (unless (equal type (nl-glsl--ty e))
            (nl-glsl--err line "assign" "cannot convert from '%s' to '%s'"
                          (nl-glsl--type-name (nl-glsl--ty e)) (nl-glsl--type-name type)))
          (when (and (< nl-glsl--ver 300) (nl-glsl--contains type #'nl-glsl--array-p))
            (nl-glsl--err line op "array assignment not supported for this version"))
          (list 'assign type place e))
      (let* ((aop (substring op 0 -1))
             (r (nl-glsl--binary-op line aop place e)))
        (unless (equal (nl-glsl--ty r) type)
          (nl-glsl--err line op "cannot convert from '%s' to '%s'"
                        (nl-glsl--type-name (nl-glsl--ty r)) (nl-glsl--type-name type)))
        (list 'opassign type aop place e (eq (car r) 'matmul))))))

(defun nl-glsl--index (line e i)
  "Type E[I] at LINE."
  (let ((type (nl-glsl--ty e)) elt count)
    (cond ((nl-glsl--array-p type) (setq elt (nth 1 type) count (nth 2 type)))
          ((nl-glsl--vector-p type)
           (setq elt (nl-glsl--base type) count (nl-glsl--rows type)))
          ((nl-glsl--matrix-p type)
           (setq elt (nl-glsl--vector-of 'float (nl-glsl--rows type))
                 count (nl-glsl--cols type)))
          (t (nl-glsl--err line "[" "left of '[' is not of type array, matrix, or vector")))
    (unless (memq (nl-glsl--ty i) '(int uint))
      (nl-glsl--err line "[]" "integer expression required"))
    (when (eq (car i) 'const)
      (let ((k (aref (nth 2 i) 0)))
        (unless (and (>= k 0) (< k count))
          (nl-glsl--err line "[]" "index out of range '%d'" k))))
    (nl-glsl--maybe-fold (list 'index elt e i) e i)))

(defun nl-glsl--field (line e name)
  "Type the selection of NAME from E at LINE."
  (let ((type (nl-glsl--ty e)))
    (cond
     ((nl-glsl--struct-p type)
      (let ((fields (nth 2 type)) (offset 0))
        (while (and fields (not (string= (car (car fields)) name)))
          (setq offset (+ offset (nl-glsl--size (cdr (car fields))))
                fields (cdr fields)))
        (unless fields (nl-glsl--err line name "no such field in structure"))
        (nl-glsl--maybe-fold (list 'member (cdr (car fields)) e offset) e)))
     ((nl-glsl--vector-p type)
      (let ((n (length name)) (size (nl-glsl--rows type)) set indices)
        (unless (<= 1 n 4) (nl-glsl--err line name "vector field selection out of range"))
        (dotimes (k n)
          (let ((c (aref name k)) (found nil))
            (dolist (letters '("xyzw" "rgba" "stpq"))
              (dotimes (j 4)
                (when (= (aref letters j) c) (setq found (cons letters j)))))
            (unless found (nl-glsl--err line name "no such field"))
            (when (and set (not (eq set (car found))))
              (nl-glsl--err line name "vector field selection not from the same set"))
            (setq set (car found))
            (unless (< (cdr found) size)
              (nl-glsl--err line name "vector field selection out of range"))
            (push (cdr found) indices)))
        (nl-glsl--maybe-fold
         (list 'swizzle (nl-glsl--vector-of (nl-glsl--base type) n) e (nreverse indices))
         e)))
     (t (nl-glsl--err line name "field selection requires structure or vector on left side")))))

;;; Calls and constructors

(defun nl-glsl--types-of (exprs)
  "Return the types of EXPRS."
  (mapcar (lambda (e) (nl-glsl--ty e)) exprs))

(defun nl-glsl--no-overload (line name)
  "Report at LINE that no function NAME matches."
  (nl-glsl--err line name "no matching overloaded function found"))

(defun nl-glsl--call (line what args)
  "Type a call of WHAT, a name or type, with ARGS at LINE."
  (let ((args (mapcar #'nl-glsl--rvalue args)))
    (cond
     ((not (stringp what))
      (nl-glsl--construct line (nl-glsl--resolve-type what line) args))
     (t
      (let ((entry (nl-glsl--lookup what)))
        (pcase (car entry)
          ('type (nl-glsl--construct line (cdr entry) args))
          ('var (nl-glsl--err line what "function call on a variable"))
          ('funcs (nl-glsl--user-call line what (cdr entry) args))
          (_ (nl-glsl--builtin-call line what args))))))))

(defun nl-glsl--user-call (line name overloads args)
  "Type the call at LINE of the function NAME, one of OVERLOADS, with ARGS."
  (let* ((types (nl-glsl--types-of args))
         (fn (cl-find-if (lambda (f)
                           (equal (mapcar #'nl-glsl-var-type (nl-glsl-function-params f)) types))
                         overloads)))
    (unless fn (nl-glsl--no-overload line name))
    (cl-loop for p in (nl-glsl-function-params fn)
             for a in args
             when (memq (nl-glsl-var-mode p) '(out inout))
             do (nl-glsl--check-writable line name a))
    (when nl-glsl--function
      (cl-pushnew fn (nl-glsl-function-calls nl-glsl--function)))
    (list 'call (nl-glsl-function-return fn) fn args)))

(defun nl-glsl--builtin-call (line name args)
  "Type the call at LINE of the built-in NAME with ARGS."
  (let ((sigs (gethash name nl-glsl--builtin-table))
        (types (nl-glsl--types-of args))
        (found nil))
    (unless sigs (nl-glsl--no-overload line name))
    (dolist (s sigs)
      (when (and (not found) (equal (nth 1 s) types)
                 (nl-glsl--builtin-available (nth 2 s) nl-glsl--stage nl-glsl--ver nl-glsl--exts))
        (setq found s)))
    (unless found (nl-glsl--no-overload line name))
    (let ((node (list 'builtin (nth 0 found) name args)))
      (if (or (memq (nth 2 found) '(derivative))
              (and (string-prefix-p "tex" name)))
          node
        (apply #'nl-glsl--maybe-fold node args)))))

(defun nl-glsl--construct (line type args)
  "Type the constructor of TYPE with ARGS at LINE."
  (let ((name (nl-glsl--type-name type))
        (node (list 'construct type args)))
    (cond
     ((nl-glsl--struct-p type)
      (let ((fields (nth 2 type)))
        (unless (equal (mapcar #'cdr fields) (nl-glsl--types-of args))
          (nl-glsl--err line name "constructor arguments do not match the structure"))
        (when (nl-glsl--contains type #'nl-glsl--sampler-p)
          (nl-glsl--err line name "cannot construct a structure containing samplers"))))
     ((or (eq type 'void) (nl-glsl--sampler-p type) (nl-glsl--array-p type))
      (nl-glsl--err line name "cannot construct this type"))
     (t
      (unless args (nl-glsl--err line name "constructor does not have any arguments"))
      (dolist (a args)
        (unless (and (nl-glsl--base (nl-glsl--ty a))
                     (not (nl-glsl--sampler-p (nl-glsl--ty a))))
          (nl-glsl--err line name "cannot convert from '%s'"
                        (nl-glsl--type-name (nl-glsl--ty a)))))
      (let ((need (nl-glsl--size type))
            (have 0))
        (cond
         ((= need 1)
          (when (cdr args) (nl-glsl--err line name "too many arguments")))
         ((and (null (cdr args))
               (or (nl-glsl--scalar-p (nl-glsl--ty (car args)))
                   (and (nl-glsl--matrix-p type) (nl-glsl--matrix-p (nl-glsl--ty (car args)))))))
         (t
          (dolist (a args)
            (when (and (nl-glsl--matrix-p type) (nl-glsl--matrix-p (nl-glsl--ty a)))
              (nl-glsl--err line name "matrix constructed from a matrix takes no other arguments"))
            (when (>= have need) (nl-glsl--err line name "too many arguments"))
            (setq have (+ have (nl-glsl--size (nl-glsl--ty a)))))
          (when (< have need)
            (nl-glsl--err line name "not enough data provided for construction")))))))
    (apply #'nl-glsl--maybe-fold node args)))

;;; Statements

(defun nl-glsl--boolean (ast line what)
  "Type AST, the condition of WHAT at LINE, which must be a bool."
  (let ((e (nl-glsl--rvalue ast)))
    (unless (eq (nl-glsl--ty e) 'bool)
      (nl-glsl--err line what "boolean expression expected"))
    e))

(defun nl-glsl--statement-list (stmts)
  "Check STMTS and return a block."
  (let ((out nil))
    (dolist (s stmts)
      (let ((x (nl-glsl--check-statement s)))
        (when x (push x out))))
    (cons 'block (nreverse out))))

(defun nl-glsl--scoped-statement (ast)
  "Check the statement AST in its own scope."
  (nl-glsl--in-scope (or (and ast (nl-glsl--check-statement ast)) (list 'block))))

(defun nl-glsl--loop-condition (ast line)
  "Check the loop condition AST at LINE; return (PRE . EXPR).
PRE is a declaration statement or nil."
  (pcase ast
    ('nil (cons nil (nl-glsl--const 'bool t)))
    (`(conddecl ,cline ,quals ,spec ,name ,init)
     (let* ((stmt (nl-glsl--check-statement
                   (list 'decl cline quals spec (list (list cline name nil init nil)))))
            (var (cdr (nl-glsl--lookup name))))
       (unless (and var (eq (nl-glsl-var-type var) 'bool) (not (eq (nl-glsl-var-storage var) 'const)))
         (nl-glsl--err cline name "boolean expression expected"))
       ;; The variable is declared once; every test assigns it.
       (cons (list 'decl var nil)
             (list 'assign 'bool (nl-glsl--reference var cline) (nth 2 stmt)))))
    (_ (cons nil (nl-glsl--boolean ast line "loop")))))

(defun nl-glsl--make-loop (condition step body test-first)
  "Build a loop from CONDITION (PRE . EXPR), STEP, BODY and TEST-FIRST."
  (let ((loop (list 'loop (cdr condition) step body test-first)))
    (if (car condition) (list 'block (car condition) loop) loop)))

(defun nl-glsl--check-statement (ast)
  "Check the statement AST; return its typed form or nil."
  (pcase ast
    (`(block ,_ ,stmts) (nl-glsl--in-scope (nl-glsl--statement-list stmts)))
    (`(empty ,_) nil)
    (`(expr ,_ ,e) (list 'expr (nl-glsl--rvalue e)))
    (`(decl ,line ,quals ,spec ,decls) (nl-glsl--local-decl line quals spec decls))
    (`(precision ,line ,p ,type) (nl-glsl--precision-statement line p type) nil)
    (`(if ,line ,c ,a ,b)
     (let ((test (nl-glsl--boolean c line "if")))
       (list 'if test (nl-glsl--scoped-statement a)
             (and b (nl-glsl--scoped-statement b)))))
    (`(for ,line ,init ,c ,step ,body)
     (nl-glsl--in-scope
      (let* ((i (and init (nl-glsl--check-statement init)))
             (nl-glsl--loops (1+ nl-glsl--loops))
             (condition (nl-glsl--loop-condition c line))
             (s (and step (nl-glsl--rvalue step)))
             (b (nl-glsl--scoped-statement body))
             (loop (nl-glsl--make-loop condition s b t)))
        (if i (list 'block i loop) loop))))
    (`(while ,line ,c ,body)
     (nl-glsl--in-scope
      (let* ((nl-glsl--loops (1+ nl-glsl--loops))
             (condition (nl-glsl--loop-condition c line))
             (b (nl-glsl--scoped-statement body)))
        (nl-glsl--make-loop condition nil b t))))
    (`(do ,line ,body ,c)
     (let* ((nl-glsl--loops (1+ nl-glsl--loops))
            (b (nl-glsl--scoped-statement body))
            (test (nl-glsl--boolean c line "while")))
       (list 'loop test nil b nil)))
    (`(return ,line ,e)
     (let ((want (nl-glsl-function-return nl-glsl--function))
           (value (and e (nl-glsl--rvalue e))))
       (if (eq want 'void)
           (when value (nl-glsl--err line "return" "void function cannot return a value"))
         (unless value (nl-glsl--err line "return" "non-void function must return a value"))
         (unless (equal (nl-glsl--ty value) want)
           (nl-glsl--err line "return" "function return is not matching type")))
       (setf (nl-glsl-function-returns nl-glsl--function) t)
       (list 'return value)))
    (`(,(and kind (or 'break 'continue)) ,line)
     (when (= nl-glsl--loops 0)
       (nl-glsl--err line kind "%s statement only allowed in loops" kind))
     (list kind))
    (`(discard ,line)
     (unless (eq nl-glsl--stage 'fragment)
       (nl-glsl--err line "discard" "not supported in this stage"))
     (list 'discard))))

(defun nl-glsl--precision-statement (line precision type)
  "Set the default PRECISION of TYPE at LINE."
  (unless (memq type '(float int sampler2D samplerCube))
    (nl-glsl--err line "precision" "illegal type argument for default precision qualifier"))
  (setf (alist-get type (car nl-glsl--precisions)) precision))

(defun nl-glsl--declared-type (spec size line name)
  "Return the type of the variable NAME declared with SPEC and SIZE at LINE."
  (when (eq spec 'void) (nl-glsl--err line name "illegal use of type 'void'"))
  (nl-glsl--array-of spec size line))

(defun nl-glsl--const-value (line name type init)
  "Return the constant scalars of INIT, the initializer of the const NAME."
  (unless init (nl-glsl--err line name "variables with qualifier 'const' must be initialized"))
  (when (nl-glsl--contains type #'nl-glsl--array-p)
    (nl-glsl--err line name "arrays cannot be initialized"))
  (let ((e (nl-glsl--rvalue init)))
    (unless (equal (nl-glsl--ty e) type)
      (nl-glsl--err line "=" "cannot convert from '%s' to '%s'"
                    (nl-glsl--type-name (nl-glsl--ty e)) (nl-glsl--type-name type)))
    (unless (eq (car e) 'const)
      (nl-glsl--err line name "assigning non-constant to const"))
    (nth 2 e)))

(defun nl-glsl--local-decl (line quals spec decls)
  "Check a local declaration at LINE with QUALS, SPEC and DECLS."
  (let ((storage (plist-get quals :storage))
        (type0 (nl-glsl--resolve-type spec line))
        (out nil))
    (when (and storage (not (eq storage 'const)))
      (nl-glsl--err line storage "qualifier only allowed at global scope"))
    (when (or (plist-get quals :invariant) (plist-get quals :interp) (plist-get quals :location))
      (nl-glsl--err line "qualifier" "not allowed on a local variable"))
    (dolist (d decls)
      (pcase-let ((`(,dline ,name ,size ,init ,_) d))
        (let* ((type (nl-glsl--declared-type type0 size dline name))
               (precision (nl-glsl--effective-precision type (plist-get quals :precision) dline)))
          (when (nl-glsl--contains type #'nl-glsl--sampler-p)
            (nl-glsl--err dline name "samplers must be uniform"))
          (if (eq storage 'const)
              (let ((value (nl-glsl--const-value dline name type init)))
                (nl-glsl--declare
                 name (cons 'var (nl-glsl--make-var :name name :type type :storage 'const
                                                    :value value :precision precision))
                 dline))
            (let ((value (and init
                              (progn
                                (when (nl-glsl--array-p type)
                                  (nl-glsl--err dline name "arrays cannot be initialized"))
                                (nl-glsl--rvalue init))))
                  (var (nl-glsl--make-var :name name :type type :storage 'local
                                          :precision precision :line dline)))
              (when value
                (unless (equal (nl-glsl--ty value) type)
                  (nl-glsl--err dline "=" "cannot convert from '%s' to '%s'"
                                (nl-glsl--type-name (nl-glsl--ty value))
                                (nl-glsl--type-name type)))
                (when (and (< nl-glsl--ver 300) (nl-glsl--contains type #'nl-glsl--array-p))
                  (nl-glsl--err dline "=" "array assignment not supported for this version")))
              ;; The name is visible after its initializer.
              (nl-glsl--declare name (cons 'var var) dline)
              (push (list 'decl var value) out))))))
    (cond ((null out) nil)
          ((null (cdr out)) (car out))
          (t (cons 'splice (nreverse out))))))

;;; Globals

(defun nl-glsl--qualified-type-ok (line name storage type interp)
  "Fail at LINE unless the global NAME may have STORAGE, TYPE and INTERP."
  (let* ((elt (if (nl-glsl--array-p type) (nth 1 type) type))
         (base (nl-glsl--base elt))
         (bad (lambda (why) (nl-glsl--err line name "cannot use this type as %s" why))))
    (pcase storage
      ('uniform)
      ('attribute
       (unless (eq nl-glsl--stage 'vertex)
         (nl-glsl--err line name "attribute not supported in this stage"))
       (when (or (nl-glsl--array-p type)
                 (not (if (< nl-glsl--ver 300) (eq base 'float) (memq base '(float int uint)))))
         (funcall bad "an attribute")))
      ('varying
       (unless (if (< nl-glsl--ver 300)
                   (eq base 'float)
                 (and (or (memq base '(float int uint)) (nl-glsl--struct-p elt))
                      (not (nl-glsl--contains type (lambda (x) (or (eq (nl-glsl--base x) 'bool)
                                                                  (nl-glsl--sampler-p x)))))))
         (funcall bad "a varying"))
       (when (and (>= nl-glsl--ver 300)
                  (nl-glsl--contains type (lambda (x) (memq (nl-glsl--base x) '(int uint))))
                  (not (eq interp 'flat)))
         (when (or (eq nl-glsl--stage 'fragment) t)
           (nl-glsl--err line name "integer varyings must be qualified flat"))))
      ('output
       (unless (and (memq base '(float int uint)) (not (nl-glsl--matrix-p elt)))
         (funcall bad "a fragment output"))))))

(defun nl-glsl--global-decl (line quals spec decls)
  "Check a global declaration at LINE with QUALS, SPEC and DECLS."
  (let* ((storage (plist-get quals :storage))
         (invariant (plist-get quals :invariant))
         (type0 (nl-glsl--resolve-type spec line)))
    (when (>= nl-glsl--ver 300)
      (when (eq storage 'in)
        (setq storage (if (eq nl-glsl--stage 'vertex) 'attribute 'varying)))
      (when (eq storage 'out)
        (setq storage (if (eq nl-glsl--stage 'vertex) 'varying 'output))))
    (when (memq storage '(in out inout))
      (nl-glsl--err line storage "qualifier not allowed at global scope"))
    (when (and invariant (not (or (eq storage 'varying) (eq storage 'output))))
      (nl-glsl--err line "invariant" "only allowed on outputs and varyings"))
    (when (and (plist-get quals :location)
               (not (or (and (eq storage 'attribute) (eq nl-glsl--stage 'vertex))
                        (eq storage 'output))))
      (nl-glsl--err line "location" "not allowed here"))
    (when (and (plist-get quals :interp) (not (eq storage 'varying)))
      (nl-glsl--err line (plist-get quals :interp) "only allowed on varyings"))
    (when (and (null decls) (plist-get quals :precision))
      (nl-glsl--effective-precision type0 (plist-get quals :precision) line))
    (dolist (d decls)
      (pcase-let ((`(,dline ,name ,size ,init ,_) d))
        (let* ((type (nl-glsl--declared-type type0 size dline name))
               (precision (nl-glsl--effective-precision type (plist-get quals :precision) dline)))
          (when (and storage (not (eq storage 'const)) init)
            (nl-glsl--err dline name "cannot initialize this type of qualifier"))
          (when (and (not (eq storage 'uniform))
                     (nl-glsl--contains type #'nl-glsl--sampler-p))
            (nl-glsl--err dline name "samplers must be uniform"))
          (nl-glsl--qualified-type-ok dline name storage type (plist-get quals :interp))
          (if (eq storage 'const)
              (nl-glsl--declare
               name (cons 'var (nl-glsl--make-var
                                :name name :type type :storage 'const :precision precision
                                :value (nl-glsl--const-value dline name type init)))
               dline)
            (let ((var (nl-glsl--make-var
                        :name name :type type :storage storage :precision precision
                        :line dline :invariant invariant
                        :interp (plist-get quals :interp)
                        :location (plist-get quals :location)))
                  (value nil))
              (when init
                (when (nl-glsl--array-p type)
                  (nl-glsl--err dline name "arrays cannot be initialized"))
                (let ((e (nl-glsl--rvalue init)))
                  (unless (equal (nl-glsl--ty e) type)
                    (nl-glsl--err dline "=" "cannot convert from '%s' to '%s'"
                                  (nl-glsl--type-name (nl-glsl--ty e))
                                  (nl-glsl--type-name type)))
                  (unless (eq (car e) 'const)
                    (nl-glsl--err dline name "non-constant global initializer"))
                  (setq value (nth 2 e))))
              (nl-glsl--declare name (cons 'var var) dline)
              (push var nl-glsl--globals)
              (when value (push (cons var value) nl-glsl--inits)))))))))

(defun nl-glsl--param-var (param)
  "Make the variable of the parsed parameter PARAM; return it."
  (pcase-let ((`(,quals ,spec ,name ,size ,line) param))
    (let* ((storage (plist-get quals :storage))
           (const (or (eq storage 'const) (plist-get quals :const-in)))
           (mode (if (memq storage '(nil const)) 'in storage))
           (type (nl-glsl--declared-type (nl-glsl--resolve-type spec line) size line
                                         (or name "parameter"))))
      (unless (memq storage '(nil const in out inout))
        (nl-glsl--err line storage "qualifier not allowed on a parameter"))
      (when (and const (not (eq mode 'in)))
        (nl-glsl--err line "const" "cannot be used with out or inout"))
      (when (or (plist-get quals :invariant) (plist-get quals :interp) (plist-get quals :location))
        (nl-glsl--err line "qualifier" "not allowed on a parameter"))
      (when (and (not (eq mode 'in)) (nl-glsl--contains type #'nl-glsl--sampler-p))
        (nl-glsl--err line mode "samplers cannot be output parameters"))
      (nl-glsl--make-var :name name :type type :storage 'param :mode mode
                         :readonly const :line line
                         :precision (nl-glsl--effective-precision
                                     type (plist-get quals :precision) line)))))

(defun nl-glsl--global-function (line quals spec name params body)
  "Check the function NAME declared at LINE with QUALS, SPEC, PARAMS and BODY."
  (let* ((type (nl-glsl--resolve-type spec line))
         (vars (mapcar #'nl-glsl--param-var params))
         (types (mapcar #'nl-glsl-var-type vars))
         (entry (gethash name (car nl-glsl--scopes)))
         fn)
    (when (eq (car-safe spec) 'struct-spec)
      (nl-glsl--err line name "structures cannot be defined in a return type"))
    (when (or (plist-get quals :storage) (plist-get quals :invariant))
      (nl-glsl--err line name "no qualifiers allowed for function return"))
    (unless (eq type 'void)
      (nl-glsl--effective-precision type (plist-get quals :precision) line))
    (when (or (nl-glsl--array-p type) (nl-glsl--contains type #'nl-glsl--sampler-p)
              (and (< nl-glsl--ver 300) (nl-glsl--contains type #'nl-glsl--array-p)))
      (nl-glsl--err line name "function cannot return this type"))
    (nl-glsl--check-name name line)
    (when (gethash name nl-glsl--builtin-table)
      (nl-glsl--err line name "redefinition of built-in function"))
    (when (and entry (not (eq (car entry) 'funcs)))
      (nl-glsl--err line name "redefinition"))
    (when (string= name "main")
      (unless (and (eq type 'void) (null vars))
        (nl-glsl--err line name "main function cannot accept a parameter or return a value")))
    (setq fn (cl-find-if (lambda (f)
                           (equal (mapcar #'nl-glsl-var-type (nl-glsl-function-params f)) types))
                         (cdr entry)))
    (if fn
        (progn
          (unless (equal (nl-glsl-function-return fn) type)
            (nl-glsl--err line name "overloaded functions must have the same return type"))
          (cl-loop for p in (nl-glsl-function-params fn)
                   for v in vars
                   unless (and (eq (nl-glsl-var-mode p) (nl-glsl-var-mode v))
                               (eq (nl-glsl-var-readonly p) (nl-glsl-var-readonly v))
                               (eq (nl-glsl-var-precision p) (nl-glsl-var-precision v)))
                   do (nl-glsl--err line name "parameter qualifiers differ from the prototype"))
          (when (and body (nl-glsl-function-body fn))
            (nl-glsl--err line name "function already has a body")))
      (setq fn (nl-glsl--make-function :name name :return type :params vars :line line))
      (puthash name (cons 'funcs (cons fn (cdr entry))) (car nl-glsl--scopes))
      (push fn nl-glsl--functions))
    (when body
      (setf (nl-glsl-function-params fn) vars)
      (let ((nl-glsl--function fn) (nl-glsl--loops 0))
        (nl-glsl--in-scope
         (dolist (v vars)
           (when (nl-glsl-var-name v)
             (nl-glsl--declare (nl-glsl-var-name v) (cons 'var v) (nl-glsl-var-line v))))
         ;; The body shares the scope of the parameters.
         (setf (nl-glsl-function-body fn) (nl-glsl--statement-list (nth 2 body)))))
      (unless (or (eq type 'void) (nl-glsl-function-returns fn))
        (nl-glsl--err line name "function does not return a value")))))

(defun nl-glsl--external-check (decl)
  "Check the top level declaration DECL."
  (pcase decl
    (`(precision ,line ,p ,type) (nl-glsl--precision-statement line p type))
    (`(empty ,_))
    (`(invariant ,line ,names)
     (dolist (name names)
       (let ((entry (nl-glsl--lookup name)))
         (unless (eq (car entry) 'var)
           (nl-glsl--err line name "undeclared identifier"))
         (let ((var (cdr entry)))
           (unless (memq (nl-glsl-var-storage var) '(varying builtin-out output))
             (nl-glsl--err line name "cannot be invariant"))
           (setf (nl-glsl-var-invariant var) t)))))
    (`(decl ,line ,quals ,spec ,decls) (nl-glsl--global-decl line quals spec decls))
    (`(function ,line ,quals ,spec ,name ,params ,body)
     (nl-glsl--global-function line quals spec name params body))))

(defun nl-glsl--builtin-globals ()
  "Declare the built-in variables and constants in the current scope."
  (cl-flet ((var (name type storage precision)
              (let ((v (nl-glsl--make-var :name name :type type :storage storage
                                          :precision precision)))
                (puthash name (cons 'var v) (car nl-glsl--scopes))
                (push v nl-glsl--globals)))
            (constant (name value)
              (puthash name (cons 'var (nl-glsl--make-var
                                        :name name :type 'int :storage 'const
                                        :value (vector value)))
                       (car nl-glsl--scopes))))
    (dolist (c '(("gl_MaxVertexAttribs" . 16) ("gl_MaxVertexUniformVectors" . 256)
                 ("gl_MaxVaryingVectors" . 30) ("gl_MaxVertexTextureImageUnits" . 16)
                 ("gl_MaxCombinedTextureImageUnits" . 32) ("gl_MaxTextureImageUnits" . 16)
                 ("gl_MaxFragmentUniformVectors" . 256) ("gl_MaxDrawBuffers" . 1)))
      (constant (car c) (cdr c)))
    (puthash "gl_DepthRange"
             (cons 'var (nl-glsl--make-var
                         :name "gl_DepthRange" :storage 'const :value [0.0 1.0 1.0]
                         :type '(struct "gl_DepthRangeParameters"
                                        (("near" . float) ("far" . float) ("diff" . float)) 0)))
             (car nl-glsl--scopes))
    (if (eq nl-glsl--stage 'vertex)
        (progn (var "gl_Position" 'vec4 'builtin-out 'highp)
               (var "gl_PointSize" 'float 'builtin-out 'mediump))
      (var "gl_FragCoord" 'vec4 'builtin-in 'mediump)
      (var "gl_FrontFacing" 'bool 'builtin-in nil)
      (var "gl_PointCoord" 'vec2 'builtin-in 'mediump)
      (when (< nl-glsl--ver 300)
        (var "gl_FragColor" 'vec4 'builtin-out 'mediump)
        (var "gl_FragData" '(array vec4 1) 'builtin-out 'mediump)))))

(defun nl-glsl--check-recursion (functions)
  "Fail if the call graph of FUNCTIONS has a cycle or is missing a body."
  (let ((state (make-hash-table :test 'eq)))
    (cl-labels ((visit (f depth)
                  (pcase (gethash f state)
                    ('done)
                    ('busy (nl-glsl--err (nl-glsl-function-line f) (nl-glsl-function-name f)
                                         "recursive function call"))
                    (_ (when (> depth nl-glsl--max-nesting)
                         (nl-glsl--err (nl-glsl-function-line f) (nl-glsl-function-name f)
                                       "function calls nested too deeply"))
                       (puthash f 'busy state)
                       (dolist (c (nl-glsl-function-calls f))
                         (unless (nl-glsl-function-body c)
                           (nl-glsl--err (nl-glsl-function-line c) (nl-glsl-function-name c)
                                         "function has no body"))
                         (visit c (1+ depth)))
                       (puthash f 'done state)))))
      (dolist (f functions) (visit f 0)))))

(defun nl-glsl--check (ast stage version extensions)
  "Check the declarations AST of STAGE; return an `nl-glsl-shader'.
VERSION and EXTENSIONS come from the preprocessor."
  (let* ((nl-glsl--stage stage)
         (nl-glsl--ver version)
         (nl-glsl--exts extensions)
         (nl-glsl--scopes (list (make-hash-table :test 'equal)))
         (nl-glsl--precisions
          (list (if (eq stage 'vertex)
                    (list (cons 'float 'highp) (cons 'int 'highp)
                          (cons 'sampler2D 'lowp) (cons 'samplerCube 'lowp))
                  (list (cons 'int 'mediump)
                        (cons 'sampler2D 'lowp) (cons 'samplerCube 'lowp)))))
         (nl-glsl--function nil)
         (nl-glsl--loops 0)
         (nl-glsl--globals nil)
         (nl-glsl--inits nil)
         (nl-glsl--functions nil)
         (nl-glsl--struct-count 0))
    (nl-glsl--builtin-globals)
    ;; User declarations get their own scope above the built-ins.
    (push (make-hash-table :test 'equal) nl-glsl--scopes)
    (dolist (d ast) (nl-glsl--external-check d))
    (nl-glsl--check-recursion (reverse nl-glsl--functions))
    (let ((main (cl-find-if (lambda (f) (and (string= (nl-glsl-function-name f) "main")
                                             (nl-glsl-function-body f)))
                            nl-glsl--functions))
          (globals (nreverse nl-glsl--globals)))
      (unless main (nl-glsl--fail 0 "'' : missing main function"))
      (let ((color (cl-find "gl_FragColor" globals :key #'nl-glsl-var-name :test #'equal))
            (data (cl-find "gl_FragData" globals :key #'nl-glsl-var-name :test #'equal)))
        (when (and color data (nl-glsl-var-written color) (nl-glsl-var-written data))
          (nl-glsl--fail 0 "'gl_FragData' : cannot use both gl_FragData and gl_FragColor")))
      (nl-glsl--make-shader :stage stage :version version :extensions extensions
                            :globals globals :inits (nreverse nl-glsl--inits)
                            :functions (nreverse nl-glsl--functions) :main main))))

(provide 'nl-glsl-check)
;;; nl-glsl-check.el ends here
