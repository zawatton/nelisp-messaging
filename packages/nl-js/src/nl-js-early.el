;;; nl-js-early.el --- early errors of nl-js -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; One pass over the syntax tree for the errors a program must be refused for
;; before any of it runs, which need the enclosing context: redeclarations,
;; `super' and `new.target' out of place, labels, class element names and
;; parameter lists.  Errors that the parser can see by itself are there.

;;; Code:

(require 'nl-js-parse)
(declare-function nl-js--re-compile "nl-js-regexp" (source flags))

(defvar nl-js--e-strict nil)
(defvar nl-js--e-labels nil "Labels around the statement being checked.")
(defvar nl-js--e-super-call nil "Non-nil where super() may appear.")
(defvar nl-js--e-super-prop nil "Non-nil where super.x may appear.")
(defvar nl-js--e-new-target nil "Non-nil where new.target may appear.")
(defvar nl-js--e-field nil "Non-nil where `arguments' is forbidden.")

(defun nl-js--e-bound (pattern out)
  "Push the names PATTERN binds on OUT."
  (pcase pattern
    (`(id ,name ,_) (cons name out))
    (`(pdef ,p ,_) (nl-js--e-bound p out))
    (`(rest ,p) (nl-js--e-bound p out))
    (`(parr ,elems ,rest)
     (dolist (e elems) (setq out (nl-js--e-bound e out)))
     (nl-js--e-bound rest out))
    (`(pobj ,props ,rest)
     (dolist (p props) (setq out (nl-js--e-bound (cadr p) out)))
     (nl-js--e-bound rest out))
    (_ out)))

(defun nl-js--e-dups (names)
  (let ((seen (make-hash-table :test 'equal)))
    (dolist (n names)
      (when (gethash n seen)
        (nl-js--syntax-error "Identifier '%s' has already been declared" n))
      (puthash n t seen))))

(defun nl-js--e-lexical (s functions)
  "Names that statement S declares lexically in its list, as (NAME . KIND).
With FUNCTIONS, function declarations are lexical there."
  (pcase s
    (`(var ,(and kind (or 'let 'const)) ,decls ,_)
     (let (names)
       (dolist (d decls) (setq names (nl-js--e-bound (car d) names)))
       (when (member "let" names) (nl-js--syntax-error "let is disallowed as a lexically bound name"))
       (mapcar (lambda (n) (cons n kind)) names)))
    (`(classdecl ,p) (list (cons (plist-get p :name) 'class)))
    (`(fundecl ,p) (and functions
                        (list (cons (plist-get p :name)
                                    (if (or (plist-get p :async) (plist-get p :gen)) 'class 'fn)))))
    (`(label ,_ ,body) (and (not functions) (eq (car body) 'fundecl) nil))
    (`(export ,_ ,decl . ,_) (and decl (nl-js--e-lexical decl functions)))
    (_ nil)))

(defun nl-js--e-var-names (stmts out)
  "Push the names declared with var anywhere in STMTS on OUT."
  (dolist (s stmts)
    (pcase s
      (`(var var ,decls ,_) (dolist (d decls) (setq out (nl-js--e-bound (car d) out))))
      (`(block ,body) (setq out (nl-js--e-var-names body out)))
      (`(if ,_ ,a ,b) (setq out (nl-js--e-var-names (list a b) out)))
      (`(for ,init ,_ ,_ ,body) (setq out (nl-js--e-var-names (list init body) out)))
      (`(,(or 'forof 'forin) ,kind ,target ,_ ,body . ,_)
       (when (eq kind 'var) (setq out (nl-js--e-bound target out)))
       (setq out (nl-js--e-var-names (list body) out)))
      (`(while ,_ ,body) (setq out (nl-js--e-var-names (list body) out)))
      (`(do ,body ,_) (setq out (nl-js--e-var-names (list body) out)))
      (`(try ,a ,_ ,h ,f) (setq out (nl-js--e-var-names (list a h f) out)))
      (`(switch ,_ ,cases) (dolist (c cases) (setq out (nl-js--e-var-names (cdr c) out))))
      (`(label ,_ ,b) (setq out (nl-js--e-var-names (list b) out)))
      (`(export ,_ ,decl . ,_) (when decl (setq out (nl-js--e-var-names (list decl) out))))))
  out)

(defun nl-js--e-scope (stmts top extra)
  "Check the declarations of the statement list STMTS.
TOP is non-nil for a script or function body, where functions act as var.
EXTRA are names (parameters) the lexical declarations may not repeat."
  (let (lexical)
    (dolist (s stmts)
      (setq lexical (nconc (nl-js--e-lexical s (not top)) lexical)))
    (when lexical
      (let ((seen (make-hash-table :test 'equal))
            (vars (make-hash-table :test 'equal)))
        (dolist (n (nl-js--e-var-names stmts nil)) (puthash n t vars))
        (when top
          (dolist (s stmts)
            (when (eq (car s) 'fundecl) (puthash (plist-get (cadr s) :name) t vars))))
        (dolist (n extra) (puthash n t vars))
        (dolist (l lexical)
          (let ((old (gethash (car l) seen)))
            (when (or (gethash (car l) vars)
                      ;; Sloppy code may repeat a plain function in a block.
                      (and old (not (and (eq old 'fn) (eq (cdr l) 'fn) (not nl-js--e-strict)))))
              (nl-js--syntax-error "Identifier '%s' has already been declared" (car l))))
          (puthash (car l) (cdr l) seen))))))

(defun nl-js--e-stmts (stmts)
  (dolist (s stmts) (nl-js--e-stmt s)))

(defun nl-js--e-body (s &optional loop)
  "Check S, the body of an if or a LOOP, where declarations are not allowed."
  (let ((x s))
    (while (eq (car x) 'label) (setq x (nth 2 x)))
    (pcase (car x)
      ('fundecl (when (or loop nl-js--e-strict (not (eq x s))
                          (plist-get (cadr x) :async) (plist-get (cadr x) :gen))
                  (nl-js--syntax-error "In this position a function declaration is not allowed")))
      ('var (unless (eq (nth 1 x) 'var)
              (nl-js--syntax-error "Lexical declaration cannot appear in a single-statement context")))
      ('classdecl (nl-js--syntax-error "A class declaration cannot appear in a single-statement context"))))
  (nl-js--e-stmt s))

(defun nl-js--e-loop-head (kind names body)
  (when (memq kind '(let const))
    (when (member "let" names) (nl-js--syntax-error "let is disallowed as a lexically bound name"))
    (nl-js--e-dups names)
    (let ((vars (nl-js--e-var-names (list body) nil)))
      (dolist (n names)
        (when (member n vars) (nl-js--syntax-error "Identifier '%s' has already been declared" n))))))

(defun nl-js--e-stmt (s)
  (pcase s
    ('nil nil)
    (`(expr ,e) (nl-js--e-expr e))
    (`(var ,_ ,decls ,_)
     (dolist (d decls) (nl-js--e-expr (car d)) (nl-js--e-expr (cdr d))))
    (`(block ,body) (nl-js--e-scope body nil nil) (nl-js--e-stmts body))
    (`(if ,c ,a ,b) (nl-js--e-expr c) (nl-js--e-body a) (when b (nl-js--e-body b)))
    (`(for ,init ,test ,update ,body)
     (when (eq (car init) 'var)
       (nl-js--e-loop-head (nth 1 init)
                           (let (names) (dolist (d (nth 2 init)) (setq names (nl-js--e-bound (car d) names))) names)
                           body))
     (nl-js--e-stmt init)
     (nl-js--e-expr test)
     (nl-js--e-expr update)
     (nl-js--e-body body t))
    (`(,(or 'forof 'forin) ,kind ,target ,obj ,body . ,_)
     (nl-js--e-loop-head kind (nl-js--e-bound target nil) body)
     (nl-js--e-expr target)
     (nl-js--e-expr obj)
     (nl-js--e-body body t))
    (`(while ,c ,body) (nl-js--e-expr c) (nl-js--e-body body t))
    (`(do ,body ,c) (nl-js--e-expr c) (nl-js--e-body body t))
    (`(,(or 'return 'throw) ,e) (nl-js--e-expr e))
    (`(label ,name ,body)
     (when (member name nl-js--e-labels)
       (nl-js--syntax-error "Label '%s' has already been declared" name))
     (let ((nl-js--e-labels (cons name nl-js--e-labels)))
       (nl-js--e-body body)))
    (`(try ,block ,param ,handler ,finalizer)
     (nl-js--e-stmt block)
     (when handler
       (let ((names (nl-js--e-bound param nil)))
         (nl-js--e-dups names)
         (dolist (inner (nth 1 handler))
           (dolist (l (nl-js--e-lexical inner t))
             (when (member (car l) names)
               (nl-js--syntax-error "Identifier '%s' has already been declared" (car l))))))
       (nl-js--e-expr param)
       (nl-js--e-stmt handler))
     (nl-js--e-stmt finalizer))
    (`(switch ,d ,cases)
     (nl-js--e-expr d)
     (let ((all (cl-loop for c in cases append (cdr c))) (defaults 0))
       (dolist (c cases) (unless (car c) (setq defaults (1+ defaults))))
       (when (> defaults 1) (nl-js--syntax-error "More than one default clause in switch statement"))
       (nl-js--e-scope all nil nil)
       (dolist (c cases) (nl-js--e-expr (car c)) (nl-js--e-stmts (cdr c)))))
    (`(fundecl ,p) (nl-js--e-function p))
    (`(classdecl ,p) (nl-js--e-class p))
    (`(export ,_ ,decl . ,_) (nl-js--e-stmt decl))
    (_ nil)))

(defun nl-js--e-function (p)
  "Check the function described by the plist P."
  (let* ((arrow (plist-get p :arrow))
         (kind (plist-get p :kind))
         (params (plist-get p :params))
         (body (plist-get p :body))
         (strict (or (plist-get p :strict) nl-js--e-strict))
         (simple (cl-every (lambda (x) (eq (car x) 'id)) params))
         names)
    (dolist (x params) (setq names (nl-js--e-bound x names)))
    (when (or strict (not simple) arrow (eq kind 'method) (eq kind 'ctor))
      (nl-js--e-dups names))
    (when (and (plist-get p :own-strict) (not simple))
      (nl-js--syntax-error "Illegal 'use strict' directive in function with non-simple parameter list"))
    ;; A directive in the body makes the name and parameters strict too.
    (when (plist-get p :own-strict)
      (let ((nl-js--strict t) (nl-js--in-gen nil) (nl-js--in-async nil))
        (dolist (n names) (nl-js--check-binding n))
        (let ((name (plist-get p :name)))
          (when (and name (not (equal name "")) (not (eq kind 'method)))
            (nl-js--check-binding name)))))
    (let ((nl-js--e-strict strict)
          (nl-js--e-labels nil)
          (nl-js--e-super-call (if arrow nl-js--e-super-call (eq kind 'ctor-derived)))
          (nl-js--e-super-prop (if arrow nl-js--e-super-prop (memq kind '(method ctor ctor-derived))))
          (nl-js--e-new-target (if arrow nl-js--e-new-target t))
          (nl-js--e-field (and arrow nl-js--e-field)))
      (dolist (x params) (nl-js--e-expr x))
      (nl-js--e-scope body t names)
      (nl-js--e-stmts body))))

(defun nl-js--e-class (p)
  (let ((nl-js--e-strict t)
        (derived (plist-get p :has-parent))
        (privates (make-hash-table :test 'equal))
        (ctor (plist-get p :ctor)))
    (nl-js--e-expr (plist-get p :parent))
    (when ctor
      (let ((plist (cl-copy-list (cadr ctor))))
        (plist-put plist :kind (if derived 'ctor-derived 'ctor))
        (nl-js--e-function plist)))
    (dolist (m (plist-get p :members))
      (let ((type (nth 0 m)) (static (nth 1 m)) (key (nth 2 m)) (value (nth 3 m)))
        (pcase key
          (`(private ,n)
           (let ((old (gethash n privates))
                 (new (cons (if (memq type '(get set)) type 'other) static)))
             (when (equal n "constructor") (nl-js--syntax-error "Classes may not have a private field named '#constructor'"))
             (when old
               (unless (and (memq (car old) '(get set)) (memq (car new) '(get set))
                            (not (eq (car old) (car new))) (eq (cdr old) static))
                 (nl-js--syntax-error "Identifier '#%s' has already been declared" n)))
             (puthash n (if old (cons 'other static) new) privates)))
          (`(str ,n)
           (when (and (eq type 'field) (equal n "constructor"))
             (nl-js--syntax-error "Classes may not have a field named 'constructor'"))
           (when (and static (equal n "prototype"))
             (nl-js--syntax-error "Classes may not have a static property named 'prototype'"))
           (when (and (memq type '(get set)) (not static) (equal n "constructor"))
             (nl-js--syntax-error "Class constructor may not be an accessor")))
          (`(computed ,e) (nl-js--e-expr e)))
        (pcase type
          ('field (let ((nl-js--e-super-prop t) (nl-js--e-super-call nil)
                        (nl-js--e-new-target t) (nl-js--e-field t))
                    (nl-js--e-expr value)))
          ('block (let ((nl-js--e-field t) (plist (cadr value)))
                    (let ((nl-js--e-labels nil) (nl-js--e-super-prop t) (nl-js--e-super-call nil)
                          (nl-js--e-new-target t))
                      (nl-js--e-scope (plist-get plist :body) t nil)
                      (nl-js--e-stmts (plist-get plist :body)))))
          (_ (let ((plist (cadr value)))
               (pcase type
                 ('get (when (plist-get plist :params)
                         (nl-js--syntax-error "Getter must not have any formal parameters")))
                 ('set (unless (and (= (length (plist-get plist :params)) 1)
                                    (not (eq (car (car (plist-get plist :params))) 'rest)))
                         (nl-js--syntax-error "Setter must have exactly one formal parameter"))))
               (nl-js--e-function plist))))))))

(defun nl-js--e-expr (node)
  "Check the expression or pattern NODE."
  (when (consp node)
    (pcase node
      (`(id ,name ,_)
       (when (and nl-js--e-field (equal name "arguments"))
         (nl-js--syntax-error "'arguments' is not allowed in class field initializer or static block")))
      ;; A bad literal refuses the program; without the matcher it can only
      ;; fail when it runs.
      (`(regex ,body ,flags)
       (when (require 'nl-jsregexp nil t) (nl-js--re-compile body flags)))
      (`(,(or 'num 'str 'bool 'null 'this 'tmp 'lisp) . ,_) nil)
      (`(newtarget)
       (unless nl-js--e-new-target (nl-js--syntax-error "new.target expression is not allowed here")))
      (`(super) (nl-js--syntax-error "'super' keyword unexpected here"))
      (`(member (super) ,prop ,_)
       (unless nl-js--e-super-prop (nl-js--syntax-error "'super' keyword unexpected here"))
       (nl-js--e-expr prop))
      (`(call (super) ,args ,_)
       (unless nl-js--e-super-call (nl-js--syntax-error "'super' keyword unexpected here"))
       (mapc #'nl-js--e-expr args))
      (`(fn ,p) (nl-js--e-function p))
      (`(class ,p) (nl-js--e-class p))
      (`(arr ,elems) (mapc #'nl-js--e-expr elems))
      (`(obj ,props)
       (let ((protos 0))
         (dolist (p props)
           (pcase p
             (`(spread ,e) (nl-js--e-expr e))
             (`(proto ,e) (setq protos (1+ protos)) (nl-js--e-expr e))
             (`(short ,_ (assign . ,_)) (nl-js--syntax-error "Invalid shorthand property initializer"))
             (`(,(or 'init 'short) ,key ,value) (nl-js--e-expr (cadr key)) (nl-js--e-expr value))
             (`(,kind ,key (fn ,plist))
              (nl-js--e-expr (cadr key))
              (when (and (eq kind 'get) (plist-get plist :params))
                (nl-js--syntax-error "Getter must not have any formal parameters"))
              (when (and (eq kind 'set) (not (and (= (length (plist-get plist :params)) 1)
                                                  (not (eq (car (car (plist-get plist :params))) 'rest)))))
                (nl-js--syntax-error "Setter must have exactly one formal parameter"))
              (nl-js--e-function plist))))
         (when (> protos 1)
           (nl-js--syntax-error "Duplicate __proto__ fields are not allowed in object literals"))))
      (`(member ,obj ,prop ,_) (nl-js--e-expr obj) (nl-js--e-expr prop))
      (`(priv ,obj ,_ ,_) (nl-js--e-expr obj))
      (`(unary "delete" (priv . ,_)) (nl-js--syntax-error "Private fields can not be deleted"))
      (`(tmpl ,_ ,_ ,exprs) (mapc #'nl-js--e-expr exprs))
      (_ (let ((l node))
           (while (consp l)
             (let ((x (car l)))
               (cond ((consp x)
                      (if (consp (car x))
                          ;; A list of expressions, as arguments or a sequence.
                          (mapc #'nl-js--e-expr x)
                        (nl-js--e-expr x)))))
             (setq l (cdr l))))))))

(defun nl-js--early (tree)
  "Signal the early errors of the parsed program TREE; return TREE."
  (let ((nl-js--e-strict (car tree))
        (nl-js--e-labels nil)
        (nl-js--e-super-call nil)
        (nl-js--e-super-prop nil)
        (nl-js--e-new-target nil)
        (nl-js--e-field nil))
    (nl-js--e-scope (cdr tree) t nil)
    (nl-js--e-stmts (cdr tree))
    tree))

(provide 'nl-js-early)
;;; nl-js-early.el ends here
