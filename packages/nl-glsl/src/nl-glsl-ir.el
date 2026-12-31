;;; nl-glsl-ir.el --- typed intermediate form -*- lexical-binding: t; -*-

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

;; The form between the front end (nl-glsl-check.el) and a back end.  All
;; names are resolved, all types known, constant expressions are folded.
;;
;; Expressions are (OP TYPE . ARGS):
;;   (const T VALUES)     VALUES: vector of the scalars of T; bool is t/nil
;;   (var T VAR)          VAR: an `nl-glsl-var'
;;   (swizzle T E INDICES)
;;   (member T E OFFSET)  OFFSET in scalars
;;   (index T E I)        element of an array, vector or matrix column
;;   (neg T A) (not T A) (bitnot T A)
;;   (arith T OP A B)     OP one of "+" "-" "*" "/" "%" "&" "|" "^" "<<"
;;                        ">>"; component-wise, a scalar operand applies to
;;                        every component
;;   (matmul T A B)       linear algebraic product; shapes from the types
;;   (compare bool OP A B) (equal bool A B) (nequal bool A B)
;;   (and bool A B) (or bool A B) (xor bool A B)
;;   (cond T C A B)
;;   (assign T PLACE E)
;;   (opassign T OP PLACE E LINEAR)  PLACE is evaluated once
;;   (preinc T PLACE DELTA) (postinc T PLACE DELTA)
;;   (seq T A B)
;;   (call T FUNCTION ARGS)   FUNCTION: an `nl-glsl-function'
;;   (builtin T NAME ARGS)    NAME: a string
;;   (construct T ARGS)
;; A PLACE is a var, swizzle, member or index expression.
;;
;; Statements:
;;   (block STMT...) (expr E) (decl VAR INIT-or-nil) (if C STMT STMT-or-nil)
;;   (loop COND STEP BODY TEST-FIRST) (return E-or-nil) (break) (continue)
;;   (discard) (splice STMT...)
;; The STEP of a loop is an expression or nil.  `splice' holds statements
;; that belong to the scope around it.

;;; Code:

(require 'cl-lib)

(cl-defstruct (nl-glsl-var (:constructor nl-glsl--make-var) (:copier nil))
  name type
  ;; nil (global or local), param, const, attribute, uniform, varying,
  ;; output, builtin-in or builtin-out.
  storage
  ;; in, out or inout for a parameter.
  mode
  precision value line readonly used written invariant interp location
  block)

(cl-defstruct (nl-glsl-function (:constructor nl-glsl--make-function) (:copier nil))
  name return params body line calls globals returns)

(cl-defstruct (nl-glsl-shader (:constructor nl-glsl--make-shader) (:copier nil))
  stage version extensions
  ;; Global variables in order of declaration, built-ins included.
  globals
  ;; List of (VAR . VALUES) for initialized plain globals.
  inits
  functions main invariant-all)

(defsubst nl-glsl--ty (node) "Type of the expression NODE." (cadr node))

(provide 'nl-glsl-ir)
;;; nl-glsl-ir.el ends here
