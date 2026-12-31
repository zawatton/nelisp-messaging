;;; nl-jsregexp-common.el --- Shared definitions for nl-jsregexp  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The error conditions, the limits and the surrogate arithmetic used by the
;; parser, the compiler and the matcher.

;;; Code:

(define-error 'nl-jsregexp-error "nl-jsregexp error")
(define-error 'nl-jsregexp-syntax-error "Invalid regular expression"
  'nl-jsregexp-error)
(define-error 'nl-jsregexp-limit "Regular expression limit exceeded"
  'nl-jsregexp-error)
(define-error 'nl-jsregexp-unsupported "Regular expression feature not available"
  'nl-jsregexp-error)

(defconst nl-jsregexp-max-source-length 100000
  "Longest pattern source accepted.")

(defconst nl-jsregexp-max-depth 400
  "Deepest nesting of groups and classes accepted in a pattern.")

(defconst nl-jsregexp-max-look-depth 40
  "Deepest nesting of lookahead and lookbehind accepted in a pattern.")

(defconst nl-jsregexp-max-groups 10000
  "Largest number of capture groups accepted in a pattern.")

(defconst nl-jsregexp-infinity (ash 1 50)
  "Repetition count that stands for no upper bound.")

(defmacro nl-jsregexp--high-surrogate-p (c)
  "Non-nil if the integer C is a high surrogate."
  `(eq (logand ,c #x1ffc00) #xd800))

(defmacro nl-jsregexp--low-surrogate-p (c)
  "Non-nil if the integer C is a low surrogate."
  `(eq (logand ,c #x1ffc00) #xdc00))

(defmacro nl-jsregexp--pair-value (hi lo)
  "Code point of the surrogate pair HI LO."
  `(+ #x10000 (ash (logand ,hi #x3ff) 10) (logand ,lo #x3ff)))

(provide 'nl-jsregexp-common)
;;; nl-jsregexp-common.el ends here
