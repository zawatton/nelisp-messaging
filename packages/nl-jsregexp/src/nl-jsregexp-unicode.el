;;; nl-jsregexp-unicode.el --- Unicode properties and case classes  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The names \p{...} accepts and the case equivalence tables of ignoreCase.
;; General_Category, Script and Script_Extensions come from the tables of
;; nl-jsregexp-tables.el, loaded when first needed; nothing is asked of the
;; runtime's Unicode data.

;;; Code:

(require 'nl-jsregexp-common)
(require 'nl-jsregexp-data)

(defconst nl-jsregexp--categories
  '((("L" "Letter") Lu Ll Lt Lm Lo)
    (("LC" "Cased_Letter") Lu Ll Lt)
    (("Lu" "Uppercase_Letter") Lu) (("Ll" "Lowercase_Letter") Ll)
    (("Lt" "Titlecase_Letter") Lt) (("Lm" "Modifier_Letter") Lm)
    (("Lo" "Other_Letter") Lo)
    (("M" "Mark" "Combining_Mark") Mn Mc Me)
    (("Mn" "Nonspacing_Mark") Mn) (("Mc" "Spacing_Mark") Mc)
    (("Me" "Enclosing_Mark") Me)
    (("N" "Number") Nd Nl No)
    (("Nd" "Decimal_Number" "digit") Nd) (("Nl" "Letter_Number") Nl)
    (("No" "Other_Number") No)
    (("P" "Punctuation" "punct") Pc Pd Ps Pe Pi Pf Po)
    (("Pc" "Connector_Punctuation") Pc) (("Pd" "Dash_Punctuation") Pd)
    (("Ps" "Open_Punctuation") Ps) (("Pe" "Close_Punctuation") Pe)
    (("Pi" "Initial_Punctuation") Pi) (("Pf" "Final_Punctuation") Pf)
    (("Po" "Other_Punctuation") Po)
    (("S" "Symbol") Sm Sc Sk So)
    (("Sm" "Math_Symbol") Sm) (("Sc" "Currency_Symbol") Sc)
    (("Sk" "Modifier_Symbol") Sk) (("So" "Other_Symbol") So)
    (("Z" "Separator") Zs Zl Zp)
    (("Zs" "Space_Separator") Zs) (("Zl" "Line_Separator") Zl)
    (("Zp" "Paragraph_Separator") Zp)
    (("C" "Other") Cc Cf Cs Co Cn)
    (("Cc" "Control" "cntrl") Cc) (("Cf" "Format") Cf)
    (("Cs" "Surrogate") Cs) (("Co" "Private_Use") Co)
    (("Cn" "Unassigned") Cn))
  "General_Category value names and the categories they stand for.")

(defconst nl-jsregexp--binary-properties
  (split-string "ASCII ASCII_Hex_Digit AHex Alphabetic Alpha Any Assigned
Bidi_Control Bidi_C Bidi_Mirrored Bidi_M Case_Ignorable CI Cased
Changes_When_Casefolded CWCF Changes_When_Casemapped CWCM
Changes_When_Lowercased CWL Changes_When_NFKC_Casefolded CWKCF
Changes_When_Titlecased CWT Changes_When_Uppercased CWU Dash
Default_Ignorable_Code_Point DI Deprecated Dep Diacritic Dia Emoji
Emoji_Component EComp Emoji_Modifier EMod Emoji_Modifier_Base EBase
Emoji_Presentation EPres Extended_Pictographic ExtPict Extender Ext
Grapheme_Base Gr_Base Grapheme_Extend Gr_Ext Hex_Digit Hex
IDS_Binary_Operator IDSB IDS_Trinary_Operator IDST ID_Continue IDC ID_Start
IDS Ideographic Ideo Join_Control Join_C Logical_Order_Exception LOE
Lowercase Lower Math Noncharacter_Code_Point NChar Pattern_Syntax Pat_Syn
Pattern_White_Space Pat_WS Quotation_Mark QMark Radical Regional_Indicator RI
Sentence_Terminal STerm Soft_Dotted SD Terminal_Punctuation Term
Unified_Ideograph UIdeo Uppercase Upper Variation_Selector VS White_Space
space XID_Continue XIDC XID_Start XIDS")
  "Names of the binary properties of ECMAScript.")

(defconst nl-jsregexp--string-properties
  '("Basic_Emoji" "Emoji_Keycap_Sequence" "RGI_Emoji" "RGI_Emoji_Flag_Sequence"
    "RGI_Emoji_Modifier_Sequence" "RGI_Emoji_Tag_Sequence"
    "RGI_Emoji_ZWJ_Sequence")
  "Names of the properties of strings, allowed with the v flag only.")


(defvar nl-jsregexp-tables-categories)
(defvar nl-jsregexp-tables-category-runs)
(defvar nl-jsregexp-tables-scripts)
(defvar nl-jsregexp-tables-script-runs)
(defvar nl-jsregexp-tables-extension-sets)
(defvar nl-jsregexp-tables-extension-runs)

(defun nl-jsregexp--run-value (runs shift c)
  "Return the value RUNS gives the character C, below #x110000.
Each element of RUNS is a first character shifted left by SHIFT, with a
value in the low bits, in increasing order."
  (let* ((mask (1- (ash 1 shift)))
         (key (logior (ash c shift) mask))
         (low 0)
         (high (1- (length runs))))
    (while (< low high)
      (let ((mid (ash (+ low high 1) -1)))
        (if (<= (aref runs mid) key)
            (setq low mid)
          (setq high (1- mid)))))
    (logand (aref runs low) mask)))

(defun nl-jsregexp--category (c)
  "Return the General_Category of the character C as a symbol."
  (require 'nl-jsregexp-tables)
  (if (< c #x110000)
      (aref nl-jsregexp-tables-categories
            (nl-jsregexp--run-value nl-jsregexp-tables-category-runs 5 c))
    'Cn))

(defun nl-jsregexp--category-test (names)
  "Return a test for the General_Category values NAMES, a list of symbols."
  (require 'nl-jsregexp-tables)
  (let ((bits 0)
        (runs nl-jsregexp-tables-category-runs)
        (i 0))
    (while (< i (length nl-jsregexp-tables-categories))
      (when (memq (aref nl-jsregexp-tables-categories i) names)
        (setq bits (logior bits (ash 1 i))))
      (setq i (1+ i)))
    (lambda (c)
      (and (< c #x110000)
           (/= 0 (logand bits (ash 1 (nl-jsregexp--run-value runs 5 c))))))))

(defun nl-jsregexp--script-number (name)
  "Return the number of the Script value called NAME, or nil."
  (require 'nl-jsregexp-tables)
  (let ((i 0)
        (n (length nl-jsregexp-tables-scripts))
        found)
    (while (and (not found) (< i n))
      (when (member name (aref nl-jsregexp-tables-scripts i))
        (setq found i))
      (setq i (1+ i)))
    found))

(defun nl-jsregexp--script-test (number)
  "Return a test for the characters whose Script is NUMBER."
  (require 'nl-jsregexp-tables)
  (let ((runs nl-jsregexp-tables-script-runs))
    (lambda (c)
      (and (< c #x110000)
           (eq (nl-jsregexp--run-value runs 8 c) number)))))

(defun nl-jsregexp--extension-test (number)
  "Return a test for the characters whose Script_Extensions hold NUMBER."
  (require 'nl-jsregexp-tables)
  (let* ((runs nl-jsregexp-tables-extension-runs)
         (sets nl-jsregexp-tables-extension-sets)
         (holds (make-vector (length sets) nil))
         (i 0))
    (while (< i (length sets))
      (let ((set (aref sets i))
            (k 0))
        (while (< k (length set))
          (when (eq (aref set k) number)
            (aset holds i t))
          (setq k (1+ k))))
      (setq i (1+ i)))
    (lambda (c)
      (and (< c #x110000)
           (aref holds (nl-jsregexp--run-value runs 10 c))))))

(defconst nl-jsregexp--fixed-properties
  '((("ASCII") (0 . #x7f))
    (("Any") (0 . #x10ffff))
    (("ASCII_Hex_Digit" "AHex") (48 . 57) (65 . 70) (97 . 102))
    (("Hex_Digit" "Hex") (48 . 57) (65 . 70) (97 . 102)
     (#xff10 . #xff19) (#xff21 . #xff26) (#xff41 . #xff46))
    (("Join_Control" "Join_C") (#x200c . #x200d))
    (("Regional_Indicator" "RI") (#x1f1e6 . #x1f1ff)))
  "Binary properties that are a few fixed ranges.")

(defun nl-jsregexp--find-names (name table)
  "Return the entry of TABLE whose list of names holds NAME, or nil."
  (let (found)
    (while (and table (not found))
      (when (member name (car (car table)))
        (setq found (car table)))
      (setq table (cdr table)))
    found))

(defun nl-jsregexp--property (name value)
  "Return the class leaf for \\p{NAME=VALUE}, or \\p{NAME} if VALUE is nil.
Return nil if ECMAScript has no such property.  Signal
`nl-jsregexp-unsupported' for a property the runtime has no table for."
  (let (entry)
    (cond
     (value
      (cond ((member name '("General_Category" "gc"))
             (and (setq entry (nl-jsregexp--find-names value nl-jsregexp--categories))
                  (cons 'gc (cdr entry))))
            ((member name '("Script" "sc"))
             (and (setq entry (nl-jsregexp--script-number value))
                  (list 'script entry)))
            ((member name '("Script_Extensions" "scx"))
             (and (setq entry (nl-jsregexp--script-number value))
                  (list 'scx entry)))))
     ((setq entry (nl-jsregexp--find-names name nl-jsregexp--categories))
      (cons 'gc (cdr entry)))
     ((setq entry (nl-jsregexp--find-names name nl-jsregexp--fixed-properties))
      (cons 'ranges (cdr entry)))
     ((equal name "Assigned") '(not (gc Cn)))
     ((progn (require 'nl-jsregexp-tables)
             (setq entry (nl-jsregexp--find-names name nl-jsregexp-tables-emoji)))
      (cons 'ranges (cdr entry)))
     ((member name nl-jsregexp--binary-properties)
      (signal 'nl-jsregexp-unsupported
              (list (format "no Unicode table for \\p{%s}" name)))))))

(defun nl-jsregexp--expand-runs (runs)
  "Return a hash table from each character in RUNS to the next of its class."
  (let ((table (make-hash-table :test 'eq :size 3200))
        (i 0)
        (n (length runs)))
    (while (< i n)
      (let ((c (aref runs i))
            (count (aref runs (+ i 1)))
            (stride (aref runs (+ i 2)))
            (delta (aref runs (+ i 3))))
        (while (> count 0)
          (puthash c (+ c delta) table)
          (setq c (+ c stride)
                count (1- count))))
      (setq i (+ i 4)))
    table))

(defconst nl-jsregexp--legacy-orbits
  (nl-jsregexp--expand-runs nl-jsregexp-data-legacy-runs)
  "Next member of each character's case class, without the u flag.")

(defconst nl-jsregexp--unicode-orbits
  (nl-jsregexp--expand-runs nl-jsregexp-data-unicode-runs)
  "Next member of each character's case class, with the u or v flag.")

(defun nl-jsregexp--case-class (c orbits)
  "Return the list of characters that match C under the case table ORBITS."
  (let ((list (list c))
        (d (gethash c orbits)))
    (while (and d (not (eq d c)))
      (push d list)
      (setq d (gethash d orbits)))
    (nreverse list)))

(provide 'nl-jsregexp-unicode)
;;; nl-jsregexp-unicode.el ends here
