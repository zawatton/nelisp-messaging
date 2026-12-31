;;; nl-jsregexp-unicode.el --- Unicode properties and case classes  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The names \p{...} accepts and the case equivalence tables of ignoreCase.
;; General_Category comes from the runtime's `get-char-code-property'.  The
;; runtimes have no Script property, so Script names are only validated.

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

(defconst nl-jsregexp--scripts
  (split-string "
Adlam Ahom Anatolian_Hieroglyphs Arabic Armenian Avestan Balinese Bamum
Bassa_Vah Batak Bengali Beria_Erfe Bhaiksuki Bopomofo Brahmi Braille
Buginese Buhid Canadian_Aboriginal Carian Caucasian_Albanian Chakma Cham
Cherokee Chorasmian Common Coptic Cuneiform Cypriot Cypro_Minoan Cyrillic
Deseret Devanagari Dives_Akuru Dogra Duployan Egyptian_Hieroglyphs Elbasan
Elymaic Ethiopic Garay Georgian Glagolitic Gothic Grantha Greek Gujarati
Gunjala_Gondi Gurmukhi Gurung_Khema Han Hangul Hanifi_Rohingya Hanunoo
Hatran Hebrew Hiragana Imperial_Aramaic Inherited Inscriptional_Pahlavi
Inscriptional_Parthian Javanese Kaithi Kannada Katakana Kawi Kayah_Li
Kharoshthi Khitan_Small_Script Khmer Khojki Khudawadi Kirat_Rai Lao Latin
Lepcha Limbu Linear_A Linear_B Lisu Lycian Lydian Mahajani Makasar
Malayalam Mandaic Manichaean Marchen Masaram_Gondi Medefaidrin Meetei_Mayek
Mende_Kikakui Meroitic_Cursive Meroitic_Hieroglyphs Miao Modi Mongolian Mro
Multani Myanmar Nabataean Nag_Mundari Nandinagari New_Tai_Lue Newa Nko
Nushu Nyiakeng_Puachue_Hmong Ogham Ol_Chiki Ol_Onal Old_Hungarian
Old_Italic Old_North_Arabian Old_Permic Old_Persian Old_Sogdian
Old_South_Arabian Old_Turkic Old_Uyghur Oriya Osage Osmanya Pahawh_Hmong
Palmyrene Pau_Cin_Hau Phags_Pa Phoenician Psalter_Pahlavi Rejang Runic
Samaritan Saurashtra Sharada Shavian Siddham Sidetic SignWriting Sinhala
Sogdian Sora_Sompeng Soyombo Sundanese Sunuwar Syloti_Nagri Syriac Tagalog
Tagbanwa Tai_Le Tai_Tham Tai_Viet Tai_Yo Takri Tamil Tangsa Tangut Telugu
Thaana Thai Tibetan Tifinagh Tirhuta Todhri Tolong_Siki Toto Tulu_Tigalari
Ugaritic Unknown Vai Vithkuqi Wancho Warang_Citi Yezidi Yi Zanabazar_Square
Adlm Aghb Arab Armi Armn Avst Bali Bamu Bass Batk Beng Berf Bhks Bopo Brah
Brai Bugi Buhd Cakm Cans Cari Cher Chrs Copt Qaac Cpmn Cprt Cyrl Deva Diak
Dogr Dsrt Dupl Egyp Elba Elym Ethi Gara Geor Glag Gong Gonm Goth Gran Grek
Gujr Gukh Guru Hang Hani Hano Hatr Hebr Hira Hluw Hmng Hmnp Hung Ital Java
Kali Kana Khar Khmr Khoj Kits Knda Krai Kthi Lana Laoo Latn Lepc Limb Lina
Linb Lyci Lydi Mahj Maka Mand Mani Marc Medf Mend Merc Mero Mlym Mong Mroo
Mtei Mult Mymr Nagm Nand Narb Nbat Nkoo Nshu Ogam Olck Onao Orkh Orya Osge
Osma Ougr Palm Pauc Perm Phag Phli Phlp Phnx Plrd Prti Rjng Rohg Runr Samr
Sarb Saur Sgnw Shaw Shrd Sidd Sidt Sind Sinh Sogd Sogo Sora Soyo Sund Sunu
Sylo Syrc Tagb Takr Tale Talu Taml Tang Tavt Tayo Telu Tfng Tglg Thaa Tibt
Tirh Tnsa Todr Tols Tutg Ugar Vaii Vith Wara Wcho Xpeo Xsux Yezi Yiii Zanb
Zinh Qaai Zyyy Zzzz")
  "Names of the Script values.")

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
            ((and (member name '("Script" "sc" "Script_Extensions" "scx"))
                  (member value nl-jsregexp--scripts))
             (signal 'nl-jsregexp-unsupported
                     (list (format "no Unicode Script table for \\p{%s=%s}"
                                   name value))))))
     ((setq entry (nl-jsregexp--find-names name nl-jsregexp--categories))
      (cons 'gc (cdr entry)))
     ((setq entry (nl-jsregexp--find-names name nl-jsregexp--fixed-properties))
      (cons 'ranges (cdr entry)))
     ((equal name "Assigned") '(not (gc Cn)))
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
