;;; nl-jsregexp-test.el --- Tests for nl-jsregexp  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Expected values come from node 22 (RegExp with the d flag) and, for what
;; node 22 does not have, from ECMA-262.  tools/jsregexp-compare.sh compares
;; thousands of further cases with node.

;;; Code:

(require 'ert)
(require 'nl-jsregexp)

(defun nl-jsregexp-test--exec (pattern flags string &optional start limit)
  "Match PATTERN with FLAGS against STRING from START within LIMIT steps."
  (nl-jsregexp-exec (nl-jsregexp-compile pattern flags) string (or start 0) limit))

(defun nl-jsregexp-test--all (cases)
  "Check each (PATTERN FLAGS STRING EXPECTED) of CASES."
  (dolist (case cases)
    (should (equal (list (nth 0 case) (nth 1 case) (nth 2 case)
                         (nl-jsregexp-test--exec (nth 0 case) (nth 1 case)
                                                 (nth 2 case)))
                   case))))

(ert-deftest nl-jsregexp-backtracking-order ()
  (nl-jsregexp-test--all
   '(("abc" "" "xxabcx" [2 5])
     ("abc" "" "abd" nil)
     ("a(b+)c" "" "xxabbbc" [2 7 3 6])
     ("(a|ab)(c|bcd)(d*)" "" "abcd" [0 4 0 1 1 4 4 4])
     ("(z)((a+)?(b+)?(c))*" "" "zaacbbbcac" [0 10 0 1 8 10 8 9 nil nil 9 10])
     ("(a*)*" "" "b" [0 0 nil nil])
     ("(.*?)a(?!(a+)b\\2c)\\2(.*)" "" "baaabaac" [0 8 0 2 nil nil 3 8])
     ("a{2,4}?b" "" "aaaaab" [1 6]))))

(ert-deftest nl-jsregexp-lookaround-and-references ()
  (nl-jsregexp-test--all
   '(("(?=(a+))a*b\\1" "" "baaabac" [3 6 3 4])
     ("(?<=\\$)\\d+" "" "costs $15" [7 9])
     ("(?<!x)y" "" "xyzy" [3 4])
     ("(?<=(\\d+)(\\d+))$" "" "1053" [4 4 0 1 1 4])
     ("(?<=\\1(a))x" "" "aax" [2 3 1 2])
     ("\\1(a)\\2" "" "a\x02" [0 2 0 1])
     ("(\\w+)\\s\\1" "i" "say Hello hello" [4 15 4 9])
     ("(\\ud800)\\1" "u" "\uD800\uD800\uDC00" nil))))

(ert-deftest nl-jsregexp-flags-and-classes ()
  (nl-jsregexp-test--all
   '(("^b$" "m" "a\nb\nc" [2 3])
     ("^b$" "" "a\nb\nc" nil)
     ("a.b" "s" "a\nb" [0 3])
     ("a.b" "" "a\nb" nil)
     ("[\\d-z]+" "" "5-z" [0 3])
     ("\\w+" "iu" "\u017f\u212a!" [0 2])
     ("\\W" "iu" "\u017f\u212as!" [3 4])
     ("[α-ω]+" "i" "ΑΒΓς" [0 4])
     ("ß" "iu" "ẞ" [0 1])
     ("ß" "i" "ẞ" nil)
     ("\\P{Ll}" "iu" "a" [0 1])
     ("\\P{Ll}" "iv" "a" nil)
     ("^\\p{Lu}+" "u" "ÄÖx" [0 2])
     ("\\p{gc=Letter}+" "u" "12ab!" [2 4])
     ("[\\q{abc|d|}]" "v" "abc" [0 3])
     ("[\\q{abc|ab}a]+" "v" "ababca" [0 6])
     ("[[a-z]--[aeiou]]+" "v" "aeixyzu" [3 6])
     ("[[[^aA]\\q{a1}]--b]" "iv" "baAaAB " [6 7]))))

(ert-deftest nl-jsregexp-start-and-sticky ()
  (let ((re (nl-jsregexp-compile "a+" ""))
        (sticky (nl-jsregexp-compile "a+" "y")))
    (should (equal (nl-jsregexp-exec re "aa baa" 2) [4 6]))
    (should-not (nl-jsregexp-exec sticky "aa baa" 2))
    (should (equal (nl-jsregexp-exec sticky "aa baa" 4) [4 6]))
    (should-not (nl-jsregexp-exec re "aa" 3))
    (should (equal (nl-jsregexp-exec re "aa" -5) [0 2]))))

(ert-deftest nl-jsregexp-utf16-and-whole-characters ()
  (let ((units (string #xD83D #xDE00))
        (whole (string #x1F600)))
    ;; Positions count what the string holds.
    (should (equal (nl-jsregexp-test--exec "." "u" units) [0 2]))
    (should (equal (nl-jsregexp-test--exec "." "u" whole) [0 1]))
    (should (equal (nl-jsregexp-test--exec "." "" units) [0 1]))
    (should (equal (nl-jsregexp-test--exec whole "" units) [0 2]))
    (should (equal (nl-jsregexp-test--exec whole "" whole) [0 1]))
    (should (equal (nl-jsregexp-test--exec units "u" whole) [0 1]))
    (should (equal (nl-jsregexp-test--exec (concat whole "+") "u" (concat units units))
                   [0 4]))
    (should (equal (nl-jsregexp-test--exec (concat whole "+") "" (concat units units))
                   [0 2]))
    (should-not (nl-jsregexp-test--exec "\\ud83d" "u" units))
    (should (equal (nl-jsregexp-test--exec "(?<=.)x" "u" (concat units "x")) [2 3]))
    ;; A start inside a pair means the pair.
    (should (equal (nl-jsregexp-test--exec "." "uy" units 1) [0 2]))
    ;; The search does not look inside a pair (ECMA-262 AdvanceStringIndex).
    (should (equal (nl-jsregexp-test--exec "\\B" "u" (concat "a" units units "aaa"))
                   [3 3]))))

(ert-deftest nl-jsregexp-named-groups ()
  (let ((re (nl-jsregexp-compile "(?<year>\\d{4})-(\\d)-(?<day>\\d\\d)" "du")))
    (should (equal (nl-jsregexp-flags re) "du"))
    (should (= (nl-jsregexp-group-count re) 3))
    (should (equal (nl-jsregexp-group-names re) ["year" nil "day"]))
    (should (equal (nl-jsregexp-named-groups re) '(("year" 1) ("day" 3)))))
  ;; Duplicate names in different alternatives are ES2025; node 22 lacks them.
  (let ((re (nl-jsregexp-compile "(?:(?<x>a)|(?<x>b))\\k<x>" "")))
    (should (equal (nl-jsregexp-named-groups re) '(("x" 1 2))))
    (should (equal (nl-jsregexp-exec re "abb" 0) [1 3 nil nil 1 2]))
    (should (equal (nl-jsregexp-exec re "aa" 0) [0 2 0 1 nil nil])))
  (should-error (nl-jsregexp-compile "(?<x>a)(?<x>b)" "")
                :type 'nl-jsregexp-syntax-error)
  (should-error (nl-jsregexp-compile "(?<x>a)|b(?<x>c)(?<x>d)" "")
                :type 'nl-jsregexp-syntax-error))

(ert-deftest nl-jsregexp-early-errors ()
  (dolist (case '(("(" "") (")" "") ("[" "") ("a**" "") ("{1}" "") ("a{2,1}" "")
                  ("(?<a>.)\\k<c>" "") ("[b-a]" "") ("\\" "") ("(?<=a)+" "")
                  ("(?=a)*" "u") ("(?i:a)" "") ("{" "u") ("]" "u") ("\\z" "u")
                  ("\\c1" "u") ("[\\d-a]" "u") ("\\2(a)" "u") ("\\p{Nope}" "u")
                  ("\\p{Script=Nope}" "u") ("[a&&&b]" "v") ("[^\\q{ab}]" "v")
                  ("[(]" "v") ("a" "gg") ("a" "uv") ("a" "x")))
    (should (equal (list case
                         (condition-case nil
                             (progn (nl-jsregexp-compile (car case) (nth 1 case)) 'ok)
                           (nl-jsregexp-syntax-error 'error)))
                   (list case 'error))))
  ;; Annex B accepts these without u.
  (dolist (p '("{" "}" "]" "\\z" "\\c1" "x{2" "[\\d-a]" "\\2(a)" "\\k" "(?=a)*"))
    (should (nl-jsregexp-p (nl-jsregexp-compile p "")))))

(ert-deftest nl-jsregexp-missing-tables ()
  (should-error (nl-jsregexp-compile "\\p{Alphabetic}" "u")
                :type 'nl-jsregexp-unsupported)
  (should-error (nl-jsregexp-compile "\\p{RGI_Emoji}" "v")
                :type 'nl-jsregexp-unsupported)
  (should (memq 'nl-jsregexp-error
                (get 'nl-jsregexp-unsupported 'error-conditions))))

(ert-deftest nl-jsregexp-limits ()
  (should-error (nl-jsregexp-test--exec "(a+)+b" "" (make-string 40 ?a) 0 20000)
                :type 'nl-jsregexp-limit)
  (should-error (nl-jsregexp-test--exec "(?:){1000000000}" "" "a" 0 20000)
                :type 'nl-jsregexp-limit)
  (should-error (nl-jsregexp-compile (make-string 501 ?\() "")
                :type 'nl-jsregexp-error)
  (should-error (nl-jsregexp-compile (concat (make-string 500 ?\() "a"
                                             (make-string 500 ?\)))
                                     "")
                :type 'nl-jsregexp-limit)
  (should-error (nl-jsregexp-compile (make-string 100001 ?a) "")
                :type 'nl-jsregexp-limit)
  ;; The regexp works again after a limit was reached.
  (let ((re (nl-jsregexp-compile "(a|a)*b" "")))
    (should-error (nl-jsregexp-exec re (make-string 30 ?a) 0 1000)
                  :type 'nl-jsregexp-limit)
    (should (equal (nl-jsregexp-exec re "aab" 0) [0 3 1 2]))))

(ert-deftest nl-jsregexp-deep-patterns-and-long-inputs ()
  (let ((deep (concat (mapconcat #'identity (make-list 300 "(?:") "") "a"
                      (mapconcat #'identity (make-list 300 ")+") ""))))
    (should (equal (nl-jsregexp-test--exec deep "" "aaa") [0 3])))
  (should (equal (nl-jsregexp-test--exec
                  (mapconcat #'identity (make-list 2000 "a?") "") "" "aaa")
                 [0 3]))
  (should (equal (nl-jsregexp-test--exec
                  "(a|b)*c" "" (concat (make-string 20000 ?a) "c"))
                 [0 20001 19999 20000]))
  (should (equal (nl-jsregexp-test--exec
                  "^(.)*?x" "" (concat (make-string 20000 ?a) "x"))
                 [0 20001 19999 20000])))

(ert-deftest nl-jsregexp-without-runtime-unicode-data ()
  ;; A plain NeLisp has no `get-char-code-property'.
  (let ((saved (and (fboundp 'get-char-code-property)
                    (symbol-function 'get-char-code-property))))
    (unwind-protect
        (progn
          (fmakunbound 'get-char-code-property)
          (nl-jsregexp-test--all
           '(("\\p{L}+" "u" "1aé!" [1 3])
             ("^\\p{Lu}+" "u" "ÄÖx" [0 2])
             ("\\p{Script=Greek}+" "u" "abαβγ\u0342x" [2 5])
             ("\\p{scx=Grek}+" "u" "a\u0342\u1cd0α" [1 2])
             ("\\p{sc=Grek}" "iu" "µ" [0 1])
             ("\\p{Script_Extensions=Devanagari}+" "u" "x\u0964\u0915y" [1 3])
             ("\\P{sc=Common}+" "u" " 1ab " [2 4])
             ("(?<π_ʰ>.)\\k<π_ʰ>" "" "zz" [0 2 0 1])
             ("\\w+" "iu" "\u017f\u212a!" [0 2]))))
      (when saved
        (fset 'get-char-code-property saved)))))

(provide 'nl-jsregexp-test)
;;; nl-jsregexp-test.el ends here
