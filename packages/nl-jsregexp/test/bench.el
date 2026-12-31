;;; bench.el --- Time five patterns  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; emacs -Q --batch -L src -l test/bench.el     (or the same with nelisp)
;; test/bench.mjs does the same work in node.  Each line is the name, the
;; number of matches and the milliseconds one pass over the text takes.

;;; Code:

(require 'nl-jsregexp)

(defun nlb--text ()
  "Return about 20,000 characters of log-like text, as bench.mjs does."
  (let ((words ["alpha" "beta" "gamma" "delta" "foo12" "bar7" "value" "of" "the" "x"])
        (lines nil)
        (i 0))
    (while (< i 300)
      (push (format "%s %s 2024-%02d-%02d user%d@host%d.com \"say \\\"%s\\\" now\" %s %s\n"
                    (aref words (% i 10)) (aref words (% (* i 7) 10))
                    (1+ (% i 12)) (1+ (% i 28)) i (% i 13)
                    (aref words (% (* i 3) 10))
                    (aref words (% (+ i 4) 10)) (if (= i 299) "needle" "hay"))
            lines)
      (setq i (1+ i)))
    (apply #'concat (nreverse lines))))

(let ((text (nlb--text)))
  (dolist (case '(("literal" "needle" "g")
                  ("date" "(\\d{4})-(\\d\\d)-(\\d\\d)" "g")
                  ("email" "\\b(\\w+)@(\\w+)\\.com\\b" "g")
                  ("alternation" "(?:foo|bar|baz)\\d+" "gi")
                  ("string" "\"((?:[^\"\\\\]|\\\\.)*)\"" "g")))
    (let ((re (nl-jsregexp-compile (nth 1 case) (nth 2 case)))
          (start (float-time))
          (passes 0)
          count)
      (while (or (= passes 0) (< (- (float-time) start) 1.0))
        (let ((at 0)
              m)
          (setq count 0)
          (while (setq m (nl-jsregexp-exec re text at))
            (setq count (1+ count)
                  at (max (aref m 1) (1+ (aref m 0))))))
        (setq passes (1+ passes)))
      (princ (format "%-12s %4d matches %10.3f ms\n" (car case) count
                     (/ (* 1000 (- (float-time) start)) passes))))))

;;; bench.el ends here
