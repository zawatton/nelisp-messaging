;;; nl-js-regexp.el --- RegExp objects and string methods -*- lexical-binding: t; -*-

;; The matcher is the separate package nl-jsregexp, loaded on first use.
;; Sticky matching is emulated by rejecting a match that begins elsewhere.

;;; Code:

(require 'nl-js-rt)
(require 'nl-js-lex)
(require 'nl-js-def)
(require 'nl-js-lib)

(declare-function nl-jsregexp-compile "nl-jsregexp")
(declare-function nl-jsregexp-exec "nl-jsregexp")

(defun nl-js--re-require ()
  (unless (or (fboundp 'nl-jsregexp-compile) (require 'nl-jsregexp nil t))
    (nl-js--syntax-error "Regular expressions need the package nl-jsregexp, which is not on the load path")))

(defun nl-js--re-group-names (source)
  "Alist (NAME . GROUP-NUMBER) of the named groups of SOURCE."
  (let ((i 0) (n 0) (len (length source)) class names)
    (while (< i len)
      (let ((c (aref source i)))
        (cond ((eq c ?\\) (setq i (1+ i)))
              (class (when (eq c ?\]) (setq class nil)))
              ((eq c ?\[) (setq class t))
              ((eq c ?\()
               (if (not (and (< (1+ i) len) (eq (aref source (1+ i)) ??))) (setq n (1+ n))
                 (when (eq (string-match "(\\?<\\([^=!>][^>]*\\)>" source i) i)
                   (setq n (1+ n))
                   (push (cons (match-string 1 source) n) names))))))
      (setq i (1+ i)))
    (nreverse names)))

(defun nl-js--re-compile (source flags)
  "Compile SOURCE to (REGEXP NAMES)."
  (nl-js--re-require)
  (list (condition-case err (nl-jsregexp-compile source flags)
          (nl-jsregexp-syntax-error
           (nl-js--syntax-error "Invalid regular expression: /%s/%s: %S" source flags (cdr err))))
        (nl-js--re-group-names source)))

(defun nl-js--re-search (compiled s start sticky)
  "Match COMPILED in S from START; return the capture vector or nil.
With STICKY the match must begin at START."
  (nl-js--tick)
  (let ((r (nl-jsregexp-exec (car compiled) s start (max 1000 (+ nl-js--steps nl-js--steps-reserve)))))
    (and r (or (not sticky) (= (aref r 0) start)) r)))

;;;; RegExp objects

(defvar nl-js--regexp-proto nil)

(defun nl-js--make-regexp (source flags &optional proto)
  ;; DATA is [COMPILED SOURCE FLAGS].
  (let ((o (nl-js--make (or proto nl-js--regexp-proto) 'RegExp)))
    (aset o 6 (vector (nl-js--re-compile source flags) source flags))
    (nl-js--define o "lastIndex" 0 t nil nil)
    o))

(defvar nl-js--re-cache (make-hash-table :test 'equal))

(defun nl-js--regexp-literal (source flags)
  (let* ((key (cons source flags))
         (compiled (or (gethash key nl-js--re-cache)
                       (puthash key (nl-js--re-compile source flags) nl-js--re-cache)))
         (o (nl-js--make nl-js--regexp-proto 'RegExp)))
    (aset o 6 (vector compiled source flags))
    (nl-js--define o "lastIndex" 0 t nil nil)
    o))

(defun nl-js--regexpp (v) (and (nl-js--objectp v) (eq (aref v 3) 'RegExp) (vectorp (aref v 6))))

(defun nl-js--reject-regexp (v)
  (when (nl-js--regexpp v)
    (nl-js--type-error "First argument must not be a regular expression")))

(defun nl-js--re-flag (re c) (seq-contains-p (aref (aref re 6) 2) c))

(defun nl-js--re-exec-raw (re s)
  "Run RE on S honouring lastIndex; return the capture vector or nil."
  (let* ((d (aref re 6))
         (global (or (nl-js--re-flag re ?g) (nl-js--re-flag re ?y)))
         (start (if global (nl-js--to-integer (nl-js--get re "lastIndex")) 0))
         (caps (and (<= start (length s))
                    (nl-js--re-search (aref d 0) s (truncate (max 0 start)) (nl-js--re-flag re ?y)))))
    (when global (nl-js--put re "lastIndex" (if caps (aref caps 1) 0) t))
    caps))

(defun nl-js--re-group-values (caps s)
  (cl-loop for i from 0 below (/ (length caps) 2)
           collect (let ((a (aref caps (* 2 i))))
                     (if a (substring s a (aref caps (1+ (* 2 i)))) :undefined))))

(defun nl-js--re-groups-object (re values)
  (let ((names (nth 1 (aref (aref re 6) 0))))
    (if (not names) :undefined
      (let ((o (nl-js--new-object)))
        (dolist (n names) (nl-js--define o (car n) (nth (cdr n) values) t t t))
        o))))

(defun nl-js--re-result (re caps s)
  (let* ((values (nl-js--re-group-values caps s))
         (a (nl-js--array values)))
    (nl-js--define a "index" (aref caps 0) t t t)
    (nl-js--define a "input" s t t t)
    (nl-js--define a "groups" (nl-js--re-groups-object re values) t t t)
    a))

(defun nl-js--re-advance (re caps)
  "Step lastIndex past an empty match of RE."
  (when (= (aref caps 0) (aref caps 1))
    (nl-js--put re "lastIndex" (1+ (aref caps 1)) t)))

(defun nl-js--re-all (re s)
  (nl-js--put re "lastIndex" 0 t)
  (let (out caps)
    (while (setq caps (nl-js--re-exec-raw re s))
      (push caps out)
      (nl-js--re-advance re caps))
    (nreverse out)))

(defun nl-js--expand (template matched position s captures groups)
  "Expand the replacement TEMPLATE."
  (if (not (string-search "$" template)) template
    (replace-regexp-in-string
     "\\$\\(\\$\\|&\\|`\\|'\\|[0-9][0-9]?\\|<[^>]*>\\)"
     (lambda (all)
       (let ((c (substring all 1)))
         (cond ((equal c "$") "$")
               ((equal c "&") matched)
               ((equal c "`") (substring s 0 position))
               ((equal c "'") (substring s (min (length s) (+ position (length matched)))))
               ((eq (aref c 0) ?<)
                (if (eq groups :undefined) all
                  (let ((v (nl-js--get groups (substring c 1 -1)))) (if (eq v :undefined) "" (nl-js--to-string v)))))
               (t (let ((n (string-to-number c)) (rest ""))
                    (when (and (> n (length captures)) (= (length c) 2))
                      (setq n (string-to-number (substring c 0 1)) rest (substring c 1)))
                    (if (or (= n 0) (> n (length captures))) all
                      (let ((v (nth (1- n) captures)))
                        (concat (if (eq v :undefined) "" v) rest))))))))
     template t t)))

(defun nl-js--replace (s pattern replacement all)
  (let ((fn (and (nl-js--functionp replacement) (aref replacement 4)))
        (template nil) matches (out nil) (last 0))
    (unless fn (setq template (nl-js--to-string replacement)))
    (if (nl-js--regexpp pattern)
        (progn
          (when (and all (not (nl-js--re-flag pattern ?g))) (nl-js--type-error "replaceAll must be called with a global RegExp"))
          (setq matches
                (mapcar (lambda (caps)
                          (let ((v (nl-js--re-group-values caps s)))
                            (list (aref caps 0) (car v) (cdr v) (nl-js--re-groups-object pattern v))))
                        (if (nl-js--re-flag pattern ?g) (nl-js--re-all pattern s)
                          (let ((c (nl-js--re-exec-raw pattern s))) (and c (list c)))))))
      (let* ((p (nl-js--to-string pattern)) (i 0))
        (while (and i (<= i (length s)) (setq i (string-search p s i)))
          (push (list i p nil :undefined) matches)
          (setq i (if all (+ i (max 1 (length p))) nil)))
        (setq matches (nreverse matches))))
    (dolist (m matches)
      (pcase-let ((`(,pos ,matched ,captures ,groups) m))
        (when (>= pos last)
          (push (substring s last pos) out)
          (push (if fn
                    (nl-js--to-string
                     (apply fn :undefined matched (append captures (list pos s) (unless (eq groups :undefined) (list groups)))))
                  (nl-js--expand template matched pos s captures groups))
                out)
          (setq last (+ pos (length matched))))))
    (push (substring s (min last (length s))) out)
    (apply #'concat (nreverse out))))

(defun nl-js--split (s separator limit)
  (let ((lim (if (eq limit :undefined) 4294967295 (nl-js--to-uint32 limit)))
        parts)
    (cond
     ((= lim 0))
     ((eq separator :undefined) (setq parts (list s)))
     ((nl-js--regexpp separator)
      (let ((compiled (aref (aref separator 6) 0)) (last 0) (i 0))
        (if (= (length s) 0)
            (unless (nl-js--re-search compiled s 0 t) (setq parts (list s)))
          (while (< i (length s))
            (let ((caps (nl-js--re-search compiled s i t)))
              (if (or (not caps) (= (aref caps 1) last)) (setq i (1+ i))
                (push (substring s last i) parts)
                (dolist (g (cdr (nl-js--re-group-values caps s))) (push g parts))
                (setq last (aref caps 1) i last))))
          (push (substring s (min last (length s))) parts)
          (setq parts (nreverse parts)))))
     (t
      (let ((sep (nl-js--to-string separator)) (i 0) j)
        (if (string= sep "")
            (setq parts (mapcar #'string (append s nil)))
          (while (setq j (string-search sep s i))
            (push (substring s i j) parts)
            (setq i (+ j (length sep))))
          (push (substring s i) parts)
          (setq parts (nreverse parts))))))
    (when (> (length parts) lim) (setq parts (cl-subseq parts 0 lim)))
    (nl-js--array parts)))

(defun nl-js--init-regexp (g)
  (setq nl-js--regexp-proto (nl-js--new-object))
  (let ((rp nl-js--regexp-proto) (sp nl-js--string-proto))
    (nl-js--constructor
     g "RegExp" 2 rp
     (lambda (_this &rest args)
       (let ((p (car args)) (f (cadr args)))
         (if (and (nl-js--regexpp p) (memq f '(nil :undefined))) p
           (nl-js--construct (symbol-value (nl-js--global-cell "RegExp")) args))))
     (lambda (nt &optional p f &rest _)
       (let ((source (cond ((nl-js--regexpp p) (aref (aref p 6) 1))
                           ((memq p '(nil :undefined)) "(?:)")
                           (t (nl-js--to-string p))))
             (flags (cond ((memq f '(nil :undefined)) (if (nl-js--regexpp p) (aref (aref p 6) 2) ""))
                          (t (nl-js--to-string f)))))
         (nl-js--make-regexp (if (string= source "") "(?:)" source) flags (nl-js--proto-for nt rp)))))
    (cl-flet ((data (this) (unless (nl-js--regexpp this) (nl-js--type-error "not a RegExp")) (aref this 6)))
      (nl-js--getter rp "source" (lambda (this) (aref (data this) 1)))
      (nl-js--getter rp "flags" (lambda (this) (aref (data this) 2)))
      (dolist (spec '(("global" ?g) ("ignoreCase" ?i) ("multiline" ?m) ("sticky" ?y) ("unicode" ?u) ("dotAll" ?s)))
        (let ((c (cadr spec)))
          (nl-js--getter rp (car spec) (lambda (this) (and (seq-contains-p (aref (data this) 2) c) t)))))
      (nl-js--defn rp "exec" 1 (this s)
        (data this)
        (let* ((s (nl-js--to-string s)) (caps (nl-js--re-exec-raw this s)))
          (if caps (nl-js--re-result this caps s) :null)))
      (nl-js--defn rp "test" 1 (this s)
        (data this)
        (and (nl-js--re-exec-raw this (nl-js--to-string s)) t))
      (nl-js--defn rp "toString" 0 (this)
        (format "/%s/%s" (aref (data this) 1) (aref (data this) 2))))
    (nl-js--defn sp "match" 1 (this re)
      (let ((s (nl-js--this-string this))
            (re (if (nl-js--regexpp re) re (nl-js--make-regexp (if (eq re :undefined) "(?:)" (nl-js--to-string re)) ""))))
        (if (nl-js--re-flag re ?g)
            (let ((all (nl-js--re-all re s)))
              (if all (nl-js--array (mapcar (lambda (c) (substring s (aref c 0) (aref c 1))) all)) :null))
          (let ((caps (nl-js--re-exec-raw re s)))
            (if caps (nl-js--re-result re caps s) :null)))))
    (nl-js--defn sp "matchAll" 1 (this re)
      (let ((s (nl-js--this-string this)))
        (when (and (nl-js--regexpp re) (not (nl-js--re-flag re ?g)))
          (nl-js--type-error "String.prototype.matchAll called with a non-global RegExp argument"))
        (let* ((copy (nl-js--make-regexp (if (nl-js--regexpp re) (aref (aref re 6) 1) (nl-js--to-string re))
                                         (if (nl-js--regexpp re) (aref (aref re 6) 2) "g")))
               (all (nl-js--re-all copy s)))
          (nl-js--make-iterator
           (lambda () (if all (nl-js--re-result copy (pop all) s) nl-js--done))))))
    (nl-js--defn sp "search" 1 (this re)
      (let* ((s (nl-js--this-string this))
             (re (if (nl-js--regexpp re) re (nl-js--make-regexp (nl-js--to-string re) "")))
             (caps (nl-js--re-search (aref (aref re 6) 0) s 0 nil)))
        (if caps (aref caps 0) -1)))
    (nl-js--defn sp "replace" 2 (this pattern replacement)
      (nl-js--replace (nl-js--this-string this) pattern replacement nil))
    (nl-js--defn sp "replaceAll" 2 (this pattern replacement)
      (nl-js--replace (nl-js--this-string this) pattern replacement t))
    (nl-js--defn sp "split" 2 (this separator limit)
      (nl-js--split (nl-js--this-string this) separator limit))))

(provide 'nl-js-regexp)
;;; nl-js-regexp.el ends here
