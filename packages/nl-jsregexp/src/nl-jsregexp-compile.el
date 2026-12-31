;;; nl-jsregexp-compile.el --- Compile a pattern tree to closures  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Every node becomes a closure (lambda (I) ...) that matches at position I
;; and calls its continuation.  It returns t on success, nil on failure, or
;; `jump' to have the trampoline `nl-jsregexp--run' go on with the closure
;; and position left in the context.  Choice points live on an explicit
;; stack, and long chains and loops go through `jump', so the depth of Lisp
;; calls does not grow with the input.
;;
;; The context is a vector shared by the closures of one regexp:
;;   0 string   1 length     2 registers  3 stack   4 stack pointer
;;   5 jump closure          6 jump position        7 steps left
;;   8 extra of the choice point being resumed      9 end of the match
;; A stack entry is three slots: a closure, a position and an extra value;
;; or a register number and its old value; or nil, a barrier.

;;; Code:

(require 'nl-jsregexp-common)
(require 'nl-jsregexp-unicode)

(defconst nl-jsregexp-max-stack 600000
  "Largest number of choice points and saved registers kept at once.")

(defvar nl-jsregexp--x nil "Context vector of the regexp being compiled.")
(defvar nl-jsregexp--cu nil "Non-nil if compiling in Unicode mode.")
(defvar nl-jsregexp--cv nil "Non-nil if compiling with the v flag.")
(defvar nl-jsregexp--ci nil "Non-nil if compiling with the i flag.")
(defvar nl-jsregexp--cm nil "Non-nil if compiling with the m flag.")
(defvar nl-jsregexp--cs nil "Non-nil if compiling with the s flag.")
(defvar nl-jsregexp--chain 0 "Static call depth of the closure compiled last.")
(defvar nl-jsregexp--ncaps 0 "Number of capture groups.")
(defvar nl-jsregexp--nregs 0 "Number of registers allocated.")

;;; Matching time

(defun nl-jsregexp--push (x a b c)
  "Push the stack entry A B C on the stack of the context X."
  (let ((stack (aref x 3))
        (sp (aref x 4)))
    (when (>= sp (length stack))
      (when (>= sp (* 3 nl-jsregexp-max-stack))
        (signal 'nl-jsregexp-limit (list "backtracking stack full")))
      (let ((new (make-vector (* 2 (length stack)) nil))
            (k 0))
        (while (< k sp)
          (aset new k (aref stack k))
          (setq k (1+ k)))
        (setq stack new)
        (aset x 3 new)))
    (aset stack sp a)
    (aset stack (+ sp 1) b)
    (aset stack (+ sp 2) c)
    (aset x 4 (+ sp 3))))

(defun nl-jsregexp--set-reg (x index value)
  "Set register INDEX of X to VALUE, saving the old value if it may return."
  (let ((regs (aref x 2)))
    (when (> (aref x 4) 0)
      (nl-jsregexp--push x index (aref regs index) nil))
    (aset regs index value)))

(defun nl-jsregexp--spend (x n)
  "Take N steps from the budget of X."
  (when (< (aset x 7 (- (aref x 7) n)) 0)
    (signal 'nl-jsregexp-limit (list "step limit reached"))))

(defun nl-jsregexp--run (x k i base)
  "Run closure K at position I, backtracking no further than BASE in X."
  (let ((result nil)
        (running t)
        sp stack head)
    (while running
      (setq result (funcall k i))
      (cond
       ((eq result t) (setq running nil))
       ((eq result 'jump)
        (nl-jsregexp--spend x 1)
        (setq k (aref x 5)
              i (aref x 6)))
       (t
        (setq result nil)
        (while (and (not result) (> (setq sp (aref x 4)) base))
          (setq sp (- sp 3)
                stack (aref x 3)
                head (aref stack sp))
          (aset x 4 sp)
          (cond
           ((integerp head)
            (aset (aref x 2) head (aref stack (1+ sp))))
           (head
            (setq k head
                  i (aref stack (1+ sp))
                  result t)
            (aset x 8 (aref stack (+ sp 2))))))
        (if result
            (progn (setq result nil)
                   (nl-jsregexp--spend x 1))
          (setq running nil)))))
    result))

(defun nl-jsregexp--look-run (x body i positive)
  "Match the lookaround BODY at I in X.  Return non-nil if it matched.
If POSITIVE, keep the captures of the match but none of its choice points."
  (let ((base (aref x 4))
        matched)
    ;; A barrier: it makes every register write inside be saved.
    (nl-jsregexp--push x nil nil nil)
    (setq matched (nl-jsregexp--run x body i (+ base 3)))
    (let ((stack (aref x 3))
          (sp (aref x 4))
          (to base)
          (p (+ base 3)))
      (cond
       ((and matched positive)
        (when (> base 0)
          (while (< p sp)
            (when (integerp (aref stack p))
              (aset stack to (aref stack p))
              (aset stack (+ to 1) (aref stack (+ p 1)))
              (aset stack (+ to 2) nil)
              (setq to (+ to 3)))
            (setq p (+ p 3))))
        (aset x 4 to))
       (t
        (while (> sp base)
          (setq sp (- sp 3))
          (when (integerp (aref stack sp))
            (aset (aref x 2) (aref stack sp) (aref stack (1+ sp)))))
        (aset x 4 base))))
    matched))

;;; Characters and classes

(defun nl-jsregexp--width-at (s i len)
  "Return 2 if a surrogate pair of S starts at I, which is below LEN, else 1."
  (if (and (nl-jsregexp--high-surrogate-p (aref s i))
           (< (1+ i) len)
           (nl-jsregexp--low-surrogate-p (aref s (1+ i))))
      2
    1))

(defun nl-jsregexp--width-before (s i)
  "Return 2 if a surrogate pair of S ends at I, else 1."
  (if (and (> i 1)
           (nl-jsregexp--low-surrogate-p (aref s (1- i)))
           (nl-jsregexp--high-surrogate-p (aref s (- i 2))))
      2
    1))

(defun nl-jsregexp--stepper (test dir unicode x)
  "Return a function that matches one character for TEST from a position.
It returns the new position or nil.  DIR is 1 or -1, UNICODE says whether
a surrogate pair is one character, X is the context."
  (cond
   ((> dir 0)
    (if unicode
        (lambda (i)
          (let ((len (aref x 1))
                (s (aref x 0)))
            (and (< i len)
                 (let ((c (aref s i)))
                   (if (and (nl-jsregexp--high-surrogate-p c)
                            (< (1+ i) len)
                            (nl-jsregexp--low-surrogate-p (aref s (1+ i))))
                       (and (funcall test (nl-jsregexp--pair-value c (aref s (1+ i))))
                            (+ i 2))
                     (and (funcall test c) (1+ i)))))))
      (lambda (i)
        (and (< i (aref x 1))
             (funcall test (aref (aref x 0) i))
             (1+ i)))))
   (unicode
    (lambda (i)
      (and (> i 0)
           (let* ((s (aref x 0))
                  (c (aref s (1- i))))
             (if (and (> i 1)
                      (nl-jsregexp--low-surrogate-p c)
                      (nl-jsregexp--high-surrogate-p (aref s (- i 2))))
                 (and (funcall test (nl-jsregexp--pair-value (aref s (- i 2)) c))
                      (- i 2))
               (and (funcall test c) (1- i)))))))
   (t
    (lambda (i)
      (and (> i 0)
           (funcall test (aref (aref x 0) (1- i)))
           (1- i))))))

(defun nl-jsregexp--orbits ()
  "Return the case table of the current flags, or nil without the i flag."
  (and nl-jsregexp--ci
       (if nl-jsregexp--cu nl-jsregexp--unicode-orbits
         nl-jsregexp--legacy-orbits)))

(defun nl-jsregexp--in-orbit (test c orbits)
  "Non-nil if TEST holds for C or for a character of its case class in ORBITS."
  (or (funcall test c)
      (let ((d (gethash c orbits))
            found)
        (while (and d (not found) (not (eq d c)))
          (if (funcall test d)
              (setq found t)
            (setq d (gethash d orbits))))
        found)))

(defun nl-jsregexp--ranges-test (ranges)
  "Return a test for membership in the list RANGES of (LO . HI)."
  (let ((sorted (sort (copy-sequence ranges)
                      (lambda (a b) (< (car a) (car b)))))
        merged)
    (dolist (r sorted)
      (if (and merged (<= (car r) (1+ (cdr (car merged)))))
          (when (> (cdr r) (cdr (car merged)))
            (setcdr (car merged) (cdr r)))
        (push (cons (car r) (cdr r)) merged)))
    (let* ((n (length merged))
           (v (make-vector (* 2 n) 0))
           (k (* 2 n)))
      (dolist (r merged)
        (setq k (- k 2))
        (aset v k (car r))
        (aset v (1+ k) (cdr r)))
      (cond
       ((= n 0) (lambda (_c) nil))
       ((= n 1)
        (let ((lo (aref v 0))
              (hi (aref v 1)))
          (lambda (c) (and (>= c lo) (<= c hi)))))
       (t
        (lambda (c)
          (let ((low 0)
                (high (1- n))
                (found nil))
            (while (and (not found) (<= low high))
              (let* ((mid (ash (+ low high) -1))
                     (at (* 2 mid)))
                (cond ((< c (aref v at)) (setq high (1- mid)))
                      ((> c (aref v (1+ at))) (setq low (1+ mid)))
                      (t (setq found t)))))
            found)))))))

(defun nl-jsregexp--any-of (tests)
  "Return a test that holds if one of TESTS does."
  (if (cdr tests)
      (lambda (c)
        (let ((l tests)
              found)
          (while (and l (not found))
            (setq found (funcall (car l) c)
                  l (cdr l)))
          found))
    (car tests)))

(defun nl-jsregexp--class-test (class orbits)
  "Return a test for the characters of CLASS.
With ORBITS non-nil each leaf matches its characters' whole case classes,
which is what the v flag asks for; pass nil otherwise."
  (pcase (car class)
    ((or 'ranges 'gc 'str)
     (let ((test
            (pcase (car class)
              ('ranges (nl-jsregexp--ranges-test (cdr class)))
              ('gc (let ((cats (cdr class)))
                     (lambda (c)
                       (and (< c #x110000)
                            (memq (get-char-code-property c 'general-category) cats)
                            t))))
              ('str (let (ranges)
                      (dolist (s (cdr class))
                        (when (and s (null (cdr s)))
                          (push (cons (car s) (car s)) ranges)))
                      (nl-jsregexp--ranges-test ranges))))))
       (if orbits
           (lambda (c) (nl-jsregexp--in-orbit test c orbits))
         test)))
    ('not (let ((test (nl-jsregexp--class-test (nth 1 class) orbits)))
            (lambda (c) (not (funcall test c)))))
    ('or (let (ranges tests)
           ;; All plain ranges become one search.
           (dolist (part (delete-dups (copy-sequence (cdr class))))
             (if (eq (car part) 'ranges)
                 (setq ranges (append (cdr part) ranges))
               (push (nl-jsregexp--class-test part orbits) tests)))
           (when (or ranges (not tests))
             (push (nl-jsregexp--class-test (cons 'ranges ranges) orbits) tests))
           (nl-jsregexp--any-of tests)))
    ((or 'and 'diff)
     (let ((first (nl-jsregexp--class-test (nth 1 class) orbits))
           (rest (mapcar (lambda (p) (nl-jsregexp--class-test p orbits))
                         (nthcdr 2 class)))
           (want (eq (car class) 'and)))
       (lambda (c)
         (and (funcall first c)
              (let ((l rest)
                    (ok t))
                (while (and l ok)
                  (setq ok (eq want (and (funcall (car l) c) t))
                        l (cdr l)))
                ok)))))))

(defun nl-jsregexp--cached (test &optional table)
  "Return TEST with its answers for ASCII remembered in TABLE.
An entry of TABLE is nil while unknown, then t or 0."
  (let ((table (or table (make-vector 128 nil))))
    (lambda (c)
      (if (< c 128)
          (let ((v (aref table c)))
            (if v
                (eq v t)
              (aset table c (if (funcall test c) t 0))
              (eq (aref table c) t)))
        (funcall test c)))))

(defun nl-jsregexp--node-test (node)
  "Return the character test of NODE if it matches exactly one character."
  (cond
   ((integerp node)
    (let ((orbits (nl-jsregexp--orbits)))
      (if (and orbits (gethash node orbits))
          (let ((class (nl-jsregexp--case-class node orbits)))
            (lambda (c) (and (memq c class) t)))
        (lambda (c) (eq c node)))))
   ((eq (car node) 'any)
    (if nl-jsregexp--cs
        (lambda (_c) t)
      (lambda (c) (not (or (eq c 10) (eq c 13) (eq c #x2028) (eq c #x2029))))))
   ((eq (car node) 'set)
    (let* ((negate (nth 1 node))
           (orbits (nl-jsregexp--orbits))
           (inner (nl-jsregexp--class-test (nth 2 node) nil))
           (test (if orbits
                     (lambda (c) (nl-jsregexp--in-orbit inner c orbits))
                   inner)))
      (nl-jsregexp--cached
       (if negate (lambda (c) (not (funcall test c))) test))))
   ((and (eq (car node) 'vset)
         (not (nl-jsregexp--strings (nth 2 node))))
    (let ((test (nl-jsregexp--class-test (nth 2 node) (nl-jsregexp--orbits))))
      (nl-jsregexp--cached
       (if (nth 1 node) (lambda (c) (not (funcall test c))) test))))))

(defun nl-jsregexp--canonical (c orbits)
  "Return the smallest character of the case class of C in ORBITS."
  (if (not orbits)
      c
    (apply #'min (nl-jsregexp--case-class c orbits))))

(defun nl-jsregexp--strings (class)
  "Return the strings of the v class CLASS that are not one character long.
Under the i flag they are in canonical case."
  (let ((orbits (nl-jsregexp--orbits))
        result)
    (pcase (car class)
      ('str (dolist (s (cdr class))
              (unless (and s (null (cdr s)))
                (push (mapcar (lambda (c) (nl-jsregexp--canonical c orbits)) s)
                      result)))
            (setq result (delete-dups result)))
      ('or (dolist (part (cdr class))
             (dolist (s (nl-jsregexp--strings part))
               (push s result)))
           (setq result (delete-dups result)))
      ((or 'and 'diff)
       (let ((want (eq (car class) 'and)))
         (setq result (nl-jsregexp--strings (nth 1 class)))
         (dolist (part (nthcdr 2 class))
           (let ((other (make-hash-table :test 'equal))
                 keep)
             (dolist (s (nl-jsregexp--strings part))
               (puthash s t other))
             (dolist (s result)
               (when (eq want (gethash s other))
                 (push s keep)))
             (setq result (nreverse keep)))))))
    result))

(defun nl-jsregexp--expand-vset (node)
  "Rewrite the v class NODE that holds strings as alternatives."
  (when (nth 1 node)
    (signal 'nl-jsregexp-syntax-error
            (list "Negated character class may contain strings")))
  (let ((strings (sort (copy-sequence (nl-jsregexp--strings (nth 2 node)))
                       (lambda (a b) (> (length a) (length b)))))
        alternatives
        empty)
    (dolist (s strings)
      (if s
          (push (cons 'seq (copy-sequence s)) alternatives)
        (setq empty t)))
    ;; The single characters come after the longer strings.
    (push (list 'vset nil (nl-jsregexp--chars-only (nth 2 node))) alternatives)
    (when empty (push (list 'seq) alternatives))
    (cons 'alt (nreverse alternatives))))

(defun nl-jsregexp--chars-only (class)
  "Return the v class CLASS as far as single characters go."
  (pcase (car class)
    ((or 'ranges 'gc) class)
    ('str (let (ranges)
            (dolist (s (cdr class))
              (when (and s (null (cdr s)))
                (push (cons (car s) (car s)) ranges)))
            (cons 'ranges ranges)))
    (_ (cons (car class) (mapcar #'nl-jsregexp--chars-only (cdr class))))))

;;; Nodes

(defun nl-jsregexp--c-char (test next dir)
  "Compile one character matching TEST, then NEXT, in direction DIR."
  (let ((x nl-jsregexp--x))
    (setq nl-jsregexp--chain (1+ nl-jsregexp--chain))
    (if (and (> dir 0) (not nl-jsregexp--cu))
        (lambda (i)
          (and (< i (aref x 1))
               (funcall test (aref (aref x 0) i))
               (funcall next (1+ i))))
      (let ((step (nl-jsregexp--stepper test dir nl-jsregexp--cu x)))
        (lambda (i)
          (let ((j (funcall step i)))
            (and j (funcall next j))))))))

(defun nl-jsregexp--c-literal (c next dir)
  "Compile the literal character C, then NEXT, in direction DIR."
  (let ((orbits (nl-jsregexp--orbits))
        (x nl-jsregexp--x))
    (if (or (> c #xffff)
            (nl-jsregexp--high-surrogate-p c)
            (nl-jsregexp--low-surrogate-p c)
            (and orbits (gethash c orbits))
            (< dir 0))
        (nl-jsregexp--c-char (nl-jsregexp--node-test c) next dir)
      (setq nl-jsregexp--chain (1+ nl-jsregexp--chain))
      (lambda (i)
        (and (< i (aref x 1))
             (eq (aref (aref x 0) i) c)
             (funcall next (1+ i)))))))

(defun nl-jsregexp--c-string (chars next)
  "Compile the run of literal CHARS, forwards, then NEXT."
  (let* ((x nl-jsregexp--x)
         (v (vconcat chars))
         (n (length v)))
    (setq nl-jsregexp--chain (1+ nl-jsregexp--chain))
    (lambda (i)
      (and (<= (+ i n) (aref x 1))
           (let ((s (aref x 0))
                 (k 0))
             (while (and (< k n) (eq (aref s (+ i k)) (aref v k)))
               (setq k (1+ k)))
             (when (> k 16) (nl-jsregexp--spend x (ash k -4)))
             (= k n))
           (funcall next (+ i n))))))

(defun nl-jsregexp--c-pair (hi lo next dir)
  "Compile the code units HI LO of one character, then NEXT, in direction DIR.
They also match the whole character in a string that holds it as one."
  (let ((x nl-jsregexp--x)
        (whole (nl-jsregexp--pair-value hi lo)))
    (setq nl-jsregexp--chain (1+ nl-jsregexp--chain))
    (if (> dir 0)
        (lambda (i)
          (let ((s (aref x 0))
                (len (aref x 1)))
            (cond
             ((and (< (1+ i) len) (eq (aref s i) hi) (eq (aref s (1+ i)) lo))
              (funcall next (+ i 2)))
             ((and (< i len) (eq (aref s i) whole))
              (funcall next (1+ i))))))
      (lambda (i)
        (let ((s (aref x 0)))
          (cond
           ((and (> i 1) (eq (aref s (1- i)) lo) (eq (aref s (- i 2)) hi))
            (funcall next (- i 2)))
           ((and (> i 0) (eq (aref s (1- i)) whole))
            (funcall next (1- i)))))))))

(defun nl-jsregexp--c-jump (next)
  "Return a closure that reaches NEXT through the trampoline."
  (let ((x nl-jsregexp--x))
    (setq nl-jsregexp--chain 1)
    (lambda (i)
      (aset x 5 next)
      (aset x 6 i)
      'jump)))

(defun nl-jsregexp--plain-literal-p (node)
  "Non-nil if NODE is a literal that one code unit of the string must equal."
  (and (integerp node)
       (< node #x10000)
       (not (nl-jsregexp--high-surrogate-p node))
       (not (nl-jsregexp--low-surrogate-p node))
       (not (and nl-jsregexp--ci (gethash node (nl-jsregexp--orbits))))))

(defun nl-jsregexp--c-seq (nodes next dir follow)
  "Compile the sequence NODES, then NEXT, in direction DIR.
FOLLOW is the character NEXT starts with, or nil."
  (unless nl-jsregexp--cu
    ;; Join the two code units of a character written as one.
    (let (out)
      (while nodes
        (let ((a (car nodes))
              (b (nth 1 nodes)))
          (if (and (integerp a) (nl-jsregexp--high-surrogate-p a)
                   (integerp b) (nl-jsregexp--low-surrogate-p b))
              (progn (push (list 'pair a b) out)
                     (setq nodes (cddr nodes)))
            (push a out)
            (setq nodes (cdr nodes)))))
      (setq nodes (nreverse out))))
  (let ((list (if (> dir 0) (reverse nodes) nodes))
        (k next))
    (while list
      (when (>= nl-jsregexp--chain 24)
        (setq k (nl-jsregexp--c-jump k)))
      (let ((node (car list)))
        (if (and (> dir 0)
                 (nl-jsregexp--plain-literal-p node)
                 (cdr list)
                 (nl-jsregexp--plain-literal-p (nth 1 list)))
            (let (chars)
              (while (and list (nl-jsregexp--plain-literal-p (car list)))
                (push (car list) chars)
                (setq list (cdr list)))
              (setq follow (car chars)
                    k (nl-jsregexp--c-string chars k)))
          (setq k (nl-jsregexp--c-node node k dir follow)
                follow (and (> dir 0) (nl-jsregexp--plain-literal-p node) node)
                list (cdr list)))))
    k))

(defun nl-jsregexp--head (node)
  "Return what a forward match of NODE must start with, or nil if unknown.
It is a code unit or a test of a character."
  (let ((nodes (nl-jsregexp--first-nodes node)))
    (cond
     ((not nodes) nil)
     ((and (null (cdr nodes)) (nl-jsregexp--plain-literal-p (car nodes)))
      (car nodes))
     ((and (not nl-jsregexp--cu) (< (length nodes) 4))
      (nl-jsregexp--cached
       (nl-jsregexp--any-of (mapcar #'nl-jsregexp--node-test nodes)))))))

(defun nl-jsregexp--c-alt (alternatives next dir follow)
  "Compile the ALTERNATIVES, each followed by NEXT, in direction DIR.
FOLLOW is the character NEXT starts with, or nil."
  (let* ((x nl-jsregexp--x)
         (n (length alternatives))
         (closures (make-vector n nil))
         ;; What an alternative must start with, if that is known: a code
         ;; unit, or a test of one.
         (heads (make-vector n nil))
         (depth 0)
         (chain nl-jsregexp--chain)
         (k 0))
    (dolist (alternative alternatives)
      (setq nl-jsregexp--chain chain)
      (aset closures k (nl-jsregexp--c-node alternative next dir follow))
      (setq depth (max depth nl-jsregexp--chain))
      (when (> dir 0)
        (aset heads k (nl-jsregexp--head alternative)))
      (setq k (1+ k)))
    (setq nl-jsregexp--chain (1+ depth))
    (letrec ((viable
              (lambda (from i)
                (let ((c (and (< i (aref x 1)) (aref (aref x 0) i)))
                      (begin from)
                      head)
                  (while (and (< from n)
                              (setq head (aref heads from))
                              (not (if (integerp head)
                                       (eq head c)
                                     ;; A whole astral character starts
                                     ;; two code units.
                                     (and c (or (> c #xffff) (funcall head c))))))
                    (setq from (1+ from)))
                  (when (> (- from begin) 16)
                    (nl-jsregexp--spend x (ash (- from begin) -4)))
                  (and (< from n) from))))
             (start
              (lambda (from i)
                (let ((other (funcall viable (1+ from) i)))
                  (when other (nl-jsregexp--push x retry i other))
                  (funcall (aref closures from) i))))
             (retry (lambda (i) (funcall start (aref x 8) i))))
      (lambda (i)
        (let ((first (funcall viable 0 i)))
          (and first (funcall start first i)))))))

(defun nl-jsregexp--c-single (test next dir min max greedy follow)
  "Compile a repetition of one character matching TEST, then NEXT.
DIR, MIN, MAX and GREEDY are the direction and the bounds.  FOLLOW is the
character NEXT starts with, if that is known and DIR is 1."
  (let* ((x nl-jsregexp--x)
         (unicode nl-jsregexp--cu)
         (table (make-vector 128 nil))
         (test (nl-jsregexp--cached test table))
         (step (nl-jsregexp--stepper test dir unicode x))
         (back (cond ((and unicode (> dir 0))
                      (lambda (j) (- j (nl-jsregexp--width-before (aref x 0) j))))
                     (unicode
                      (lambda (j) (+ j (nl-jsregexp--width-at (aref x 0) j (aref x 1)))))
                     ((> dir 0) #'1-)
                     (t #'1+)))
         (fast (and (> dir 0) (not unicode))))
    (setq nl-jsregexp--chain (1+ nl-jsregexp--chain))
    (if greedy
        (let (give-back retry)
          ;; Offer the positions from J back to LOW to the continuation.
          (setq give-back
                (lambda (j low)
                  (when follow
                    (let ((s (aref x 0))
                          (len (aref x 1)))
                      (while (and j (not (and (< j len) (eq (aref s j) follow))))
                        (setq j (and (/= j low) (funcall back j))))))
                  (when j
                    (unless (= j low)
                      (nl-jsregexp--push x retry j low))
                    (funcall next j))))
          (setq retry (lambda (j)
                        (funcall give-back (funcall back j) (aref x 8))))
          (lambda (i)
            (let ((j i)
                  (n 0)
                  (low nil)
                  k)
              (if fast
                  (let* ((s (aref x 0))
                         (limit (if (< max (- (aref x 1) i)) (+ i max) (aref x 1)))
                         c v)
                    (while (and (< j limit)
                                (progn
                                  (setq c (aref s j)
                                        v (and (< c 128) (aref table c)))
                                  (if v (eq v t) (funcall test c))))
                      (setq j (1+ j)))
                    (setq n (- j i))
                    (when (>= n min) (setq low (+ i min))))
                (when (= min 0) (setq low i))
                (while (and (< n max) (setq k (funcall step j)))
                  (setq j k
                        n (1+ n))
                  (when (= n min) (setq low j))))
              (when (> n 16) (nl-jsregexp--spend x (ash n -4)))
              (and low (funcall give-back j low)))))
      (let (retry)
        (setq retry
              (lambda (j)
                (let ((n (aref x 8))
                      (k nil))
                  (and (< n max)
                       (setq k (funcall step j))
                       (progn (nl-jsregexp--push x retry k (1+ n))
                              (funcall next k))))))
        (lambda (i)
          (let ((j i)
                (n 0))
            (while (and j (< n min))
              (setq j (funcall step j)
                    n (1+ n)))
            (when (> n 16) (nl-jsregexp--spend x (ash n -4)))
            (and j
                 (progn (nl-jsregexp--push x retry j n)
                        (funcall next j)))))))))

(defun nl-jsregexp--c-clear (first end)
  "Return a function that forgets the groups from FIRST below END, or nil."
  (when (< first end)
    (let ((x nl-jsregexp--x)
          (low (* 2 first))
          (high (* 2 end)))
      (lambda ()
        (let ((k low)
              (regs (aref x 2)))
          (when (> (- high low) 32)
            (nl-jsregexp--spend x (ash (- high low) -5)))
          (while (< k high)
            (when (aref regs k)
              (nl-jsregexp--set-reg x k nil))
            (setq k (1+ k))))))))

(defun nl-jsregexp--c-optional (atom next dir greedy first end)
  "Compile ATOM at most once, then NEXT.
DIR, GREEDY, FIRST and END are as in the tree."
  (let* ((x nl-jsregexp--x)
         (register nl-jsregexp--nregs)
         (clear (nl-jsregexp--c-clear first end))
         (tail (progn
                 (setq nl-jsregexp--nregs (1+ register)
                       nl-jsregexp--chain (1+ nl-jsregexp--chain))
                 (lambda (i)
                   (and (/= i (aref (aref x 2) register))
                        (funcall next i)))))
         (body (nl-jsregexp--c-node atom tail dir nil))
         (enter (lambda (i)
                  (nl-jsregexp--set-reg x register i)
                  (when clear (funcall clear))
                  (funcall body i))))
    (setq nl-jsregexp--chain (+ nl-jsregexp--chain 2))
    (if greedy
        (lambda (i)
          (nl-jsregexp--push x next i nil)
          (funcall enter i))
      (lambda (i)
        (nl-jsregexp--push x enter i nil)
        (funcall next i)))))

(defun nl-jsregexp--c-loop (atom next dir min max greedy first end)
  "Compile the general repetition of ATOM, then NEXT.
DIR, MIN, MAX, GREEDY, FIRST and END are as in the tree."
  (let* ((x nl-jsregexp--x)
         (count nl-jsregexp--nregs)
         (start (1+ count))
         (clear (nl-jsregexp--c-clear first end))
         (chain nl-jsregexp--chain)
         ;; An unbounded repetition of what cannot be empty needs neither
         ;; the counter nor the test for an empty iteration.
         (star (and (= min 0) (>= max #x7fffffff)
                    (nl-jsregexp--first-nodes atom)))
         head iterate tail body)
    (setq nl-jsregexp--nregs (+ count 2))
    (setq tail
          (if star
              (lambda (i)
                (aset x 5 head)
                (aset x 6 i)
                'jump)
            (lambda (i)
              (let* ((regs (aref x 2))
                     (n (aref regs count)))
                (unless (and (>= n min) (= i (aref regs start)))
                  (nl-jsregexp--set-reg x count (1+ n))
                  (aset x 5 head)
                  (aset x 6 i)
                  'jump)))))
    (setq nl-jsregexp--chain 1)
    (setq body (nl-jsregexp--c-node atom tail dir nil))
    (setq iterate (if star
                      (if clear
                          (lambda (i)
                            (funcall clear)
                            (funcall body i))
                        body)
                    (lambda (i)
                      (nl-jsregexp--set-reg x start i)
                      (when clear (funcall clear))
                      (funcall body i))))
    (setq head
          (cond
           ((not star)
            (lambda (i)
              (let ((n (aref (aref x 2) count)))
                (cond
                 ((< n min) (funcall iterate i))
                 ((>= n max) (funcall next i))
                 (greedy (nl-jsregexp--push x next i nil)
                         (funcall iterate i))
                 (t (nl-jsregexp--push x iterate i nil)
                    (funcall next i))))))
           (greedy (lambda (i)
                     (nl-jsregexp--push x next i nil)
                     (funcall iterate i)))
           (t (lambda (i)
                (nl-jsregexp--push x iterate i nil)
                (funcall next i)))))
    (setq nl-jsregexp--chain (+ (max chain nl-jsregexp--chain) 3))
    (if star
        head
      (lambda (i)
        (nl-jsregexp--set-reg x count 0)
        (funcall head i)))))

(defun nl-jsregexp--c-rep (node next dir follow)
  "Compile the repetition NODE, then NEXT, in direction DIR.
FOLLOW is the character NEXT starts with, or nil."
  (let ((atom (nth 1 node))
        (min (nth 2 node))
        (max (nth 3 node))
        (greedy (nth 4 node))
        (first (nth 5 node))
        (end (nth 6 node))
        test)
    (cond
     ((= max 0) next)
     ((setq test (nl-jsregexp--node-test atom))
      (nl-jsregexp--c-single test next dir min max greedy follow))
     ((and (= min 0) (= max 1))
      (nl-jsregexp--c-optional atom next dir greedy first end))
     (t (nl-jsregexp--c-loop atom next dir min max greedy first end)))))

(defun nl-jsregexp--c-cap (index body next dir follow)
  "Compile the capture group INDEX around BODY, then NEXT, in direction DIR."
  (let* ((x nl-jsregexp--x)
         (begin (+ (* 2 (1+ nl-jsregexp--ncaps)) (1- index)))
         (low (* 2 index))
         (high (1+ low))
         (close (progn
                  (setq nl-jsregexp--chain (1+ nl-jsregexp--chain))
                  (if (> dir 0)
                      (lambda (i)
                        (nl-jsregexp--set-reg x low (aref (aref x 2) begin))
                        (nl-jsregexp--set-reg x high i)
                        (funcall next i))
                    (lambda (i)
                      (nl-jsregexp--set-reg x low i)
                      (nl-jsregexp--set-reg x high (aref (aref x 2) begin))
                      (funcall next i)))))
         (inner (nl-jsregexp--c-node body close dir follow)))
    (setq nl-jsregexp--chain (1+ nl-jsregexp--chain))
    (lambda (i)
      (nl-jsregexp--set-reg x begin i)
      (funcall inner i))))

(defun nl-jsregexp--c-ref (indices next dir)
  "Compile a back reference to one of INDICES, then NEXT, in direction DIR."
  (let ((x nl-jsregexp--x)
        (orbits (nl-jsregexp--orbits))
        (unicode nl-jsregexp--cu))
    (setq nl-jsregexp--chain (1+ nl-jsregexp--chain))
    (lambda (i)
      (let ((regs (aref x 2))
            (l indices)
            from to)
        (while (and l (not from))
          (setq from (aref regs (* 2 (car l))))
          (when from (setq to (aref regs (1+ (* 2 (car l))))))
          (setq l (cdr l)))
        (if (not from)
            (funcall next i)
          (let* ((s (aref x 0))
                 (len (aref x 1))
                 (n (- to from))
                 (at (if (> dir 0) i (- i n)))
                 (ok (and (>= at 0) (<= (+ at n) len)))
                 (k 0))
            (when (and ok (> n 16)) (nl-jsregexp--spend x (ash n -4)))
            (while (and ok (< k n))
              (let ((a (aref s (+ from k)))
                    (b (aref s (+ at k)))
                    (w 1))
                (when unicode
                  (when (and (= (nl-jsregexp--width-at s (+ from k) to) 2)
                             (= (nl-jsregexp--width-at s (+ at k) (+ at n)) 2))
                    (setq a (nl-jsregexp--pair-value a (aref s (+ from k 1)))
                          b (nl-jsregexp--pair-value b (aref s (+ at k 1)))
                          w 2)))
                (setq ok (or (eq a b)
                             (and orbits (memq b (nl-jsregexp--case-class a orbits))
                                  t))
                      k (+ k w))))
            ;; A match may not end inside a surrogate pair.
            (when (and ok unicode (> n 0))
              (let ((edge (if (> dir 0) (+ at n) at)))
                (when (and (> edge 0) (< edge len)
                           (= (nl-jsregexp--width-before s (1+ edge)) 2))
                  (setq ok nil))))
            (and ok (funcall next (if (> dir 0) (+ at n) at)))))))))

(defun nl-jsregexp--line-terminator-p (c)
  "Non-nil if C ends a line."
  (or (eq c 10) (eq c 13) (eq c #x2028) (eq c #x2029)))

(defun nl-jsregexp--c-node (node next dir follow)
  "Compile NODE, then NEXT, matching in direction DIR.
FOLLOW is the character NEXT starts with, or nil."
  (let ((x nl-jsregexp--x))
    (if (integerp node)
        (nl-jsregexp--c-literal node next dir)
      (pcase (car node)
        ('seq (nl-jsregexp--c-seq (cdr node) next dir follow))
        ('alt (nl-jsregexp--c-alt (cdr node) next dir follow))
        ('pair (nl-jsregexp--c-pair (nth 1 node) (nth 2 node) next dir))
        ((or 'any 'set) (nl-jsregexp--c-char (nl-jsregexp--node-test node) next dir))
        ('vset (let ((test (nl-jsregexp--node-test node)))
                 (if test
                     (nl-jsregexp--c-char test next dir)
                   (nl-jsregexp--c-node (nl-jsregexp--expand-vset node)
                                        next dir follow))))
        ('cap (nl-jsregexp--c-cap (nth 1 node) (nth 2 node) next dir follow))
        ('rep (nl-jsregexp--c-rep node next dir follow))
        ('ref (nl-jsregexp--c-ref (nth 1 node) next dir))
        ('bol (setq nl-jsregexp--chain (1+ nl-jsregexp--chain))
              (if nl-jsregexp--cm
                  (lambda (i)
                    (and (or (= i 0)
                             (nl-jsregexp--line-terminator-p (aref (aref x 0) (1- i))))
                         (funcall next i)))
                (lambda (i) (and (= i 0) (funcall next i)))))
        ('eol (setq nl-jsregexp--chain (1+ nl-jsregexp--chain))
              (if nl-jsregexp--cm
                  (lambda (i)
                    (and (or (= i (aref x 1))
                             (nl-jsregexp--line-terminator-p (aref (aref x 0) i)))
                         (funcall next i)))
                (lambda (i) (and (= i (aref x 1)) (funcall next i)))))
        ('wb (let ((negate (nth 1 node))
                   (word (nl-jsregexp--cached
                          (nl-jsregexp--ranges-test
                           (cdr (if (and nl-jsregexp--cu nl-jsregexp--ci)
                                    '(ranges (48 . 57) (65 . 90) (95 . 95)
                                             (97 . 122) (383 . 383) (8490 . 8490))
                                  '(ranges (48 . 57) (65 . 90) (95 . 95)
                                           (97 . 122))))))))
               (setq nl-jsregexp--chain (1+ nl-jsregexp--chain))
               (lambda (i)
                 (let* ((s (aref x 0))
                        (a (and (> i 0) (funcall word (aref s (1- i)))))
                        (b (and (< i (aref x 1)) (funcall word (aref s i)))))
                   (and (eq (eq (not a) (not b)) negate)
                        (funcall next i))))))
        ('look
         (let* ((behind (nth 1 node))
                (negate (nth 2 node))
                (chain nl-jsregexp--chain)
                (body (progn
                        (setq nl-jsregexp--chain 0)
                        (nl-jsregexp--c-node (nth 3 node) (lambda (_i) t)
                                             (if behind -1 1) nil))))
           (setq nl-jsregexp--chain (+ (max chain nl-jsregexp--chain) 1))
           (if negate
               (lambda (i)
                 (and (not (nl-jsregexp--look-run x body i nil))
                      (funcall next i)))
             (lambda (i)
               (and (nl-jsregexp--look-run x body i t)
                    (funcall next i))))))))))

;;; Fast paths

(defun nl-jsregexp--word-node-p (node)
  "Non-nil if NODE is sure to match only ASCII word characters."
  (cond
   ((integerp node) (and (< node 128) (nl-jsregexp--word-char-p node)))
   ((and (eq (car-safe node) 'set) (not (nth 1 node)))
    (let ((ok t))
      (dolist (part (if (eq (car (nth 2 node)) 'or)
                        (cdr (nth 2 node))
                      (list (nth 2 node))))
        (if (eq (car part) 'ranges)
            (dolist (r (cdr part))
              (let ((c (car r)))
                (while (and ok (<= c (cdr r)))
                  (setq ok (and (< c 128) (nl-jsregexp--word-char-p c))
                        c (1+ c)))))
          (setq ok nil)))
      ok))))

(defun nl-jsregexp--word-char-p (c)
  "Non-nil if the ASCII character C is a word character of \\w."
  (or (and (>= c ?a) (<= c ?z)) (and (>= c ?A) (<= c ?Z))
      (and (>= c ?0) (<= c ?9)) (eq c ?_)))

(defun nl-jsregexp--first-nodes (node)
  "Return the one-character nodes a match of NODE can start with.
Return nil if that is not known or a match can be empty."
  (cond
   ((integerp node) (list node))
   (t
    (pcase (car node)
      ('set (list node))
      ('cap (nl-jsregexp--first-nodes (nth 2 node)))
      ('rep (and (> (nth 2 node) 0) (nl-jsregexp--first-nodes (nth 1 node))))
      ('seq (let ((l (cdr node)))
              (while (and l (memq (car-safe (car l)) '(bol eol wb look)))
                (setq l (cdr l)))
              (and l (nl-jsregexp--first-nodes (car l)))))
      ('alt (let ((l (cdr node))
                  (all nil)
                  (ok t))
              (while (and l ok)
                (let ((f (nl-jsregexp--first-nodes (car l))))
                  (if f
                      (setq all (append f all))
                    (setq ok nil)))
                (setq l (cdr l)))
              (and ok all)))))))

(defun nl-jsregexp--prefix (tree)
  "Return the literal string every match of TREE starts with, or nil."
  (let ((l (and (eq (car-safe tree) 'seq) (cdr tree)))
        chars)
    (while (and l (nl-jsregexp--plain-literal-p (car l)))
      (push (car l) chars)
      (setq l (cdr l)))
    (and chars (concat (nreverse chars)))))

(defun nl-jsregexp--build (tree ncaps flags x)
  "Compile TREE with NCAPS capture groups under FLAGS for the context X.
Return (MAIN REGISTERS PREFIX FIRST ANCHORED)."
  (let* ((nl-jsregexp--x x)
         (nl-jsregexp--cv (and (memq ?v flags) t))
         (nl-jsregexp--cu (and (or (memq ?u flags) (memq ?v flags)) t))
         (nl-jsregexp--ci (and (memq ?i flags) t))
         (nl-jsregexp--cm (and (memq ?m flags) t))
         (nl-jsregexp--cs (and (memq ?s flags) t))
         (nl-jsregexp--ncaps ncaps)
         (nl-jsregexp--nregs (+ (* 2 (1+ ncaps)) ncaps))
         (nl-jsregexp--chain 0)
         (success (lambda (i) (aset x 9 i) t))
         (main (nl-jsregexp--c-node tree success 1 nil))
         (prefix (nl-jsregexp--prefix tree))
         (nodes (and (not prefix) (nl-jsregexp--first-nodes tree)))
         (first nil)
         (anchored (and (not nl-jsregexp--cm)
                        (eq (car-safe tree) 'seq)
                        (eq (car-safe (nth 1 tree)) 'bol))))
    (when (and nodes (< (length nodes) 12))
      (let ((table (make-vector 128 nil))
            (boundary
             ;; A leading \b before word characters: the search can skip
             ;; positions that follow a word character.
             (and (eq (car-safe tree) 'seq)
                  (equal (nth 1 tree) '(wb nil))
                  (not nl-jsregexp--ci)
                  (not (memq nil (mapcar #'nl-jsregexp--word-node-p nodes))))))
        (setq first (vector (nl-jsregexp--cached
                             (nl-jsregexp--any-of
                              (mapcar #'nl-jsregexp--node-test nodes))
                             table)
                            table boundary))))
    (list main nl-jsregexp--nregs prefix first anchored)))

(provide 'nl-jsregexp-compile)
;;; nl-jsregexp-compile.el ends here
