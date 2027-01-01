;;; nl-js-unit.el --- Tiering and the cache of translated programs -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Where the engine does not byte-compile everything (NeLisp), a program
;; chunk is the unit of two decisions.
;;
;; Tier: a small chunk whose source promises many loop turns or calls is
;; byte-compiled as a whole before it runs; the others are evaluated.  The
;; whole chunk is the unit because its closures share variables.
;;
;; Cache: a program that was slow to prepare or busy is handed, after it
;; ran, to a separate low-priority process (GNU Emacs when installed, else
;; this runtime), which translates and compiles it and writes the file that
;; the next load takes.  The loading process writes only the source text.
;; Global cells are uninterned symbols of one realm; they are tied to the
;; cells of the loading realm.  A file is used only when it is private to
;; the user and its hash fits.

;;; Code:

(require 'nl-js-cache)
(require 'nl-js-rt)
(require 'nl-js-parse)
(require 'nl-js-early)
(require 'nl-js-gen)
(require 'nl-js-flat)

(defvar nl-js-byte-compile)

(defvar nl-js-tier-threshold
  (let ((v (getenv "NL_JS_TIER")))
    (cond ((null v) 100000)
          ((member v '("off" "0" "")) nil)
          (t (string-to-number v))))
  "Expected loop turns and calls from which a program is byte-compiled.
It matters only while `nl-js-byte-compile' is nil.  1 compiles every
program that can be; nil compiles none.")

(defvar nl-js-tier-budget 8.0
  "Most seconds that compiling one program may be expected to take.")

(defvar nl-js-tier-seconds-per-cons 0.0004
  "Measured time of the NeLisp byte compiler for each cons of a form.")

(defvar nl-js-program-cache
  (not (equal (getenv "NL_JS_PROGRAM_CACHE") "0"))
  "Non-nil to keep translated programs in `nl-js-cache-directory'.")

(defvar nl-js-program-cache-limit (* 64 1024 1024)
  "Most bytes the kept programs may take; the oldest are removed.")

(defvar nl-js-program-cache-min-seconds 0.5
  "A program that was faster than this to prepare, and idle, is not kept.")

(defvar nl-js-background-compile
  (let ((v (getenv "NL_JS_BACKGROUND")))
    (if v (equal v "1") (not noninteractive)))
  "Non-nil to build the cache of programs in a child process.
Without it nothing is added to the cache.")

(defvar nl-js-background-program
  (let ((v (getenv "NL_JS_CHILD")))
    (and v (not (equal v "")) v))
  "The Lisp the child runs, or nil: the running Emacs, or for NeLisp GNU Emacs.")

(defvar nl-js-background-engine t
  "Non-nil if the child also compiles the engine when it is missing.")

(defvar nl-js--spawn t "Nil to leave jobs without starting a child, for tests.")

(defvar nl-js-tier-failures 0
  "How many times the byte compiler failed on a program.")

(defvar nl-js--tier-reason nil "Why the compiler last failed, or nil.")
(defvar byte-compile-log-warning-function)
(defvar nl-js--tier-logged nil "Non-nil once a compiler failure was reported.")
(defvar nl-js--pending-programs nil "Jobs for the child, newest first.")
(defvar nl-js--engine-key nil "Cons of the engine's key, computed once.")
(defvar byte-compile-warnings)
(defvar byte-compile-cond-use-jump-table)

;;;; Tier

(defun nl-js--literal-bound (test)
  "The number TEST compares against, or nil."
  (and (eq (car-safe test) 'bin)
       (member (cadr test) '("<" "<=" ">" ">=" "!=" "!=="))
       (let ((a (nth 2 test)) (b (nth 3 test)))
         (cond ((eq (car-safe b) 'num) (abs (cadr b)))
               ((eq (car-safe a) 'num) (abs (cadr a)))))))

(defun nl-js--expected-turns (tree)
  "A cheap guess of the loop turns and calls of the parsed TREE."
  (let ((total 1)
        (rest (list (cons 1 tree))))
    (while (and rest (< total 1000000000))
      (let* ((item (pop rest))
             (times (car item))
             (x (cdr item)))
        (when (consp x)
          (let ((head (car x)) inner)
            (cond
             ((memq head '(for while dowhile forof forin))
              (let ((bound (or (and (memq head '(for while dowhile))
                                    (nl-js--literal-bound
                                     (nth (if (eq head 'while) 1 2) x)))
                               1000)))
                (setq inner (min 1000000000 (* times (max 1 bound)))
                      total (+ total inner))))
             ;; A named function that names itself recurses.
             ((and (eq head :params)
                   (stringp (plist-get x :name))
                   (nl-js--calls-p (plist-get x :body) (plist-get x :name)))
              (setq total (+ total 100000))))
            (let ((tail x))
              (while (consp tail)
                (when (consp (car tail))
                  (push (cons (or inner times) (car tail)) rest))
                (setq tail (cdr tail))))))))
    total))

(defun nl-js--calls-p (tree name)
  "Non-nil when TREE calls the identifier NAME."
  (let ((rest (list tree)) x found)
    (while (and rest (not found))
      (setq x (pop rest))
      (when (consp x)
        (if (and (eq (car x) 'call)
                 (eq (car-safe (cadr x)) 'id)
                 (equal (cadr (cadr x)) name))
            (setq found t)
          (while (consp x)
            (when (consp (car x)) (push (car x) rest))
            (setq x (cdr x))))))
    found))

(defun nl-js--tier-compile (form)
  "FORM byte-compiled, or nil.  A failure is reported once."
  (and (fboundp 'byte-compile)
       (require 'bytecomp nil t)
       (let ((f (condition-case err
                    (let ((byte-compile-warnings nil)
                          (inhibit-message t)
                          (lexical-binding t)
                          ;; A jump table is a hash table, which would not
                          ;; be written into the cache.
                          (byte-compile-cond-use-jump-table nil)
                          (byte-compile-log-warning-function
                           (lambda (text &rest level)
                             (when (memq :error level)
                               (setq nl-js--tier-reason text)))))
                      (byte-compile (copy-tree form)))
                  (error (nl-js--tier-log err) nil))))
         (cond ((not (functionp f)) (nl-js--tier-log 'no-function) nil)
               ((nl-js--wide-stack-p f) (nl-js--tier-log 'stack-set2) nil)
               (t f)))))

(defun nl-js--wide-stack-p (object)
  "Non-nil when the byte code in OBJECT uses `byte-stack-set2'.
NeLisp has no such instruction; a function with over 255 locals needs it."
  (cond
   ((byte-code-function-p object)
    (let* ((code (aref object 1))
           (end (if (stringp code) (length code) 0))
           (i 0) op found)
      (while (and (< i end) (not found))
        (setq op (aref code i)
              found (= op 179)
              i (+ i (cond ((< op 48) (pcase (logand op 7) (6 2) (7 3) (_ 1)))
                           ((memq op '(49 50 129 130 131 132 133 134)) 3)
                           ((memq op '(175 176 177 178 182)) 2)
                           (t 1)))))
      (or found (nl-js--wide-stack-p (aref object 2)))))
   ((vectorp object)
    (let ((i (length object)) found)
      (while (and (> i 0) (not found))
        (setq i (1- i)
              found (nl-js--wide-stack-p (aref object i))))
      found))
   ((consp object)
    (or (nl-js--wide-stack-p (car object))
        (nl-js--wide-stack-p (cdr object))))))

(defun nl-js--tier-log (what)
  (setq nl-js-tier-failures (1+ nl-js-tier-failures))
  (unless (stringp nl-js--tier-reason)
    (setq nl-js--tier-reason (format "%S" what)))
  (unless nl-js--tier-logged
    (setq nl-js--tier-logged t)
    (message "nl-js: a program stays evaluated, the compiler failed: %S" what)))

(defun nl-js--tier-fits-p (form)
  "Non-nil when FORM can be compiled within `nl-js-tier-budget'."
  (let ((left (truncate (/ nl-js-tier-budget nl-js-tier-seconds-per-cons)))
        (rest (list form))
        x)
    (while (and rest (>= left 0))
      (setq x (pop rest))
      (while (and (consp x) (>= left 0))
        (setq left (1- left))
        (when (consp (car x)) (push (car x) rest))
        (setq x (cdr x))))
    (>= left 0)))

;;;; Objects that can be written and read

(defun nl-js--map-symbols (object fn)
  "Replace each symbol S inside OBJECT by (FN S), in place.
Signal an error for an object that cannot be read back."
  (let ((seen (make-hash-table :test 'eq))
        (rest (list object))
        x i a)
    (while rest
      (setq x (pop rest))
      (unless (gethash x seen)
        (puthash x t seen)
        (cond
         ((consp x)
          (setq a (car x))
          (cond ((symbolp a) (setcar x (funcall fn a)))
                ((not (or (stringp a) (numberp a))) (push a rest)))
          (setq a (cdr x))
          (cond ((null a))
                ((symbolp a) (setcdr x (funcall fn a)))
                ((not (or (stringp a) (numberp a))) (push a rest))))
         ((or (vectorp x) (byte-code-function-p x))
          (setq i (if (vectorp x) (length x) 3))
          (while (> i 0)
            (setq i (1- i)
                  a (aref x i))
            (cond ((symbolp a) (when (vectorp x) (aset x i (funcall fn a))))
                  ((not (or (stringp a) (numberp a))) (push a rest)))))
         ((or (symbolp x) (stringp x) (numberp x)))
         (t (error "nl-js: unprintable object")))))))

;;;; Files

(defun nl-js--program-key (source module)
  (let ((engine (cdr (or nl-js--engine-key
                         (setq nl-js--engine-key (cons t (nl-js-cache-key)))))))
    (and engine
         (secure-hash 'sha256 (concat engine "\0" (if module "module" "script")
                                      "\0" source)))))

(defun nl-js--program-file (key kind)
  (concat (file-name-as-directory nl-js-cache-directory) "program-" key "." kind))

(defun nl-js--program-read (file key)
  "The object kept in FILE for KEY, or nil."
  (condition-case nil
      (and (nl-js-cache--private-p file)
           (with-temp-buffer
             (let ((coding-system-for-read 'utf-8-emacs-unix))
               (insert-file-contents file))
             (goto-char (point-min))
             (let* ((end (line-end-position))
                    (head (split-string (buffer-substring (point-min) end) " "))
                    (body (buffer-substring (min (point-max) (1+ end)) (point-max))))
               (and (equal (car head) "nl-js-program")
                    (equal (nth 1 head) key)
                    (equal (nth 2 head) (secure-hash 'sha256 body))
                    (car (read-from-string body))))))
    (error nil)))

(defun nl-js--private-directory ()
  "The cache directory, made private when new, or nil when it is not."
  (let ((dir (directory-file-name nl-js-cache-directory)))
    (unless (file-directory-p dir)
      (make-directory dir t)
      (set-file-modes dir #o700))
    (and (not (file-symlink-p dir))
         (eql (logand (file-modes dir) #o077) 0)
         (eql (nl-js-cache--owner dir) (nl-js-cache--uid))
         dir)))

(defun nl-js--program-write (file key body)
  "Put BODY for KEY into FILE, atomically."
  (let ((dir (nl-js--private-directory)))
    (when (and dir (< (length body) nl-js-program-cache-limit))
      (let ((temp (make-temp-file (concat dir "/program-tmp")))
            (coding-system-for-write 'utf-8-emacs-unix))
        (unwind-protect
            (progn
              (with-temp-file temp
                (insert "nl-js-program " key " " (secure-hash 'sha256 body) "\n" body))
              (set-file-modes temp #o600)
              (rename-file temp file t))
          (when (file-exists-p temp) (delete-file temp))))
      (nl-js--program-prune dir))))

(defun nl-js--program-prune (dir)
  "Remove the oldest kept programs of DIR until they fit the limit."
  (let ((files nil) (total 0))
    (dolist (f (directory-files dir t "\\`program-[0-9a-f]+\\.nljs\\'"))
      (unless (file-symlink-p f)
        (let ((a (file-attributes f)))
          (when (and a (not (car a)))
            (setq total (+ total (nth 7 a)))
            (push (list (float-time (nth 5 a)) (nth 7 a) f) files)))))
    (setq files (sort files (lambda (x y) (< (car x) (car y)))))
    (while (and files (> total nl-js-program-cache-limit))
      (setq total (- total (nth 1 (car files))))
      (delete-file (nth 2 (car files)))
      (setq files (cdr files)))))

;;;; Loading a program

(defun nl-js--serialize (program declared &optional note)
  "PROGRAM and the globals DECLARED as text, or nil when it cannot be.
PROGRAM is a form or a compiled function; it must not have run."
  (condition-case nil
      (let ((names (make-hash-table :test 'eq))
            (used (make-hash-table :test 'eq))
            cells)
        (maphash (lambda (name cell) (puthash cell name names))
                 nl-js--global-cells)
        (nl-js--map-symbols program
                            (lambda (s)
                              (let ((name (gethash s names)))
                                (when name (puthash s name used)))
                              s))
        (maphash (lambda (cell name) (push (cons name cell) cells)) used)
        (let ((print-gensym t) (print-circle t) (print-length nil)
              (print-level nil) (print-quoted t)
              ;; ASCII only: no coding system keeps a lone surrogate.
              (print-escape-nonascii t) (print-escape-multibyte t)
              (print-escape-control-characters t))
          (prin1-to-string (list cells declared program note))))
    (error nil)))

(defun nl-js--link (object)
  "The program in OBJECT, tied to the global cells of this realm."
  (let ((cells (nth 0 object))
        (declared (nth 1 object))
        (program (nth 2 object))
        (map (make-hash-table :test 'eq))
        replace)
    (dolist (c cells)
      (let ((cell (gethash (car c) nl-js--global-cells)))
        (if cell
            (progn (puthash (cdr c) cell map) (setq replace t))
          (set (cdr c) :unbound)
          (puthash (car c) (cdr c) nl-js--global-cells))))
    (when replace
      (nl-js--map-symbols program (lambda (s) (gethash s map s))))
    (dolist (d declared)
      (let ((cell (nl-js--global-cell (car d))))
        (cond ((eq (cdr d) 'gvar)
               (when (eq (symbol-value cell) :unbound) (set cell :undefined)))
              ((memq (cdr d) '(glet gconst gclass)) (set cell :tdz)))))
    program))

(defun nl-js--translate (tree module)
  "Translate TREE.  Return (FORM DECLARED TURNS)."
  (let* ((tree (nl-js--early tree))
         (turns (and nl-js-tier-threshold (nl-js--expected-turns (cdr tree))))
         (nl-js--declared (list nil))
         (form (nl-js--compile-program tree module)))
    (list form (nreverse (car nl-js--declared)) turns)))

(defun nl-js--evaluable (form)
  (nl-js--reuse-names (nl-js--plain-form form)))

(defmacro nl-js--off-the-clock (&rest body)
  "Run BODY, which tiering or the cache added, outside the time limit."
  `(let ((start (float-time)))
     (prog1 (progn ,@body)
       (when nl-js--deadline
         (setq nl-js--deadline (+ nl-js--deadline (- (float-time) start)))))))

(defun nl-js--prepare (source module)
  "The function running the program SOURCE, from the cache when possible.
Return (FUNCTION . JOB); JOB is for the child, or nil."
  (let* ((key (and nl-js-program-cache nl-js-cache-directory
                   (nl-js--program-key source module)))
         (file (and key (nl-js--program-file key "nljs")))
         (kept (and file (file-exists-p file) (nl-js--program-read file key)))
         program compiled)
    (if kept
        (setq program (nl-js--link kept)
              compiled (byte-code-function-p program))
      (pcase-let ((`(,form ,_ ,turns)
                   (nl-js--translate (nl-js--parse source module) module)))
        (when (and nl-js-tier-threshold
                   (>= turns nl-js-tier-threshold)
                   (nl-js--tier-fits-p form))
          (let ((f (nl-js--off-the-clock (nl-js--tier-compile form))))
            (when f (setq program f compiled t))))
        (unless compiled (setq program (nl-js--evaluable form)))))
    (cons (if compiled program (eval program t))
          (and key (not kept) (list key module source)))))

(defvar nl-js-program-cache-min-size 50000
  "Characters from which a script is looked up where each is compiled at once.")

(defun nl-js--prepare-large (source module)
  "Like `nl-js--prepare' where scripts are byte-compiled when they are loaded.
One too large for that runs interpreted, unless the child compiled it before."
  (let* ((key (and nl-js-program-cache nl-js-cache-directory
                   (>= (length source) nl-js-program-cache-min-size)
                   (nl-js--program-key source module)))
         (file (and key (nl-js--program-file key "nljs")))
         (kept (and file (file-exists-p file) (nl-js--program-read file key)))
         (program (if kept (nl-js--link kept)
                    (nl-js--compile (nl-js--parse source module) module))))
    (if (compiled-function-p program)
        (list program)
      (cons (if kept (eval program t) program)
            (and key (not kept) nl-js-background-compile
                 (list key module source))))))

(defun nl-js--steps-left ()
  (+ nl-js--steps nl-js--steps-reserve))

(defun nl-js--load (source module &rest args)
  "Run the program SOURCE as a script, or as a MODULE, with ARGS."
  (if nl-js-byte-compile
      (let ((prepared (nl-js--prepare-large source module)))
        (unwind-protect (apply (car prepared) args)
          (when (cdr prepared)
            (push (cdr prepared) nl-js--pending-programs))))
    (let* ((start (float-time))
           (prepared (nl-js--prepare source module))
           (slow (>= (- (float-time) start) nl-js-program-cache-min-seconds))
           (before (nl-js--steps-left)))
      (unwind-protect (apply (car prepared) args)
        (when (and (cdr prepared)
                   nl-js-background-compile
                   (or slow
                       (and nl-js-tier-threshold
                            (> (- before (nl-js--steps-left))
                               nl-js-tier-threshold))))
          (push (cdr prepared) nl-js--pending-programs))))))

;;;; The child that fills the cache

(defconst nl-js--shell-script
  "d=$1; shift
find \"$d/build.lock\" -maxdepth 0 -mmin +30 -exec rmdir {} \\; 2>/dev/null
mkdir \"$d/build.lock\" 2>/dev/null || exit 0
( NL_JS_BACKGROUND=0; export NL_JS_BACKGROUND
  ulimit -v 8388608 2>/dev/null
  nice -n 19 timeout 900 \"$@\"
  rmdir \"$d/build.lock\" ) >/dev/null 2>&1 </dev/null &"
  "Run the command in the background unless a child of this cache runs.")

(defun nl-js--child-program ()
  (or nl-js-background-program
      ;; GNU Emacs compiles for itself: another version may not fit.
      (and (boundp 'nelisp-version)
           (fboundp 'executable-find) (executable-find "emacs"))
      (and (boundp 'invocation-directory)
           (concat invocation-directory invocation-name))))

(defun nl-js--child-command ()
  "The command line of the child.  The sources are never on it."
  (let ((program (nl-js--child-program))
        (dirs (list nl-js-cache--sources
                    (expand-file-name "../../nl-jsregexp/src"
                                      nl-js-cache--sources)))
        (compiler (locate-library "bytecomp")))
    ;; A plain NeLisp has its byte compiler in a directory of its own.
    (when (and compiler (string-match-p "nelisp" program))
      (setq dirs (append dirs (list (file-name-directory compiler)))))
    (append (list program "-Q" "--batch")
            (apply #'append (mapcar (lambda (d) (list "-L" d)) dirs))
            (list "--eval"
                  (format "(progn (require 'nl-js) (nl-js-background-main %S %S))"
                          (expand-file-name nl-js-cache-directory)
                          (nl-js-cache-runtime))))))

(defun nl-js--flush-programs ()
  "Hand what the script just loaded left to be compiled to a child."
  (let ((pending (nreverse nl-js--pending-programs)))
    (setq nl-js--pending-programs nil)
    (when pending
      (condition-case nil
          (when (nl-js--private-directory)
            (dolist (job pending)
              (nl-js--job-write (nth 0 job) (nth 1 job) (nth 2 job)))
            (when (and nl-js--spawn (nl-js--child-program) (executable-find "sh"))
              (apply #'call-process "sh" nil nil nil "-c" nl-js--shell-script
                     "sh" (directory-file-name
                           (expand-file-name nl-js-cache-directory))
                     (nl-js--child-command))))
        (error nil)))))

(defun nl-js--job-write (key module source)
  "Leave SOURCE in a private file for the child."
  (let ((temp (make-temp-file (concat (file-name-as-directory nl-js-cache-directory)
                                      "program-tmp")))
        (coding-system-for-write 'utf-8-unix))
    (with-temp-file temp (insert (if module "module\n" "script\n") source))
    (set-file-modes temp #o600)
    (rename-file temp (nl-js--program-file key "job") t)))

(defvar nl-js-compile-engine)

(defun nl-js-background-main (directory runtime)
  "Compile the jobs of DIRECTORY for the Lisp RUNTIME, then its engine."
  (let* ((nl-js-cache-directory directory)
         (nl-js-background-compile nil)
         (nl-js-compile-engine nil)
         (engine (nl-js-cache-key runtime))
         jobs)
    (while (setq jobs (directory-files directory t "\\`program-[0-9a-f]+\\.job\\'"))
      (dolist (job jobs)
        (condition-case err
            (nl-js--job-run job engine)
          (error (message "nl-js: job failed: %S" err)))
        (when (file-exists-p job) (delete-file job))))
    (unless (or (not nl-js-background-engine)
                (file-exists-p (nl-js-cache--file engine))
                (not (require 'bytecomp nil t)))
      (nl-js-compile-cache engine))))

(defun nl-js--job-run (job engine)
  (let ((key (substring (file-name-base job) (length "program-"))))
    ;; What is compiled here will be trusted: take only our own files.
    (when (nl-js-cache--private-p job)
      (let* ((text (with-temp-buffer
                     (let ((coding-system-for-read 'utf-8-unix))
                       (insert-file-contents job))
                     (buffer-string)))
             (module (string-prefix-p "module\n" text))
             (source (substring text 7))
             (nl-js-tier-threshold nil))
        (delete-file job)
        (when (equal key (secure-hash 'sha256 (concat engine "\0"
                                                      (if module "module" "script")
                                                      "\0" source)))
          (nl-js--build key source module))))))

(defun nl-js--compile-parts (form)
  "FORM compiled, with scope records and long bodies cut into parts, or nil."
  (let ((expanded (macroexpand-all form)))
    (or (nl-js--tier-compile (nl-js--chunk (nl-js--record expanded) 40))
        (progn (setq nl-js--tier-reason nil)
               (nl-js--tier-compile
                (nl-js--chunk (nl-js--record expanded) 8))))))

(defun nl-js--build (key source module)
  "Write the program file of SOURCE, compiled when it can be."
  (let ((cache nl-js-cache-directory))
    (nl-js--call-in
     ;; No compiled engine here: its jump tables would be copied inline.
     (let ((nl-js-cache-directory nil)) (nl-js-make-realm))
     (lambda ()
       (pcase-let* ((nl-js-cache-directory cache)
                    (`(,form ,declared ,_)
                     (nl-js--translate (nl-js--parse source module) module))
                    (body nil))
         (setq nl-js--tier-reason nil)
         (let ((f (and (or (not (boundp 'nelisp-version)) (nl-js--tier-fits-p form))
                       (nl-js--compile-parts form))))
           (setq body (and f (nl-js--serialize f declared "compiled"))))
         (unless body
           (setq body (nl-js--serialize
                       (nl-js--evaluable form) declared
                       (format "evaluated: %s" (or nl-js--tier-reason
                                                   "over the budget")))))
         (when body
           (nl-js--program-write (nl-js--program-file key "nljs") key body)))))))

;;;; Scope records

(defvar nl-js--record-over 40
  "A scope with more variables than this keeps them in one vector.
NeLisp has 255 stack slots for byte code.")

(defun nl-js--bound-symbols (form)
  "How often each symbol is bound in the expanded FORM."
  (let ((counts (make-hash-table :test 'eq))
        (rest (list form))
        x)
    (while rest
      (setq x (pop rest))
      (when (and (consp x) (not (eq (car x) 'quote)))
        (when (and (memq (car x) '(let let*)) (listp (cadr x)))
          (dolist (b (cadr x))
            (let ((v (if (consp b) (car b) b)))
              (puthash v (1+ (gethash v counts 0)) counts))))
        (while (consp x)
          (push (pop x) rest))))
    counts))

(defun nl-js--record (form)
  "FORM, macro expanded, with the variables of large scopes in vectors.
Only for the compiler.  Each binding of a program has a symbol of its own,
so one bound once can be replaced wherever it appears, and closures share
it by sharing the vector.  A `let' makes a new vector each time it runs."
  (let ((counts (nl-js--bound-symbols form))
        (places (make-hash-table :test 'eq)))
    (cl-labels
        ((walk (x)
           (cond
            ((symbolp x) (let ((p (gethash x places)))
                           (if p (list 'aref (car p) (cdr p)) x)))
            ((not (consp x)) x)
            (t (pcase x
                 (`(quote . ,_) x)
                 (`(lambda ,args . ,body) `(lambda ,args ,@(mapcar #'walk body)))
                 (`(,(or 'let 'let*) ,binds . ,body) (scope (car x) binds body))
                 (`(setq . ,pairs)
                  (let (out)
                    (while pairs
                      (let* ((v (pop pairs))
                             (value (walk (pop pairs)))
                             (p (gethash v places)))
                        (push (if p (list 'aset (car p) (cdr p) value)
                                (list 'setq v value))
                              out)))
                    (macroexp-progn (nreverse out))))
                 (`(condition-case ,var ,body . ,handlers)
                  `(condition-case ,var ,(walk body)
                     ,@(mapcar (lambda (h) (cons (car h) (mapcar #'walk (cdr h))))
                               handlers)))
                 (_ (let (out)
                      (while (consp x) (push (walk (pop x)) out))
                      (nconc (nreverse out) x)))))))
         (scope (head binds body)
           (let ((mine (cl-remove-if-not
                        (lambda (b)
                          (let ((v (if (consp b) (car b) b)))
                            (and (not (eq v (intern-soft (symbol-name v))))
                                 (= (gethash v counts 0) 1))))
                        binds)))
             (if (<= (length mine) nl-js--record-over)
                 `(,head ,(mapcar (lambda (b) (if (consp b) (list (car b) (walk (cadr b))) b))
                                  binds)
                         ,@(mapcar #'walk body))
               (let ((record (make-symbol "scope")) (i 0) sets others)
                 (dolist (b binds)
                   (let ((v (if (consp b) (car b) b))
                         (value (walk (if (consp b) (cadr b) nil))))
                     (if (not (memq b mine))
                         (push (list v value) others)
                       (when value (push (list 'aset record i value) sets))
                       (puthash v (cons record i) places)
                       (setq i (1+ i)))))
                 `(let ((,record (make-vector ,i nil)))
                    ,@(nreverse sets)
                    (,head ,(nreverse others) ,@(mapcar #'walk body))))))))
      (walk form))))

(defun nl-js--part (body)
  "Call BODY, a part cut from a long body.
A direct call of the lambda would be put back inline by the optimizer."
  (funcall body))

(defun nl-js--cut-body (body size)
  "BODY, a list of forms run in turn, as calls of at most SIZE forms each."
  (while (> (length body) size)
    (let (groups)
      (while body
        (let (group (n size))
          (while (and body (> n 0))
            (push (pop body) group)
            (setq n (1- n)))
          (push `(nl-js--part (lambda () ,@(nreverse group))) groups)))
      (setq body (nreverse groups))))
  body)

(defun nl-js--chunk (form size)
  "FORM with its long bodies cut into functions of their own.
A large library overflows the byte code of one function otherwise.  The
variables stay shared, as closures share them."
  (if (or (not (consp form)) (eq (car form) 'quote))
      form
    (let ((items nil) (tail form))
      (while (consp tail)
        (push (nl-js--chunk (pop tail) size) items))
      (setq form (nconc (nreverse items) tail)))
    (pcase form
      (`(,(and head (or 'lambda 'let 'let*)) ,vars . ,body)
       `(,head ,vars ,@(nl-js--cut-body body size)))
      (`(progn . ,body) `(progn ,@(nl-js--cut-body body size)))
      (_ form))))

(provide 'nl-js-unit)
;;; nl-js-unit.el ends here
