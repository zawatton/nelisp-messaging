;;; nl-js-cache.el --- byte-compiled engine kept on disk -*- lexical-binding: t; -*-

;; Version: 0.2.1

;;; Commentary:

;; Byte-compiling the engine when the first realm is made takes too long on
;; NeLisp.  `nl-js-compile-cache' does it once, into one file of compiled
;; function definitions, and later processes load that file.  The compiler
;; may be another runtime: GNU Emacs can write the file for a NeLisp.
;;
;; The name of the file holds a hash of the sources and of the runtime that
;; will load it, so a file made from other sources or for another runtime is
;; never looked at.  A file is loaded only when it and its directory belong
;; to the current user and the directory is closed to everybody else.

;;; Code:

(defvar nl-js-cache-directory
  (let ((explicit (getenv "NL_JS_CACHE"))
        (xdg (getenv "XDG_CACHE_HOME"))
        (home (getenv "HOME")))
    (cond ((and explicit (not (equal explicit ""))) explicit)
          ((and xdg (not (equal xdg ""))) (concat (file-name-as-directory xdg) "nl-js"))
          ((and home (not (equal home ""))) (concat (file-name-as-directory home) ".cache/nl-js"))))
  "Directory of the compiled engine, or nil to use none.")

(defconst nl-js-cache--modules
  '("nl-js-rt" "nl-js-def" "nl-js-lex" "nl-js-parse" "nl-js-early" "nl-js-gen"
    "nl-js-flat" "nl-js-lib" "nl-js-lib2" "nl-js-lib3" "nl-js-async"
    "nl-js-regexp" "nl-js-typed" "nl-js-intl" "nl-js-reflect" "nl-js-cache"
    "nl-js-unit" "nl-js")
  "The files of the engine, each after those it requires.")

(defconst nl-js-cache--sources
  (file-name-directory (or load-file-name buffer-file-name
                           (locate-library "nl-js-cache.el")))
  "Where the sources of the engine are.")

(defun nl-js-cache-runtime ()
  "What identifies the running Lisp."
  (if (boundp 'nelisp-version)
      (concat "nelisp-" nelisp-version)
    (concat "emacs-" emacs-version)))

(defun nl-js-cache--read (file)
  (with-temp-buffer
    (insert-file-contents file)
    (buffer-string)))

(defun nl-js-cache-key (&optional runtime)
  "Name of the compiled engine for RUNTIME, by default the running one.
Return nil when a source is missing."
  (let ((parts (list (or runtime (nl-js-cache-runtime))))
        (complete t))
    (dolist (m nl-js-cache--modules)
      (let ((file (concat nl-js-cache--sources m ".el")))
        (if (file-readable-p file)
            (push (nl-js-cache--read file) parts)
          (setq complete nil))))
    (and complete
         (secure-hash 'sha256 (mapconcat #'identity (nreverse parts) "\0")))))

(defun nl-js-cache--file (key)
  (concat (file-name-as-directory nl-js-cache-directory) "engine-" key ".elc"))

(defun nl-js-cache--owner (file)
  "User id owning FILE."
  (nth 2 (file-attributes file)))

(defun nl-js-cache--uid ()
  "User id of this process: the owner of a file it makes.
A plain NeLisp has no `user-uid'."
  (let ((probe (make-temp-file "nl-js-uid")))
    (unwind-protect (nl-js-cache--owner probe)
      (delete-file probe))))

(defun nl-js-cache--private-p (file)
  "Non-nil when FILE and the cache directory can only be of this user."
  (let ((dir (directory-file-name nl-js-cache-directory)))
    (and (file-exists-p file)
         (file-directory-p dir)
         (not (file-symlink-p dir))
         (not (file-symlink-p file))
         (eql (logand (file-modes dir) #o077) 0)
         (eql (logand (file-modes file) #o022) 0)
         (let ((uid (nl-js-cache--uid)))
           (and (eql (nl-js-cache--owner dir) uid)
                (eql (nl-js-cache--owner file) uid))))))

(defun nl-js-cache-load ()
  "Load the compiled engine if there is a trustworthy one.  Non-nil if done."
  (and nl-js-cache-directory
       ;; The common case, no cache at all, costs no hashing.
       (file-directory-p nl-js-cache-directory)
       (condition-case nil
           (let* ((key (nl-js-cache-key))
                  (file (and key (nl-js-cache--file key))))
             (and file
                  (nl-js-cache--private-p file)
                  (progn (load file nil t t) t)))
         ;; A damaged file must not stop the engine: the sources are loaded.
         (error nil))))

(defun nl-js-cache--definitions ()
  "The function definitions of the engine."
  (let (forms)
    (dolist (m nl-js-cache--modules)
      (with-temp-buffer
        (insert-file-contents (concat nl-js-cache--sources m ".el"))
        (goto-char (point-min))
        (condition-case nil
            (while t
              (let ((form (read (current-buffer))))
                (when (memq (car-safe form) '(defun defsubst))
                  (push form forms))))
          (end-of-file nil))))
    (nreverse forms)))

;;;###autoload
(defun nl-js-compile-cache (&optional key)
  "Byte-compile the engine into `nl-js-cache-directory' and return the file.
KEY, from `nl-js-cache-key' of another runtime, names the file for that
one.  Signal an error when there is no byte compiler."
  (unless nl-js-cache-directory (error "nl-js: no cache directory"))
  (unless (require 'bytecomp nil t) (error "nl-js: this Lisp has no byte compiler"))
  (require 'nl-js)
  (let* ((key (or key (nl-js-cache-key)))
         (file (nl-js-cache--file key))
         (dir (directory-file-name nl-js-cache-directory)))
    (unless (file-directory-p dir)
      (make-directory dir t)
      (set-file-modes dir #o700))
    (unless (and (not (file-symlink-p dir))
                 (eql (logand (file-modes dir) #o077) 0)
                 (eql (nl-js-cache--owner dir) (nl-js-cache--uid)))
      (error "nl-js: the cache directory %s is not private" dir))
    ;; Work inside the private directory, then rename into place.
    (let* ((source (make-temp-file (concat dir "/build") nil ".el"))
           (output (concat source "c")))
      (unwind-protect
          (progn
            (with-temp-file source
              (insert ";;; -*- lexical-binding: t; -*-\n")
              (let ((print-length nil) (print-level nil) (print-quoted t))
                (dolist (form (nl-js-cache--definitions))
                  (prin1 form (current-buffer))
                  (insert "\n"))))
            (let ((byte-compile-warnings nil)
                  ;; Jump tables need not work in another runtime.
                  (byte-compile-cond-use-jump-table nil)
                  (byte-compile-dest-file-function (lambda (_) output)))
              (unless (and (byte-compile-file source) (file-exists-p output))
                (error "nl-js: compiling the engine failed")))
            (set-file-modes output #o600)
            (rename-file output file t))
        (when (file-exists-p source) (delete-file source))
        (when (file-exists-p output) (delete-file output))))
    file))

(defvar byte-compile-warnings)
(defvar byte-compile-cond-use-jump-table)
(defvar byte-compile-dest-file-function)

(provide 'nl-js-cache)
;;; nl-js-cache.el ends here
