;;; nl-canvas-host-compile.el --- Keep the rasterizer compiled -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The functions of nl-canvas, nl-canvas-gpu and this package are kept compiled in the
;; private cache of nl-js (`nl-js-cache-directory', subdirectory "canvas").
;; A child process of the running Lisp writes the file, as nl-js does for its
;; engine.  Without a cache, nothing is compiled in the foreground until the
;; frames of a page have taken `nl-canvas-host-compile-after' seconds.

;;; Code:

(require 'cl-lib)
(require 'nl-js)

(declare-function nl-canvas-compile "nl-canvas")
(declare-function nl-canvas-gpu-compile "nl-canvas-gpu")
(defvar nl-canvas--hot-functions)
(defvar nl-canvas-gpu--hot-functions)

(defvar byte-compile-warnings)
(defvar byte-compile-cond-use-jump-table)

(defvar nl-canvas-host-compile-after 2.0
  "Seconds of drawing after which the loops are compiled in this process.")

(defconst nl-canvas-host-compile--files
  '("nl-canvas-common" "nl-canvas" "nl-canvas-path" "nl-canvas-font" "nl-canvas-png"
    "nl-canvas-data" "nl-canvas-style" "nl-canvas-composite" "nl-canvas-effects"
    "nl-canvas-image" "nl-canvas-gpu" "nl-canvas-text" "nl-canvas-host-css"
    "nl-canvas-host-dom" "nl-canvas-host-gpu2d" "nl-canvas-host-js"
    "nl-canvas-host-objects" "nl-canvas-host-2d" "nl-canvas-host"
    "nelisp-gpu-server")
  "The libraries whose functions are compiled, when they are loaded.")

(defvar nl-canvas-host-compile--tried nil
  "The libraries for which the cache was looked at.")

(defun nl-canvas-host-compile--sources ()
  "The sources of the loaded drawing libraries."
  (delq nil (mapcar (lambda (name)
                      (and (featurep (intern name))
                           (locate-library (concat name ".el"))))
                    nl-canvas-host-compile--files)))

(defun nl-canvas-host-compile--functions ()
  "The hot functions which are not compiled yet."
  (cl-remove-if-not
   (lambda (f) (and (fboundp f) (not (compiled-function-p (symbol-function f)))))
   (append nl-canvas--hot-functions
           (and (featurep 'nl-canvas-gpu) nl-canvas-gpu--hot-functions))))

(defun nl-canvas-host-compile--names (sources)
  "The functions which the files SOURCES define at top level."
  (let (names)
    (dolist (file sources)
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (while (re-search-forward "^(defun \\([^ \t\n()]+\\) " nil t)
          (push (intern (match-string 1)) names))))
    (delete-dups (nreverse names))))

(defun nl-canvas-host-compile--directory ()
  (and nl-js-cache-directory
       (concat (file-name-as-directory (expand-file-name nl-js-cache-directory))
               "canvas")))

(defun nl-canvas-host-compile--file (sources runtime)
  "The cache file for SOURCES compiled for RUNTIME."
  (concat (file-name-as-directory (nl-canvas-host-compile--directory))
          "raster-"
          (secure-hash 'sha256 (mapconcat #'identity
                                          (cons runtime (mapcar #'nl-js-cache--read sources))
                                          "\0"))
          ".el"))

(defun nl-canvas-host-compile-load ()
  "Load the compiled loops from the cache.  Non-nil when done."
  (let ((dir (nl-canvas-host-compile--directory)))
    (and dir (file-directory-p dir)
         (condition-case nil
             (let ((file (nl-canvas-host-compile--file
                          (nl-canvas-host-compile--sources) (nl-js-cache-runtime)))
                   (nl-js-cache-directory dir))
               (and (nl-js-cache--private-p file)
                    (progn (load file nil t t) t)))
           (error nil)))))

(defun nl-canvas-host-compile-write (directory)
  "Compile the loops of the loaded libraries into DIRECTORY, a private one.
The functions are compiled one by one and written as they are: a plain NeLisp
has `byte-compile', but not all that `byte-compile-file' needs."
  (let* ((nl-js-cache-directory directory)
         (sources (nl-canvas-host-compile--sources))
         (dir (nl-canvas-host-compile--directory))
         (file (nl-canvas-host-compile--file sources (nl-js-cache-runtime)))
         (byte-compile-warnings nil)
         (byte-compile-cond-use-jump-table nil)
         forms)
    (require 'bytecomp)
    (dolist (f (delete-dups
                (append nl-canvas--hot-functions
                        (and (featurep 'nl-canvas-gpu) nl-canvas-gpu--hot-functions)
                        (nl-canvas-host-compile--names sources))))
      (when (fboundp f)
        (unless (compiled-function-p (symbol-function f))
          ;; One which cannot be compiled stays as it is.
          (condition-case nil (byte-compile f) (error nil)))
        (when (compiled-function-p (symbol-function f))
          (push (list 'defalias (list 'quote f) (symbol-function f)) forms))))
    (let ((temp (make-temp-file (concat dir "/build") nil ".el")))
      (unwind-protect
          (progn
            (with-temp-file temp
              (insert ";;; -*- lexical-binding: t; coding: utf-8-emacs-unix -*-\n")
              (let ((print-length nil) (print-level nil) (print-quoted t))
                (dolist (form (nreverse forms))
                  (prin1 form (current-buffer))
                  (insert "\n"))))
            (set-file-modes temp #o600)
            (rename-file temp file t))
        (when (file-exists-p temp) (delete-file temp))))
    file))

(defun nl-canvas-host-compile-main (directory libraries)
  "In the child: compile the loops of LIBRARIES into the cache DIRECTORY."
  (dolist (name libraries)
    (require (intern name) nil t))
  (nl-canvas-host-compile-write directory))

(defun nl-canvas-host-compile--directories ()
  "Where the loaded libraries of these packages are."
  (let (dirs)
    (dolist (feature features)
      (when (string-match-p "\\`\\(nl-\\|nelisp-gpu\\)" (symbol-name feature))
        (let ((file (locate-library (symbol-name feature))))
          (when file
            (cl-pushnew (file-name-directory file) dirs :test #'equal)))))
    dirs))

(defun nl-canvas-host-compile--spawn ()
  "Start a child which fills the cache, unless one runs."
  (when (and nl-js-background-compile nl-js--spawn (nl-js--private-directory))
    (condition-case nil
        (let* ((dir (nl-canvas-host-compile--directory))
               (sources (nl-canvas-host-compile--sources))
               ;; The same Lisp: its records and macros must agree.
               (program (or nl-js-background-program
                            (concat invocation-directory invocation-name)))
               (compiler (locate-library "bytecomp"))
               (dirs (delete-dups
                      (append (nl-canvas-host-compile--directories)
                              (and compiler (string-match-p "nelisp" program)
                                   (list (file-name-directory compiler)))))))
          (unless (file-directory-p dir)
            (make-directory dir t)
            (set-file-modes dir #o700))
          (apply #'call-process "sh" nil nil nil "-c" nl-js--shell-script "sh" dir
                 (append
                  (list program "-Q" "--batch")
                  (apply #'append (mapcar (lambda (d) (list "-L" d)) dirs))
                  (list "--eval"
                        (format "(progn (require 'nl-canvas-host-compile) (nl-canvas-host-compile-main %S '%S))"
                                (expand-file-name nl-js-cache-directory)
                                (mapcar #'file-name-base sources))))))
      (error nil))))

(defun nl-canvas-host-compile-start ()
  "Use the cache, else ask a child for it.  Nothing is compiled here."
  (let ((libraries (nl-canvas-host-compile--sources)))
    (when (and (nl-canvas-host-compile--functions)
               (not (equal libraries nl-canvas-host-compile--tried)))
      (setq nl-canvas-host-compile--tried libraries)
      (unless (nl-canvas-host-compile-load)
        (nl-canvas-host-compile--spawn)))))

(defun nl-canvas-host-compile-now ()
  "Compile the loops in this process."
  (nl-canvas-compile)
  (when (featurep 'nl-canvas-gpu) (nl-canvas-gpu-compile)))

(provide 'nl-canvas-host-compile)
;;; nl-canvas-host-compile.el ends here
