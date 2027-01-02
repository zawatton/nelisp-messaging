;;; nl-canvas-cache.el --- Keep the drawing code compiled -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The functions of the loaded drawing libraries are kept compiled in a private
;; directory (`nl-canvas-cache-directory').  A child process of the running Lisp
;; writes the file; the next `nl-canvas-cache-start' loads it.  The directory
;; must be owned by this user and closed to everybody else.  Nothing here needs
;; more than nl-canvas; other libraries are only named.

;;; Code:

(require 'cl-lib)

(declare-function nl-canvas-compile "nl-canvas")
(declare-function nl-canvas-gpu-compile "nl-canvas-gpu")
(defvar nl-canvas--hot-functions)
(defvar nl-canvas-gpu--hot-functions)

(defvar byte-compile-warnings)
(defvar byte-compile-cond-use-jump-table)

(defvar nl-canvas-cache-directory
  (let ((explicit (getenv "NL_CANVAS_CACHE"))
        (xdg (getenv "XDG_CACHE_HOME"))
        (home (getenv "HOME")))
    (cond ((equal explicit "0") nil)
          ((and explicit (not (equal explicit ""))) explicit)
          ((and xdg (not (equal xdg ""))) (concat (file-name-as-directory xdg) "nl-canvas"))
          ((and home (not (equal home "")))
           (concat (file-name-as-directory home) ".cache/nl-canvas"))))
  "Directory of the compiled drawing code, or nil to use none.")

(defvar nl-canvas-cache-background t
  "Non-nil to fill the cache in a child process.
No child is started in batch unless the value is `always'.")

(defvar nl-canvas-cache-program nil
  "The Lisp the child runs, or nil: the running one.")

(defvar nl-canvas-cache-after 2.0
  "Seconds of drawing after which a window compiles the loops itself.
Only when the cache has nothing by then, which is so at the first use.")

(defvar nl-canvas-cache--spawn t "Nil to start no child, for tests.")

(defconst nl-canvas-cache--libraries
  '("nl-canvas-common" "nl-canvas" "nl-canvas-path" "nl-canvas-font" "nl-canvas-png"
    "nl-canvas-data" "nl-canvas-style" "nl-canvas-composite" "nl-canvas-effects"
    "nl-canvas-image" "nl-canvas-gpu" "nl-canvas-native" "nl-canvas-native-sample"
    "nl-canvas-native-blend" "nl-canvas-native-data" "nl-canvas-native-text"
    "nl-canvas-native-png" "nl-canvas-native-path" "nl-canvas-text" "nl-canvas-window"
    "nl-canvas-chart" "nelisp-gpu-server"
    ;; What draws each frame of a 3D scene.
    "nl-webgl-core" "nl-webgl-buffer" "nl-webgl-program" "nl-webgl-texture"
    "nl-webgl-raster" "nl-webgl-fast" "nl-webgl-draw" "nl-webgl-backend"
    "nl-webgl-glsl" "nl-webgl-canvas" "nl-canvas-3d")
  "The libraries whose functions are compiled, when they are loaded.")

(defvar nl-canvas-cache--tried nil
  "The sources for which the cache was looked at.")

(defun nl-canvas-cache--sources (&optional libraries)
  "The sources of the loaded ones of the known libraries and LIBRARIES."
  (delq nil (mapcar (lambda (name)
                      (and (featurep (intern name))
                           (locate-library (concat name ".el"))))
                    (delete-dups (append nl-canvas-cache--libraries libraries nil)))))

(defun nl-canvas-cache--advised-p (function)
  (and (fboundp 'advice--p) (fboundp function)
       (advice--p (symbol-function function))))

(defun nl-canvas-cache--hot-functions ()
  (append (and (boundp 'nl-canvas--hot-functions) nl-canvas--hot-functions)
          (and (featurep 'nl-canvas-gpu) nl-canvas-gpu--hot-functions)))

(defun nl-canvas-cache--functions ()
  "The hot functions which are not compiled yet."
  (cl-remove-if-not
   (lambda (f) (and (fboundp f) (not (compiled-function-p (symbol-function f)))))
   (nl-canvas-cache--hot-functions)))

(defun nl-canvas-cache--names (sources)
  "The functions which the files SOURCES define at top level."
  (let (names)
    (dolist (file sources)
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (while (re-search-forward "^(defun \\([^ \t\n()]+\\) " nil t)
          (push (intern (match-string 1)) names))))
    (delete-dups (nreverse names))))

(defun nl-canvas-cache-runtime ()
  "What identifies the running Lisp."
  (if (boundp 'nelisp-version)
      (concat "nelisp-" nelisp-version)
    (concat "emacs-" emacs-version)))

(defun nl-canvas-cache--read (file)
  (with-temp-buffer
    (insert-file-contents file)
    (buffer-string)))

(defun nl-canvas-cache--owner (file)
  "User id owning FILE."
  (nth 2 (file-attributes file)))

(defun nl-canvas-cache--uid ()
  "User id of this process: the owner of a file it makes.
A plain NeLisp has no `user-uid'."
  (let ((probe (make-temp-file "nl-canvas-uid")))
    (unwind-protect (nl-canvas-cache--owner probe)
      (delete-file probe))))

(defun nl-canvas-cache--private-p (file)
  "Non-nil when FILE and the cache directory can only be of this user."
  (let ((dir (directory-file-name nl-canvas-cache-directory)))
    (and (file-exists-p file)
         (file-directory-p dir)
         (not (file-symlink-p dir))
         (not (file-symlink-p file))
         (eql (logand (file-modes dir) #o077) 0)
         (eql (logand (file-modes file) #o022) 0)
         (let ((uid (nl-canvas-cache--uid)))
           (and (eql (nl-canvas-cache--owner dir) uid)
                (eql (nl-canvas-cache--owner file) uid))))))

(defun nl-canvas-cache--private-directory ()
  "The cache directory, made private when new, or nil when it is not."
  (let ((dir (directory-file-name (expand-file-name nl-canvas-cache-directory))))
    (unless (file-directory-p dir)
      (make-directory dir t)
      (set-file-modes dir #o700))
    (and (not (file-symlink-p dir))
         (eql (logand (file-modes dir) #o077) 0)
         (eql (nl-canvas-cache--owner dir) (nl-canvas-cache--uid))
         dir)))

(defun nl-canvas-cache--file (sources runtime)
  "The cache file for SOURCES compiled for RUNTIME."
  (concat (file-name-as-directory (expand-file-name nl-canvas-cache-directory))
          "code-"
          (secure-hash 'sha256 (mapconcat #'identity
                                          (cons runtime
                                                (mapcar #'nl-canvas-cache--read sources))
                                          "\0"))
          ".el"))

(defun nl-canvas-cache--define (function code)
  "Make CODE the definition of FUNCTION, unless it is advised or compiled."
  (unless (or (nl-canvas-cache--advised-p function)
              (and (fboundp function) (compiled-function-p (symbol-function function))))
    (defalias function code)))

(defun nl-canvas-cache-load (&optional libraries)
  "Load the compiled code of the loaded libraries and LIBRARIES.
Non-nil when done."
  (and nl-canvas-cache-directory
       ;; The common case, no cache at all, costs no hashing.
       (file-directory-p nl-canvas-cache-directory)
       (condition-case nil
           (let ((file (nl-canvas-cache--file (nl-canvas-cache--sources libraries)
                                              (nl-canvas-cache-runtime))))
             (and (nl-canvas-cache--private-p file)
                  (progn (load file nil t t) t)))
         ;; A damaged file must not stop the drawing: the sources are loaded.
         (error nil))))

(defun nl-canvas-cache-write (directory &optional libraries)
  "Compile the loaded libraries and LIBRARIES into DIRECTORY, a private one.
The functions are compiled one by one and written as they are: a plain NeLisp
has `byte-compile', but not all that `byte-compile-file' needs."
  (let* ((nl-canvas-cache-directory directory)
         (dir (nl-canvas-cache--private-directory))
         (sources (nl-canvas-cache--sources libraries))
         (file (and dir (nl-canvas-cache--file sources (nl-canvas-cache-runtime))))
         (byte-compile-warnings nil)
         (byte-compile-cond-use-jump-table nil)
         forms)
    (when dir
      (require 'bytecomp)
      (dolist (f (delete-dups (append (nl-canvas-cache--hot-functions)
                                      (nl-canvas-cache--names sources))))
        (when (and (fboundp f) (not (nl-canvas-cache--advised-p f)))
          (unless (compiled-function-p (symbol-function f))
            ;; One which cannot be compiled stays as it is.
            (condition-case nil (byte-compile f) (error nil)))
          (when (compiled-function-p (symbol-function f))
            (push (list 'nl-canvas-cache--define (list 'quote f) (symbol-function f))
                  forms))))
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
      file)))

(defun nl-canvas-cache-main (directory libraries)
  "In the child: compile LIBRARIES into the cache DIRECTORY."
  (dolist (name libraries)
    (require (intern name) nil t))
  (nl-canvas-cache-write directory libraries))

(defun nl-canvas-cache--directories (sources)
  "Where the loaded libraries of these packages and SOURCES are."
  (let ((dirs (delete-dups (mapcar #'file-name-directory sources))))
    (dolist (feature features)
      (when (string-match-p "\\`\\(nl-\\|nelisp-gpu\\)" (symbol-name feature))
        (let ((file (locate-library (symbol-name feature))))
          (when file
            (cl-pushnew (file-name-directory file) dirs :test #'equal)))))
    dirs))

(defconst nl-canvas-cache--shell-script
  "d=$1; shift
find \"$d/build.lock\" -maxdepth 0 -mmin +30 -exec rmdir {} \\; 2>/dev/null
mkdir \"$d/build.lock\" 2>/dev/null || exit 0
( NL_JS_BACKGROUND=0; export NL_JS_BACKGROUND
  ulimit -v 8388608 2>/dev/null
  nice -n 19 timeout 900 \"$@\"
  rmdir \"$d/build.lock\" ) >/dev/null 2>&1 </dev/null &"
  "Run the command in the background unless a child of this cache runs.")

(defun nl-canvas-cache--spawn (sources)
  "Start a child which compiles SOURCES into the cache, unless one runs."
  (when (and nl-canvas-cache--spawn nl-canvas-cache-background
             (or (eq nl-canvas-cache-background 'always) (not noninteractive)))
    (condition-case nil
        (let* ((dir (nl-canvas-cache--private-directory))
               ;; The same Lisp: its records and macros must agree.
               (program (or nl-canvas-cache-program
                            (concat invocation-directory invocation-name)))
               (compiler (locate-library "bytecomp"))
               (dirs (delete-dups
                      (append (nl-canvas-cache--directories sources)
                              (and compiler (string-match-p "nelisp" program)
                                   (list (file-name-directory compiler)))))))
          (when dir
            (apply #'call-process "sh" nil nil nil "-c" nl-canvas-cache--shell-script
                   "sh" dir
                   (append
                    (list program "-Q" "--batch")
                    (apply #'append (mapcar (lambda (d) (list "-L" d)) dirs))
                    (list "--eval"
                          (format "(progn (require 'nl-canvas-cache) (nl-canvas-cache-main %S '%S))"
                                  dir (mapcar #'file-name-base sources)))))))
      (error nil))))

(defun nl-canvas-cache-start (&optional libraries)
  "Use the cache, else ask a child for it.  Nothing is compiled here.
LIBRARIES are feature names compiled besides the known ones, when loaded."
  (when (and nl-canvas-cache-directory (nl-canvas-cache--functions))
    (let ((sources (nl-canvas-cache--sources libraries)))
      (unless (cl-every (lambda (s) (member s nl-canvas-cache--tried)) sources)
        (setq nl-canvas-cache--tried
              (delete-dups (append sources nl-canvas-cache--tried)))
        (unless (nl-canvas-cache-load libraries)
          (nl-canvas-cache--spawn sources))))))

(defun nl-canvas-cache-now ()
  "Compile the loops in this process."
  (nl-canvas-compile)
  (when (featurep 'nl-canvas-gpu) (nl-canvas-gpu-compile)))

(provide 'nl-canvas-cache)
;;; nl-canvas-cache.el ends here
