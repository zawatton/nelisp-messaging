;;; nl-canvas-view.el --- Run a canvas page live in a buffer -*- lexical-binding: t; -*-

;;; Commentary:

;; `nl-canvas-view-file' runs an HTML page or script with `nl-canvas-host'
;; and shows its first canvas in a buffer: animation from one timer, keys and
;; mouse sent to the page, console and errors in a log buffer.

;;; Code:

;; The settings which moved to `nl-canvas-window' keep their old names.  The
;; aliases come before its definitions; a value set when it was already loaded
;; is carried over.
(dolist (name '("fps" "scale" "data-type" "ready-data-type" "gc-threshold"
                "key-release" "visible-function"))
  (let ((old (intern (concat "nl-canvas-view-" name)))
        (new (intern (concat "nl-canvas-window-" name))))
    (when (and (boundp old) (boundp new))
      (set new (symbol-value old)))))
(define-obsolete-variable-alias 'nl-canvas-view-fps
  'nl-canvas-window-fps "0.4.0")
(define-obsolete-variable-alias 'nl-canvas-view-scale
  'nl-canvas-window-scale "0.4.0")
(define-obsolete-variable-alias 'nl-canvas-view-data-type
  'nl-canvas-window-data-type "0.4.0")
(define-obsolete-variable-alias 'nl-canvas-view-ready-data-type
  'nl-canvas-window-ready-data-type "0.4.0")
(define-obsolete-variable-alias 'nl-canvas-view-gc-threshold
  'nl-canvas-window-gc-threshold "0.4.0")
(define-obsolete-variable-alias 'nl-canvas-view-key-release
  'nl-canvas-window-key-release "0.4.0")
(define-obsolete-variable-alias 'nl-canvas-view-visible-function
  'nl-canvas-window-visible-function "0.4.0")

(require 'cl-lib)
(require 'nl-canvas-host)
(require 'nl-canvas-window)


(defgroup nl-canvas-view nil
  "Canvas pages in a buffer."
  :group 'multimedia)

(defcustom nl-canvas-view-load-time-limit 30
  "Seconds the scripts of a page may take while it loads."
  :type 'number)

(defcustom nl-canvas-view-frame-time-limit 2
  "Seconds one later entry into the page (frame, timer, event) may take."
  :type 'number)

(defcustom nl-canvas-view-compile t
  "Non-nil to byte compile the drawing loops when a page is opened."
  :type 'boolean)

(defvar-local nl-canvas-view--host nil)
(defvar-local nl-canvas-view--source nil
  "(FILE-OR-SOURCE . OPTIONS) of the page, for reload.")

;;;; The mode

(defalias 'nl-canvas-view-send-key #'nl-canvas-window-send-key)
(defalias 'nl-canvas-view-mouse #'nl-canvas-window-mouse)
(defalias 'nl-canvas-view-toggle-pause #'nl-canvas-window-toggle-pause)
(defalias 'nl-canvas-view-show-log #'nl-canvas-window-show-log)

(defun nl-canvas-view-reload ()
  "Run the page of this buffer again."
  (interactive)
  (nl-canvas-window--stop-timer)
  (nl-canvas-view--start (car nl-canvas-view--source)
                         (cdr nl-canvas-view--source)))

(defvar nl-canvas-view-mode-map
  (let ((map (nl-canvas-window--define-keys (make-sparse-keymap)
                                            #'nl-canvas-view-send-key
                                            #'nl-canvas-view-mouse
                                            #'nl-canvas-view-toggle-pause
                                            #'nl-canvas-view-show-log)))
    (define-key map (kbd "C-c C-r") #'nl-canvas-view-reload)
    map)
  "Keys of `nl-canvas-view-mode'.")

(define-derived-mode nl-canvas-view-mode nl-canvas-window-mode "Canvas"
  "Major mode of a buffer running a canvas page."
  ;; nemacs' `define-derived-mode' does not install the map itself.
  (when (fboundp 'use-local-map)
    (use-local-map nl-canvas-view-mode-map)))

(defun nl-canvas-view--client (host error-cell)
  "The `nl-canvas-window' client of the page HOST.
ERROR-CELL is a cons whose car the page's error callback sets."
  (make-nl-canvas-window-client
   :advance (lambda (time)
              (let ((skip (1- (floor (/ time nl-canvas-host--frame-ms)))))
                (when (> skip (nl-canvas-host-vsync host))
                  (setf (nl-canvas-host-vsync host) skip)))
              (setcar error-cell nil)
              (nl-canvas-host-frame host time)
              (when (car error-cell)
                (error "%s" (car error-cell))))
   :picture (lambda () (nl-canvas-host-canvas host))
   :key (lambda (type key code modifiers)
          (nl-canvas-host-key host type key code modifiers))
   :mouse (lambda (type x y button modifiers count)
            (if (eq type 'wheel)
                (nl-canvas-host-wheel host x y button nil modifiers)
              (nl-canvas-host-mouse host type x y button modifiers count)))))

(defun nl-canvas-view--start (source options)
  "Open the page SOURCE with OPTIONS in the current view buffer."
  (let* ((log (get-buffer-create
               (format "*nl-canvas-view log: %s*" (buffer-name))))
         (failed (list nil))
         host)
    (setq nl-canvas-view--source (cons source options))
    (with-current-buffer log
      (let ((inhibit-read-only t)) (erase-buffer)))
    (setq host
          ;; Translating a library makes much garbage: collecting it at the usual
          ;; threshold took four fifths of the time to open a three.js page.
          (let ((gc-cons-threshold (max gc-cons-threshold (or nl-canvas-window-gc-threshold 0))))
            (apply #'nl-canvas-host-open source
                   :console (lambda (level text)
                              (nl-canvas-window--log log (format "[%s] %s" level text)))
                   :error (lambda (text)
                            (setcar failed text)
                            (nl-canvas-window--log log (concat "Error: " text)))
                   :time-limit nl-canvas-view-load-time-limit
                   :compile nl-canvas-view-compile
                   options)))
    (setq nl-canvas-view--host host)
    (setf (nl-js-realm-time-limit (nl-canvas-host-realm host))
          nl-canvas-view-frame-time-limit)
    (when (car failed)
      (message "nl-canvas-view: the page reported errors (C-c C-l)"))
    ;; The host has seen to the compiled code, or :compile says to leave it.
    (let ((state (let ((nl-canvas-cache-directory nil))
                   (nl-canvas-window--attach
                    (nl-canvas-view--client host failed) "nl-canvas-view" log))))
      (unless (nl-canvas-window--state-image state)
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert "The page has no canvas.\n")))
      state)))

(defun nl-canvas-view--open (source name options)
  "Show the page SOURCE in a new view buffer for NAME with OPTIONS."
  (let ((buffer (generate-new-buffer (format "*canvas: %s*" name))))
    (switch-to-buffer buffer)
    (nl-canvas-view-mode)
    (condition-case err
        (nl-canvas-view--start source options)
      (error (kill-buffer buffer)
             (signal (car err) (cdr err))))
    buffer))

;;;###autoload
(defun nl-canvas-view-file (file &rest options)
  "Run the HTML page or script FILE in a buffer and return the buffer.
OPTIONS are passed to `nl-canvas-host-open'."
  (interactive "fCanvas page: ")
  (let ((file (expand-file-name file)))
    (unless (file-readable-p file)
      (user-error "Cannot read %s" file))
    (nl-canvas-view--open file (file-name-nondirectory file) options)))

;;;###autoload
(defun nl-canvas-view-source (source &optional name &rest options)
  "Run the page or script text SOURCE in a buffer and return the buffer.
NAME labels the buffer; OPTIONS are passed to `nl-canvas-host-open'."
  (nl-canvas-view--open source (or name "source") options))

(provide 'nl-canvas-view)
;;; nl-canvas-view.el ends here
