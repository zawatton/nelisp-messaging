;;; readme.el --- run the examples of READMEs -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;; Evaluate the Lisp blocks of each README given, then run three ticks of every window.
(defvar nl-canvas-cache-directory)
(setq nl-canvas-cache-directory nil)
(defvar readme-failed nil)
(dolist (file command-line-args-left)
  (let ((n 0) blocks)
    (with-temp-buffer (insert-file-contents file)
      (while (re-search-forward "^#\\+begin_src \\(emacs-lisp\\|elisp\\|lisp\\)[^\n]*\n" nil t)
        (let ((b (point))) (re-search-forward "^#\\+end_src") (push (buffer-substring b (match-beginning 0)) blocks))))
    (dolist (text (nreverse blocks))
      (setq n (1+ n))
      (condition-case err
          (with-temp-buffer (insert text) (goto-char (point-min))
            (let (form forms) (while (setq form (condition-case nil (read (current-buffer)) (end-of-file nil))) (push form forms))
              (dolist (f (nreverse forms)) (eval f t)))
            (when (boundp 'nl-canvas-window--states)
              (setq nl-canvas-window-visible-function (lambda (_) t))
              (dolist (st (copy-sequence nl-canvas-window--states))
                (dotimes (i 3) (nl-canvas-window--step st (+ 1000 (* i 0.05))))
                (when (nl-canvas-window--state-stopped st) (error "stopped: %s" (with-current-buffer (nl-canvas-window--log-buffer st) (buffer-string))))
                (kill-buffer (nl-canvas-window--state-buffer st))))
            (princ (format "ok   %s block %d\n" file n)))
        (error (setq readme-failed t) (princ (format "FAIL %s block %d: %S\n" file n err)) (when (boundp 'nl-canvas-window--states) (setq nl-canvas-window--states nil)))))))
(setq command-line-args-left nil)
(kill-emacs (if readme-failed 1 0))
