;;; js-run.el --- run JavaScript files with nl-js -*- lexical-binding: t; -*-

(require 'nl-js)

(dolist (file command-line-args-left)
  (let ((realm (nl-js-make-realm
                :console (lambda (_level text)
                           (princ (concat text "\n"))))))
    (condition-case err
        (progn
          (nl-js-run realm (with-temp-buffer
                             (let ((coding-system-for-read 'utf-8-unix))
                               (insert-file-contents file))
                             (buffer-string)))
          (let ((now 0))
            (while (and (< now 60000) (nl-js-pending-p realm))
              (setq now (+ now 16))
              (nl-js-run-timers realm now)
              (nl-js-run-frame realm now))))
      (nl-js-uncaught (princ (format "Uncaught %s\n" (cadr err)))))))
(setq command-line-args-left nil)
;;; js-run.el ends here
