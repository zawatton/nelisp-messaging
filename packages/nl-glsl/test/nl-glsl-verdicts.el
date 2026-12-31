;;; nl-glsl-verdicts.el --- verdicts for tools/glsl-compare.sh -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with a directory of *.vert and *.frag files as argument.  Prints
;; "FILE ok|bad|internal LINE" for each.

;;; Code:

(require 'nl-glsl)

(defun nl-glsl-verdicts--read (file)
  "Return the text of FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (buffer-string)))

(defun nl-glsl-verdicts--verdict (thunk)
  "Call THUNK; return (VERDICT . LINE)."
  (condition-case err
      (progn (funcall thunk) (cons "ok" 0))
    (nl-glsl-error
     (let ((log (cadr err)))
       (cons (if (string-match-p "internal error" log) "internal" "bad")
             (if (string-match "\\`ERROR: 0:\\([0-9]+\\):" log)
                 (string-to-number (match-string 1 log))
               0))))))

(defun nl-glsl-verdicts (dir)
  "Print the verdict of every case of DIR."
  (dolist (file (directory-files dir t "\\.\\(vert\\|frag\\)\\'"))
    (let ((name (file-name-nondirectory file)))
      (cond
       ((string-match-p "\\.link\\.frag\\'" name))
       (t
        (let ((v (nl-glsl-verdicts--verdict
                  (if (string-match-p "\\.link\\.vert\\'" name)
                      (lambda ()
                        (nl-glsl-link
                         (nl-glsl-compile (nl-glsl-verdicts--read file) 'vertex)
                         (nl-glsl-compile (nl-glsl-verdicts--read
                                           (concat (file-name-sans-extension file) ".frag"))
                                          'fragment)))
                    (lambda ()
                      (nl-glsl-compile (nl-glsl-verdicts--read file)
                                       (if (string-suffix-p ".vert" name) 'vertex 'fragment)))))))
          (princ (format "%s %s %d\n"
                         (if (string-match "\\`\\(.*\\)\\.vert\\'" name)
                             (if (string-match-p "\\.link\\.vert\\'" name)
                                 (substring name 0 -5)
                               name)
                           name)
                         (car v) (cdr v)))))))))

(let ((dir (car command-line-args-left)))
  (setq command-line-args-left nil)
  (nl-glsl-verdicts dir))

;;; nl-glsl-verdicts.el ends here
