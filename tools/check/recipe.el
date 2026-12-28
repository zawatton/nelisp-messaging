;;; recipe.el --- nelix recipe from a manifest.el  -*- lexical-binding: t; -*-

(defun nl-recipe--manifest (file)
  (with-temp-buffer
    (insert-file-contents file)
    (read (current-buffer))))

(defun nl-recipe-version ()
  (princ (plist-get (nl-recipe--manifest (pop command-line-args-left))
                    :version)))

(defun nl-recipe-write ()
  "Write a recipe; arguments are PACKAGE-DIR OUTPUT URL HASH."
  (let* ((dir (pop command-line-args-left))
         (out (pop command-line-args-left))
         (url (pop command-line-args-left))
         (hash (pop command-line-args-left))
         (manifest (nl-recipe--manifest (expand-file-name "manifest.el" dir)))
         (name (plist-get manifest :name))
         (extra (cons "README.org"
                      (and (file-exists-p
                            (expand-file-name "src/third-party/README" dir))
                           '("src/third-party/README"))))
         (entry (list :source (list :type 'url :url url :sha256 hash)
                      :dependencies (plist-get manifest :requires)
                      :install (list :type 'build
                                     :build-system 'emacs-package
                                     :pname name
                                     :load-paths '("src")
                                     :extra-data-paths extra
                                     :features (list (intern name))))))
    (with-temp-file out
      (let ((print-length nil) (print-level nil))
        (insert (format ";;; %s.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-\n\n" name)
                "(require 'nelix-registry)\n\n"
                "(nelix-package\n"
                (format " :name %S\n :version %S\n" name (plist-get manifest :version))
                " :class 'emacs-package\n"
                " :systems\n '(")
        (insert (mapconcat (lambda (system) (prin1-to-string (cons system entry)))
                           '(x86_64-linux x86_64-windows)
                           "\n   "))
        (insert (format "))\n\n;;; %s.el ends here\n" name))))))
