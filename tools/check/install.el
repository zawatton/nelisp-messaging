;;; install.el --- Install the recipes into a scratch nelix profile  -*- lexical-binding: t; -*-

;; NL_SCRATCH holds store, profiles and source cache; NL_REGISTRY_ROOT is the
;; tree holding registry/ and dist/.  Prints "NAME DIRECTORY" per package.

(setq load-prefer-newer t)
(require 'nelix-registry)
(require 'nelix-builder)

(let* ((scratch (file-name-as-directory (getenv "NL_SCRATCH")))
       (tree (file-name-as-directory (getenv "NL_REGISTRY_ROOT")))
       (default-directory tree))
  (setq nelix-store-root (concat scratch "store")
        nelix-profile-root (concat scratch "profiles")
        nelix-fetch-cache-directory (concat scratch "sources")
        nelix-registry-include-packaged-root nil)
  (nelix-registry-load-root (concat tree "registry"))
  (dolist (name command-line-args-left)
    (let ((report (nelix-native-install name "scratch" 'x86_64-linux)))
      (princ (format "installed %s %s\n" name (plist-get report :store-path)))))
  (setq command-line-args-left nil))
