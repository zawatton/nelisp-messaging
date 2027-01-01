;;; nl-canvas-window.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas-window"
 :version "0.1.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-window-0.1.0.tar.gz" :sha256 "sha256-6e443a04a28ca194ae235b6ae4574f3fb6c90d0182e6c39624e956b70fab6e8d") :dependencies ("nl-canvas") :install (:type build :build-system emacs-package :pname "nl-canvas-window" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-window)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-window-0.1.0.tar.gz" :sha256 "sha256-6e443a04a28ca194ae235b6ae4574f3fb6c90d0182e6c39624e956b70fab6e8d") :dependencies ("nl-canvas") :install (:type build :build-system emacs-package :pname "nl-canvas-window" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-window)))))

;;; nl-canvas-window.el ends here
