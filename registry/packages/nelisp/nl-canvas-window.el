;;; nl-canvas-window.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas-window"
 :version "0.1.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-window-0.1.0.tar.gz" :sha256 "sha256-bc5183180eb6f64feffed32c6b105e8e1ff8e4ce8c1adfa5b37b0a41ec0e792a") :dependencies ("nl-canvas") :install (:type build :build-system emacs-package :pname "nl-canvas-window" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-window)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-window-0.1.0.tar.gz" :sha256 "sha256-bc5183180eb6f64feffed32c6b105e8e1ff8e4ce8c1adfa5b37b0a41ec0e792a") :dependencies ("nl-canvas") :install (:type build :build-system emacs-package :pname "nl-canvas-window" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-window)))))

;;; nl-canvas-window.el ends here
