;;; nl-canvas.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas"
 :version "0.5.3"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-0.5.3.tar.gz" :sha256 "sha256-330d14cf0cffa26a99e3e823b2e50ad10a6a264f57e7fc87771ef542af797f2c") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-canvas" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-0.5.3.tar.gz" :sha256 "sha256-330d14cf0cffa26a99e3e823b2e50ad10a6a264f57e7fc87771ef542af797f2c") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-canvas" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas)))))

;;; nl-canvas.el ends here
