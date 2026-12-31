;;; nl-canvas.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas"
 :version "0.4.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-0.4.0.tar.gz" :sha256 "sha256-62045caaa2f8c72ffc75b362c5a125096773f5e44ca5bafdc041fa0b02eb24ce") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-canvas" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-0.4.0.tar.gz" :sha256 "sha256-62045caaa2f8c72ffc75b362c5a125096773f5e44ca5bafdc041fa0b02eb24ce") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-canvas" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas)))))

;;; nl-canvas.el ends here
