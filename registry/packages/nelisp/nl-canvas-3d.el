;;; nl-canvas-3d.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas-3d"
 :version "0.1.1"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-3d-0.1.1.tar.gz" :sha256 "sha256-b6ab5919abdb9aafcecda934e2b5231e438eeb5814baa400adaed2ed4976fa8e") :dependencies ("nl-webgl" "nl-canvas" "nl-canvas-window") :install (:type build :build-system emacs-package :pname "nl-canvas-3d" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-3d)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-3d-0.1.1.tar.gz" :sha256 "sha256-b6ab5919abdb9aafcecda934e2b5231e438eeb5814baa400adaed2ed4976fa8e") :dependencies ("nl-webgl" "nl-canvas" "nl-canvas-window") :install (:type build :build-system emacs-package :pname "nl-canvas-3d" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-3d)))))

;;; nl-canvas-3d.el ends here
