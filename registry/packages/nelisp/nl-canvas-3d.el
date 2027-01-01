;;; nl-canvas-3d.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas-3d"
 :version "0.1.2"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-3d-0.1.2.tar.gz" :sha256 "sha256-11aa5bcaf19a0a20142d60df723c99fd6a4edde05cf97892d78e6e11420d0171") :dependencies ("nl-webgl" "nl-canvas" "nl-canvas-window") :install (:type build :build-system emacs-package :pname "nl-canvas-3d" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-3d)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-3d-0.1.2.tar.gz" :sha256 "sha256-11aa5bcaf19a0a20142d60df723c99fd6a4edde05cf97892d78e6e11420d0171") :dependencies ("nl-webgl" "nl-canvas" "nl-canvas-window") :install (:type build :build-system emacs-package :pname "nl-canvas-3d" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-3d)))))

;;; nl-canvas-3d.el ends here
