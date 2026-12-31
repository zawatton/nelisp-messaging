;;; nl-canvas.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas"
 :version "0.5.1"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-0.5.1.tar.gz" :sha256 "sha256-5c2ac48f1430b7b8046b7c3d481834bb8c62ce3281b39a0137a3e1cee1fbe85b") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-canvas" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-0.5.1.tar.gz" :sha256 "sha256-5c2ac48f1430b7b8046b7c3d481834bb8c62ce3281b39a0137a3e1cee1fbe85b") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-canvas" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas)))))

;;; nl-canvas.el ends here
