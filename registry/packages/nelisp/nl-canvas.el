;;; nl-canvas.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas"
 :version "0.5.9"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-0.5.9.tar.gz" :sha256 "sha256-1dc6b7f019b53ddfbd08937d3dda44607b32561641c006dfa362188301745677") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-canvas" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-0.5.9.tar.gz" :sha256 "sha256-1dc6b7f019b53ddfbd08937d3dda44607b32561641c006dfa362188301745677") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-canvas" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas)))))

;;; nl-canvas.el ends here
