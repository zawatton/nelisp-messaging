;;; nl-canvas.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas"
 :version "0.5.8"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-0.5.8.tar.gz" :sha256 "sha256-3ebbc3e1364a35720256f001d02f2b3ffba8c6e8c97680f09de59b637fdfca36") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-canvas" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-0.5.8.tar.gz" :sha256 "sha256-3ebbc3e1364a35720256f001d02f2b3ffba8c6e8c97680f09de59b637fdfca36") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-canvas" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas)))))

;;; nl-canvas.el ends here
