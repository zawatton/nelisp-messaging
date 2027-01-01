;;; nl-canvas-view.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas-view"
 :version "0.4.2"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-view-0.4.2.tar.gz" :sha256 "sha256-db49b0b78a95773031f240ec110d82b6e39ccc4c115a5d6f642f5968ba0865f7") :dependencies ("nl-js" "nl-canvas" "nl-image" "nl-canvas-host" "nl-canvas-window") :install (:type build :build-system emacs-package :pname "nl-canvas-view" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-view)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-view-0.4.2.tar.gz" :sha256 "sha256-db49b0b78a95773031f240ec110d82b6e39ccc4c115a5d6f642f5968ba0865f7") :dependencies ("nl-js" "nl-canvas" "nl-image" "nl-canvas-host" "nl-canvas-window") :install (:type build :build-system emacs-package :pname "nl-canvas-view" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-view)))))

;;; nl-canvas-view.el ends here
