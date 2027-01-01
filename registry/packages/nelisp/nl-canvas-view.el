;;; nl-canvas-view.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas-view"
 :version "0.4.1"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-view-0.4.1.tar.gz" :sha256 "sha256-28491d3b839b2a1c2e0c02c8570f98ec67caa19337a6ba2cc1b36b657ba55026") :dependencies ("nl-js" "nl-canvas" "nl-image" "nl-canvas-host" "nl-canvas-window") :install (:type build :build-system emacs-package :pname "nl-canvas-view" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-view)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-view-0.4.1.tar.gz" :sha256 "sha256-28491d3b839b2a1c2e0c02c8570f98ec67caa19337a6ba2cc1b36b657ba55026") :dependencies ("nl-js" "nl-canvas" "nl-image" "nl-canvas-host" "nl-canvas-window") :install (:type build :build-system emacs-package :pname "nl-canvas-view" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-view)))))

;;; nl-canvas-view.el ends here
