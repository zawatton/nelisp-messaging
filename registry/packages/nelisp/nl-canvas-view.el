;;; nl-canvas-view.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas-view"
 :version "0.3.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-view-0.3.0.tar.gz" :sha256 "sha256-fa25cb0707cfa61e6ad0177ae384d4f21e173fe7e490cc2518e990ef800447ad") :dependencies ("nl-js" "nl-canvas" "nl-image" "nl-canvas-host") :install (:type build :build-system emacs-package :pname "nl-canvas-view" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-view)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-view-0.3.0.tar.gz" :sha256 "sha256-fa25cb0707cfa61e6ad0177ae384d4f21e173fe7e490cc2518e990ef800447ad") :dependencies ("nl-js" "nl-canvas" "nl-image" "nl-canvas-host") :install (:type build :build-system emacs-package :pname "nl-canvas-view" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-view)))))

;;; nl-canvas-view.el ends here
