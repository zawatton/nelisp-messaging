;;; nl-canvas-view.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas-view"
 :version "0.4.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-view-0.4.0.tar.gz" :sha256 "sha256-29dcc079df67e5e4bbbe5b49488b849f31e436fdcd74fe122cd75e3595fa9d9d") :dependencies ("nl-js" "nl-canvas" "nl-image" "nl-canvas-host" "nl-canvas-window") :install (:type build :build-system emacs-package :pname "nl-canvas-view" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-view)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-view-0.4.0.tar.gz" :sha256 "sha256-29dcc079df67e5e4bbbe5b49488b849f31e436fdcd74fe122cd75e3595fa9d9d") :dependencies ("nl-js" "nl-canvas" "nl-image" "nl-canvas-host" "nl-canvas-window") :install (:type build :build-system emacs-package :pname "nl-canvas-view" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-view)))))

;;; nl-canvas-view.el ends here
