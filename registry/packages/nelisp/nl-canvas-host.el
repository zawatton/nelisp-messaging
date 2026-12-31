;;; nl-canvas-host.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas-host"
 :version "0.8.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-host-0.8.0.tar.gz" :sha256 "sha256-2ca71c2d8f43374138ccb3073c879408f13c5383b29d8dd13df361c2fe5bc39d") :dependencies ("nl-js" "nl-canvas" "nl-image") :install (:type build :build-system emacs-package :pname "nl-canvas-host" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-host)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-host-0.8.0.tar.gz" :sha256 "sha256-2ca71c2d8f43374138ccb3073c879408f13c5383b29d8dd13df361c2fe5bc39d") :dependencies ("nl-js" "nl-canvas" "nl-image") :install (:type build :build-system emacs-package :pname "nl-canvas-host" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-host)))))

;;; nl-canvas-host.el ends here
