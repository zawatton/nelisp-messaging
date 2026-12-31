;;; nl-canvas-view.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas-view"
 :version "0.2.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-view-0.2.0.tar.gz" :sha256 "sha256-a3dc68ec1d98a2ec6f1f3d6a1d387e08ba7d84da85e4f3830cd1b538dad23a22") :dependencies ("nl-js" "nl-canvas" "nl-image" "nl-canvas-host") :install (:type build :build-system emacs-package :pname "nl-canvas-view" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-view)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-view-0.2.0.tar.gz" :sha256 "sha256-a3dc68ec1d98a2ec6f1f3d6a1d387e08ba7d84da85e4f3830cd1b538dad23a22") :dependencies ("nl-js" "nl-canvas" "nl-image" "nl-canvas-host") :install (:type build :build-system emacs-package :pname "nl-canvas-view" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-view)))))

;;; nl-canvas-view.el ends here
