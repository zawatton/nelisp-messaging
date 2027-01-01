;;; nl-canvas-3d.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas-3d"
 :version "0.1.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-3d-0.1.0.tar.gz" :sha256 "sha256-e90848c8dcb758481121ffd270f7453b759f5bb0d8d357db5ff8d0a1efb53e1e") :dependencies ("nl-webgl" "nl-canvas" "nl-canvas-window") :install (:type build :build-system emacs-package :pname "nl-canvas-3d" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-3d)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-3d-0.1.0.tar.gz" :sha256 "sha256-e90848c8dcb758481121ffd270f7453b759f5bb0d8d357db5ff8d0a1efb53e1e") :dependencies ("nl-webgl" "nl-canvas" "nl-canvas-window") :install (:type build :build-system emacs-package :pname "nl-canvas-3d" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-3d)))))

;;; nl-canvas-3d.el ends here
