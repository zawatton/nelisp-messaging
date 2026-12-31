;;; nl-canvas-view.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas-view"
 :version "0.1.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-view-0.1.0.tar.gz" :sha256 "sha256-849f6b79282660bf6845160c1cb1f7252656e8a3128b3dfaa5f082a6bbd52551") :dependencies ("nl-js" "nl-canvas" "nl-image" "nl-canvas-host") :install (:type build :build-system emacs-package :pname "nl-canvas-view" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-view)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-view-0.1.0.tar.gz" :sha256 "sha256-849f6b79282660bf6845160c1cb1f7252656e8a3128b3dfaa5f082a6bbd52551") :dependencies ("nl-js" "nl-canvas" "nl-image" "nl-canvas-host") :install (:type build :build-system emacs-package :pname "nl-canvas-view" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-view)))))

;;; nl-canvas-view.el ends here
