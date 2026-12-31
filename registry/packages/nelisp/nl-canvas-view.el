;;; nl-canvas-view.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas-view"
 :version "0.3.2"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-view-0.3.2.tar.gz" :sha256 "sha256-cb8c2b07cfe7f1ee77f2a667faefda256d495aa6b5406366723056c35118b145") :dependencies ("nl-js" "nl-canvas" "nl-image" "nl-canvas-host") :install (:type build :build-system emacs-package :pname "nl-canvas-view" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-view)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-view-0.3.2.tar.gz" :sha256 "sha256-cb8c2b07cfe7f1ee77f2a667faefda256d495aa6b5406366723056c35118b145") :dependencies ("nl-js" "nl-canvas" "nl-image" "nl-canvas-host") :install (:type build :build-system emacs-package :pname "nl-canvas-view" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-view)))))

;;; nl-canvas-view.el ends here
