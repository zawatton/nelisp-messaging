;;; nl-canvas-view.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas-view"
 :version "0.3.1"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-view-0.3.1.tar.gz" :sha256 "sha256-4f08919d430f4a2409bbd1812073f7ebddd2f42eb7615991798edd27349bc6f1") :dependencies ("nl-js" "nl-canvas" "nl-image" "nl-canvas-host") :install (:type build :build-system emacs-package :pname "nl-canvas-view" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-view)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-view-0.3.1.tar.gz" :sha256 "sha256-4f08919d430f4a2409bbd1812073f7ebddd2f42eb7615991798edd27349bc6f1") :dependencies ("nl-js" "nl-canvas" "nl-image" "nl-canvas-host") :install (:type build :build-system emacs-package :pname "nl-canvas-view" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-view)))))

;;; nl-canvas-view.el ends here
