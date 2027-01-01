;;; nl-canvas-host.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas-host"
 :version "0.8.1"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-host-0.8.1.tar.gz" :sha256 "sha256-bd4447795659928cf3a11679af70130464e949e41b442f9779aef979b70d5086") :dependencies ("nl-js" "nl-canvas" "nl-image") :install (:type build :build-system emacs-package :pname "nl-canvas-host" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-host)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-host-0.8.1.tar.gz" :sha256 "sha256-bd4447795659928cf3a11679af70130464e949e41b442f9779aef979b70d5086") :dependencies ("nl-js" "nl-canvas" "nl-image") :install (:type build :build-system emacs-package :pname "nl-canvas-host" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-host)))))

;;; nl-canvas-host.el ends here
