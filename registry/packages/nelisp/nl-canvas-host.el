;;; nl-canvas-host.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas-host"
 :version "0.8.6"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-host-0.8.6.tar.gz" :sha256 "sha256-8a0c2a5cfb0c63c48dbd13c8033d5fbc3ae1c40a636a0620bb6ed80e6faae3bf") :dependencies ("nl-js" "nl-canvas" "nl-image") :install (:type build :build-system emacs-package :pname "nl-canvas-host" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-host)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-host-0.8.6.tar.gz" :sha256 "sha256-8a0c2a5cfb0c63c48dbd13c8033d5fbc3ae1c40a636a0620bb6ed80e6faae3bf") :dependencies ("nl-js" "nl-canvas" "nl-image") :install (:type build :build-system emacs-package :pname "nl-canvas-host" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-host)))))

;;; nl-canvas-host.el ends here
