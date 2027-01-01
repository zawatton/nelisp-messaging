;;; nl-canvas-native.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas-native"
 :version "0.1.2"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-native-0.1.2.tar.gz" :sha256 "sha256-af817ac1f5879687f381a3b57f0d5d9b7e1746ffd7998bcfba8dc2a03e395635") :dependencies ("nl-canvas") :install (:type build :build-system emacs-package :pname "nl-canvas-native" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-native)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-native-0.1.2.tar.gz" :sha256 "sha256-af817ac1f5879687f381a3b57f0d5d9b7e1746ffd7998bcfba8dc2a03e395635") :dependencies ("nl-canvas") :install (:type build :build-system emacs-package :pname "nl-canvas-native" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-native)))))

;;; nl-canvas-native.el ends here
