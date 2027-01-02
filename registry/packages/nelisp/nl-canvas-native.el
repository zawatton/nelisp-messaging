;;; nl-canvas-native.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas-native"
 :version "0.1.4"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-native-0.1.4.tar.gz" :sha256 "sha256-80699db83c6b6eb5a724635d4049e15f1daa32d742ac9e5116e92e79d9c00883") :dependencies ("nl-canvas") :install (:type build :build-system emacs-package :pname "nl-canvas-native" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-native)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-native-0.1.4.tar.gz" :sha256 "sha256-80699db83c6b6eb5a724635d4049e15f1daa32d742ac9e5116e92e79d9c00883") :dependencies ("nl-canvas") :install (:type build :build-system emacs-package :pname "nl-canvas-native" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-native)))))

;;; nl-canvas-native.el ends here
