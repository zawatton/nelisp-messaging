;;; nl-canvas-native.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas-native"
 :version "0.1.7"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-native-0.1.7.tar.gz" :sha256 "sha256-b2c4aa04042510f3a92906f61026dd3c7232a1953c523a4a320c7c03e66bffb8") :dependencies ("nl-canvas") :install (:type build :build-system emacs-package :pname "nl-canvas-native" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-native)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-native-0.1.7.tar.gz" :sha256 "sha256-b2c4aa04042510f3a92906f61026dd3c7232a1953c523a4a320c7c03e66bffb8") :dependencies ("nl-canvas") :install (:type build :build-system emacs-package :pname "nl-canvas-native" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-native)))))

;;; nl-canvas-native.el ends here
