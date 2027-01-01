;;; nl-canvas-native.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas-native"
 :version "0.1.1"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-native-0.1.1.tar.gz" :sha256 "sha256-38c98d926282dec7377028179c017d10f327628a851257116ef76030a596c4e1") :dependencies ("nl-canvas") :install (:type build :build-system emacs-package :pname "nl-canvas-native" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-native)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-native-0.1.1.tar.gz" :sha256 "sha256-38c98d926282dec7377028179c017d10f327628a851257116ef76030a596c4e1") :dependencies ("nl-canvas") :install (:type build :build-system emacs-package :pname "nl-canvas-native" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-native)))))

;;; nl-canvas-native.el ends here
