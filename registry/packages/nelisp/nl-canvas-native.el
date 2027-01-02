;;; nl-canvas-native.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas-native"
 :version "0.1.9"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-native-0.1.9.tar.gz" :sha256 "sha256-b248a214ec38e3f200c8cb1fae0922e32b24faf58f7d48ceb9d0d0d4bc0d8687") :dependencies ("nl-canvas") :install (:type build :build-system emacs-package :pname "nl-canvas-native" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-native)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-native-0.1.9.tar.gz" :sha256 "sha256-b248a214ec38e3f200c8cb1fae0922e32b24faf58f7d48ceb9d0d0d4bc0d8687") :dependencies ("nl-canvas") :install (:type build :build-system emacs-package :pname "nl-canvas-native" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-native)))))

;;; nl-canvas-native.el ends here
