;;; nl-jsregexp.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-jsregexp"
 :version "0.1.1"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-jsregexp-0.1.1.tar.gz" :sha256 "sha256-a557f8d8de76ddb46222952bd6f26053ba1eb221f95180ffe3aad6fc762e0e10") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-jsregexp" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-jsregexp)))
   (x86_64-windows :source (:type url :url "file://dist/nl-jsregexp-0.1.1.tar.gz" :sha256 "sha256-a557f8d8de76ddb46222952bd6f26053ba1eb221f95180ffe3aad6fc762e0e10") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-jsregexp" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-jsregexp)))))

;;; nl-jsregexp.el ends here
