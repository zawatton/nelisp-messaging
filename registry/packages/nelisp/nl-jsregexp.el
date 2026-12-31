;;; nl-jsregexp.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-jsregexp"
 :version "0.1.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-jsregexp-0.1.0.tar.gz" :sha256 "sha256-31eb5d6f12b5912b9f1e7374ad644014fe45bfcb3b3e5e2f395d3a1898615939") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-jsregexp" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-jsregexp)))
   (x86_64-windows :source (:type url :url "file://dist/nl-jsregexp-0.1.0.tar.gz" :sha256 "sha256-31eb5d6f12b5912b9f1e7374ad644014fe45bfcb3b3e5e2f395d3a1898615939") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-jsregexp" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-jsregexp)))))

;;; nl-jsregexp.el ends here
