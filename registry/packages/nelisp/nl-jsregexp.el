;;; nl-jsregexp.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-jsregexp"
 :version "0.1.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-jsregexp-0.1.0.tar.gz" :sha256 "sha256-071472535875fa50f01dd83cf15fe05cef14095eebda1c212c720d85eba1d7a9") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-jsregexp" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-jsregexp)))
   (x86_64-windows :source (:type url :url "file://dist/nl-jsregexp-0.1.0.tar.gz" :sha256 "sha256-071472535875fa50f01dd83cf15fe05cef14095eebda1c212c720d85eba1d7a9") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-jsregexp" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-jsregexp)))))

;;; nl-jsregexp.el ends here
