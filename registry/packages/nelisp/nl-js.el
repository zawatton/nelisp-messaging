;;; nl-js.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-js"
 :version "0.2.4"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-js-0.2.4.tar.gz" :sha256 "sha256-77e08e5817fd34b9242f0feaadb39ebebba8c1da7df3a891cb8b34c3ca3b5179") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-js" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-js)))
   (x86_64-windows :source (:type url :url "file://dist/nl-js-0.2.4.tar.gz" :sha256 "sha256-77e08e5817fd34b9242f0feaadb39ebebba8c1da7df3a891cb8b34c3ca3b5179") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-js" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-js)))))

;;; nl-js.el ends here
