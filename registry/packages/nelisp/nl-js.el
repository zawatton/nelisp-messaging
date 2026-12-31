;;; nl-js.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-js"
 :version "0.1.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-js-0.1.0.tar.gz" :sha256 "sha256-e979f966884e6a24dea63cbf8b2c5f80b47ce4f248ee4a41b31818e411b7b193") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-js" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-js)))
   (x86_64-windows :source (:type url :url "file://dist/nl-js-0.1.0.tar.gz" :sha256 "sha256-e979f966884e6a24dea63cbf8b2c5f80b47ce4f248ee4a41b31818e411b7b193") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-js" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-js)))))

;;; nl-js.el ends here
