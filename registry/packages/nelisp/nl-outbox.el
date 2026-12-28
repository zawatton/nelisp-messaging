;;; nl-outbox.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-outbox"
 :version "0.1.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-outbox-0.1.0.tar.gz" :sha256 "sha256-496e694bbd56ab82678413dbfb0d60d6eab1b8799b9cbeebfef8875f082c67bb") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-outbox" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-outbox)))
   (x86_64-windows :source (:type url :url "file://dist/nl-outbox-0.1.0.tar.gz" :sha256 "sha256-496e694bbd56ab82678413dbfb0d60d6eab1b8799b9cbeebfef8875f082c67bb") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-outbox" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-outbox)))))

;;; nl-outbox.el ends here
