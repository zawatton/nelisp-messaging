;;; nl-outbox.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-outbox"
 :version "0.1.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-outbox-0.1.0.tar.gz" :sha256 "sha256-356f18f7a5eefb9bc68b94b1e4d9820451e5dbed84bd8dac170c7b0a6ad1f570") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-outbox" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-outbox)))
   (x86_64-windows :source (:type url :url "file://dist/nl-outbox-0.1.0.tar.gz" :sha256 "sha256-356f18f7a5eefb9bc68b94b1e4d9820451e5dbed84bd8dac170c7b0a6ad1f570") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-outbox" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-outbox)))))

;;; nl-outbox.el ends here
