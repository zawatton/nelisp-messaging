;;; nl-maildir.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-maildir"
 :version "0.1.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-maildir-0.1.0.tar.gz" :sha256 "sha256-5319362251cb616927209fbbaba973bd0bf03cd7fb5686dce6654e65b9eed73e") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-maildir" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-maildir)))
   (x86_64-windows :source (:type url :url "file://dist/nl-maildir-0.1.0.tar.gz" :sha256 "sha256-5319362251cb616927209fbbaba973bd0bf03cd7fb5686dce6654e65b9eed73e") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-maildir" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-maildir)))))

;;; nl-maildir.el ends here
