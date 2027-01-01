;;; nl-thrift.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-thrift"
 :version "0.1.1"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-thrift-0.1.1.tar.gz" :sha256 "sha256-9cd9de2847ffa7be88b33c30307cc794628e19deaaf198aef0bb15f72a73a6fd") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-thrift" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-thrift)))
   (x86_64-windows :source (:type url :url "file://dist/nl-thrift-0.1.1.tar.gz" :sha256 "sha256-9cd9de2847ffa7be88b33c30307cc794628e19deaaf198aef0bb15f72a73a6fd") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-thrift" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-thrift)))))

;;; nl-thrift.el ends here
