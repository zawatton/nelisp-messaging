;;; nl-thrift.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-thrift"
 :version "0.1.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-thrift-0.1.0.tar.gz" :sha256 "sha256-cee20f1d122d1d1cb4775b37586ce76997c692de3d15090fbf44d0c6c4565d66") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-thrift" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-thrift)))
   (x86_64-windows :source (:type url :url "file://dist/nl-thrift-0.1.0.tar.gz" :sha256 "sha256-cee20f1d122d1d1cb4775b37586ce76997c692de3d15090fbf44d0c6c4565d66") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-thrift" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-thrift)))))

;;; nl-thrift.el ends here
