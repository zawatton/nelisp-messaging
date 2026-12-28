;;; nl-qr.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-qr"
 :version "0.1.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-qr-0.1.0.tar.gz" :sha256 "sha256-582d7f403473509a4cd60c578fff04ab2854b297f374b573b2755c2118c9d10f") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-qr" :load-paths ("src") :extra-data-paths ("README.org" "src/third-party/README") :features (nl-qr)))
   (x86_64-windows :source (:type url :url "file://dist/nl-qr-0.1.0.tar.gz" :sha256 "sha256-582d7f403473509a4cd60c578fff04ab2854b297f374b573b2755c2118c9d10f") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-qr" :load-paths ("src") :extra-data-paths ("README.org" "src/third-party/README") :features (nl-qr)))))

;;; nl-qr.el ends here
