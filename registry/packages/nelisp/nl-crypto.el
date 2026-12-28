;;; nl-crypto.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-crypto"
 :version "0.1.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-crypto-0.1.0.tar.gz" :sha256 "sha256-a20b25a3159a94a20ab529adac85252f595bbf08567854178f919046c633e4de") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-crypto" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-crypto)))
   (x86_64-windows :source (:type url :url "file://dist/nl-crypto-0.1.0.tar.gz" :sha256 "sha256-a20b25a3159a94a20ab529adac85252f595bbf08567854178f919046c633e4de") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-crypto" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-crypto)))))

;;; nl-crypto.el ends here
