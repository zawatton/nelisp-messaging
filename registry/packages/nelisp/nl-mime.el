;;; nl-mime.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-mime"
 :version "0.1.1"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-mime-0.1.1.tar.gz" :sha256 "sha256-b9d0dd71b1aaed98bd1ea0fd6ee505c152edc5e38d6fad971f73a8407116941b") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-mime" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-mime)))
   (x86_64-windows :source (:type url :url "file://dist/nl-mime-0.1.1.tar.gz" :sha256 "sha256-b9d0dd71b1aaed98bd1ea0fd6ee505c152edc5e38d6fad971f73a8407116941b") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-mime" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-mime)))))

;;; nl-mime.el ends here
