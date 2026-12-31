;;; nl-js.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-js"
 :version "0.2.5"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-js-0.2.5.tar.gz" :sha256 "sha256-f8b499fd0290d1f7753bfc32b76f01ac9f711cd9d20f0139e60b4af237ef35f1") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-js" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-js)))
   (x86_64-windows :source (:type url :url "file://dist/nl-js-0.2.5.tar.gz" :sha256 "sha256-f8b499fd0290d1f7753bfc32b76f01ac9f711cd9d20f0139e60b4af237ef35f1") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-js" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-js)))))

;;; nl-js.el ends here
