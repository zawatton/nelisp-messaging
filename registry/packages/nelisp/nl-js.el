;;; nl-js.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-js"
 :version "0.3.4"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-js-0.3.4.tar.gz" :sha256 "sha256-dd9074f1e0e978048b63f7599e803031fbd423f8b72e84063aad2656d7f12a3f") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-js" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-js)))
   (x86_64-windows :source (:type url :url "file://dist/nl-js-0.3.4.tar.gz" :sha256 "sha256-dd9074f1e0e978048b63f7599e803031fbd423f8b72e84063aad2656d7f12a3f") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-js" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-js)))))

;;; nl-js.el ends here
