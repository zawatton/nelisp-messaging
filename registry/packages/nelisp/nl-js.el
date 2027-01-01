;;; nl-js.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-js"
 :version "0.3.2"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-js-0.3.2.tar.gz" :sha256 "sha256-f37302c531070a715255ad510b0c517f9628e54685b151a6fadcec010c577d56") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-js" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-js)))
   (x86_64-windows :source (:type url :url "file://dist/nl-js-0.3.2.tar.gz" :sha256 "sha256-f37302c531070a715255ad510b0c517f9628e54685b151a6fadcec010c577d56") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-js" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-js)))))

;;; nl-js.el ends here
