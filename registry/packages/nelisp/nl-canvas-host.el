;;; nl-canvas-host.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas-host"
 :version "0.8.4"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-host-0.8.4.tar.gz" :sha256 "sha256-fed5d107afc779bbe2aec34779e60c6c72a2ca2850e7123f1548d7cc957eaf0a") :dependencies ("nl-js" "nl-canvas" "nl-image") :install (:type build :build-system emacs-package :pname "nl-canvas-host" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-host)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-host-0.8.4.tar.gz" :sha256 "sha256-fed5d107afc779bbe2aec34779e60c6c72a2ca2850e7123f1548d7cc957eaf0a") :dependencies ("nl-js" "nl-canvas" "nl-image") :install (:type build :build-system emacs-package :pname "nl-canvas-host" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-host)))))

;;; nl-canvas-host.el ends here
