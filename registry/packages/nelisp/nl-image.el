;;; nl-image.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-image"
 :version "0.1.1"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-image-0.1.1.tar.gz" :sha256 "sha256-a5af461ea8d0045edc79a0a1bddd4074bf1d47e7e42185f2eb6616d8d67526b0") :dependencies ("nl-canvas") :install (:type build :build-system emacs-package :pname "nl-image" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-image)))
   (x86_64-windows :source (:type url :url "file://dist/nl-image-0.1.1.tar.gz" :sha256 "sha256-a5af461ea8d0045edc79a0a1bddd4074bf1d47e7e42185f2eb6616d8d67526b0") :dependencies ("nl-canvas") :install (:type build :build-system emacs-package :pname "nl-image" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-image)))))

;;; nl-image.el ends here
