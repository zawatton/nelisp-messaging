;;; nl-webgl.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-webgl"
 :version "0.3.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-webgl-0.3.0.tar.gz" :sha256 "sha256-5753c7204fcc1a6a46989c2ba37ff742cc62cc439a1b3c8e0d3ece4848907bf0") :dependencies ("nl-glsl" "nl-js" "nl-canvas" "nl-image") :install (:type build :build-system emacs-package :pname "nl-webgl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl)))
   (x86_64-windows :source (:type url :url "file://dist/nl-webgl-0.3.0.tar.gz" :sha256 "sha256-5753c7204fcc1a6a46989c2ba37ff742cc62cc439a1b3c8e0d3ece4848907bf0") :dependencies ("nl-glsl" "nl-js" "nl-canvas" "nl-image") :install (:type build :build-system emacs-package :pname "nl-webgl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl)))))

;;; nl-webgl.el ends here
