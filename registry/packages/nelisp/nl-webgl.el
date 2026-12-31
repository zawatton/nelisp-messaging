;;; nl-webgl.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-webgl"
 :version "0.3.1"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-webgl-0.3.1.tar.gz" :sha256 "sha256-4eab63c76a3532c7da5ce9716d2fc48d54f98c70a73335febea45ec647ab3636") :dependencies ("nl-glsl" "nl-js" "nl-canvas" "nl-image") :install (:type build :build-system emacs-package :pname "nl-webgl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl)))
   (x86_64-windows :source (:type url :url "file://dist/nl-webgl-0.3.1.tar.gz" :sha256 "sha256-4eab63c76a3532c7da5ce9716d2fc48d54f98c70a73335febea45ec647ab3636") :dependencies ("nl-glsl" "nl-js" "nl-canvas" "nl-image") :install (:type build :build-system emacs-package :pname "nl-webgl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl)))))

;;; nl-webgl.el ends here
