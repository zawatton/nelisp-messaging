;;; nl-webgl.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-webgl"
 :version "0.7.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-webgl-0.7.0.tar.gz" :sha256 "sha256-dba7853a1c136b9facc495484b376b0674dde4a2f973c1b9f121c81ee1c535f2") :dependencies ("nl-glsl" "nl-canvas") :install (:type build :build-system emacs-package :pname "nl-webgl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl)))
   (x86_64-windows :source (:type url :url "file://dist/nl-webgl-0.7.0.tar.gz" :sha256 "sha256-dba7853a1c136b9facc495484b376b0674dde4a2f973c1b9f121c81ee1c535f2") :dependencies ("nl-glsl" "nl-canvas") :install (:type build :build-system emacs-package :pname "nl-webgl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl)))))

;;; nl-webgl.el ends here
