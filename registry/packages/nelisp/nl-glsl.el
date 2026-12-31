;;; nl-glsl.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-glsl"
 :version "0.1.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-glsl-0.1.0.tar.gz" :sha256 "sha256-77b7104feb8cd0b81d13935b7f983878b71b4267a0d3e3b1781b71819a727cd3") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-glsl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-glsl)))
   (x86_64-windows :source (:type url :url "file://dist/nl-glsl-0.1.0.tar.gz" :sha256 "sha256-77b7104feb8cd0b81d13935b7f983878b71b4267a0d3e3b1781b71819a727cd3") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-glsl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-glsl)))))

;;; nl-glsl.el ends here
