;;; nl-glsl.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-glsl"
 :version "0.2.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-glsl-0.2.0.tar.gz" :sha256 "sha256-2e39c587b9da36f9bf4d3738e544c37b7f526165b8d5df4dbef0e72a453f3f22") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-glsl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-glsl)))
   (x86_64-windows :source (:type url :url "file://dist/nl-glsl-0.2.0.tar.gz" :sha256 "sha256-2e39c587b9da36f9bf4d3738e544c37b7f526165b8d5df4dbef0e72a453f3f22") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-glsl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-glsl)))))

;;; nl-glsl.el ends here
