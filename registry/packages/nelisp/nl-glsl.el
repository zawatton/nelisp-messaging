;;; nl-glsl.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-glsl"
 :version "0.2.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-glsl-0.2.0.tar.gz" :sha256 "sha256-57fd99af0b2421e766ee387d7005d80a3d795a04f847573e4a9edfc2e16e3eeb") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-glsl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-glsl)))
   (x86_64-windows :source (:type url :url "file://dist/nl-glsl-0.2.0.tar.gz" :sha256 "sha256-57fd99af0b2421e766ee387d7005d80a3d795a04f847573e4a9edfc2e16e3eeb") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-glsl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-glsl)))))

;;; nl-glsl.el ends here
