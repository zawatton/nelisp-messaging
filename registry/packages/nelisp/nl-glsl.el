;;; nl-glsl.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-glsl"
 :version "0.2.1"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-glsl-0.2.1.tar.gz" :sha256 "sha256-f4c22305e57c7bfb151aa6dfbccf3ba5f77e7aff6f2be336205d90264fd3d561") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-glsl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-glsl)))
   (x86_64-windows :source (:type url :url "file://dist/nl-glsl-0.2.1.tar.gz" :sha256 "sha256-f4c22305e57c7bfb151aa6dfbccf3ba5f77e7aff6f2be336205d90264fd3d561") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-glsl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-glsl)))))

;;; nl-glsl.el ends here
