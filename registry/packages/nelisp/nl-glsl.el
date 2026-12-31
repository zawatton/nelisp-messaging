;;; nl-glsl.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-glsl"
 :version "0.4.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-glsl-0.4.0.tar.gz" :sha256 "sha256-5007d327497875e6a609559acbdc130b9c0e1e5bb1eceb81efbd440296d9ba5f") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-glsl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-glsl)))
   (x86_64-windows :source (:type url :url "file://dist/nl-glsl-0.4.0.tar.gz" :sha256 "sha256-5007d327497875e6a609559acbdc130b9c0e1e5bb1eceb81efbd440296d9ba5f") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-glsl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-glsl)))))

;;; nl-glsl.el ends here
