;;; nl-webgl-gpu.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-webgl-gpu"
 :version "0.3.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-webgl-gpu-0.3.0.tar.gz" :sha256 "sha256-89beb0f4eba3cd7183656c3e790157c31e9cc2c21f63e844ca050137e3eae489") :dependencies ("nl-webgl" "nl-glsl" "nelisp-gpu") :install (:type build :build-system emacs-package :pname "nl-webgl-gpu" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl-gpu)))
   (x86_64-windows :source (:type url :url "file://dist/nl-webgl-gpu-0.3.0.tar.gz" :sha256 "sha256-89beb0f4eba3cd7183656c3e790157c31e9cc2c21f63e844ca050137e3eae489") :dependencies ("nl-webgl" "nl-glsl" "nelisp-gpu") :install (:type build :build-system emacs-package :pname "nl-webgl-gpu" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl-gpu)))))

;;; nl-webgl-gpu.el ends here
