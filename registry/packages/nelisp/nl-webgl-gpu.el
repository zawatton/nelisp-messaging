;;; nl-webgl-gpu.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-webgl-gpu"
 :version "0.5.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-webgl-gpu-0.5.0.tar.gz" :sha256 "sha256-78cb370d9c78d93f291038460422052d09cd7e40ca65632a5b339e007ef903e1") :dependencies ("nl-webgl" "nl-glsl" "nelisp-gpu") :install (:type build :build-system emacs-package :pname "nl-webgl-gpu" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl-gpu)))
   (x86_64-windows :source (:type url :url "file://dist/nl-webgl-gpu-0.5.0.tar.gz" :sha256 "sha256-78cb370d9c78d93f291038460422052d09cd7e40ca65632a5b339e007ef903e1") :dependencies ("nl-webgl" "nl-glsl" "nelisp-gpu") :install (:type build :build-system emacs-package :pname "nl-webgl-gpu" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl-gpu)))))

;;; nl-webgl-gpu.el ends here
