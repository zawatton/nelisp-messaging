;;; nl-webgl-gpu.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-webgl-gpu"
 :version "0.4.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-webgl-gpu-0.4.0.tar.gz" :sha256 "sha256-f675b170b989a0ded55bf9890071a4de162fa4d7e959209b5b8e7cd004d7f553") :dependencies ("nl-webgl" "nl-glsl" "nelisp-gpu") :install (:type build :build-system emacs-package :pname "nl-webgl-gpu" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl-gpu)))
   (x86_64-windows :source (:type url :url "file://dist/nl-webgl-gpu-0.4.0.tar.gz" :sha256 "sha256-f675b170b989a0ded55bf9890071a4de162fa4d7e959209b5b8e7cd004d7f553") :dependencies ("nl-webgl" "nl-glsl" "nelisp-gpu") :install (:type build :build-system emacs-package :pname "nl-webgl-gpu" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl-gpu)))))

;;; nl-webgl-gpu.el ends here
