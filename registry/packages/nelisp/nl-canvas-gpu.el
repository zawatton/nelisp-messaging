;;; nl-canvas-gpu.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas-gpu"
 :version "0.1.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-gpu-0.1.0.tar.gz" :sha256 "sha256-8db1811e05ad0f8841fd858214cf258c4ef8532c24569f163fdb2971460c9975") :dependencies ("nl-canvas" "nelisp-gpu") :install (:type build :build-system emacs-package :pname "nl-canvas-gpu" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-gpu)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-gpu-0.1.0.tar.gz" :sha256 "sha256-8db1811e05ad0f8841fd858214cf258c4ef8532c24569f163fdb2971460c9975") :dependencies ("nl-canvas" "nelisp-gpu") :install (:type build :build-system emacs-package :pname "nl-canvas-gpu" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-gpu)))))

;;; nl-canvas-gpu.el ends here
