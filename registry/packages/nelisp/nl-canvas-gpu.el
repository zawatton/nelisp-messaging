;;; nl-canvas-gpu.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas-gpu"
 :version "0.4.1"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-gpu-0.4.1.tar.gz" :sha256 "sha256-8be59c17086e37c6edef1e2919f016a5b4fd0d240152a31ee712ca84ce8effa2") :dependencies ("nl-canvas" "nelisp-gpu") :install (:type build :build-system emacs-package :pname "nl-canvas-gpu" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-gpu)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-gpu-0.4.1.tar.gz" :sha256 "sha256-8be59c17086e37c6edef1e2919f016a5b4fd0d240152a31ee712ca84ce8effa2") :dependencies ("nl-canvas" "nelisp-gpu") :install (:type build :build-system emacs-package :pname "nl-canvas-gpu" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-gpu)))))

;;; nl-canvas-gpu.el ends here
