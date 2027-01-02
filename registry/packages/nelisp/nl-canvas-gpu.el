;;; nl-canvas-gpu.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas-gpu"
 :version "0.4.4"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-gpu-0.4.4.tar.gz" :sha256 "sha256-c52c930d73bf98709f8be47f456ebc89091b8394753f1c3017d832bcc8607138") :dependencies ("nl-canvas" "nelisp-gpu") :install (:type build :build-system emacs-package :pname "nl-canvas-gpu" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-gpu)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-gpu-0.4.4.tar.gz" :sha256 "sha256-c52c930d73bf98709f8be47f456ebc89091b8394753f1c3017d832bcc8607138") :dependencies ("nl-canvas" "nelisp-gpu") :install (:type build :build-system emacs-package :pname "nl-canvas-gpu" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-gpu)))))

;;; nl-canvas-gpu.el ends here
