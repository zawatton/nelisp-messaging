;;; nl-canvas-gpu.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas-gpu"
 :version "0.4.3"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-gpu-0.4.3.tar.gz" :sha256 "sha256-123589f8a3142c7df697b8b3825ba7fb5c2c78ae18c4ac2965aeee0cd921789b") :dependencies ("nl-canvas" "nelisp-gpu") :install (:type build :build-system emacs-package :pname "nl-canvas-gpu" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-gpu)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-gpu-0.4.3.tar.gz" :sha256 "sha256-123589f8a3142c7df697b8b3825ba7fb5c2c78ae18c4ac2965aeee0cd921789b") :dependencies ("nl-canvas" "nelisp-gpu") :install (:type build :build-system emacs-package :pname "nl-canvas-gpu" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-gpu)))))

;;; nl-canvas-gpu.el ends here
