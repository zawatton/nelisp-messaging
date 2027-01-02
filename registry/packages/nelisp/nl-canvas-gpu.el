;;; nl-canvas-gpu.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas-gpu"
 :version "0.4.5"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-gpu-0.4.5.tar.gz" :sha256 "sha256-6dc104053c98059c5632c6b597828e624a40cc5f3cb7fbfb058ccba8ca69b416") :dependencies ("nl-canvas" "nelisp-gpu") :install (:type build :build-system emacs-package :pname "nl-canvas-gpu" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-gpu)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-gpu-0.4.5.tar.gz" :sha256 "sha256-6dc104053c98059c5632c6b597828e624a40cc5f3cb7fbfb058ccba8ca69b416") :dependencies ("nl-canvas" "nelisp-gpu") :install (:type build :build-system emacs-package :pname "nl-canvas-gpu" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-gpu)))))

;;; nl-canvas-gpu.el ends here
