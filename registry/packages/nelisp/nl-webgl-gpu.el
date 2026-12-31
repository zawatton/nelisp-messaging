;;; nl-webgl-gpu.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-webgl-gpu"
 :version "0.2.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-webgl-gpu-0.2.0.tar.gz" :sha256 "sha256-3814ee3b34d84eadf5a41c5eb6cc56edb09299123ea0462bb7d7506ae1f5c196") :dependencies ("nl-webgl" "nl-glsl" "nelisp-gpu") :install (:type build :build-system emacs-package :pname "nl-webgl-gpu" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl-gpu)))
   (x86_64-windows :source (:type url :url "file://dist/nl-webgl-gpu-0.2.0.tar.gz" :sha256 "sha256-3814ee3b34d84eadf5a41c5eb6cc56edb09299123ea0462bb7d7506ae1f5c196") :dependencies ("nl-webgl" "nl-glsl" "nelisp-gpu") :install (:type build :build-system emacs-package :pname "nl-webgl-gpu" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl-gpu)))))

;;; nl-webgl-gpu.el ends here
