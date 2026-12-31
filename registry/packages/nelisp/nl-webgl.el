;;; nl-webgl.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-webgl"
 :version "0.1.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-webgl-0.1.0.tar.gz" :sha256 "sha256-8d0d4c8d0248adc5ef666a1d64aa007492ffa75b8d057a64c855f4427dc47b87") :dependencies ("nl-glsl" "nl-js") :install (:type build :build-system emacs-package :pname "nl-webgl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl)))
   (x86_64-windows :source (:type url :url "file://dist/nl-webgl-0.1.0.tar.gz" :sha256 "sha256-8d0d4c8d0248adc5ef666a1d64aa007492ffa75b8d057a64c855f4427dc47b87") :dependencies ("nl-glsl" "nl-js") :install (:type build :build-system emacs-package :pname "nl-webgl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl)))))

;;; nl-webgl.el ends here
