;;; nl-webgl.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-webgl"
 :version "0.2.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-webgl-0.2.0.tar.gz" :sha256 "sha256-0fe5a51b7887a8daff50cda5dc1229b4b2dd2c74432f0906680bdc93590b7662") :dependencies ("nl-glsl" "nl-js") :install (:type build :build-system emacs-package :pname "nl-webgl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl)))
   (x86_64-windows :source (:type url :url "file://dist/nl-webgl-0.2.0.tar.gz" :sha256 "sha256-0fe5a51b7887a8daff50cda5dc1229b4b2dd2c74432f0906680bdc93590b7662") :dependencies ("nl-glsl" "nl-js") :install (:type build :build-system emacs-package :pname "nl-webgl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl)))))

;;; nl-webgl.el ends here
