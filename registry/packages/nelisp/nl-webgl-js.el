;;; nl-webgl-js.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-webgl-js"
 :version "0.1.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-webgl-js-0.1.0.tar.gz" :sha256 "sha256-14368698b2b448bcf2b0524551e55abb46d22c69deb640ebce464cd592ba3358") :dependencies ("nl-webgl" "nl-js" "nl-canvas" "nl-image") :install (:type build :build-system emacs-package :pname "nl-webgl-js" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl-js)))
   (x86_64-windows :source (:type url :url "file://dist/nl-webgl-js-0.1.0.tar.gz" :sha256 "sha256-14368698b2b448bcf2b0524551e55abb46d22c69deb640ebce464cd592ba3358") :dependencies ("nl-webgl" "nl-js" "nl-canvas" "nl-image") :install (:type build :build-system emacs-package :pname "nl-webgl-js" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl-js)))))

;;; nl-webgl-js.el ends here
