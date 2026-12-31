;;; nl-webgl.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-webgl"
 :version "0.5.1"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-webgl-0.5.1.tar.gz" :sha256 "sha256-03d62db0f3342f3444c43a77fe5c6bbfedb944e2b2988c78142ca2127e7c7a89") :dependencies ("nl-glsl" "nl-js" "nl-canvas" "nl-image") :install (:type build :build-system emacs-package :pname "nl-webgl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl)))
   (x86_64-windows :source (:type url :url "file://dist/nl-webgl-0.5.1.tar.gz" :sha256 "sha256-03d62db0f3342f3444c43a77fe5c6bbfedb944e2b2988c78142ca2127e7c7a89") :dependencies ("nl-glsl" "nl-js" "nl-canvas" "nl-image") :install (:type build :build-system emacs-package :pname "nl-webgl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl)))))

;;; nl-webgl.el ends here
