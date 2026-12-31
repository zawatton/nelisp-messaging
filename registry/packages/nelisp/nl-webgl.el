;;; nl-webgl.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-webgl"
 :version "0.1.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-webgl-0.1.0.tar.gz" :sha256 "sha256-f36042101a5391e9dc87096904faf6db1197b76cbbd1fca3ca8c3ddaf633e6fa") :dependencies ("nl-glsl" "nl-js") :install (:type build :build-system emacs-package :pname "nl-webgl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl)))
   (x86_64-windows :source (:type url :url "file://dist/nl-webgl-0.1.0.tar.gz" :sha256 "sha256-f36042101a5391e9dc87096904faf6db1197b76cbbd1fca3ca8c3ddaf633e6fa") :dependencies ("nl-glsl" "nl-js") :install (:type build :build-system emacs-package :pname "nl-webgl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl)))))

;;; nl-webgl.el ends here
