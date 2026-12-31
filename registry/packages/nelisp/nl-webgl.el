;;; nl-webgl.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-webgl"
 :version "0.5.4"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-webgl-0.5.4.tar.gz" :sha256 "sha256-bccd46b2114ad81bc28f31ee3d941b811732addc998a6fd649379eebf4f45a72") :dependencies ("nl-glsl" "nl-js" "nl-canvas" "nl-image") :install (:type build :build-system emacs-package :pname "nl-webgl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl)))
   (x86_64-windows :source (:type url :url "file://dist/nl-webgl-0.5.4.tar.gz" :sha256 "sha256-bccd46b2114ad81bc28f31ee3d941b811732addc998a6fd649379eebf4f45a72") :dependencies ("nl-glsl" "nl-js" "nl-canvas" "nl-image") :install (:type build :build-system emacs-package :pname "nl-webgl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl)))))

;;; nl-webgl.el ends here
