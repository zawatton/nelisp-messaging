;;; nl-webgl.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-webgl"
 :version "0.4.2"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-webgl-0.4.2.tar.gz" :sha256 "sha256-28cc6293312a3069b6be9cff9ffd2c9a17105fbf602d922262c3d9f55ea915c9") :dependencies ("nl-glsl" "nl-js" "nl-canvas" "nl-image") :install (:type build :build-system emacs-package :pname "nl-webgl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl)))
   (x86_64-windows :source (:type url :url "file://dist/nl-webgl-0.4.2.tar.gz" :sha256 "sha256-28cc6293312a3069b6be9cff9ffd2c9a17105fbf602d922262c3d9f55ea915c9") :dependencies ("nl-glsl" "nl-js" "nl-canvas" "nl-image") :install (:type build :build-system emacs-package :pname "nl-webgl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl)))))

;;; nl-webgl.el ends here
