;;; nl-webgl.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-webgl"
 :version "0.7.2"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-webgl-0.7.2.tar.gz" :sha256 "sha256-da8b5f9d01e8133e69d448ad0536ebd9088e5d80ba2c777b8428bbb7e7fc9a14") :dependencies ("nl-glsl" "nl-canvas") :install (:type build :build-system emacs-package :pname "nl-webgl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl)))
   (x86_64-windows :source (:type url :url "file://dist/nl-webgl-0.7.2.tar.gz" :sha256 "sha256-da8b5f9d01e8133e69d448ad0536ebd9088e5d80ba2c777b8428bbb7e7fc9a14") :dependencies ("nl-glsl" "nl-canvas") :install (:type build :build-system emacs-package :pname "nl-webgl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl)))))

;;; nl-webgl.el ends here
