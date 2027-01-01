;;; nl-webgl.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-webgl"
 :version "0.7.1"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-webgl-0.7.1.tar.gz" :sha256 "sha256-e7192ae2ec521f96e670d8fed46f92dc0cde8745eb45dbd2cc133faafce7297e") :dependencies ("nl-glsl" "nl-canvas") :install (:type build :build-system emacs-package :pname "nl-webgl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl)))
   (x86_64-windows :source (:type url :url "file://dist/nl-webgl-0.7.1.tar.gz" :sha256 "sha256-e7192ae2ec521f96e670d8fed46f92dc0cde8745eb45dbd2cc133faafce7297e") :dependencies ("nl-glsl" "nl-canvas") :install (:type build :build-system emacs-package :pname "nl-webgl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl)))))

;;; nl-webgl.el ends here
