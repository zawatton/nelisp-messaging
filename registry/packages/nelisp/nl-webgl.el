;;; nl-webgl.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-webgl"
 :version "0.1.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-webgl-0.1.0.tar.gz" :sha256 "sha256-7da730bba53bbcd1331189a0c4fd20b253a5a57acc0d88b6b497f11e82e551ca") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-webgl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl)))
   (x86_64-windows :source (:type url :url "file://dist/nl-webgl-0.1.0.tar.gz" :sha256 "sha256-7da730bba53bbcd1331189a0c4fd20b253a5a57acc0d88b6b497f11e82e551ca") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-webgl" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-webgl)))))

;;; nl-webgl.el ends here
