;;; nl-canvas-window.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas-window"
 :version "0.1.1"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-window-0.1.1.tar.gz" :sha256 "sha256-5fbb81f291c1ab08cfa79f24fc02fb5532d375f5df1cb0467362f66186ccbf3b") :dependencies ("nl-canvas") :install (:type build :build-system emacs-package :pname "nl-canvas-window" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-window)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-window-0.1.1.tar.gz" :sha256 "sha256-5fbb81f291c1ab08cfa79f24fc02fb5532d375f5df1cb0467362f66186ccbf3b") :dependencies ("nl-canvas") :install (:type build :build-system emacs-package :pname "nl-canvas-window" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-window)))))

;;; nl-canvas-window.el ends here
