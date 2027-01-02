;;; nl-image.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-image"
 :version "0.1.2"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-image-0.1.2.tar.gz" :sha256 "sha256-d440ec07c8cffd8ad0184aeb7ff82051e5968f73b49b005830dac1cc67a40488") :dependencies ("nl-canvas") :install (:type build :build-system emacs-package :pname "nl-image" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-image)))
   (x86_64-windows :source (:type url :url "file://dist/nl-image-0.1.2.tar.gz" :sha256 "sha256-d440ec07c8cffd8ad0184aeb7ff82051e5968f73b49b005830dac1cc67a40488") :dependencies ("nl-canvas") :install (:type build :build-system emacs-package :pname "nl-image" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-image)))))

;;; nl-image.el ends here
