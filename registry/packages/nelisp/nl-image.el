;;; nl-image.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-image"
 :version "0.1.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-image-0.1.0.tar.gz" :sha256 "sha256-503c4edd4d81e4073a58593d1ed4e98fa8bf37be33d7a24dabbef64cc40b6628") :dependencies ("nl-canvas") :install (:type build :build-system emacs-package :pname "nl-image" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-image)))
   (x86_64-windows :source (:type url :url "file://dist/nl-image-0.1.0.tar.gz" :sha256 "sha256-503c4edd4d81e4073a58593d1ed4e98fa8bf37be33d7a24dabbef64cc40b6628") :dependencies ("nl-canvas") :install (:type build :build-system emacs-package :pname "nl-image" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-image)))))

;;; nl-image.el ends here
