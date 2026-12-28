;;; nl-schedule.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-schedule"
 :version "0.2.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-schedule-0.2.0.tar.gz" :sha256 "sha256-0415feb318cfa1bf4a0205822c8106a2d41e822aa32a09065d80ebd4f15b3385") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-schedule" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-schedule)))
   (x86_64-windows :source (:type url :url "file://dist/nl-schedule-0.2.0.tar.gz" :sha256 "sha256-0415feb318cfa1bf4a0205822c8106a2d41e822aa32a09065d80ebd4f15b3385") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-schedule" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-schedule)))))

;;; nl-schedule.el ends here
