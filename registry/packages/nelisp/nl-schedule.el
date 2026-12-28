;;; nl-schedule.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-schedule"
 :version "0.1.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-schedule-0.1.0.tar.gz" :sha256 "sha256-64ba73023b61ec739b9a97b7ea06e2211bbe2ca9e59451c2373569b173febff3") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-schedule" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-schedule)))
   (x86_64-windows :source (:type url :url "file://dist/nl-schedule-0.1.0.tar.gz" :sha256 "sha256-64ba73023b61ec739b9a97b7ea06e2211bbe2ca9e59451c2373569b173febff3") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-schedule" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-schedule)))))

;;; nl-schedule.el ends here
