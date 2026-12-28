;;; nl-schedule.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-schedule"
 :version "0.2.1"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-schedule-0.2.1.tar.gz" :sha256 "sha256-c9316c769a3993c01e59266b20d43702cc9a91012c25a414080ca7b8b271d22f") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-schedule" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-schedule)))
   (x86_64-windows :source (:type url :url "file://dist/nl-schedule-0.2.1.tar.gz" :sha256 "sha256-c9316c769a3993c01e59266b20d43702cc9a91012c25a414080ca7b8b271d22f") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-schedule" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-schedule)))))

;;; nl-schedule.el ends here
