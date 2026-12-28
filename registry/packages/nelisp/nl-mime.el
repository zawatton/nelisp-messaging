;;; nl-mime.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-mime"
 :version "0.1.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-mime-0.1.0.tar.gz" :sha256 "sha256-768c70eaeb5922bc3e11cd0ec2f0e4b49c8fd1b5e6433a469b51e257bb206e85") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-mime" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-mime)))
   (x86_64-windows :source (:type url :url "file://dist/nl-mime-0.1.0.tar.gz" :sha256 "sha256-768c70eaeb5922bc3e11cd0ec2f0e4b49c8fd1b5e6433a469b51e257bb206e85") :dependencies nil :install (:type build :build-system emacs-package :pname "nl-mime" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-mime)))))

;;; nl-mime.el ends here
