;;; nl-canvas-chart.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas-chart"
 :version "0.1.1"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-chart-0.1.1.tar.gz" :sha256 "sha256-af234964ac0544fa3f06bea505809178086fd5ff434357c42465a7e2a6a91561") :dependencies ("nl-canvas" "nl-canvas-window") :install (:type build :build-system emacs-package :pname "nl-canvas-chart" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-chart)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-chart-0.1.1.tar.gz" :sha256 "sha256-af234964ac0544fa3f06bea505809178086fd5ff434357c42465a7e2a6a91561") :dependencies ("nl-canvas" "nl-canvas-window") :install (:type build :build-system emacs-package :pname "nl-canvas-chart" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-chart)))))

;;; nl-canvas-chart.el ends here
