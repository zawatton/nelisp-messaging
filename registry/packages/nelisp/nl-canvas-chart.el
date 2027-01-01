;;; nl-canvas-chart.el --- Nelix recipe made by tools/make-recipe -*- lexical-binding: t; -*-

(require 'nelix-registry)

(nelix-package
 :name "nl-canvas-chart"
 :version "0.1.0"
 :class 'emacs-package
 :systems
 '((x86_64-linux :source (:type url :url "file://dist/nl-canvas-chart-0.1.0.tar.gz" :sha256 "sha256-c6fdf3a7141e894e7f51c0226137e1573b228563635d65febff430e7123c8a69") :dependencies ("nl-canvas" "nl-canvas-window") :install (:type build :build-system emacs-package :pname "nl-canvas-chart" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-chart)))
   (x86_64-windows :source (:type url :url "file://dist/nl-canvas-chart-0.1.0.tar.gz" :sha256 "sha256-c6fdf3a7141e894e7f51c0226137e1573b228563635d65febff430e7123c8a69") :dependencies ("nl-canvas" "nl-canvas-window") :install (:type build :build-system emacs-package :pname "nl-canvas-chart" :load-paths ("src") :extra-data-paths ("README.org") :features (nl-canvas-chart)))))

;;; nl-canvas-chart.el ends here
