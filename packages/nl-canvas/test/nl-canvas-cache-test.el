;;; nl-canvas-cache-test.el --- Tests for the compiled code cache -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'nl-canvas)
(require 'nl-canvas-cache)

(defmacro nl-canvas-cache-test--with (&rest body)
  "Run BODY with an empty private cache directory and restore the drawing code."
  (declare (indent 0))
  `(let* ((root (make-temp-file "nl-canvas-cache-test" t))
          (nl-canvas-cache-directory root)
          (nl-canvas-cache--tried nil)
          (saved (mapcar (lambda (f) (cons f (and (fboundp f) (symbol-function f))))
                         (delete-dups
                          (append (nl-canvas-cache--hot-functions)
                                  (nl-canvas-cache--names
                                   (nl-canvas-cache--sources)))))))
     (unwind-protect (progn (set-file-modes root #o700) ,@body)
       (dolist (cell saved)
         (when (cdr cell) (fset (car cell) (cdr cell))))
       (delete-directory root t))))

(defun nl-canvas-cache-test--pixels ()
  (let ((canvas (nl-canvas-create 16 16)))
    (nl-canvas-set-fill-style canvas "#c00")
    (nl-canvas-fill-rect canvas 2 3 9 7)
    (copy-sequence (nl-canvas--canvas-pixels canvas))))

(ert-deftest nl-canvas-cache-write-and-load ()
  (nl-canvas-cache-test--with
    (let* ((source (symbol-function 'nl-canvas--raster))
           (pixels (nl-canvas-cache-test--pixels))
           (file (nl-canvas-cache-write root)))
      (should (file-exists-p file))
      (fset 'nl-canvas--raster source)
      (should (nl-canvas-cache-load))
      (should (compiled-function-p (symbol-function 'nl-canvas--raster)))
      (should (equal (nl-canvas-cache-test--pixels) pixels)))))

(ert-deftest nl-canvas-cache-refuses-open-and-linked ()
  (nl-canvas-cache-test--with
    (let ((file (nl-canvas-cache-write root)))
      (should (nl-canvas-cache-load))
      (set-file-modes root #o755)
      (should-not (nl-canvas-cache-load))
      (set-file-modes root #o700)
      (set-file-modes file #o666)
      (should-not (nl-canvas-cache-load))
      (set-file-modes file #o600)
      (rename-file file (concat file ".real"))
      (make-symbolic-link (concat file ".real") file)
      (should-not (nl-canvas-cache-load))
      (let ((link (concat root "-link")))
        (make-symbolic-link root link)
        (unwind-protect
            (let ((nl-canvas-cache-directory link))
              (should-not (nl-canvas-cache-load))
              (should-not (nl-canvas-cache--private-directory)))
          (delete-file link))))))

(ert-deftest nl-canvas-cache-changed-source ()
  (nl-canvas-cache-test--with
    (let* ((source (concat root "/nl-canvas-cache-test-lib.el"))
           (libraries '("nl-canvas-cache-test-lib"))
           (load-path (cons root load-path)))
      (with-temp-file source
        (insert "(defun nl-canvas-cache-test-lib () 1)\n(provide 'nl-canvas-cache-test-lib)\n"))
      (unwind-protect
          (progn
            (require 'nl-canvas-cache-test-lib)
            (nl-canvas-cache-write root libraries)
            (should (nl-canvas-cache-load libraries))
            (with-temp-file source
              (insert "(defun nl-canvas-cache-test-lib () 2)\n(provide 'nl-canvas-cache-test-lib)\n"))
            (should-not (nl-canvas-cache-load libraries)))
        (fmakunbound 'nl-canvas-cache-test-lib)
        (setq features (delq 'nl-canvas-cache-test-lib features))))))

(ert-deftest nl-canvas-cache-no-child-in-batch ()
  (nl-canvas-cache-test--with
    (let ((nl-canvas-cache-background t)
          (calls 0))
      (cl-letf (((symbol-function 'call-process) (lambda (&rest _) (setq calls (1+ calls)) 0))
                ((symbol-function 'nl-canvas-cache--functions) (lambda () '(x))))
        (nl-canvas-cache-start)
        (should (= calls 0))
        ;; The same call starts one where batch is allowed.
        (setq nl-canvas-cache--tried nil)
        (let ((nl-canvas-cache-background 'always))
          (nl-canvas-cache-start)
          (should (= calls 1))
          (nl-canvas-cache-start)
          (should (= calls 1)))))))

(ert-deftest nl-canvas-cache-advised-survives ()
  (nl-canvas-cache-test--with
    (let ((source (symbol-function 'nl-canvas--raster))
          (advice (lambda (&rest args) (apply (car args) (cdr args)))))
      (nl-canvas-cache-write root)
      (fset 'nl-canvas--raster source)
      (advice-add 'nl-canvas--raster :around advice)
      (unwind-protect
          (progn
            (should (nl-canvas-cache-load))
            (should (advice-member-p advice 'nl-canvas--raster)))
        (advice-remove 'nl-canvas--raster advice)))))

(provide 'nl-canvas-cache-test)
;;; nl-canvas-cache-test.el ends here
