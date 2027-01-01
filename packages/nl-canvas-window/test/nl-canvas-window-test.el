;;; nl-canvas-window-test.el --- tests without a display -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'nl-canvas-window)

(defconst nl-canvas-window-test--root
  (expand-file-name "../.." (file-name-directory
                             (or load-file-name buffer-file-name))))

;;;; What the packages reach

(defun nl-canvas-window-test--requires (form)
  "The features which FORM requires, at any depth."
  (let (found)
    (when (consp form)
      (when (and (eq (car form) 'require) (eq (car-safe (nth 1 form)) 'quote))
        (push (symbol-name (nth 1 (nth 1 form))) found))
      (while (consp form)
        (setq found (append (nl-canvas-window-test--requires (car form)) found)
              form (cdr form))))
    found))

(defun nl-canvas-window-test--forms (file)
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (let (forms form)
      (while (setq form (condition-case nil (read (current-buffer))
                          (end-of-file nil)))
        (push form forms))
      forms)))

(defun nl-canvas-window-test--table ()
  "Alist of each package and the packages it requires directly."
  (let ((packages (directory-files nl-canvas-window-test--root nil "\\`nl-"))
        owner table)
    (dolist (p packages)
      (dolist (f (directory-files
                  (expand-file-name (concat p "/src") nl-canvas-window-test--root)
                  nil "\\.el\\'"))
        (push (cons (file-name-sans-extension f) p) owner)))
    (dolist (p packages table)
      (let* ((dir (expand-file-name p nl-canvas-window-test--root))
             (manifest (car (nl-canvas-window-test--forms
                             (expand-file-name "manifest.el" dir))))
             (needs (copy-sequence (plist-get manifest :requires))))
        (dolist (f (directory-files (expand-file-name "src" dir) t "\\.el\\'"))
          (dolist (form (nl-canvas-window-test--forms f))
            (dolist (feature (nl-canvas-window-test--requires form))
              (let ((q (cdr (assoc feature owner))))
                (when (and q (not (equal q p))) (push q needs))))))
        (push (cons p (delete-dups needs)) table)))))

(defun nl-canvas-window-test--reached (table roots forbidden)
  "List (ROOT . PACKAGE) for each FORBIDDEN package which a ROOT reaches in TABLE."
  (let (bad)
    (dolist (root roots (nreverse bad))
      (let ((seen nil)
            (todo (list root)))
        (while todo
          (let ((p (pop todo)))
            (unless (member p seen)
              (push p seen)
              (when (member p forbidden) (push (cons root p) bad))
              (setq todo (append (cdr (assoc p table)) todo)))))))))

(ert-deftest nl-canvas-window-needs-no-page-engine ()
  ;; Drawing from Lisp, 2D and 3D, needs no JavaScript; nl-webgl is the engine
  ;; for it and may be reached.
  (let ((table (nl-canvas-window-test--table)))
    ;; The sources were read.
    (should (member "nl-canvas" (cdr (assoc "nl-canvas-window" table))))
    (should (member "nl-canvas-window" (cdr (assoc "nl-canvas-view" table))))
    (should (member "nl-webgl" (cdr (assoc "nl-canvas-3d" table))))
    (should-not (nl-canvas-window-test--reached
                 table '("nl-canvas-window" "nl-canvas" "nl-canvas-gpu" "nl-canvas-chart"
                         "nl-webgl" "nl-webgl-gpu" "nl-glsl" "nl-canvas-3d")
                 '("nl-js" "nl-canvas-host" "nl-webgl-js")))))

(ert-deftest nl-canvas-window-dependency-check-can-fail ()
  (should (equal (nl-canvas-window-test--reached
                  '(("a" "b") ("b" "nl-js") ("c")) '("a" "c") '("nl-js"))
                 '(("a" . "nl-js"))))
  (should (equal (nl-canvas-window-test--requires
                  '(when x (require 'nl-js nil t)))
                 '("nl-js"))))

;;;; The window

(defmacro nl-canvas-window-test--with (var open &rest body)
  "Run BODY with VAR bound to the state of the buffer which OPEN returns."
  (declare (indent 2))
  `(save-window-excursion
     (let* ((buffer ,open)
            (,var (buffer-local-value 'nl-canvas-window--state buffer)))
       (unwind-protect (progn ,@body)
         (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest nl-canvas-window-animate ()
  (let* ((nl-canvas-window-visible-function (lambda (_) t))
         (canvas (nl-canvas-create 8 6))
         (times nil)
         (closed 0))
    (nl-canvas-window-test--with state
        (nl-canvas-window-animate
         "a" canvas (lambda (c time) (should (eq c canvas)) (push time times) t)
         :close (lambda () (setq closed (1+ closed))))
      (should (nl-canvas-window--state-timer state))
      (should (nl-canvas-window--state-image state))
      (let ((frames (nl-canvas-window--state-frames state)))
        (nl-canvas-window--step state 100.0)
        (nl-canvas-window--step state 160.0)
        (should (= (length times) 2))
        (should (<= (- (car times) (cadr times)) 100.0))
        (should (= (nl-canvas-window--state-frames state) (+ frames 2))))
      (with-current-buffer (nl-canvas-window--state-buffer state)
        (nl-canvas-window-toggle-pause))
      (nl-canvas-window--step state 161.0)
      (should (= (length times) 2)))
    (should (= closed 1))))

(ert-deftest nl-canvas-window-still-picture ()
  (let ((canvas (nl-canvas-create 4 4)))
    (nl-canvas-window-test--with state (nl-canvas-window-show "s" canvas)
      (should (nl-canvas-window--state-image state))
      (should-not (nl-canvas-window--state-timer state))
      (let ((frames (nl-canvas-window--state-frames state)))
        (nl-canvas-window-refresh (nl-canvas-window--state-buffer state))
        (should (= (nl-canvas-window--state-frames state) (1+ frames)))))))

(ert-deftest nl-canvas-window-rect-refresh ()
  (let ((client (nl-canvas-window--canvas-client
                 (nl-canvas-create 20 10)
                 (lambda (_ time) (cond ((= time 1) '(1 2 3 4))
                                        ((= time 2) '(10 0 2 2))))
                 nil)))
    (let ((advance (nl-canvas-window-client-advance client))
          (picture (nl-canvas-window-client-picture client)))
      ;; The first picture is whole.
      (should (plist-get (funcall picture) :changed))
      (should-not (plist-get (funcall picture) :changed))
      (funcall advance 1)
      (should (equal (plist-get (funcall picture) :rect) '(1 2 3 4)))
      (funcall advance 3)
      (should-not (plist-get (funcall picture) :changed))
      (funcall advance 1)
      (funcall advance 2)
      (should (equal (plist-get (funcall picture) :rect) '(1 0 11 6))))))

(ert-deftest nl-canvas-window-error-stops-once ()
  (let ((runs 0))
    (nl-canvas-window-test--with state
        (nl-canvas-window-animate
         "e" (nl-canvas-create 4 4)
         (lambda (_ _) (setq runs (1+ runs)) (error "broken draw")))
      (nl-canvas-window--step state 1.0)
      (nl-canvas-window--step state 2.0)
      (should (= runs 1))
      (should (nl-canvas-window--state-stopped state))
      (with-current-buffer (nl-canvas-window--state-log state)
        (should (equal (buffer-string) "Animation stopped: broken draw\n"))))))

(ert-deftest nl-canvas-window-keys-and-mouse ()
  (let (seen)
    (nl-canvas-window-test--with state
        (nl-canvas-window-animate
         "k" (nl-canvas-create 4 4) (lambda (_ _) nil)
         :key (lambda (&rest args) (push args seen))
         :mouse (lambda (&rest args) (push args seen)))
      (nl-canvas-window--press state '("a" nil nil) 5.0)
      (nl-canvas-window--release-keys state 6.0)
      (nl-canvas-window--mouse state 'up 1 2 0 nil 2)
      (nl-canvas-window--mouse state 'wheel 1 2 100)
      (should (equal (nreverse seen)
                     '((down "a" nil nil) (up "a" nil nil)
                       (up 1 2 0 nil 2) (wheel 1 2 100 nil nil)))))))

(ert-deftest nl-canvas-window-old-names ()
  (unless (require 'nl-canvas-view nil t)
    (ert-skip "no nl-canvas-view"))
  (let ((nl-canvas-view-fps 7))
    (should (= nl-canvas-window-fps 7))))

;;; nl-canvas-window-test.el ends here
