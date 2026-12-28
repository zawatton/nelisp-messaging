;;; nl-qr-test.el --- Tests for nl-qr  -*- lexical-binding: t; -*-

(require 'ert)
(require 'nl-qr)

(defun nl-qr-test--finder-p (m x0 y0)
  "Return non-nil when M has a finder pattern at X0, Y0."
  (let ((ok t))
    (dotimes (dy 7)
      (dotimes (dx 7)
        (let ((ring (max (abs (- dx 3)) (abs (- dy 3)))))
          (unless (eql (aref (aref m (+ y0 dy)) (+ x0 dx))
                       (if (= ring 2) 0 1))
            (setq ok nil)))))
    ok))

(ert-deftest nl-qr-test-matrix ()
  (let ((m (nl-qr-matrix "hello")))
    (should (= (length m) 21))
    (should (= (length (aref m 0)) 21))
    (should (nl-qr-test--finder-p m 0 0))
    (should (nl-qr-test--finder-p m 14 0))
    (should (nl-qr-test--finder-p m 0 14)))
  (should (> (length (nl-qr-matrix (make-string 100 ?a) 'M)) 21)))

(ert-deftest nl-qr-test-svg ()
  (let ((svg (nl-qr-to-svg "hello" 2 1)))
    (should (string-match-p "width=\"46\"" svg))
    (should (string-match-p "M2 2h2v2h-2z" svg))))

(ert-deftest nl-qr-test-write-svg ()
  (let ((file (make-temp-file "nl-qr-test" nil ".svg")))
    (nl-qr-write-svg "hello" file)
    (should (equal (with-temp-buffer
                     (insert-file-contents file)
                     (buffer-string))
                   (nl-qr-to-svg "hello")))
    (delete-file file)))

(ert-deftest nl-qr-test-text ()
  (let* ((m (nl-qr-matrix "hello"))
         (text (nl-qr-to-text "hello" 2))
         (lines (split-string text "\n" t))
         (y 0))
    (should (= (length lines) 13))
    ;; Read the characters back into modules.
    (dolist (line lines)
      (should (= (length line) 25))
      (dotimes (x 25)
        (let ((c (aref line x))
              (qx (- x 2))
              (qy (- y 2)))
          (should (= (if (memq c (list #x2588 #x2580)) 1 0)
                     (nl-qr--module m qx qy)))
          (should (= (if (memq c (list #x2588 #x2584)) 1 0)
                     (if (< (1+ y) 25) (nl-qr--module m qx (1+ qy)) 0)))))
      (setq y (+ y 2)))
    (should-not (equal text (nl-qr-to-text "hello" 2 t)))))

;;; nl-qr-test.el ends here
