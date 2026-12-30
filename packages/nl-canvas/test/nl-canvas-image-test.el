;;; nl-canvas-image-test.el --- Tests for nl-canvas-image  -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'nl-canvas-image)

;; No display is needed: the canvas descriptor is made by hand.

(defun nl-canvas-image-test--descriptor (canvas)
  "A canvas descriptor of CANVAS whose vector is all zero."
  (list 'image :type 'canvas
        :data (make-vector (* (nl-canvas-width canvas) (nl-canvas-height canvas)) 0)
        :data-width (nl-canvas-width canvas)
        :data-height (nl-canvas-height canvas)
        :background "#000000"))

(defmacro nl-canvas-image-test--quietly (&rest body)
  "Run BODY without calling Emacs' `canvas-refresh'."
  `(cl-letf (((symbol-function 'canvas-refresh) #'ignore)) ,@body))

(ert-deftest nl-canvas-image-test-convert ()
  (let ((c (nl-canvas-create 3 1))
        (v (make-vector 3 0)))
    (aset (nl-canvas--canvas-pixels c) 0 #x102030ff)
    (aset (nl-canvas--canvas-pixels c) 1 #xff000080)
    (aset (nl-canvas--canvas-pixels c) 2 #xff000000)
    (nl-canvas-image--convert c v #x0000ff 0 0 3 1)
    (should (equal v (vector #xff102030 #xff80007f #xff0000ff)))))

(ert-deftest nl-canvas-image-test-partial-and-clipped ()
  (let* ((c (nl-canvas-create 4 3 "#fff"))
         (image (nl-canvas-image-test--descriptor c))
         (v (plist-get (cdr image) :data))
         (set-positions (lambda ()
                          (let ((found nil))
                            (dotimes (i (length v) (nreverse found))
                              (unless (= (aref v i) 0) (push i found)))))))
    (nl-canvas-image-test--quietly
     (nl-canvas-image-refresh image c 1 1 2 1)
     (should (equal (funcall set-positions) '(5 6)))
     (should (= (aref v 5) #xffffffff))
     (fillarray v 0)
     (nl-canvas-image-refresh image c 2.5 -5 100 6)
     (should (equal (funcall set-positions) '(2 3)))
     (fillarray v 0)
     (nl-canvas-image-refresh image c 9 9 2 2)
     (nl-canvas-image-refresh image c 0 0 -1 1)
     (should-not (funcall set-positions))
     (nl-canvas-image-refresh image c)
     (should (= (length (funcall set-positions)) 12)))))

(ert-deftest nl-canvas-image-test-errors ()
  (let ((image (nl-canvas-image-test--descriptor (nl-canvas-create 4 3))))
    (dolist (call (list (lambda () (nl-canvas-image-refresh image (nl-canvas-create 3 4)))
                        (lambda () (nl-canvas-image-refresh
                                    image (nl-canvas-create 4 3) 1 1))))
      (should (eq (condition-case err
                      (progn (funcall call) nil)
                    (nl-canvas-error (nth 1 err)))
                  'bad-argument)))))

(ert-deftest nl-canvas-image-test-png-fallback ()
  (cl-letf (((symbol-function 'nl-canvas-image--canvas-p) #'ignore))
    (let* ((c (nl-canvas-create 4 3 "#f00"))
           (image (nl-canvas-image c))
           (same image))
      (should (eq (plist-get (cdr image) :type) 'png))
      (should (equal (plist-get (cdr image) :data) (nl-canvas-to-png c)))
      (nl-canvas-fill-rect c 0 0 2 2)
      (nl-canvas-image-refresh image c 0 0 1 1)
      (should (eq image same))
      (should (equal (plist-get (cdr image) :data) (nl-canvas-to-png c))))))

(ert-deftest nl-canvas-image-test-insert ()
  (with-temp-buffer
    (let ((image (nl-canvas-insert (nl-canvas-create 2 2 "#000"))))
      (should (eq (get-text-property (point-min) 'display) image)))))

(ert-deftest nl-canvas-image-test-zz-compiled ()
  (let ((c (nl-canvas-create 2 1 "#12345680"))
        (before (make-vector 2 0))
        (after (make-vector 2 0)))
    (nl-canvas-image--convert c before #x808080 0 0 2 1)
    (nl-canvas-compile)
    (when (require 'bytecomp nil t)
      (should (compiled-function-p (symbol-function 'nl-canvas-image--convert))))
    (nl-canvas-image--convert c after #x808080 0 0 2 1)
    (should (equal before after))))

;;; nl-canvas-image-test.el ends here
