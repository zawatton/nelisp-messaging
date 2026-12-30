;;; emacs-animation.el --- A ball bouncing in an Emacs buffer  -*- lexical-binding: t; -*-

;; emacs -Q -L src -l examples/emacs-animation.el

(require 'nl-canvas-image)

(defconst nl-canvas-animation-radius 20)

(defun nl-canvas-animation-ball (canvas x y color)
  "Draw the ball on CANVAS at X, Y in COLOR."
  (nl-canvas-set-fill-style canvas color)
  (nl-canvas-begin-path canvas)
  (nl-canvas-arc canvas x y nl-canvas-animation-radius 0 6.2832)
  (nl-canvas-fill canvas))

(defun nl-canvas-animation ()
  "Show a bouncing ball; killing the buffer stops it."
  (interactive)
  (nl-canvas-compile)
  (let* ((buffer (generate-new-buffer "*nl-canvas animation*"))
         (canvas (nl-canvas-create 400 240 "#fff"))
         (r nl-canvas-animation-radius)
         (x 60) (y 60) (dx 7) (dy 5)
         image timer)
    (with-current-buffer buffer
      (setq image (nl-canvas-insert canvas)))
    (switch-to-buffer buffer)
    (setq timer
          (run-with-timer
           0 0.05
           (lambda ()
             (if (not (buffer-live-p buffer))
                 (cancel-timer timer)
               ;; Only the rectangle holding the old and the new ball changes.
               (let ((left (- (min x (+ x dx)) r 1))
                     (top (- (min y (+ y dy)) r 1)))
                 (nl-canvas-set-fill-style canvas "#fff")
                 (nl-canvas-fill-rect canvas (- x r 1) (- y r 1) (+ r r 2) (+ r r 2))
                 (setq x (+ x dx) y (+ y dy))
                 (nl-canvas-animation-ball canvas x y "#e76f51")
                 (nl-canvas-image-refresh image canvas left top
                                          (+ r r 2 (abs dx)) (+ r r 2 (abs dy))))
               (unless (< (+ r 7) x (- (nl-canvas-width canvas) r 7))
                 (setq dx (- dx)))
               (unless (< (+ r 5) y (- (nl-canvas-height canvas) r 5))
                 (setq dy (- dy)))))))
    (with-current-buffer buffer
      (add-hook 'kill-buffer-hook (lambda () (cancel-timer timer)) nil t))
    buffer))

(unless noninteractive
  (nl-canvas-animation))
