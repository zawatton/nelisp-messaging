;;; nl-image-fuzz.el --- Seeded mutations of pictures  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `nl-image-fuzz-run' damages pictures in ways chosen by a seed and decodes
;; them: each must give a picture or `nl-image-error'.  An error from inside
;; the decoder that the guard had to convert is counted too, as "internal".

;;; Code:

(require 'nl-image)

(defvar nl-image-fuzz--seed 1)

(defun nl-image-fuzz--random (n)
  "Return a number below N from a generator that is the same everywhere."
  (setq nl-image-fuzz--seed (% (+ (* nl-image-fuzz--seed 1103515245) 12345) 2147483648))
  (% (ash nl-image-fuzz--seed -8) n))

(defun nl-image-fuzz--mutate (bytes)
  "Return a damaged copy of the unibyte string BYTES."
  (let ((s (copy-sequence bytes))
        (n (length bytes))
        (kind (nl-image-fuzz--random 8)))
    (cond
     ((= kind 0) (substring s 0 (nl-image-fuzz--random (1+ n))))
     ((= kind 1)
      (let ((a (nl-image-fuzz--random n))
            (b (nl-image-fuzz--random n)))
        (concat (substring s 0 (max a b)) (substring s (min a b)))))
     ((= kind 2)
      (let* ((a (nl-image-fuzz--random n))
             (b (min n (+ a 1 (nl-image-fuzz--random 40)))))
        (concat (substring s 0 a) (substring s b))))
     (t
      ;; Change bytes, often in the headers near the start.
      (dotimes (_ (1+ (nl-image-fuzz--random 6)))
        (let ((at (nl-image-fuzz--random (if (< (nl-image-fuzz--random 3) 2) (min n 64) n))))
          (aset s at (let ((how (nl-image-fuzz--random 4)))
                       (cond ((= how 0) 0)
                             ((= how 1) 255)
                             ((= how 2) (logxor (aref s at) (ash 1 (nl-image-fuzz--random 8))))
                             (t (nl-image-fuzz--random 256)))))))
      s))))

(defun nl-image-fuzz-run (samples first count)
  "Decode mutations FIRST to FIRST+COUNT-1 of the unibyte strings SAMPLES.
Return (PICTURES ERRORS INTERNAL OTHER), INTERNAL being a list of messages."
  (let ((pictures 0) (errors 0) (internal nil) (other nil)
        (samples (vconcat samples)))
    (dotimes (i count)
      (setq nl-image-fuzz--seed (+ 7 (* 2654435 (+ first i))))
      (let ((input (nl-image-fuzz--mutate (aref samples (% (+ first i) (length samples))))))
        (condition-case err
            (progn
              (nl-image-frames input :max-pixels 250000 :max-total-pixels 1000000
                               :max-frames 20 :max-work 20000000)
              (setq pictures (1+ pictures)))
          (nl-image-error
           (setq errors (1+ errors))
           (when (string-prefix-p "internal:" (nth 1 (cdr err)))
             (push (cons (+ first i) (nth 1 (cdr err))) internal)))
          (error (push (cons (+ first i) err) other)))))
    (list pictures errors internal other)))

(defun nl-image-fuzz-batch ()
  "Run the mutations named by the environment over the files of NL_IMAGE_LIST."
  (let ((files nil))
    (with-temp-buffer
      (insert-file-contents (getenv "NL_IMAGE_LIST"))
      (setq files (split-string (buffer-string) "\n" t)))
    (nl-image-compile)
    (let* ((samples (mapcar (lambda (f)
                              (with-temp-buffer
                                (set-buffer-multibyte nil)
                                (let ((coding-system-for-read 'binary))
                                  (insert-file-contents-literally f))
                                (buffer-string)))
                            files))
           (result (nl-image-fuzz-run samples
                                      (string-to-number (getenv "NL_IMAGE_FIRST"))
                                      (string-to-number (getenv "NL_IMAGE_COUNT")))))
      (dolist (x (nth 2 result))
        (princ (format "internal %d %s\n" (car x) (cdr x))))
      (dolist (x (nth 3 result))
        (princ (format "other %d %S\n" (car x) (cdr x))))
      (princ (format "fuzz: %d pictures, %d errors, %d internal, %d other\n"
                     (nth 0 result) (nth 1 result) (length (nth 2 result)) (length (nth 3 result)))))))

(provide 'nl-image-fuzz)
;;; nl-image-fuzz.el ends here
