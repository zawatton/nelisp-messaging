;;; emit.el --- Print results of the packages for independent.mjs  -*- lexical-binding: t; -*-

(require 'nl-check-common)
(require 'nl-crypto)
(require 'nl-qr)

(defun emit (&rest fields)
  (princ (concat (mapconcat #'identity fields " ") "\n")))

(defun emit-hex (s)
  (if (equal s "") "-" (nl-crypto-hex-encode s)))

(dotimes (_ 100)
  (let ((k (nl-check-bytes 32))
        (iv (nl-check-bytes 12))
        (p (nl-check-bytes (nl-check-rand 90)))
        (a (nl-check-bytes (nl-check-rand 40))))
    (let ((r (nl-crypto-aes256-gcm-encrypt k iv p a)))
      (emit "gcm" (emit-hex k) (emit-hex iv) (emit-hex p) (emit-hex a)
            (emit-hex (car r)) (emit-hex (cdr r))))))

(dotimes (_ 100)
  (let ((k (nl-check-bytes 32))
        (u (nl-check-bytes 32)))
    (emit "x25519" (emit-hex k) (emit-hex u)
          (emit-hex (nl-crypto-x25519 k u)))))

(dotimes (i 100)
  ;; Lower case and punctuation keep both encoders in byte mode.
  (let* ((text (concat "nl:" (nl-check-text (nl-check-rand (if (= (% i 10) 0) 150 50)))))
         (m (nl-qr-matrix text 'M)))
    (emit "qr" (emit-hex (encode-coding-string text 'utf-8))
          (mapconcat (lambda (row)
                       (mapconcat (lambda (x) (if (eql x 1) "1" "0")) row ""))
                     m "/"))))
