;;; installed.el --- Load the installed packages and use them  -*- lexical-binding: t; -*-

(require 'nl-thrift)
(require 'nl-crypto)
(require 'nl-qr)

(let ((store (getenv "NL_SCRATCH")))
  (dolist (name '("nl-thrift" "nl-crypto" "nl-qr" "qrencode"))
    (let ((file (locate-library name)))
      (unless (and file (string-prefix-p (file-truename store) (file-truename file)))
        (error "%s loaded from %s, not from the store" name file)))))
(unless (equal (nl-thrift-decode-message
                (nl-thrift-encode-message "probe" :call 1 '(:struct (1 :i32 5))))
               '("probe" :call 1 (:struct (1 :i32 5))))
  (error "nl-thrift round trip failed"))
(let* ((key (nl-crypto-random-bytes 32))
       (sealed (nl-crypto-aes256-gcm-encrypt key (make-string 12 0) "text")))
  (unless (equal (nl-crypto-aes256-gcm-decrypt key (make-string 12 0)
                                               (car sealed) (cdr sealed))
                 "text")
    (error "nl-crypto round trip failed")))
(unless (= (length (nl-qr-matrix "hello")) 21)
  (error "nl-qr failed"))
(princ "installed packages work\n")
