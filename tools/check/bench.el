;;; bench.el --- Old code against the packages  -*- lexical-binding: t; -*-

(require 'nl-check-common)
(require 'nl-thrift)
(require 'nl-crypto)
(require 'nl-qr)
(require 'nelisp-line-thrift)
(require 'nelisp-line-crypto)
(require 'nelisp-line-qr)

(defun bench-time (n fn)
  (let ((start (float-time)))
    (dotimes (_ n)
      (funcall fn))
    (- (float-time) start)))

;; NL_SIDE is old or new.  Each side runs in its own process: in one process
;; the order of the two changed NeLisp's x25519 time by 10% either way.
(defun bench (name n old new)
  "Print the best of five rounds, in ms, of N calls of OLD or NEW."
  (let ((fn (if (equal (getenv "NL_SIDE") "old") old new))
        (times nil))
    (dotimes (_ 5)
      (push (bench-time n fn) times))
    (princ (format "%s\t%d\t%.2f\n" name n (* 1000 (apply #'min times))))))

(let* ((items (let (l) (dotimes (i 200) (push i l)) l))
       (value (list :struct (list 1 :i64 123456789012) (list 2 :string "hello world")
                    (list 3 (list :list :i32) items)
                    (list 4 (list :map :binary :i32) '(("a" . 1) ("b" . 2)))))
       (bytes (nl-thrift-encode-message "probe" :call 1 value))
       (key (nl-check-bytes 32)) (iv (nl-check-bytes 12)) (iv16 (nl-check-bytes 16))
       (data (nl-check-bytes 4096))
       (gcm (nl-crypto-aes256-gcm-encrypt key iv data))
       (cbc (nl-crypto-aes256-cbc-encrypt key iv16 data))
       (u (nelisp-line-crypto-x25519-public-key (nl-check-bytes 32)))
       (text "https://example.com/q?id=0123456789abcdef&secret=abcdefgh"))
  (bench "thrift encode" 100
         (lambda () (nelisp-line-thrift-encode-message "probe" :call 1 value))
         (lambda () (nl-thrift-encode-message "probe" :call 1 value)))
  (bench "thrift decode" 100
         (lambda () (nelisp-line-thrift-decode-message bytes))
         (lambda () (nl-thrift-decode-message bytes)))
  (bench "x25519" 20
         (lambda () (nelisp-line-crypto-x25519 key u))
         (lambda () (nl-crypto-x25519 key u)))
  (bench "gcm encrypt 4 KiB" 2
         (lambda () (nelisp-line-crypto-aes256-gcm-encrypt key iv data))
         (lambda () (nl-crypto-aes256-gcm-encrypt key iv data)))
  (bench "gcm decrypt 4 KiB" 2
         (lambda () (nelisp-line-crypto-aes256-gcm-decrypt key iv (car gcm) (cdr gcm)))
         (lambda () (nl-crypto-aes256-gcm-decrypt key iv (car gcm) (cdr gcm))))
  (bench "cbc encrypt 4 KiB" 5
         (lambda () (nelisp-line-crypto-aes256-cbc-encrypt key iv16 data))
         (lambda () (nl-crypto-aes256-cbc-encrypt key iv16 data)))
  (bench "cbc decrypt 4 KiB" 5
         (lambda () (nelisp-line-crypto-aes256-cbc-decrypt key iv16 cbc))
         (lambda () (nl-crypto-aes256-cbc-decrypt key iv16 cbc)))
  (bench "hmac-sha256 4 KiB" 200
         (lambda () (nelisp-line-crypto-hmac-sha256 key data))
         (lambda () (nl-crypto-hmac-sha256 key data)))
  (bench "random 32 bytes" 5
         (lambda () (nelisp-line-crypto-random-bytes 32))
         (lambda () (nl-crypto-random-bytes 32)))
  (bench "qr matrix" 3
         (lambda () (nelisp-line-qr-matrix text))
         (lambda () (nl-qr-matrix text)))
  (bench "qr svg" 3
         (lambda () (nelisp-line-qr-to-svg text))
         (lambda () (nl-qr-to-svg text))))
