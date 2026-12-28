;;; parity.el --- Old nelisp-line code against the packages  -*- lexical-binding: t; -*-

;; Run by tools/parity.sh.  NL_KIND picks what is compared, NL_CASES how
;; many cases, NL_PARITY_TAMPER (1 or a kind) corrupts one new result.

(require 'nl-check-common)
(require 'nl-thrift)
(require 'nl-crypto)
(require 'nl-qr)
(require 'nelisp-line-thrift)
(require 'nelisp-line-crypto)
(require 'nelisp-line-qr)

(defvar parity-kind (getenv "NL_KIND"))
(defvar parity-cases (string-to-number (or (getenv "NL_CASES") "300")))
(defvar parity-tamper (member (getenv "NL_PARITY_TAMPER")
                              (list "1" parity-kind)))
(defvar parity-compared 0)
(defvar parity-failed 0)
(defvar parity-stricter 0)

(defun parity-check (old new what)
  "Count a comparison of OLD and NEW results for case WHAT."
  (when parity-tamper
    (setq parity-tamper nil
          new (list 'tampered new)))
  (setq parity-compared (1+ parity-compared))
  (unless (equal old new)
    (setq parity-failed (1+ parity-failed))
    (when (< parity-failed 4)
      (princ (format "differs: %s case %s\n" parity-kind what)))))

;;;; Thrift values

(defun parity-int (bits)
  (let ((n 0))
    (dotimes (_ (1+ (/ (1- bits) 8)))
      (setq n (logior (ash n 8) (nl-check-rand 256))))
    (setq n (logand n (1- (ash 1 bits))))
    (cond ((= (nl-check-rand 6) 0) (nl-check-rand 100))
          ((>= n (ash 1 (1- bits))) (- n (ash 1 bits)))
          (t n))))

(defun parity-double ()
  (let ((k (nl-check-rand 8)))
    (cond ((= k 0) 0.0) ((= k 1) -0.0) ((= k 2) 1.0e+INF)
          ((= k 3) 4.9e-324) ((= k 4) -1.7976931348623157e308)
          (t (* (- (parity-int 32) 0.5) (/ 1.0 (1+ (nl-check-rand 60000))))))))

(defun parity-type (depth)
  (let ((k (nl-check-rand (if (> depth 0) 12 8))))
    (cond ((= k 0) :bool) ((= k 1) :byte) ((= k 2) :i16) ((= k 3) :i32)
          ((= k 4) :i64) ((= k 5) :double) ((= k 6) :string)
          ((= k 7) :binary) ((= k 8) :struct)
          ((= k 9) (list :list (parity-type (1- depth))))
          ((= k 10) (list :set (parity-type (1- depth))))
          (t (list :map (parity-type 0) (parity-type (1- depth)))))))

(defun parity-value (type depth)
  (let ((head (if (consp type) (car type) type)))
    (cond ((eq head :bool) (= (nl-check-rand 2) 0))
          ((eq head :byte) (- (nl-check-rand 256) 128))
          ((eq head :i16) (parity-int 16))
          ((eq head :i32) (parity-int 32))
          ((eq head :i64) (parity-int 64))
          ((eq head :double) (parity-double))
          ((eq head :string) (nl-check-text (nl-check-rand 20)))
          ((eq head :binary) (nl-check-bytes (nl-check-rand 20)))
          ((eq head :struct) (parity-struct (1- depth)))
          ((eq head :map)
           (let ((n (nl-check-rand 4)) (out nil))
             (dotimes (_ n)
               (push (cons (parity-value (nth 1 type) 0)
                           (parity-value (nth 2 type) (1- depth)))
                     out))
             out))
          (t (let ((n (if (= (nl-check-rand 10) 0) 20 (nl-check-rand 4)))
                   (out nil))
               (dotimes (_ n)
                 (push (parity-value (cadr type) (1- depth)) out))
               out)))))

(defun parity-struct (depth)
  (let ((n (nl-check-rand 6)) (id 0) (out nil))
    (dotimes (_ n)
      (setq id (+ id 1 (if (= (nl-check-rand 5) 0) (nl-check-rand 200) 0)))
      (let ((type (parity-type (max depth 0))))
        (push (list id type (parity-value type (max depth 0))) out)))
    (cons :struct (nreverse out))))

;;;; Kinds

(defun parity-outcome (fn)
  (condition-case e
      (list 'ok (funcall fn))
    (error (list 'error (car e)))))

(defun parity-mutate (s)
  (let ((k (nl-check-rand 3)))
    (cond ((= (length s) 0) s)
          ((= k 0) (substring s 0 (nl-check-rand (length s))))
          (t (let ((c (copy-sequence s)))
               (dotimes (_ (1+ (nl-check-rand 3)))
                 (aset c (nl-check-rand (length c)) (nl-check-rand 256)))
               c)))))

(defun parity-thrift-encode (i)
  (let ((v (parity-struct 3))
        (name (nl-check-text (nl-check-rand 12)))
        (type (nth (nl-check-rand 4) '(:call :reply :exception :oneway)))
        (seq (abs (parity-int 32))))
    (parity-check (nelisp-line-thrift-encode-message name type seq v)
                  (nl-thrift-encode-message name type seq v)
                  i)))

(defun parity-thrift-decode (i)
  (let* ((bytes (nl-thrift-encode-message
                 (nl-check-text (nl-check-rand 12)) :reply i (parity-struct 3)))
         (bytes (if (< (% i 3) 2) bytes (parity-mutate bytes)))
         (strings (= (% i 2) 0))
         (old (parity-outcome
               (lambda ()
                 (let ((nelisp-line-thrift-decode-strings strings))
                   (nelisp-line-thrift-decode-message bytes)))))
         (new (parity-outcome
               (lambda ()
                 (let ((nl-thrift-decode-strings strings))
                   (nl-thrift-decode-message bytes))))))
    (cond
     ((and (eq (car old) 'error) (eq (car new) 'error))
      (parity-check t t i))
     ;; The new decoder may refuse what the old one let through.
     ((and (eq (car new) 'error)
           (memq 'nl-thrift-error (get (cadr new) 'error-conditions)))
      (setq parity-stricter (1+ parity-stricter))
      (when (< (% i 3) 2)
        (parity-check old new i)))
     (t (parity-check old new i)))))

(defun parity-x25519 (i)
  (let ((k (nl-check-bytes 32))
        (u (nl-check-bytes 32)))
    (parity-check (nelisp-line-crypto-x25519-shared-secret k u)
                  (nl-crypto-x25519-shared-secret k u)
                  i)
    (when (= (% i 4) 0)
      (parity-check (list (nelisp-line-crypto-x25519-raw k u)
                          (nelisp-line-crypto-x25519-public-key k))
                    (list (nl-crypto-x25519-raw k u)
                          (nl-crypto-x25519-public-key k))
                    i))))

(defun parity-encrypt (i)
  (let ((key (nl-check-bytes 32))
        (iv (nl-check-bytes 12))
        (iv16 (nl-check-bytes 16))
        (plain (nl-check-bytes (nl-check-rand 80)))
        (aad (nl-check-bytes (nl-check-rand 40)))
        (hkey (nl-check-bytes (nl-check-rand 200))))
    (parity-check (list (nelisp-line-crypto-aes256-gcm-encrypt key iv plain aad)
                        (nelisp-line-crypto-aes256-cbc-encrypt key iv16 plain)
                        (nelisp-line-crypto-hmac-sha256 hkey plain))
                  (list (nl-crypto-aes256-gcm-encrypt key iv plain aad)
                        (nl-crypto-aes256-cbc-encrypt key iv16 plain)
                        (nl-crypto-hmac-sha256 hkey plain))
                  i)))

(defun parity-decrypt (i)
  (let* ((key (nl-check-bytes 32))
         (iv (nl-check-bytes 12))
         (iv16 (nl-check-bytes 16))
         (plain (nl-check-bytes (nl-check-rand 80)))
         (aad (nl-check-bytes (nl-check-rand 40)))
         (gcm (nelisp-line-crypto-aes256-gcm-encrypt key iv plain aad))
         (cbc (nelisp-line-crypto-aes256-cbc-encrypt key iv16 plain))
         (tag (if (= (% i 4) 0) (parity-mutate (cdr gcm)) (cdr gcm)))
         (cbc (if (= (% i 5) 0) (parity-mutate cbc) cbc)))
    (parity-check
     (parity-decrypted #'nelisp-line-crypto-aes256-gcm-decrypt
                       #'nelisp-line-crypto-aes256-cbc-decrypt
                       key iv iv16 (car gcm) tag aad cbc)
     (parity-decrypted #'nl-crypto-aes256-gcm-decrypt
                       #'nl-crypto-aes256-cbc-decrypt
                       key iv iv16 (car gcm) tag aad cbc)
     i)))

(defun parity-decrypted (gcm cbc key iv iv16 gcm-text tag aad cbc-text)
  "Return what GCM and CBC make of the ciphertexts; errors count as equal."
  (let ((padded (parity-outcome
                 (lambda () (funcall cbc key iv16 cbc-text))))
        (raw (parity-outcome
              (lambda () (funcall cbc key iv16 cbc-text t)))))
    (list (funcall gcm key iv gcm-text tag aad)
          (if (eq (car padded) 'ok) padded 'error)
          (if (eq (car raw) 'ok) raw 'error))))

(defun parity-qr (i)
  (let ((text (nl-check-text (1+ (nl-check-rand (if (= (% i 10) 0) 120 40))))))
    ;; The old SVG function takes no error correction level.
    (parity-check (list (nelisp-line-qr-matrix text)
                        (and (= (% i 10) 1) (nelisp-line-qr-to-svg text 3 2)))
                  (list (nl-qr-matrix text)
                        (and (= (% i 10) 1) (nl-qr-to-svg text 3 2)))
                  i)))

(let ((fn (intern (concat "parity-" parity-kind))))
  (dotimes (i parity-cases)
    (funcall fn i))
  (princ (format "%s: %d compared, %d differ, %d refused only by the new code\n"
                 parity-kind parity-compared parity-failed parity-stricter))
  (kill-emacs (if (and (> parity-compared 0) (= parity-failed 0)) 0 1)))
