;;; nl-crypto.el --- SHA-256, HMAC, X25519 and AES-256 in Emacs Lisp  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;; Experimental.  Correctness first; NOT constant-time.

;;; Commentary:

;; SHA-256 (wrapper), HMAC-SHA256, X25519, AES-256 (block, CBC, GCM),
;; OS random bytes and small byte/hex helpers.  All byte strings are
;; unibyte strings.
;;
;; None of this is constant-time.  See README.org for what it must not be
;; used for.

;;; Code:

(define-error 'nl-crypto-error "Crypto error")
(define-error 'nl-crypto-length-error "Wrong input length" 'nl-crypto-error)
(define-error 'nl-crypto-low-order-point
  "X25519 result is all zero" 'nl-crypto-error)
(define-error 'nl-crypto-random-error
  "No secure random source" 'nl-crypto-error)

;;;; Byte helpers

(defun nl-crypto--bytes-to-string (bytes)
  "Convert the list or vector BYTES of integers 0..255 to a unibyte string."
  (let ((lst (append bytes nil)) (chunks nil))
    (while lst
      (let ((n 0) (chunk nil))
        (while (and lst (< n 256))
          (push (car lst) chunk)
          (setq lst (cdr lst) n (1+ n)))
        (push (apply #'unibyte-string (nreverse chunk)) chunks)))
    (apply #'concat (nreverse chunks))))

(defun nl-crypto-hex-encode (str)
  "Return the lowercase hex encoding of unibyte string STR."
  (let ((out nil) (digits "0123456789abcdef"))
    (dotimes (i (length str))
      (let ((b (aref str i)))
        (push (aref digits (ash b -4)) out)
        (push (aref digits (logand b 15)) out)))
    (concat (nreverse out))))

(defun nl-crypto--hex-digit (c)
  "Return the value of hex digit character C."
  (cond ((and (>= c ?0) (<= c ?9)) (- c ?0))
        ((and (>= c ?a) (<= c ?f)) (+ 10 (- c ?a)))
        ((and (>= c ?A) (<= c ?F)) (+ 10 (- c ?A)))
        (t (signal 'nl-crypto-error (list "invalid hex digit" c)))))

(defun nl-crypto-hex-decode (hex)
  "Decode hex string HEX into a unibyte string."
  (unless (zerop (% (length hex) 2))
    (signal 'nl-crypto-length-error (list "odd-length hex string")))
  (let ((out nil) (i 0) (n (length hex)))
    (while (< i n)
      (push (+ (* 16 (nl-crypto--hex-digit (aref hex i)))
               (nl-crypto--hex-digit (aref hex (1+ i))))
            out)
      (setq i (+ i 2)))
    (nl-crypto--bytes-to-string (nreverse out))))

(defun nl-crypto-bytes-to-int-le (str)
  "Interpret unibyte STR as a little-endian unsigned integer."
  (let ((n 0) (i (1- (length str))))
    (while (>= i 0)
      (setq n (logior (ash n 8) (aref str i)))
      (setq i (1- i)))
    n))

(defun nl-crypto-int-to-bytes-le (n len)
  "Encode non-negative integer N as LEN little-endian bytes."
  (let ((out nil))
    (dotimes (_ len)
      (push (logand n 255) out)
      (setq n (ash n -8)))
    (nl-crypto--bytes-to-string (nreverse out))))

(defun nl-crypto-bytes-to-int-be (str)
  "Interpret unibyte STR as a big-endian unsigned integer."
  (let ((n 0))
    (dotimes (i (length str))
      (setq n (logior (ash n 8) (aref str i))))
    n))

(defun nl-crypto-int-to-bytes-be (n len)
  "Encode non-negative integer N as LEN big-endian bytes."
  (let ((out nil))
    (dotimes (_ len)
      (push (logand n 255) out)
      (setq n (ash n -8)))
    (nl-crypto--bytes-to-string out)))

(defun nl-crypto--xor (a b)
  "XOR equal-length unibyte strings A and B."
  (let ((out nil))
    (dotimes (i (length a))
      (push (logxor (aref a i) (aref b i)) out))
    (nl-crypto--bytes-to-string (nreverse out))))

;;;; SHA-256 and HMAC

(defun nl-crypto-sha256 (str)
  "Return the raw 32-byte SHA-256 digest of unibyte string STR."
  (secure-hash 'sha256 str nil nil t))

(defun nl-crypto-hmac-sha256 (key data)
  "Return HMAC-SHA256 (RFC 2104) of DATA under KEY as 32 raw bytes."
  (let* ((k (if (> (length key) 64) (nl-crypto-sha256 key) key))
         (k (concat k (make-string (- 64 (length k)) 0)))
         (ipad (nl-crypto--xor k (make-string 64 #x36)))
         (opad (nl-crypto--xor k (make-string 64 #x5c))))
    (nl-crypto-sha256
     (concat opad (nl-crypto-sha256 (concat ipad data))))))

;;;; X25519 (RFC 7748)

(defconst nl-crypto--x25519-mask (1- (ash 1 255))
  "2^255 - 1.")
(defconst nl-crypto--x25519-p (- (ash 1 255) 19)
  "The field prime 2^255 - 19.")

(defun nl-crypto--fe-reduce (x)
  "Reduce non-negative integer X modulo 2^255-19 without bignum division."
  (let ((mask nl-crypto--x25519-mask))
    (while (> x mask)
      (setq x (+ (logand x mask) (* 19 (ash x -255)))))
    (if (>= x nl-crypto--x25519-p)
        (- x nl-crypto--x25519-p)
      x)))

(defun nl-crypto--fe-mul (a b)
  "Multiply field elements A and B."
  (nl-crypto--fe-reduce (* a b)))

(defun nl-crypto--fe-add (a b)
  "Add field elements A and B."
  (nl-crypto--fe-reduce (+ a b)))

(defun nl-crypto--fe-sub (a b)
  "Subtract field element B from A."
  (nl-crypto--fe-reduce (- (+ a (* 2 nl-crypto--x25519-p)) b)))

(defun nl-crypto--fe-pow (a e)
  "Return A raised to the non-negative integer power E in the field."
  (let ((result 1) (base a))
    (while (> e 0)
      (when (= 1 (logand e 1))
        (setq result (nl-crypto--fe-mul result base)))
      (setq base (nl-crypto--fe-mul base base))
      (setq e (ash e -1)))
    result))

(defun nl-crypto--fe-invert (a)
  "Return the multiplicative inverse of A (via A^(p-2))."
  (nl-crypto--fe-pow a (- nl-crypto--x25519-p 2)))

(defun nl-crypto--x25519-ladder (k u top)
  "Run the Montgomery ladder for integer scalar K on 32-byte U from bit TOP."
  (let* ((x1 (nl-crypto--fe-reduce
              (logand (nl-crypto-bytes-to-int-le u)
                      nl-crypto--x25519-mask)))
         (x2 1) (z2 0) (x3 x1) (z3 1) (swap 0) (tt top))
    (while (>= tt 0)
      (let ((kt (logand (ash k (- tt)) 1)))
        (setq swap (logxor swap kt))
        (when (= swap 1)
          (let ((tx x2) (tz z2)) (setq x2 x3 z2 z3 x3 tx z3 tz)))
        (setq swap kt))
      (let* ((a (nl-crypto--fe-add x2 z2))
             (aa (nl-crypto--fe-mul a a))
             (b (nl-crypto--fe-sub x2 z2))
             (bb (nl-crypto--fe-mul b b))
             (e (nl-crypto--fe-sub aa bb))
             (c (nl-crypto--fe-add x3 z3))
             (d (nl-crypto--fe-sub x3 z3))
             (da (nl-crypto--fe-mul d a))
             (cb (nl-crypto--fe-mul c b))
             (s (nl-crypto--fe-add da cb))
             (df (nl-crypto--fe-sub da cb)))
        (setq x3 (nl-crypto--fe-mul s s))
        (setq z3 (nl-crypto--fe-mul
                  x1 (nl-crypto--fe-mul df df)))
        (setq x2 (nl-crypto--fe-mul aa bb))
        (setq z2 (nl-crypto--fe-mul
                  e (nl-crypto--fe-add
                     aa (nl-crypto--fe-mul 121665 e)))))
      (setq tt (1- tt)))
    (when (= swap 1)
      (let ((tx x2) (tz z2)) (setq x2 x3 z2 z3 x3 tx z3 tz)))
    (let ((result (nl-crypto--fe-mul x2 (nl-crypto--fe-invert z2))))
      ;; A peer point of small order gives zero whatever the scalar is
      ;; (RFC 7748 section 6.1), so it must not become a key.
      (when (= result 0)
        (signal 'nl-crypto-low-order-point nil))
      (nl-crypto-int-to-bytes-le result 32))))

(defun nl-crypto-x25519 (scalar u)
  "Compute X25519(SCALAR, U) per RFC 7748; both are 32-byte strings.
Return the 32-byte resulting u-coordinate.  Signal
`nl-crypto-low-order-point' when the result is all zero."
  (unless (and (= (length scalar) 32) (= (length u) 32))
    (signal 'nl-crypto-length-error
            (list "X25519 needs 32-byte scalar and u-coordinate")))
  (nl-crypto--x25519-ladder
   (logior (ash 1 254)
           (logand (nl-crypto-bytes-to-int-le scalar)
                   (- (ash 1 255) 8)))
   u 254))

(defun nl-crypto-x25519-raw (scalar u)
  "Compute the X25519 ladder of SCALAR and U without clamping SCALAR.
SCALAR is the full 256-bit little-endian integer and the ladder starts at
bit 255.  Some peers use unclamped private scalars, and this reproduces
their shared secret.  Equals `nl-crypto-x25519'
for a clamped SCALAR only when bit 255 is clear, which clamping guarantees."
  (unless (and (= (length scalar) 32) (= (length u) 32))
    (signal 'nl-crypto-length-error
            (list "X25519 needs 32-byte scalar and u-coordinate")))
  (nl-crypto--x25519-ladder
   (nl-crypto-bytes-to-int-le scalar) u 255))

(defun nl-crypto-x25519-clamped-p (scalar)
  "Return non-nil when SCALAR already has the RFC 7748 clamping bits."
  (and (= (length scalar) 32)
       (= (logand (aref scalar 0) 7) 0)
       (= (logand (aref scalar 31) #xc0) #x40)))

(defconst nl-crypto--x25519-base-point
  (concat (unibyte-string 9) (make-string 31 0))
  "The X25519 base point u-coordinate (9) as 32 bytes.")

(defun nl-crypto-x25519-public-key (private)
  "Return the X25519 public key for 32-byte PRIVATE."
  (nl-crypto-x25519 private nl-crypto--x25519-base-point))

(defun nl-crypto-x25519-generate-keypair ()
  "Return (PRIVATE . PUBLIC) built from 32 fresh random bytes.
PRIVATE is clamped (RFC 7748) so every implementation derives the same key."
  (let ((priv (copy-sequence (nl-crypto-random-bytes 32))))
    (aset priv 0 (logand (aref priv 0) 248))
    (aset priv 31 (logior (logand (aref priv 31) 127) 64))
    (cons priv (nl-crypto-x25519-public-key priv))))

(defvar nl-crypto--shared-secrets (make-hash-table :test 'equal)
  "Memo of X25519 shared secrets keyed by PRIVATE concatenated with PEER-PUBLIC.
A scalar multiplication costs about 0.1 s in Lisp.  The memo keeps private
keys and secrets in memory; `nl-crypto-clear-shared-secrets' drops them.")

(defvar nl-crypto-x25519-raw-scalar nil
  "When non-nil, `nl-crypto-x25519-shared-secret' uses the raw ladder.
Bind it dynamically to retry a decryption for peers whose private
scalar is used unclamped.  Raw results are memoized under a distinct key.")

(defun nl-crypto-x25519-shared-secret (private peer-public)
  "Return the X25519 shared secret of PRIVATE and PEER-PUBLIC."
  (let ((key (concat (if nl-crypto-x25519-raw-scalar "raw:" "std:")
                     private peer-public)))
    (or (let ((known (gethash key nl-crypto--shared-secrets)))
          (and known (copy-sequence known)))
        (let ((secret (if nl-crypto-x25519-raw-scalar
                          (nl-crypto-x25519-raw private peer-public)
                        (nl-crypto-x25519 private peer-public))))
          (when (>= (hash-table-count nl-crypto--shared-secrets) 512)
            (clrhash nl-crypto--shared-secrets))
          (puthash key (copy-sequence secret) nl-crypto--shared-secrets)
          secret))))

(defun nl-crypto-clear-shared-secrets ()
  "Forget every memoized shared secret."
  (clrhash nl-crypto--shared-secrets))

;;;; AES-256

(defvar nl-crypto--sbox nil "AES S-box vector.")
(defvar nl-crypto--inv-sbox nil "AES inverse S-box vector.")
(defvar nl-crypto--mul-tables nil
  "Alist (N . VECTOR) of GF(2^8) multiplication tables.")

(defun nl-crypto--xtime (a)
  "Multiply byte A by x in GF(2^8)."
  (logand #xff (logxor (ash a 1) (if (>= a #x80) #x1b 0))))

(defun nl-crypto--gmul (a b)
  "Multiply bytes A and B in GF(2^8) modulo x^8+x^4+x^3+x+1."
  (let ((p 0))
    (dotimes (_ 8)
      (when (= 1 (logand b 1)) (setq p (logxor p a)))
      (setq a (nl-crypto--xtime a))
      (setq b (ash b -1)))
    p))

(defun nl-crypto--rotl8 (x s)
  "Rotate byte X left by S bits."
  (logand #xff (logior (ash x s) (ash x (- s 8)))))

(defun nl-crypto--init-tables ()
  "Compute the AES S-boxes and multiplication tables once."
  (unless nl-crypto--sbox
    (let ((sbox (make-vector 256 0)) (inv (make-vector 256 0))
          (p 1) (q 1))
      (while (progn
               (setq p (logand #xff (logxor p (ash p 1)
                                            (if (/= 0 (logand p #x80)) #x1b 0))))
               (setq q (logand #xff (logxor q (ash q 1))))
               (setq q (logand #xff (logxor q (ash q 2))))
               (setq q (logand #xff (logxor q (ash q 4))))
               (when (/= 0 (logand q #x80)) (setq q (logxor q #x09)))
               (aset sbox p (logxor q
                                    (nl-crypto--rotl8 q 1)
                                    (nl-crypto--rotl8 q 2)
                                    (nl-crypto--rotl8 q 3)
                                    (nl-crypto--rotl8 q 4)
                                    #x63))
               (/= p 1)))
      (aset sbox 0 #x63)
      (dotimes (i 256) (aset inv (aref sbox i) i))
      (setq nl-crypto--inv-sbox inv)
      (setq nl-crypto--mul-tables
            (mapcar (lambda (m)
                      (let ((tab (make-vector 256 0)))
                        (dotimes (i 256)
                          (aset tab i (nl-crypto--gmul i m)))
                        (cons m tab)))
                    '(2 3 9 11 13 14)))
      (setq nl-crypto--sbox sbox))))

(defun nl-crypto--mt (m)
  "Return the multiplication table for constant M."
  (cdr (assq m nl-crypto--mul-tables)))

(defun nl-crypto-aes256-expand-key (key)
  "Expand 32-byte KEY into a 240-byte round-key vector."
  (unless (= (length key) 32)
    (signal 'nl-crypto-length-error (list "AES-256 needs a 32-byte key")))
  (nl-crypto--init-tables)
  (let ((rk (make-vector 240 0)) (sbox nl-crypto--sbox) (rcon 1))
    (dotimes (i 32) (aset rk i (aref key i)))
    (let ((i 8))
      (while (< i 60)
        (let ((t0 (aref rk (+ (* 4 (1- i)) 0)))
              (t1 (aref rk (+ (* 4 (1- i)) 1)))
              (t2 (aref rk (+ (* 4 (1- i)) 2)))
              (t3 (aref rk (+ (* 4 (1- i)) 3))))
          (cond
           ((= 0 (% i 8))
            (let ((n0 (logxor (aref sbox t1) rcon))
                  (n1 (aref sbox t2))
                  (n2 (aref sbox t3))
                  (n3 (aref sbox t0)))
              (setq t0 n0 t1 n1 t2 n2 t3 n3)
              (setq rcon (nl-crypto--xtime rcon))))
           ((= 4 (% i 8))
            (setq t0 (aref sbox t0) t1 (aref sbox t1)
                  t2 (aref sbox t2) t3 (aref sbox t3))))
          (aset rk (+ (* 4 i) 0) (logxor (aref rk (+ (* 4 (- i 8)) 0)) t0))
          (aset rk (+ (* 4 i) 1) (logxor (aref rk (+ (* 4 (- i 8)) 1)) t1))
          (aset rk (+ (* 4 i) 2) (logxor (aref rk (+ (* 4 (- i 8)) 2)) t2))
          (aset rk (+ (* 4 i) 3) (logxor (aref rk (+ (* 4 (- i 8)) 3)) t3)))
        (setq i (1+ i))))
    rk))

(defun nl-crypto--add-round-key (s rk round)
  "XOR round ROUND of RK into state vector S in place."
  (let ((base (* 16 round)))
    (dotimes (i 16)
      (aset s i (logxor (aref s i) (aref rk (+ base i)))))))

(defun nl-crypto--encrypt-vec (rk in)
  "Encrypt the 16-element byte vector IN with round keys RK; return a vector."
  (let ((s (vconcat in)) (sbox nl-crypto--sbox)
        (m2 (nl-crypto--mt 2)) (m3 (nl-crypto--mt 3)))
    (nl-crypto--add-round-key s rk 0)
    (dotimes (r 14)
      (let ((round (1+ r)) (tmp (make-vector 16 0)))
        ;; SubBytes + ShiftRows: new[row + 4col] = S(old[row + 4((col+row)%4)])
        (dotimes (c 4)
          (dotimes (row 4)
            (aset tmp (+ row (* 4 c))
                  (aref sbox (aref s (+ row (* 4 (% (+ c row) 4))))))))
        (if (< round 14)
            (dotimes (c 4)
              (let* ((o (* 4 c)) (a0 (aref tmp o)) (a1 (aref tmp (+ o 1)))
                     (a2 (aref tmp (+ o 2))) (a3 (aref tmp (+ o 3))))
                (aset s o (logxor (aref m2 a0) (aref m3 a1) a2 a3))
                (aset s (+ o 1) (logxor a0 (aref m2 a1) (aref m3 a2) a3))
                (aset s (+ o 2) (logxor a0 a1 (aref m2 a2) (aref m3 a3)))
                (aset s (+ o 3) (logxor (aref m3 a0) a1 a2 (aref m2 a3)))))
          (dotimes (i 16) (aset s i (aref tmp i))))
        (nl-crypto--add-round-key s rk round)))
    s))

(defun nl-crypto--decrypt-vec (rk in)
  "Decrypt the 16-element byte vector IN with round keys RK; return a vector."
  (let ((s (vconcat in)) (inv nl-crypto--inv-sbox)
        (m9 (nl-crypto--mt 9)) (m11 (nl-crypto--mt 11))
        (m13 (nl-crypto--mt 13)) (m14 (nl-crypto--mt 14)))
    (nl-crypto--add-round-key s rk 14)
    (let ((round 13))
      (while (>= round 0)
        (let ((tmp (make-vector 16 0)))
          ;; InvShiftRows + InvSubBytes
          (dotimes (c 4)
            (dotimes (row 4)
              (aset tmp (+ row (* 4 (% (+ c row) 4)))
                    (aref inv (aref s (+ row (* 4 c)))))))
          (dotimes (i 16) (aset s i (aref tmp i))))
        (nl-crypto--add-round-key s rk round)
        (when (> round 0)
          (dotimes (c 4)
            (let* ((o (* 4 c)) (a0 (aref s o)) (a1 (aref s (+ o 1)))
                   (a2 (aref s (+ o 2))) (a3 (aref s (+ o 3))))
              (aset s o (logxor (aref m14 a0) (aref m11 a1) (aref m13 a2) (aref m9 a3)))
              (aset s (+ o 1) (logxor (aref m9 a0) (aref m14 a1) (aref m11 a2) (aref m13 a3)))
              (aset s (+ o 2) (logxor (aref m13 a0) (aref m9 a1) (aref m14 a2) (aref m11 a3)))
              (aset s (+ o 3) (logxor (aref m11 a0) (aref m13 a1) (aref m9 a2) (aref m14 a3))))))
        (setq round (1- round))))
    s))

(defun nl-crypto--check-block (block)
  "Signal an error unless BLOCK has 16 bytes."
  (unless (= (length block) 16)
    (signal 'nl-crypto-length-error (list "AES block must be 16 bytes"))))

(defun nl-crypto-aes256-encrypt-block (key block)
  "Encrypt 16-byte BLOCK with 32-byte KEY (ECB, one block)."
  (nl-crypto--check-block block)
  (nl-crypto--bytes-to-string
   (nl-crypto--encrypt-vec
    (nl-crypto-aes256-expand-key key) (vconcat block))))

(defun nl-crypto-aes256-decrypt-block (key block)
  "Decrypt 16-byte BLOCK with 32-byte KEY (ECB, one block)."
  (nl-crypto--check-block block)
  (nl-crypto--bytes-to-string
   (nl-crypto--decrypt-vec
    (nl-crypto-aes256-expand-key key) (vconcat block))))

;;;; AES-256-CBC

(defun nl-crypto-pkcs7-pad (data)
  "Pad DATA to a 16-byte multiple with PKCS#7."
  (let ((n (- 16 (% (length data) 16))))
    (concat data (make-string n n))))

(defun nl-crypto-pkcs7-unpad (data)
  "Remove PKCS#7 padding from DATA; signal an error if it is invalid."
  (let ((len (length data)))
    (when (or (= len 0) (/= 0 (% len 16)))
      (signal 'nl-crypto-length-error (list "invalid PKCS#7 data length")))
    (let ((n (aref data (1- len))))
      (when (or (< n 1) (> n 16))
        (signal 'nl-crypto-error (list "invalid PKCS#7 padding")))
      (dotimes (i n)
        (unless (= (aref data (- len 1 i)) n)
          (signal 'nl-crypto-error (list "invalid PKCS#7 padding"))))
      (substring data 0 (- len n)))))

(defun nl-crypto-aes256-cbc-encrypt (key iv plaintext &optional no-pad)
  "Encrypt PLAINTEXT with AES-256-CBC under KEY and 16-byte IV.
PKCS#7 padding is added unless NO-PAD is non-nil (length must then be
a multiple of 16)."
  (unless (= (length iv) 16)
    (signal 'nl-crypto-length-error (list "CBC IV must be 16 bytes")))
  (let* ((rk (nl-crypto-aes256-expand-key key))
         (data (if no-pad plaintext (nl-crypto-pkcs7-pad plaintext)))
         (prev (vconcat iv)) (out nil) (i 0))
    (unless (zerop (% (length data) 16))
      (signal 'nl-crypto-length-error (list "CBC data not block aligned")))
    (while (< i (length data))
      (let ((blk (make-vector 16 0)))
        (dotimes (j 16) (aset blk j (logxor (aref data (+ i j)) (aref prev j))))
        (setq prev (nl-crypto--encrypt-vec rk blk))
        (push (nl-crypto--bytes-to-string prev) out))
      (setq i (+ i 16)))
    (apply #'concat (nreverse out))))

(defun nl-crypto-aes256-cbc-decrypt (key iv ciphertext &optional no-pad)
  "Decrypt CIPHERTEXT with AES-256-CBC under KEY and 16-byte IV.
PKCS#7 padding is removed unless NO-PAD is non-nil."
  (unless (= (length iv) 16)
    (signal 'nl-crypto-length-error (list "CBC IV must be 16 bytes")))
  (unless (zerop (% (length ciphertext) 16))
    (signal 'nl-crypto-length-error (list "CBC ciphertext not block aligned")))
  (let* ((rk (nl-crypto-aes256-expand-key key))
         (prev (vconcat iv)) (out nil) (i 0))
    (while (< i (length ciphertext))
      (let* ((blk (vconcat (substring ciphertext i (+ i 16))))
             (dec (nl-crypto--decrypt-vec rk blk)))
        (dotimes (j 16) (aset dec j (logxor (aref dec j) (aref prev j))))
        (push (nl-crypto--bytes-to-string dec) out)
        (setq prev blk))
      (setq i (+ i 16)))
    (let ((plain (apply #'concat (nreverse out))))
      (if no-pad plain (nl-crypto-pkcs7-unpad plain)))))

;;;; AES-256-GCM (NIST SP 800-38D, 96-bit IV)

(defconst nl-crypto--gcm-r (ash #xe1 120)
  "GCM reduction constant R = 11100001 || 0^120.")

(defun nl-crypto--gf128-mul (x y)
  "Multiply 128-bit integers X and Y in the GCM field."
  (let ((z 0) (v y) (i 127) (r nl-crypto--gcm-r))
    (while (>= i 0)
      (when (= 1 (logand (ash x (- i)) 1))
        (setq z (logxor z v)))
      (setq v (if (= 0 (logand v 1))
                  (ash v -1)
                (logxor (ash v -1) r)))
      (setq i (1- i)))
    z))

(defun nl-crypto--ghash-update (h y data)
  "Fold DATA (zero-padded to 16 bytes) into GHASH state Y using subkey H."
  (let ((i 0) (n (length data)))
    (while (< i n)
      (let* ((end (min n (+ i 16)))
             (blk (substring data i end))
             (blk (if (< (length blk) 16)
                      (concat blk (make-string (- 16 (length blk)) 0))
                    blk)))
        (setq y (nl-crypto--gf128-mul
                 (logxor y (nl-crypto-bytes-to-int-be blk)) h)))
      (setq i (+ i 16)))
    y))

(defun nl-crypto--gcm-ctr (rk j0 data)
  "Apply the GCM counter mode (starting at inc32(J0)) to DATA."
  (let* ((prefix (substring j0 0 12))
         (ctr (nl-crypto-bytes-to-int-be (substring j0 12 16)))
         (out nil) (i 0) (n (length data)))
    (while (< i n)
      (setq ctr (logand (1+ ctr) #xffffffff))
      (let* ((ks (nl-crypto--bytes-to-string
                  (nl-crypto--encrypt-vec
                   rk (vconcat prefix (nl-crypto-int-to-bytes-be ctr 4)))))
             (end (min n (+ i 16)))
             (chunk (substring data i end)))
        (push (nl-crypto--xor chunk (substring ks 0 (length chunk))) out))
      (setq i (+ i 16)))
    (apply #'concat (nreverse out))))

(defun nl-crypto--gcm-tag (rk h j0 aad ciphertext)
  "Compute the GCM tag for AAD and CIPHERTEXT."
  (let* ((y (nl-crypto--ghash-update h 0 aad))
         (y (nl-crypto--ghash-update h y ciphertext))
         (lens (nl-crypto-int-to-bytes-be
                (logior (ash (* 8 (length aad)) 64) (* 8 (length ciphertext))) 16))
         (y (nl-crypto--ghash-update h y lens))
         (ek (nl-crypto--bytes-to-string
              (nl-crypto--encrypt-vec rk (vconcat j0)))))
    (nl-crypto--xor ek (nl-crypto-int-to-bytes-be y 16))))

(defun nl-crypto--gcm-setup (key iv)
  "Return (ROUND-KEYS H-INTEGER J0) for KEY and 12-byte IV."
  (unless (= (length iv) 12)
    (signal 'nl-crypto-length-error (list "only 96-bit GCM IVs are supported")))
  (let* ((rk (nl-crypto-aes256-expand-key key))
         (h (nl-crypto-bytes-to-int-be
             (nl-crypto--bytes-to-string
              (nl-crypto--encrypt-vec rk (make-vector 16 0))))))
    (list rk h (concat iv (unibyte-string 0 0 0 1)))))

(defun nl-crypto-aes256-gcm-encrypt (key iv plaintext &optional aad)
  "Encrypt PLAINTEXT with AES-256-GCM; return (CIPHERTEXT . TAG).
KEY is 32 bytes, IV 12 bytes, AAD optional additional data.  TAG is 16 bytes."
  (let* ((aad (or aad "")) (s (nl-crypto--gcm-setup key iv))
         (rk (nth 0 s)) (h (nth 1 s)) (j0 (nth 2 s))
         (ct (nl-crypto--gcm-ctr rk j0 plaintext)))
    (cons ct (nl-crypto--gcm-tag rk h j0 aad ct))))

(defun nl-crypto-aes256-gcm-decrypt (key iv ciphertext tag &optional aad)
  "Decrypt CIPHERTEXT with AES-256-GCM, verifying TAG over CIPHERTEXT and AAD.
Return the plaintext, or nil when the tag does not verify."
  (let* ((aad (or aad "")) (s (nl-crypto--gcm-setup key iv))
         (rk (nth 0 s)) (h (nth 1 s)) (j0 (nth 2 s))
         (expect (nl-crypto--gcm-tag rk h j0 aad ciphertext))
         (diff (if (= (length tag) 16) 0 1)))
    (when (= diff 0)
      (dotimes (i 16)
        (setq diff (logior diff (logxor (aref tag i) (aref expect i))))))
    (when (= diff 0)
      (nl-crypto--gcm-ctr rk j0 ciphertext))))

;;;; Secure random bytes

(defun nl-crypto--run-capture (program &rest args)
  "Run PROGRAM with ARGS, capturing its output; return it or nil."
  (condition-case nil
      (with-temp-buffer
        (let ((status (apply #'call-process program nil t nil args)))
          (and (eq status 0) (buffer-string))))
    (error nil)))

(defun nl-crypto--parse-random (text n)
  "Return N bytes from TEXT, which must hold only hex digits and whitespace."
  (when (and text (not (string-match-p "[^0-9a-fA-F \t\r\n]" text)))
    (let ((hex (replace-regexp-in-string "[ \t\r\n]" "" text)))
      (and (= (length hex) (* 2 n))
           (nl-crypto-hex-decode hex)))))

(defun nl-crypto--random-commands (n)
  "Return the commands that print N bytes of the OS generator as hex."
  (if (eq system-type 'windows-nt)
      (let ((ps (format (concat "$b = New-Object byte[] %d; "
                                "$g = [System.Security.Cryptography.RandomNumberGenerator]::Create(); "
                                "$g.GetBytes($b); "
                                "($b | ForEach-Object { $_.ToString('x2') }) -join ''")
                        n)))
        (list (list "powershell" "-NoProfile" "-NonInteractive" "-Command" ps)
              (list "pwsh" "-NoProfile" "-NonInteractive" "-Command" ps)))
    ;; /dev/urandom is read through od: NeLisp 8fb9a7c0a ignores the byte
    ;; range of `insert-file-contents-literally' and runs out of memory.
    (mapcar (lambda (od)
              (list od "-An" "-v" "-tx1" (format "-N%d" n) "/dev/urandom"))
            '("/usr/bin/od" "/bin/od" "od"))))

(defun nl-crypto-random-bytes (n)
  "Return N random bytes from the operating system's generator.
Read /dev/urandom, or ask PowerShell's RandomNumberGenerator on Windows.
Never fall back to `random'; signal `nl-crypto-random-error' on failure."
  (unless (and (integerp n) (>= n 0))
    (signal 'nl-crypto-length-error (list "random byte count" n)))
  (let ((commands (nl-crypto--random-commands n))
        (result nil))
    (while (and commands (not result))
      (setq result (nl-crypto--parse-random
                    (apply #'nl-crypto--run-capture (car commands)) n))
      (setq commands (cdr commands)))
    (or result
        (signal 'nl-crypto-random-error (list "no random source worked")))))

(provide 'nl-crypto)
;;; nl-crypto.el ends here
