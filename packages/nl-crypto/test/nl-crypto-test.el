;;; nl-crypto-test.el --- Published vectors for nl-crypto  -*- lexical-binding: t; -*-

(require 'ert)
(require 'nl-crypto)

(defun nl-crypto-test--h (hex)
  (nl-crypto-hex-decode hex))

(defun nl-crypto-test--x (bytes)
  (nl-crypto-hex-encode bytes))

(ert-deftest nl-crypto-test-sha256 ()
  (should (equal (nl-crypto-test--x (nl-crypto-sha256 "abc"))
                 "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad")))

(ert-deftest nl-crypto-test-hmac-rfc4231 ()
  (dolist (c (list
              (list (make-string 20 11) "Hi There"
                    "b0344c61d8db38535ca8afceaf0bf12b881dc200c9833da726e9376c2e32cff7")
              (list "Jefe" "what do ya want for nothing?"
                    "5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843")
              (list (apply #'unibyte-string (make-list 20 #xaa))
                    (apply #'unibyte-string (make-list 50 #xdd))
                    "773ea91e36800e46854db8ebd09181a72959098b3ef8c122d9635514ced565fe")
              (list (apply #'unibyte-string (number-sequence 1 25))
                    (apply #'unibyte-string (make-list 50 #xcd))
                    "82558a389a443c0ea4cc819899f2083a85f0faa3e578f8077a2e3ff46729665b")
              (list (apply #'unibyte-string (make-list 131 #xaa))
                    "Test Using Larger Than Block-Size Key - Hash Key First"
                    "60e431591ee0b67f0d8a26aacbf5b77f8e0bc6213728c5140546040f0ee37f54")
              (list (apply #'unibyte-string (make-list 131 #xaa))
                    "This is a test using a larger than block-size key and a larger than block-size data. The key needs to be hashed before being used by the HMAC algorithm."
                    "9b09ffa71b942fcb27635fbcd5b0e944bfdc63644f0713938a7f51535c3a35e2")))
    (should (equal (nl-crypto-test--x
                    (nl-crypto-hmac-sha256 (nth 0 c) (nth 1 c)))
                   (nth 2 c)))))

(ert-deftest nl-crypto-test-x25519-rfc7748 ()
  (dolist (c '(("a546e36bf0527c9d3b16154b82465edd62144c0ac1fc5a18506a2244ba449ac4"
                "e6db6867583030db3594c1a424b15f7c726624ec26b3353b10a903a6d0ab1c4c"
                "c3da55379de9c6908e94ea4df28d084f32eccf03491c71f754b4075577a28552")
               ("4b66e9d4d1b4673c5ad22691957d6af5c11b6421e0ea01d42ca4169e7918ba0d"
                "e5210f12786811d3f4b7959d0538ae2c31dbe7106fc03c3efc4cd549c715a493"
                "95cbde9476e8907d7aade45cb4b873f88b595a68799fa152e6f8f7647aac7957")
               ("0900000000000000000000000000000000000000000000000000000000000000"
                "0900000000000000000000000000000000000000000000000000000000000000"
                "422c8e7a6227d7bca1350b3e2bb7279f7897b87bb6854b783c60e80311ae3079")))
    (should (equal (nl-crypto-test--x
                    (nl-crypto-x25519 (nl-crypto-test--h (nth 0 c))
                                      (nl-crypto-test--h (nth 1 c))))
                   (nth 2 c)))))

(ert-deftest nl-crypto-test-x25519-diffie-hellman ()
  (let ((a (nl-crypto-test--h
            "77076d0a7318a57d3c16c17251b26645df4c2f87ebc0992ab177fba51db92c2a"))
        (b (nl-crypto-test--h
            "5dab087e624a8a4b79e17f8b83800ee66f3bb1292618b6fd1c2f8b27ff88e0eb"))
        (s "4a5d9d5ba4ce2de1728e3bf480350f25e07e21c947d19e3376f09b3c1e161742"))
    (let ((pa (nl-crypto-x25519-public-key a))
          (pb (nl-crypto-x25519-public-key b)))
      (should (equal (nl-crypto-test--x pa)
                     "8520f0098930a754748b7ddcb43ef75a0dbf3a0d26381af4eba4a98eaa9b4e6a"))
      (should (equal (nl-crypto-test--x pb)
                     "de9edb7d7b7dc1b4d35b61c2ece435373f8343c85b78674dadfc7e146f882b4f"))
      (should (equal (nl-crypto-test--x (nl-crypto-x25519-shared-secret a pb)) s))
      ;; The second call comes from the memo.
      (should (equal (nl-crypto-test--x (nl-crypto-x25519-shared-secret a pb)) s))
      (should (equal (nl-crypto-test--x (nl-crypto-x25519-shared-secret b pa)) s)))))

(ert-deftest nl-crypto-test-x25519-refusals ()
  (let ((k (make-string 32 1)))
    (dolist (u (list (make-string 32 0)
                     (concat (unibyte-string 1) (make-string 31 0))))
      (should-error (nl-crypto-x25519 k u) :type 'nl-crypto-low-order-point)
      ;; The unclamped scalar gives zero for u = 0 only.
      (when (equal u (make-string 32 0))
        (should-error (nl-crypto-x25519-raw k u)
                      :type (quote nl-crypto-low-order-point)))
      (should-error (nl-crypto-x25519-shared-secret k u)
                    :type 'nl-crypto-low-order-point))
    (should-error (nl-crypto-x25519 (make-string 31 1) k)
                  :type 'nl-crypto-length-error)
    (should-error (nl-crypto-x25519 k (make-string 33 1))
                  :type 'nl-crypto-length-error)))

(ert-deftest nl-crypto-test-keypair ()
  (let ((a (nl-crypto-x25519-generate-keypair))
        (b (nl-crypto-x25519-generate-keypair)))
    (should (nl-crypto-x25519-clamped-p (car a)))
    (should-not (equal (car a) (car b)))
    (should (equal (nl-crypto-x25519-shared-secret (car a) (cdr b))
                   (nl-crypto-x25519-shared-secret (car b) (cdr a))))))

(ert-deftest nl-crypto-test-random ()
  (let ((a (nl-crypto-random-bytes 48)))
    (should (= (length a) 48))
    (should-not (multibyte-string-p a))
    (should-not (equal a (nl-crypto-random-bytes 48))))
  (should (equal (nl-crypto-random-bytes 0) ""))
  (should-error (nl-crypto-random-bytes -1) :type 'nl-crypto-error)
  (should-not (nl-crypto--parse-random "od: 0011" 2))
  (should-not (nl-crypto--parse-random "00" 2)))

(ert-deftest nl-crypto-test-aes-fips197 ()
  (let ((k (apply #'unibyte-string (number-sequence 0 31)))
        (p (nl-crypto-test--h "00112233445566778899aabbccddeeff"))
        (c (nl-crypto-test--h "8ea2b7ca516745bfeafc49904b496089")))
    (should (equal (nl-crypto-aes256-encrypt-block k p) c))
    (should (equal (nl-crypto-aes256-decrypt-block k c) p))
    (should-error (nl-crypto-aes256-encrypt-block k "short")
                  :type 'nl-crypto-length-error)
    (should-error (nl-crypto-aes256-decrypt-block k (make-string 17 0))
                  :type 'nl-crypto-length-error)
    (should-error (nl-crypto-aes256-encrypt-block (make-string 16 0) p)
                  :type 'nl-crypto-length-error)))

(ert-deftest nl-crypto-test-cbc-sp800-38a ()
  (let ((k (nl-crypto-test--h
            "603deb1015ca71be2b73aef0857d77811f352c073b6108d72d9810a30914dff4"))
        (iv (nl-crypto-test--h "000102030405060708090a0b0c0d0e0f"))
        (p (nl-crypto-test--h (concat "6bc1bee22e409f96e93d7e117393172a"
                                      "ae2d8a571e03ac9c9eb76fac45af8e51"
                                      "30c81c46a35ce411e5fbc1191a0a52ef"
                                      "f69f2445df4f9b17ad2b417be66c3710")))
        (c (nl-crypto-test--h (concat "f58c4c04d6e5f1ba779eabfb5f7bfbd6"
                                      "9cfc4e967edb808d679f777bc6702c7d"
                                      "39f23369a9d9bacfa530e26304231461"
                                      "b2eb05e2c39be9fcda6c19078c6a9d1b"))))
    (should (equal (nl-crypto-aes256-cbc-encrypt k iv p t) c))
    (should (equal (nl-crypto-aes256-cbc-decrypt k iv c t) p))
    (should (equal (nl-crypto-aes256-cbc-decrypt
                    k iv (nl-crypto-aes256-cbc-encrypt k iv "hello"))
                   "hello"))
    (should-error (nl-crypto-aes256-cbc-encrypt k "short" p)
                  :type 'nl-crypto-length-error)
    (should-error (nl-crypto-aes256-cbc-encrypt k iv "abc" t)
                  :type 'nl-crypto-length-error)
    (should-error (nl-crypto-aes256-cbc-decrypt k iv (substring c 0 17))
                  :type 'nl-crypto-length-error)
    (should-error (nl-crypto-aes256-cbc-decrypt k iv "")
                  :type 'nl-crypto-length-error)
    ;; The last plaintext byte of the vector is not valid padding.
    (should-error (nl-crypto-aes256-cbc-decrypt k iv c)
                  :type 'nl-crypto-error)))

(defconst nl-crypto-test--gcm
  (let* ((key "feffe9928665731c6d6a8f9467308308feffe9928665731c6d6a8f9467308308")
         (iv "cafebabefacedbaddecaf888")
         (p (concat "d9313225f88406e5a55909c5aff5269a86a7a9531534f7da2e4c303d8a318a72"
                    "1c3c0c95956809532fcf0e2449a6b525b16aedf5aa0de657ba637b391aafd255"))
         (c (concat "522dc1f099567d07f47f37a32a84427d643a8cdcbfe5c0c97598a2bd2555d1aa"
                    "8cb08e48590dbb3da7b08b1056828838c5f61e6393ba7a0abcc9f662898015ad")))
    ;; (KEY IV PLAINTEXT AAD CIPHERTEXT TAG), test cases 13 to 16.
    (list (list (make-string 64 ?0) (make-string 24 ?0) "" "" ""
                "530f8afbc74536b9a963b4f1c4cb738b")
          (list (make-string 64 ?0) (make-string 24 ?0) (make-string 32 ?0) ""
                "cea7403d4d606b6e074ec5d3baf39d18"
                "d0d1c8a799996bf0265b98b5d48ab919")
          (list key iv p "" c "b094dac5d93471bdec1a502270e3cc6c")
          (list key iv (substring p 0 120)
                "feedfacedeadbeeffeedfacedeadbeefabaddad2"
                (substring c 0 120) "76fc6ece0f4e1768cddf8853bb2d551b"))))

(ert-deftest nl-crypto-test-gcm-vectors ()
  (dolist (v nl-crypto-test--gcm)
    (let* ((h (mapcar #'nl-crypto-test--h v))
           (k (nth 0 h)) (iv (nth 1 h)) (p (nth 2 h)) (aad (nth 3 h))
           (r (nl-crypto-aes256-gcm-encrypt k iv p aad)))
      (should (equal (car r) (nth 4 h)))
      (should (equal (cdr r) (nth 5 h)))
      (should (equal (nl-crypto-aes256-gcm-decrypt k iv (car r) (cdr r) aad) p)))))

(ert-deftest nl-crypto-test-gcm-refusals ()
  (let* ((h (mapcar #'nl-crypto-test--h (nth 3 nl-crypto-test--gcm)))
         (k (nth 0 h)) (iv (nth 1 h)) (aad (nth 3 h)) (c (nth 4 h))
         (tag (nth 5 h))
         (bad (copy-sequence tag)))
    (aset bad 15 (logxor 1 (aref bad 15)))
    (should-not (nl-crypto-aes256-gcm-decrypt k iv c bad aad))
    (should-not (nl-crypto-aes256-gcm-decrypt k iv c (substring tag 0 12) aad))
    (should-not (nl-crypto-aes256-gcm-decrypt k iv c (concat tag "x") aad))
    (should-not (nl-crypto-aes256-gcm-decrypt k iv c tag "other"))
    (should-not (nl-crypto-aes256-gcm-decrypt k iv (substring c 1) tag aad))
    (should-error (nl-crypto-aes256-gcm-encrypt k (make-string 16 0) "x")
                  :type 'nl-crypto-length-error)
    (should-error (nl-crypto-aes256-gcm-decrypt (make-string 31 0) iv c tag aad)
                  :type 'nl-crypto-length-error)))

;;; nl-crypto-test.el ends here
