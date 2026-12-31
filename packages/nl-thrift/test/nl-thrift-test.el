;;; nl-thrift-test.el --- Tests for nl-thrift  -*- lexical-binding: t; -*-

(require 'ert)
(require 'nl-thrift)

(defun nl-thrift-test--bytes (&rest bytes)
  (apply #'unibyte-string bytes))

(defconst nl-thrift-test--struct
  '(:struct (1 :bool t) (2 :bool nil) (3 :byte -5) (4 :i16 -300)
            (5 :i32 2147483647) (6 :i64 -9223372036854775808)
            (7 :double -2.5) (8 :binary "abc") (30 (:list :i32) (1 2 3))
            (31 (:set :bool) (t nil)) (32 (:map :binary :i32) (("k" . 1)))
            (33 :struct (:struct (1 :i32 9))) (34 (:map :i32 :i32) nil)
            (35 (:list :i16) (0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16))))

(ert-deftest nl-thrift-test-known-bytes ()
  (should (equal (nl-thrift-encode-struct '(:struct (1 :i32 1) (2 :binary "a")))
                 (nl-thrift-test--bytes #x15 2 #x18 1 ?a 0)))
  (should (equal (nl-thrift-encode-struct '(:struct (1 (:list :i32) (-1 1))))
                 (nl-thrift-test--bytes #x19 #x25 1 2 0))))

(ert-deftest nl-thrift-test-round-trip ()
  (let* ((bytes (nl-thrift-encode-struct nl-thrift-test--struct))
         (back (nl-thrift-decode-struct bytes)))
    (should (= (cdr back) (length bytes)))
    (should (equal (nl-thrift-encode-struct (car back)) bytes))
    (should (equal (nth 5 (car back)) '(5 :i32 2147483647)))
    (should (equal (nth 6 (car back)) '(6 :i64 -9223372036854775808)))))

(ert-deftest nl-thrift-test-message ()
  (let ((m (nl-thrift-encode-message "probe" :call 7 '(:struct (1 :i32 5)))))
    (should (equal (nl-thrift-decode-message m)
                   '("probe" :call 7 (:struct (1 :i32 5)))))))

(ert-deftest nl-thrift-test-strings ()
  (let ((bytes (nl-thrift-encode-struct '(:struct (1 :string "\u3042")))))
    (should (equal (nth 1 (nth 1 (car (nl-thrift-decode-struct bytes))))
                   :binary))
    (let ((nl-thrift-decode-strings t))
      (should (equal (car (nl-thrift-decode-struct bytes))
                     '(:struct (1 :string "\u3042")))))))

(ert-deftest nl-thrift-test-skip ()
  (let ((st (vector (nl-thrift-test--bytes 3 ?a ?b ?c 9) 0)))
    (nl-thrift-skip-value st 8)
    (should (= (aref st 1) 4))))

(ert-deftest nl-thrift-test-truncated-every-prefix ()
  (let ((m (nl-thrift-encode-message "probe" :reply 1 nl-thrift-test--struct))
        (i 0))
    (while (< i (length m))
      (should-error (nl-thrift-decode-message (substring m 0 i))
                    :type 'nl-thrift-error)
      (setq i (1+ i)))))

(ert-deftest nl-thrift-test-huge-claims ()
  ;; A list, a map and a binary that declare about 2^34 items.
  (dolist (s (list (nl-thrift-test--bytes #x19 #xf5 255 255 255 255 63 0)
                   (nl-thrift-test--bytes #x1b 255 255 255 255 63 #x55 0)
                   (nl-thrift-test--bytes #x18 255 255 255 255 63 0)))
    (should-error (nl-thrift-decode-struct s) :type 'nl-thrift-error)))

(ert-deftest nl-thrift-test-limits ()
  (let ((bytes (nl-thrift-encode-struct '(:struct (1 (:list :i32) (1 2 3 4))))))
    (let ((nl-thrift-max-input 3))
      (should-error (nl-thrift-decode-struct bytes) :type 'nl-thrift-too-large))
    (let ((nl-thrift-max-elements 4))
      (should-error (nl-thrift-decode-struct bytes) :type 'nl-thrift-too-large))
    (let ((nl-thrift-max-elements 5))
      (should (nl-thrift-decode-struct bytes)))))

(ert-deftest nl-thrift-test-depth ()
  ;; 0x1c opens field 1 as a struct; 0x19 opens a list of one list.
  (let ((structs (concat (make-string 200000 #x1c) (make-string 200000 0)))
        (lists (concat (nl-thrift-test--bytes #x19) (make-string 100000 #x19))))
    (should-error (nl-thrift-decode-struct structs) :type 'nl-thrift-too-deep)
    (should-error (nl-thrift-decode-struct lists) :type 'nl-thrift-too-deep))
  (let ((ok (concat (make-string 63 #x1c) (make-string 64 0))))
    (should (nl-thrift-decode-struct ok))))

(ert-deftest nl-thrift-test-malformed ()
  (dolist (s (list (nl-thrift-test--bytes #x1d 0)
                   (nl-thrift-test--bytes
                    #x16 255 255 255 255 255 255 255 255 255 127 0)))
    (should-error (nl-thrift-decode-struct s) :type 'nl-thrift-malformed))
  (should-error (nl-thrift-decode-message
                 (nl-thrift-test--bytes #x81 #x21 0 0 0))
                :type 'nl-thrift-malformed)
  (should-error (nl-thrift-decode-message
                 (nl-thrift-test--bytes #x82 #xe1 0 0 0))
                :type 'nl-thrift-malformed)
  (should-error (nl-thrift-decode-struct "\u3042") :type 'nl-thrift-malformed)
  (should-error (nl-thrift-decode-struct "" 1) :type 'nl-thrift-malformed))

(ert-deftest nl-thrift-line-ends ()
  "CR LF and lone CR survive decoding; the text does not fall back to bytes."
  (dolist (text '("\u3053\r\n\u3093" "\u3053\r\u3093" "\u3053\n\u3093" "ab\r\nc"))
    (let ((raw (encode-coding-string text 'utf-8-unix)))
      (should (equal (nl-thrift--maybe-string raw) text)))))

;;; nl-thrift-test.el ends here
