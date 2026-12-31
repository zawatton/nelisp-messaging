;;; nl-mime-test.el --- Tests for nl-mime  -*- lexical-binding: t; -*-

(require 'ert)
(require 'nl-mime)

(defun nl-mime-test--u (string)
  (encode-coding-string string 'utf-8))

(defun nl-mime-test--b64 (bytes)
  (base64-encode-string bytes t))

(defun nl-mime-test--parse (&rest lines)
  (nl-mime-parse (apply #'concat (mapcar (lambda (l) (concat l "\n")) lines))))

(defconst nl-mime-test--text "日本語テスト")
(defconst nl-mime-test--jis (unibyte-string 27 36 66 70 124 75 92 56 108 37 70 37 57 37 72 27 40 66))
(defconst nl-mime-test--sjis (unibyte-string #x93 #xfa #x96 #x7b #x8c #xea #x83 #x65 #x83 #x58 #x83 #x67))
(defconst nl-mime-test--euc (unibyte-string #xc6 #xfc #xcb #xdc #xb8 #xec #xa5 #xc6 #xa5 #xb9 #xa5 #xc8))

(ert-deftest nl-mime-test-charsets ()
  (dolist (case (list (list "iso-2022-jp" nl-mime-test--jis)
                      (list "Shift_JIS" nl-mime-test--sjis)
                      (list "euc-jp" nl-mime-test--euc)
                      (list "utf-8" (nl-mime-test--u nl-mime-test--text))
                      (list nil nl-mime-test--jis)
                      (list nil nl-mime-test--sjis)
                      (list nil (nl-mime-test--u nl-mime-test--text))))
    (should (equal (nl-mime-decode-text (nth 1 case) (car case)) nl-mime-test--text)))
  ;; NEC row 13, half width kana and the single byte maps.
  (should (equal (nl-mime-decode-text (unibyte-string 27 36 66 45 33 27 40 66) "iso-2022-jp") "①"))
  (should (equal (nl-mime-decode-text (unibyte-string #xb1 #xb2) "shift_jis") "ｱｲ"))
  (should (equal (nl-mime-decode-text (unibyte-string 27 40 73 49 27 40 66) "iso-2022-jp") "ｱ"))
  (should (equal (nl-mime-decode-text (unibyte-string #x80 #xe9) "latin1") "€é"))
  (should (equal (nl-mime-decode-text (unibyte-string #xa4) "iso-8859-15") "€"))
  (should (equal (nl-mime-decode-text (unibyte-string 97 #xff) "utf-8")
                 (string ?a #xfffd)))
  (should (equal (nl-mime-decode-text (unibyte-string 97 #x82) "shift_jis")
                 (string ?a #xfffd))))

(ert-deftest nl-mime-test-encoded-words ()
  (let ((bytes (nl-mime-test--u nl-mime-test--text)))
    (dolist (subject (list (concat "=?UTF-8?B?" (nl-mime-test--b64 bytes) "?=")
                           ;; Split inside a character, folded.
                           (concat "=?utf-8?B?" (nl-mime-test--b64 (substring bytes 0 4))
                                   "?=\n =?utf-8?b?" (nl-mime-test--b64 (substring bytes 4)) "?=")
                           (concat "=?iso-2022-jp?B?" (nl-mime-test--b64 nl-mime-test--jis) "?=")
                           (concat "=?Shift_JIS?Q?"
                                   (mapconcat (lambda (b) (format "=%02X" b))
                                              nl-mime-test--sjis "")
                                   "?=")
                           ;; Raw 8 bit headers.
                           nl-mime-test--sjis
                           bytes))
      (should (equal (plist-get (nl-mime-test--parse (concat "Subject: " subject) "" "x")
                                :subject)
                     nl-mime-test--text))))
  (should (equal (nl-mime-decode-words "a =?utf-8?Q?b_c?= d") "a b c d")))

(ert-deftest nl-mime-test-parameters ()
  (let* ((name (concat nl-mime-test--text ".txt"))
         (pct (mapconcat (lambda (b) (format "%%%02X" b)) (nl-mime-test--u name) ""))
         (r (nl-mime-test--parse
             "Content-Type: application/pdf"
             "Content-Disposition: attachment;"
             (concat " filename*1*=" (substring pct 30) ";")
             (concat " filename*0*=utf-8''" (substring pct 0 30))
             "" "x"))
         (file (car (plist-get r :attachments))))
    (should (equal (plist-get file :name) name))
    (should (equal (plist-get file :type) "application/pdf"))
    (should-not (plist-get file :inline)))
  (should (equal (nl-mime-parse-parameters "text/plain; a=\"x;\\\"y\"; B=z")
                 '("text/plain" ("b" . "z") ("a" . "x;\"y")))))

(ert-deftest nl-mime-test-tree-and-transfer ()
  (let ((r (nl-mime-test--parse
            "Content-Type: multipart/mixed; boundary=a" ""
            "--a" "Content-Type: multipart/alternative; boundary=b" ""
            "--b" "Content-Type: text/plain" "" "one"
            "--b" "Content-Type: text/html" "" "<p>one</p>" "--b--"
            "--a" "Content-Type: text/plain; charset=utf-8" "Content-Transfer-Encoding: base64" ""
            (nl-mime-test--b64 (nl-mime-test--u "二"))
            "--a" "Content-Type: text/plain; charset=iso-2022-jp"
            "Content-Transfer-Encoding: quoted-printable" ""
            (concat (mapconcat (lambda (b) (format "=%02X" b)) nl-mime-test--jis "") "=")
            ""
            "--a" "Content-Type: image/png" "Content-ID: <i@example>"
            "Content-Transfer-Encoding: base64" "" "AAH/"
            "--a--" "epilogue")))
    (should (equal (plist-get r :text) (concat "one\n\n二\n\n" nl-mime-test--text)))
    (should (equal (plist-get r :html) "<p>one</p>"))
    (let ((file (car (plist-get r :attachments))))
      (should (equal (plist-get file :data) (unibyte-string 0 1 255)))
      (should (equal (plist-get file :content-id) "i@example"))
      (should (equal (plist-get file :size) 3))))
  (should (equal (plist-get (nl-mime-test--parse
                             "Content-Type: multipart/mixed; boundary=a" ""
                             "--a" "" "one" "--a" "" "two")
                            :text)
                 "one\n\ntwo")))

(ert-deftest nl-mime-test-quoted-printable ()
  (should (equal (plist-get (nl-mime-test--parse "Content-Transfer-Encoding: quoted-printable" ""
                                                 "a=3D=" "b  " "c =ZZ")
                            :text)
                 "a=b\nc =ZZ")))

(ert-deftest nl-mime-test-addresses-and-ids ()
  (let ((r (nl-mime-test--parse
            (concat "From: =?utf-8?B?" (nl-mime-test--b64 (nl-mime-test--u "山田")) "?= <a@example.com>")
            "To: \"Doe, Jane\" <j@example.org>, b@example.net (Bee), group: c@example.net;"
            "Message-ID: <m@example.com>" "References: <1@x> junk <2@x>" "" "x")))
    (should (equal (plist-get r :from) '(("山田" . "a@example.com"))))
    (should (equal (plist-get r :to) '(("Doe, Jane" . "j@example.org")
                                       ("Bee" . "b@example.net")
                                       ("" . "c@example.net"))))
    (should (equal (plist-get r :message-id) "<m@example.com>"))
    (should (equal (plist-get r :references) '("<1@x>" "<2@x>")))))

(defun nl-mime-test--multi (boundary parts)
  (concat "Content-Type: multipart/mixed; boundary=" boundary "\n\n"
          (mapconcat (lambda (p) (concat "--" boundary "\n" p "\n")) parts "")
          "--" boundary "--\n"))

(ert-deftest nl-mime-test-hostile-limits ()
  (let ((many (nl-mime-parse (nl-mime-test--multi "a" (make-list 300 "\np")))))
    (should (= (length (split-string (plist-get many :text) "\n\n")) 199))
    (should (plist-get many :truncated)))
  (let ((deep "\ndeep"))
    (dotimes (i 15)
      (setq deep (nl-mime-test--multi (format "b%d" i) (list deep))))
    (should (equal (plist-get (nl-mime-parse deep) :text) "")))
  (let ((r (nl-mime-parse (concat "Subject: ok\nX-Big: " (make-string 1048576 ?a) "\n\nbody"))))
    (should (equal (plist-get r :subject) "ok"))
    (should (equal (plist-get r :text) "body")))
  (let ((r (nl-mime-parse (concat "Subject: "
                                  (mapconcat #'identity
                                             (make-list 30000 "=?utf-8?B?YWFhYWFhYWFh?=")
                                             "\n ")
                                  "\n\nx"))))
    (should (< (length (plist-get r :subject)) nl-mime-max-header)))
  (let ((nl-mime-max-text 10))
    (should (= (length (plist-get (nl-mime-parse (concat "\n" (make-string 50 ?a))) :text)) 10)))
  (dolist (junk (list "" "\n\n" ":" "Content-Type: multipart/mixed; boundary=\"\"\n\nx"
                      "Content-Transfer-Encoding: base64\n\n@@@=A"
                      "Content-Disposition: attachment; filename*0*=''%zz\n\n=?x?B?!!?="
                      "Subject: =?nothing?Q?=ZZ?=\n\n"
                      (unibyte-string 0 255 10 27 36 10 10 128)))
    (should (nl-mime-parse junk))))

(defconst nl-mime-test--golden
  (concat "RGF0ZTogTW9uLCAwNSBKYW4gMjAyNiAwMzowNDowNSArMDAwMA0KRnJvbTogPT9VVEYtOD9CPzViR3g1NVN3SU9Xa3F1bURqZz09"
          "Pz0NCiA8dGFyb0BleGFtcGxlLmNvbT4NClRvOiAiSmFuZSBcIkpcIiBEb2UiDQogPGphbmVAZXhhbXBsZS5vcmc+DQpDYzogeEBl"
          "eGFtcGxlLm5ldA0KU3ViamVjdDogPT9VVEYtOD9CPzVwZWw1cHlzNktxZTQ0R3U1THUyNVpDTjQ0R240NEdaNDRDQjZaVzM0NEdF"
          "NUx1MjVaQ04/PQ0KID0/VVRGLTg/Qj80NEtTNW9xWTQ0S0s2TCtVNDRHWDQ0R201Nks2NktxTjQ0R1o0NEtMNDRHZjQ0S0I0NEd1"
          "Pz0NCiA9P1VURi04P0I/NDRPRzQ0SzU0NE9JNXBhSDVhMlg1WWlYPz0NCk1lc3NhZ2UtSUQ6IDxyMUBleGFtcGxlLmNvbT4NCklu"
          "LVJlcGx5LVRvOiA8YUBleGFtcGxlLmNvbT4NClJlZmVyZW5jZXM6IDxiQGV4YW1wbGUuY29tPg0KIDxhQGV4YW1wbGUuY29tPg0K"
          "TUlNRS1WZXJzaW9uOiAxLjANCkNvbnRlbnQtVHlwZTogbXVsdGlwYXJ0L21peGVkOyBib3VuZGFyeT0iPV9yMiINCg0KLS09X3Iy"
          "DQpDb250ZW50LVR5cGU6IHRleHQvcGxhaW47IGNoYXJzZXQ9VVRGLTgNCkNvbnRlbnQtVHJhbnNmZXItRW5jb2Rpbmc6IGJhc2U2"
          "NA0KDQo1cHlzNXBhSERRcHpaV052Ym1RZ2JHbHVaUTBLZEdocGNtUT0NCi0tPV9yMg0KQ29udGVudC1UeXBlOiBhcHBsaWNhdGlv"
          "bi9wZGYNCkNvbnRlbnQtVHJhbnNmZXItRW5jb2Rpbmc6IGJhc2U2NA0KQ29udGVudC1EaXNwb3NpdGlvbjogYXR0YWNobWVudDsN"
          "CiBmaWxlbmFtZSowKj11dGYtOCcnJUU1JUEwJUIxJUU1JTkxJThBJUU2JTlCJUI4JTIwMjAyNiUyMCVFMyU4MSVBODsNCiBmaWxl"
          "bmFtZSoxKj0lRTMlODElQTYlRTMlODIlODIlRTklOTUlQjclRTMlODElODQlRTMlODMlOTUlRTMlODIlQTE7DQogZmlsZW5hbWUq"
          "Mio9JUUzJTgyJUE0JUUzJTgzJUFCJUU1JTkwJThEJUUzJTgxJUFFJUUzJTgzJTg2JUUzJTgyJUI5Ow0KIGZpbGVuYW1lKjMqPSVF"
          "MyU4MyU4OCVFOCVCMyU4NyVFNiU5NiU5OSVFMyU4MSU5RCVFMyU4MSVBRSVFNCVCOCU4MDsNCiBmaWxlbmFtZSo0Kj0ucGRmDQoN"
          "ClFVRkJRVUZCUVVGQlFVRkJRVUZCUVVGQlFVRkJRVUZCUVVGQlFVRkJRVUZCUVVGQlFVRkJRVUZCUVVGQlFVRkJRVUZCUVVGQlFV"
          "RkINClFVRkJRVUZCUVVGQlFVRkJRVUZCUVVGQlFVRkJRVUZCUVVGQlFVRkJRVUZCUVVGQlFVRkJRVUZCUVVGQlFVRkJRVUZCUVVG"
          "QlFVRkINClFVRkJRVUZCDQotLT1fcjINCkNvbnRlbnQtVHlwZTogdGV4dC9wbGFpbg0KQ29udGVudC1UcmFuc2Zlci1FbmNvZGlu"
          "ZzogYmFzZTY0DQpDb250ZW50LURpc3Bvc2l0aW9uOiBhdHRhY2htZW50Ow0KIGZpbGVuYW1lPSJhLnR4dCINCg0KYUdrPQ0KLS09"
          "X3IyLS0NCg=="))

(defun nl-mime-test--build ()
  (let ((n 0))
    (nl-mime-build
     :from '("山田 太郎" . "taro@example.com")
     :to '(("Jane \"J\" Doe" . "jane@example.org"))
     :cc '(("" . "x@example.net"))
     :subject "日本語の件名です、長い件名を折り返して確認するためのテスト文字列"
     :text "本文\nsecond line\r\nthird"
     :in-reply-to "<a@example.com>"
     :references '("<b@example.com>" "<a@example.com>")
     :attachments (list (cons "報告書 2026 とても長いファイル名のテスト資料その一.pdf" (make-string 120 ?A))
                        (cons "a.txt" "hi"))
     :date (encode-time 5 4 3 5 1 2026 t) :zone 0
     :random (lambda () (setq n (1+ n)) (format "r%d" n)))))

(ert-deftest nl-mime-test-build-matches-reference ()
  ;; The bytes messenger's buildMime writes for the same input.
  (should (equal (nl-mime-test--build) (base64-decode-string nl-mime-test--golden))))

(ert-deftest nl-mime-test-build-round-trip ()
  (let ((r (nl-mime-parse (nl-mime-test--build))))
    (should (equal (plist-get r :subject)
                   "日本語の件名です、長い件名を折り返して確認するためのテスト文字列"))
    (should (equal (plist-get r :from) '(("山田 太郎" . "taro@example.com"))))
    (should (equal (plist-get r :text) "本文\nsecond line\nthird"))
    (should (equal (mapcar (lambda (a) (plist-get a :name)) (plist-get r :attachments))
                   '("報告書 2026 とても長いファイル名のテスト資料その一.pdf" "a.txt")))))

(ert-deftest nl-mime-test-build-refuses-injection ()
  (let ((from '("" . "a@example.com")) (to '(("" . "b@example.com"))))
    (dolist (args (list (list :from from :to to :subject "a\r\nBcc: c@example.com")
                        (list :from from :to to :subject (concat "a" (string #x2028)))
                        (list :from from :to '(("x\ny" . "b@example.com")))
                        (list :from from :to '(("" . "b@example.com\nBcc: c@example.com")))
                        (list :from from :to to :in-reply-to "<a@b>\nX: y")
                        (list :from from :to to :attachments '(("a\nb" . "x")))
                        (list :from from)))
      (should-error (apply #'nl-mime-build args) :type 'nl-mime-invalid))))

(ert-deftest nl-mime-line-ends ()
  "CR LF and lone CR survive decoding; the text does not fall back to bytes."
  (dolist (text '("\u3053\r\n\u3093" "\u3053\r\u3093" "\u3053\n\u3093" "ab\r\nc"))
    (let ((raw (encode-coding-string text 'utf-8-unix)))
      (should (equal (nl-mime--utf8 raw t) text)))))

;;; nl-mime-test.el ends here
