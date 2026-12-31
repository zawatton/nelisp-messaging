;;; nl-thrift.el --- Thrift compact protocol codec  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Encoder and decoder for the Apache Thrift COMPACT protocol, written in
;; portable Emacs Lisp (host Emacs and the NeLisp standalone runtime).
;; All wire output is a unibyte string.  Integer work uses only `ash',
;; `logand', `logior' and `logxor' (no division by big divisors), so the
;; full signed 64-bit range is exact.
;;
;; Value representation (explicit, schema-less):
;;
;;   struct  (:struct FIELD...)          FIELD = (ID TYPE VALUE)
;;   TYPE    :bool :byte :i16 :i32 :i64 :double :string :binary :struct
;;           (:list ELT-TYPE) (:set ELT-TYPE) (:map KEY-TYPE VAL-TYPE)
;;   VALUE   :bool    -> t / nil
;;           integers -> Lisp integers
;;           :double  -> float
;;           :string  -> a string, encoded as UTF-8
;;           :binary  -> a unibyte string, copied verbatim
;;           :struct  -> a nested (:struct FIELD...) form
;;           list/set -> a Lisp list of element VALUEs
;;           :map     -> an alist ((KEY . VALUE) ...)
;;
;; Example: (:struct (1 :i32 5) (2 :string "hi") (3 (:list :i32) (1 2)))
;;
;; Messages: (nl-thrift-encode-message NAME TYPE SEQID STRUCT) with
;; TYPE one of :call :reply :exception :oneway; the decoder returns
;; (NAME TYPE SEQID STRUCT).
;;
;; The wire format does not distinguish :string from :binary, so the decoder
;; returns :binary (a unibyte string) unless `nl-thrift-decode-strings'
;; is non-nil, in which case such values that are valid UTF-8 come back as
;; :string.  Decoding is schema-less, so unknown fields are decoded like any
;; other; `nl-thrift-skip-value' skips one value of a given wire code.
;;
;; The decoder treats its input as untrusted.  It takes a unibyte string
;; and refuses it with a child of `nl-thrift-error' when it is truncated,
;; malformed, longer than `nl-thrift-max-input', nested deeper than
;; `nl-thrift-max-depth' or holds more than `nl-thrift-max-elements'
;; fields and container items.  A declared length or count larger than the
;; bytes left is refused before anything is allocated for it.
;;
;; Doubles: encoded as 8 little-endian bytes using portable float arithmetic
;; (`logb', multiplication, `truncate'); NaN and infinities are supported.
;; The standalone runtime lacks `ldexp' and gets (expt 2.0 NEGATIVE) wrong
;; for subnormals, so powers of two come from `nl-thrift--pow2'.

;;; Code:

(defvar nl-thrift-decode-strings nil
  "When non-nil, decode binary values that are valid UTF-8 as :string.")

(define-error 'nl-thrift-error "Thrift error")
(define-error 'nl-thrift-truncated "Thrift input is truncated" 'nl-thrift-error)
(define-error 'nl-thrift-malformed "Thrift input is malformed" 'nl-thrift-error)
(define-error 'nl-thrift-too-large "Thrift input is too large" 'nl-thrift-error)
(define-error 'nl-thrift-too-deep "Thrift input is nested too deeply" 'nl-thrift-error)

(defvar nl-thrift-max-input (* 16 1024 1024)
  "Longest input, in bytes, that the decoder accepts.")

(defvar nl-thrift-max-depth 64
  "Deepest nesting of structs and containers that the decoder accepts.")

(defvar nl-thrift-max-elements 1000000
  "Most fields plus container items that one decode may produce.")

(defconst nl-thrift--ct-alist
  '((:byte . 3) (:i16 . 4) (:i32 . 5) (:i64 . 6) (:double . 7) (:binary . 8)
    (:string . 8) (:list . 9) (:set . 10) (:map . 11) (:struct . 12))
  "Compact protocol type codes (bool is handled separately).")

(defconst nl-thrift--msg-types
  '((:call . 1) (:reply . 2) (:exception . 3) (:oneway . 4)))

(defconst nl-thrift--two52 4503599627370496.0)

(defun nl-thrift--head (type)
  "Return the head keyword of TYPE."
  (if (consp type) (car type) type))

(defun nl-thrift--code (type)
  "Return the compact wire code of TYPE (bool maps to 1)."
  (let ((head (nl-thrift--head type)))
    (if (eq head :bool)
        1
      (or (cdr (assq head nl-thrift--ct-alist))
          (signal 'nl-thrift-error (list "Unknown Thrift type" type))))))

(defun nl-thrift--code-head (code)
  "Return the head keyword for wire CODE."
  (cond ((or (= code 1) (= code 2)) :bool)
        ((= code 3) :byte) ((= code 4) :i16) ((= code 5) :i32)
        ((= code 6) :i64) ((= code 7) :double)
        ((= code 8) (if nl-thrift-decode-strings :string :binary))
        ((= code 9) :list) ((= code 10) :set) ((= code 11) :map)
        ((= code 12) :struct)
        (t (signal 'nl-thrift-malformed (list "bad type code" code)))))

;;;; Encoding

(defun nl-thrift--byte (b)
  "Return a one-byte unibyte string for B."
  (unibyte-string (logand b 255)))

(defun nl-thrift--varint (n)
  "Return the unsigned varint encoding of non-negative integer N."
  (let ((bytes nil))
    (while (> n 127)
      (push (logior (logand n 127) 128) bytes)
      (setq n (ash n -7)))
    (push n bytes)
    (apply #'unibyte-string (nreverse bytes))))

(defun nl-thrift--zigzag (n)
  "Return the zigzag mapping of signed integer N (up to 64 bits)."
  (logxor (ash n 1) (ash n -63)))

(defun nl-thrift--unzigzag (u)
  "Invert `nl-thrift--zigzag' for unsigned U."
  (logxor (ash u -1) (- (logand u 1))))

(defun nl-thrift--svarint (n)
  "Return the zigzag varint encoding of signed N."
  (nl-thrift--varint (nl-thrift--zigzag n)))

(defun nl-thrift--pow2 (e)
  "Return the float 2^E exactly, for E in -1074..1023."
  (cond ((< e -1000)
         (* (nl-thrift--pow2 -1000)
            (nl-thrift--pow2 (+ e 1000))))
        ((< e 0) (/ 1.0 (nl-thrift--pow2 (- e))))
        (t (let ((r 1.0) (base 2.0) (k e))
             (while (> k 0)
               (when (= (logand k 1) 1) (setq r (* r base)))
               (setq base (* base base) k (ash k -1)))
             r))))

(defun nl-thrift--double-bytes (x)
  "Return the 8 little-endian IEEE-754 bytes of float X as a list of ints."
  (let ((sign 0) (expo 0) (frac 0))
    (cond
     ((/= x x) (setq expo 2047 frac (ash 1 51)))
     (t
      (when (or (< x 0.0) (and (= x 0.0) (< (/ 1.0 x) 0.0)))
        (setq sign 1 x (- x)))
      (cond
       ((= x 0.0))
       ((> x 1.7976931348623157e308) (setq expo 2047))
       (t
        (let ((e (logb x)))
          (if (< e -1022)
              (setq frac (truncate (* (* x (nl-thrift--pow2 1000))
                                      (nl-thrift--pow2 74))))
            (let ((m (/ (/ x (nl-thrift--pow2 (/ e 2)))
                        (nl-thrift--pow2 (- e (/ e 2))))))
              (setq expo (+ e 1023)
                    frac (truncate (* (- m 1.0) nl-thrift--two52))))))))))
    (let ((hi (logior (ash sign 63) (ash expo 52) frac)) (bytes nil) (i 0))
      (while (< i 8)
        (push (logand (ash hi (- (* 8 i))) 255) bytes)
        (setq i (1+ i)))
      (nreverse bytes))))

(defun nl-thrift--utf8 (s)
  "Return S as a unibyte UTF-8 string."
  (if (multibyte-string-p s) (encode-coding-string s 'utf-8) s))

(defun nl-thrift--encode-size (n code)
  "Return the list/set header for N elements of wire CODE."
  (if (< n 15)
      (nl-thrift--byte (logior (ash n 4) code))
    (concat (nl-thrift--byte (logior 240 code))
            (nl-thrift--varint n))))

(defun nl-thrift--encode-value (type value)
  "Return the compact encoding of VALUE of TYPE (bool as a byte)."
  (let ((head (nl-thrift--head type)))
    (cond
     ((eq head :bool) (nl-thrift--byte (if value 1 2)))
     ((eq head :byte) (nl-thrift--byte value))
     ((memq head '(:i16 :i32 :i64)) (nl-thrift--svarint value))
     ((eq head :double)
      (apply #'unibyte-string (nl-thrift--double-bytes (float value))))
     ((memq head '(:string :binary))
      (let ((s (nl-thrift--utf8 value)))
        (concat (nl-thrift--varint (length s)) s)))
     ((eq head :struct) (nl-thrift-encode-struct value))
     ((memq head '(:list :set))
      (let* ((et (cadr type))
             (parts (list (nl-thrift--encode-size
                           (length value) (nl-thrift--code et)))))
        (dolist (v value) (push (nl-thrift--encode-value et v) parts))
        (apply #'concat (nreverse parts))))
     ((eq head :map)
      (if (null value)
          (nl-thrift--byte 0)
        (let* ((kt (cadr type)) (vt (nth 2 type))
               ;; PARTS is built in reverse: the key/value byte goes first.
               (parts (list (nl-thrift--byte
                             (logior (ash (nl-thrift--code kt) 4)
                                     (nl-thrift--code vt)))
                            (nl-thrift--varint (length value)))))
          (dolist (kv value)
            (push (nl-thrift--encode-value kt (car kv)) parts)
            (push (nl-thrift--encode-value vt (cdr kv)) parts))
          (apply #'concat (nreverse parts)))))
     (t (signal 'nl-thrift-error (list "Unknown Thrift type" type))))))

(defun nl-thrift-encode-struct (struct)
  "Encode STRUCT, a (:struct FIELD...) form, to a unibyte string."
  (unless (eq (car-safe struct) :struct)
    (signal 'nl-thrift-error (list "not a Thrift struct form" struct)))
  (let ((prev 0) (parts nil))
    (dolist (field (cdr struct))
      (let* ((id (nth 0 field)) (type (nth 1 field)) (value (nth 2 field))
             (head (nl-thrift--head type))
             (code (if (eq head :bool)
                       (if value 1 2)
                     (nl-thrift--code type)))
             (delta (- id prev)))
        (push (if (and (>= delta 1) (<= delta 15))
                  (nl-thrift--byte (logior (ash delta 4) code))
                (concat (nl-thrift--byte code)
                        (nl-thrift--svarint id)))
              parts)
        (unless (eq head :bool)
          (push (nl-thrift--encode-value type value) parts))
        (setq prev id)))
    (push (nl-thrift--byte 0) parts)
    (apply #'concat (nreverse parts))))

(defun nl-thrift-encode-message (name type seqid struct)
  "Encode a message NAME of TYPE with SEQID and argument STRUCT."
  (let ((nm (nl-thrift--utf8 name))
        (mt (cdr (assq type nl-thrift--msg-types))))
    (unless mt (signal 'nl-thrift-error (list "unknown message type" type)))
    (concat (unibyte-string #x82 (logior 1 (ash mt 5)))
            (nl-thrift--varint seqid)
            (nl-thrift--varint (length nm)) nm
            (nl-thrift-encode-struct struct))))

;;;; Decoding
;; The reader state is a vector [STRING POSITION DEPTH BUDGET].

(defun nl-thrift--state (string pos)
  "Return a reader state for untrusted STRING starting at POS."
  (unless (and (stringp string) (not (multibyte-string-p string)))
    (signal 'nl-thrift-malformed (list "input is not a unibyte string")))
  (when (> (length string) nl-thrift-max-input)
    (signal 'nl-thrift-too-large (list "input length" (length string))))
  (unless (and (integerp pos) (>= pos 0) (<= pos (length string)))
    (signal 'nl-thrift-malformed (list "start position" pos)))
  (vector string pos 0 nl-thrift-max-elements))

(defun nl-thrift--enter (st)
  "Count one more level of nesting in ST."
  (when (>= (aref st 2) nl-thrift-max-depth)
    (signal 'nl-thrift-too-deep (list nl-thrift-max-depth)))
  (aset st 2 (1+ (aref st 2))))

(defun nl-thrift--leave (st)
  "Count one level of nesting less in ST."
  (aset st 2 (1- (aref st 2))))

(defun nl-thrift--claim (st count bytes)
  "Claim COUNT items needing at least BYTES input bytes each from ST."
  (when (> count (aref st 3))
    (signal 'nl-thrift-too-large (list "too many elements" count)))
  (when (> (* count bytes) (- (length (aref st 0)) (aref st 1)))
    (signal 'nl-thrift-truncated (list "declared count" count)))
  (aset st 3 (- (aref st 3) count)))

(defun nl-thrift--rbyte (st)
  "Read one unsigned byte from state ST."
  (let ((pos (aref st 1)) (s (aref st 0)))
    (when (>= pos (length s))
      (signal 'nl-thrift-truncated (list "unexpected end of input" pos)))
    (aset st 1 (1+ pos))
    (aref s pos)))

(defun nl-thrift--rvarint (st)
  "Read an unsigned varint from ST."
  (let ((result 0) (shift 0) (b 128))
    (while (>= b 128)
      (setq b (nl-thrift--rbyte st))
      ;; The tenth byte may only supply bit 63.
      (when (and (= shift 63) (> b 1))
        (signal 'nl-thrift-malformed (list "varint exceeds 64 bits")))
      (setq result (logior result (ash (logand b 127) shift)))
      (setq shift (+ shift 7)))
    result))

(defun nl-thrift--rbytes (st n)
  "Read N raw bytes from ST as a unibyte string."
  (let ((pos (aref st 1)))
    (when (> n (- (length (aref st 0)) pos))
      (signal 'nl-thrift-truncated (list "declared length" n)))
    (aset st 1 (+ pos n))
    (substring (aref st 0) pos (+ pos n))))

(defun nl-thrift--double-from-bytes (bytes)
  "Convert 8 little-endian BYTES (list of ints) to a float."
  (let ((hi 0) (i 7))
    (while (>= i 0)
      (setq hi (logior (ash hi 8) (nth i bytes)))
      (setq i (1- i)))
    (let ((sign (ash hi -63)) (expo (logand (ash hi -52) 2047))
          (frac (logand hi (1- (ash 1 52)))) (v 0.0))
      (cond
       ((= expo 2047) (setq v (if (= frac 0) 1.0e+INF (/ 0.0 0.0))))
       ((= expo 0) (setq v (* (float frac) (nl-thrift--pow2 -1074))))
       (t (setq v (* (+ 1.0 (/ (float frac) nl-thrift--two52))
                     (nl-thrift--pow2 (- expo 1023))))))
      (if (= sign 1) (- v) v))))

(defun nl-thrift--maybe-string (raw)
  "Decode RAW as UTF-8, or return RAW itself when it is not valid UTF-8."
  (let ((s (decode-coding-string raw 'utf-8-unix)))
    (if (equal (encode-coding-string s 'utf-8-unix) raw) s raw)))

(defun nl-thrift--read-size (st)
  "Read a list/set header from ST.  Return (COUNT . ELEMENT-CODE)."
  (let* ((b (nl-thrift--rbyte st))
         (n (ash b -4)))
    (when (= n 15) (setq n (nl-thrift--rvarint st)))
    (nl-thrift--claim st n 1)
    (cons n (logand b 15))))

(defun nl-thrift--read-elem (st code)
  "Read one value of wire CODE from ST.  Return (TYPE . VALUE)."
  (let ((head (nl-thrift--code-head code)))
    (cond
     ((eq head :bool) (cons :bool (= (nl-thrift--rbyte st) 1)))
     ((eq head :byte)
      (let ((b (nl-thrift--rbyte st)))
        (cons :byte (if (> b 127) (- b 256) b))))
     ((memq head '(:i16 :i32 :i64))
      (cons head (nl-thrift--unzigzag (nl-thrift--rvarint st))))
     ((eq head :double)
      (cons :double (nl-thrift--double-from-bytes
                     (append (nl-thrift--rbytes st 8) nil))))
     ((memq head '(:binary :string))
      (let ((raw (nl-thrift--rbytes st (nl-thrift--rvarint st))))
        (cons head (if (eq head :string)
                       (nl-thrift--maybe-string raw)
                     raw))))
     ((eq head :struct) (cons :struct (nl-thrift--read-struct st)))
     ((memq head '(:list :set))
      (nl-thrift--enter st)
      (let* ((hdr (nl-thrift--read-size st)) (items nil)
             (etype (nl-thrift--code-head (cdr hdr))))
        (dotimes (_ (car hdr))
          (let ((e (nl-thrift--read-elem st (cdr hdr))))
            (setq etype (car e))
            (push (cdr e) items)))
        (nl-thrift--leave st)
        (cons (list head etype) (nreverse items))))
     (t
      (let ((n (nl-thrift--rvarint st)))
        (if (= n 0)
            (cons (list :map :binary :binary) nil)
          (let* ((b (nl-thrift--rbyte st))
                 (kc (ash b -4)) (vc (logand b 15)) (kt nil) (vt nil)
                 (items nil))
            (nl-thrift--enter st)
            (nl-thrift--claim st n 2)
            (dotimes (_ n)
              (let* ((k (nl-thrift--read-elem st kc))
                     (v (nl-thrift--read-elem st vc)))
                (setq kt (car k) vt (car v))
                (push (cons (cdr k) (cdr v)) items)))
            (nl-thrift--leave st)
            (cons (list :map kt vt) (nreverse items)))))))))

(defun nl-thrift--read-struct (st)
  "Read a struct from ST (after its start) and return (:struct FIELD...)."
  (nl-thrift--enter st)
  (let ((prev 0) (fields nil) (done nil))
    (while (not done)
      (let ((b (nl-thrift--rbyte st)))
        (if (= b 0)
            (setq done t)
          (let* ((code (logand b 15)) (delta (ash b -4))
                 (id (if (= delta 0)
                         (nl-thrift--unzigzag
                          (nl-thrift--rvarint st))
                       (+ prev delta))))
            (when (< (aref st 3) 1)
              (signal 'nl-thrift-too-large (list "too many elements")))
            (aset st 3 (1- (aref st 3)))
            (push (cond ((= code 1) (list id :bool t))
                        ((= code 2) (list id :bool nil))
                        (t (let ((e (nl-thrift--read-elem st code)))
                             (list id (car e) (cdr e)))))
                  fields)
            (setq prev id)))))
    (nl-thrift--leave st)
    (cons :struct (nreverse fields))))

(defun nl-thrift-skip-value (st code)
  "Skip a value with wire CODE in reader state ST (a vector [STRING POS])."
  (let ((state (nl-thrift--state (aref st 0) (aref st 1))))
    (nl-thrift--read-elem state code)
    (aset st 1 (aref state 1)))
  nil)

(defun nl-thrift-decode-struct (string &optional start)
  "Decode a struct from unibyte STRING at START (default 0).
Return (STRUCT . END-POSITION)."
  (let* ((st (nl-thrift--state string (or start 0)))
         (s (nl-thrift--read-struct st)))
    (cons s (aref st 1))))

(defun nl-thrift-decode-message (string)
  "Decode a message from unibyte STRING.  Return (NAME TYPE SEQID STRUCT)."
  (let ((st (nl-thrift--state string 0)))
    (unless (= (nl-thrift--rbyte st) #x82)
      (signal 'nl-thrift-malformed (list "bad protocol id")))
    (let* ((vt (nl-thrift--rbyte st))
           (type (car (rassq (ash vt -5) nl-thrift--msg-types))))
      (unless (= (logand vt 31) 1)
        (signal 'nl-thrift-malformed (list "bad version")))
      (unless type
        (signal 'nl-thrift-malformed (list "bad message type")))
      (let* ((seq (nl-thrift--rvarint st))
             (name (nl-thrift--rbytes st (nl-thrift--rvarint st))))
        (list (decode-coding-string name 'utf-8-unix)
              type
              seq
              (nl-thrift--read-struct st))))))

(provide 'nl-thrift)
;;; nl-thrift.el ends here
