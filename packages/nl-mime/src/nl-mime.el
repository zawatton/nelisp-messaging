;;; nl-mime.el --- Bounded MIME reader and composer -*- lexical-binding: t; -*-

;; Copyright (C) 2026 nelisp-messaging contributors
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The GNU mail libraries do not load on NeLisp and NeLisp decodes only UTF-8,
;; so this package reads MIME itself and decodes the Japanese and single byte
;; charsets from the charset maps both runtimes ship.  Input is untrusted:
;; the reader does not signal on malformed mail and its work is bounded.
;; Input and attachment data are unibyte strings.

;;; Code:

(require 'cl-lib)
(require 'qp)
(require 'subr-x)

(defconst nl-mime-max-input (* 32 1024 1024) "Bytes of a message examined.")
(defvar nl-mime-max-header (* 64 1024) "Bytes of each header examined.")
(defvar nl-mime-max-fields 500 "Header fields kept per header.")
(defvar nl-mime-max-depth 10 "Nesting of multipart entities followed.")
(defvar nl-mime-max-parts 200 "Entities examined per message.")
(defvar nl-mime-max-text 200000 "Characters of body text returned.")
(defvar nl-mime-max-html 2000000 "Characters of HTML returned.")
(defvar nl-mime-max-addresses 100 "Addresses kept per header.")
(defvar nl-mime-max-attachments 100 "Attachments returned.")
(defvar nl-mime-charset-map-directory nil
  "Directory of the GNU charset maps, or nil to find it.")

(define-error 'nl-mime-error "MIME error")
(define-error 'nl-mime-invalid "Invalid value for an outgoing message" 'nl-mime-error)
(define-error 'nl-mime-no-charset-map "Charset map not found" 'nl-mime-error)

;;;; Charsets

(defvar nl-mime--maps (make-hash-table :test 'equal))

(defconst nl-mime--raw-regexp
  (concat "[" (string #x3fff80) "-" (string #x3fffff) "]"))

(defconst nl-mime--replacement (string #xfffd))

(defconst nl-mime--aliases
  '(("cp932" . "shift_jis") ("ms932" . "shift_jis") ("windows-31j" . "shift_jis")
    ("x-sjis" . "shift_jis") ("shift-jis" . "shift_jis") ("sjis" . "shift_jis")
    ("ms_kanji" . "shift_jis") ("iso-2022-jp-ms" . "iso-2022-jp")
    ("cp50220" . "iso-2022-jp") ("cp50221" . "iso-2022-jp") ("x-euc-jp" . "euc-jp")
    ("utf8" . "utf-8") ("latin1" . "windows-1252") ("iso-8859-1" . "windows-1252")))

(defun nl-mime--map-directory ()
  (or nl-mime-charset-map-directory
      (let ((found nil)
            (library (locate-library "mm-util")))
        (dolist (dir (list (and (boundp 'data-directory) data-directory
                                (expand-file-name "charsets" data-directory))
                           (and library
                                (expand-file-name
                                 "../../emacs-etc/charsets"
                                 (file-name-directory library)))))
          (when (and (not found) dir (file-directory-p dir))
            (setq found dir)))
        found)))

(defun nl-mime--map (name)
  "Return the hash table of the charset map NAME, or nil."
  (or (gethash name nl-mime--maps)
      (let* ((dir (nl-mime--map-directory))
             (file (and dir (expand-file-name (concat name ".map") dir))))
        (when (and file (file-readable-p file))
          (let ((table (make-hash-table :size 512)))
            (with-temp-buffer
              (set-buffer-multibyte nil)
              (insert-file-contents-literally file)
              (dolist (line (split-string (buffer-string) "\n" t))
                (when (string-match
                       "\\`0x\\([0-9A-Fa-f]+\\)\\(-0x\\([0-9A-Fa-f]+\\)\\)? 0x\\([0-9A-Fa-f]+\\)"
                       line)
                  (let* ((from (string-to-number (match-string 1 line) 16))
                         (to (if (match-string 3 line)
                                 (string-to-number (match-string 3 line) 16)
                               from))
                         (code (string-to-number (match-string 4 line) 16)))
                    (while (<= from to)
                      (puthash from code table)
                      (setq from (1+ from) code (1+ code)))))))
            (puthash name table nl-mime--maps))))))

(defun nl-mime--collect (producer)
  "Call PRODUCER with a function taking one character; return the string."
  (let ((chunk nil) (n 0) (done nil))
    (funcall producer
             (lambda (c)
               (push c chunk)
               (setq n (1+ n))
               (when (= n 2048)
                 (push (apply #'string (nreverse chunk)) done)
                 (setq chunk nil n 0))))
    (when chunk (push (apply #'string (nreverse chunk)) done))
    (apply #'concat (nreverse done))))

(defun nl-mime--utf8 (bytes strict)
  "Decode BYTES as UTF-8.  With STRICT return nil if they are not."
  (let ((text (decode-coding-string bytes 'utf-8-unix)))
    (cond ((not (string-match-p nl-mime--raw-regexp text)) text)
          (strict nil)
          (t (replace-regexp-in-string nl-mime--raw-regexp
                                       nl-mime--replacement text t t)))))

(defun nl-mime--japanese (bytes kind strict)
  "Decode BYTES of KIND (`sjis', `euc' or `jis').  STRICT as for UTF-8."
  (let ((table (or (nl-mime--map "CP932-2BYTE")
                   (signal 'nl-mime-no-charset-map (list "CP932-2BYTE"))))
        (i 0) (n (length bytes)) (mode 'ascii) (bad nil))
    (let ((text
           (nl-mime--collect
            (lambda (emit)
              (cl-flet ((fail () (setq bad t) (funcall emit #xfffd))
                        ;; Row and cell (1 based) through the CP932 map.
                        (kuten (row cell)
                          (let* ((lead (+ (/ (1- row) 2) (if (<= row 62) #x81 #xc1)))
                                 (trail (if (= (% row 2) 1)
                                            (+ cell (if (<= cell 63) #x3f #x40))
                                          (+ cell #x9e)))
                                 (c (gethash (+ (* lead 256) trail) table)))
                            (if c (funcall emit c)
                              (setq bad t)
                              (funcall emit #xfffd)))))
                (while (< i n)
                  (let ((b (aref bytes i))
                        (next (and (< (1+ i) n) (aref bytes (1+ i)))))
                    (setq i (1+ i))
                    (cond
                     ((eq kind 'sjis)
                      (cond ((< b #x80) (funcall emit b))
                            ((and (>= b #xa1) (<= b #xdf)) (funcall emit (+ #xfec0 b)))
                            (t (let ((c (and next (gethash (+ (* b 256) next) table))))
                                 (if c (progn (setq i (1+ i)) (funcall emit c))
                                   (fail))))))
                     ((eq kind 'euc)
                      (cond ((< b #x80) (funcall emit b))
                            ((and (= b #x8e) next (>= next #xa1) (<= next #xdf))
                             (setq i (1+ i))
                             (funcall emit (+ #xfec0 next)))
                            ((and (>= b #xa1) (<= b #xfe) next (>= next #xa1) (<= next #xfe))
                             (setq i (1+ i))
                             (kuten (- b #xa0) (- next #xa0)))
                            (t (fail))))
                     ((and (= b 27) next (< (1+ i) n))
                      (let ((pair (substring bytes i (+ i 2))))
                        (cond ((member pair '("$@" "$B")) (setq mode 'kanji i (+ i 2)))
                              ((member pair '("(B" "(J")) (setq mode 'ascii i (+ i 2)))
                              ((equal pair "(I") (setq mode 'kana i (+ i 2)))
                              (t (fail)))))
                     ((< b 33)
                      (when (memq b '(10 13)) (setq mode 'ascii))
                      (funcall emit b))
                     ((>= b #x80) (fail))
                     ((eq mode 'ascii) (funcall emit b))
                     ((eq mode 'kana)
                      (if (<= b #x5f) (funcall emit (+ #xff40 b)) (fail)))
                     ((and next (>= next 33) (<= next 126) (<= b 126))
                      (setq i (1+ i))
                      (kuten (- b 32) (- next 32)))
                     (t (fail))))))))))
      (unless (and strict bad) text))))

(defun nl-mime--single (bytes table)
  (nl-mime--collect
   (lambda (emit)
     (dotimes (i (length bytes))
       (let ((b (aref bytes i)))
         (funcall emit (or (gethash b table) (if (< b 128) b #xfffd))))))))

(defun nl-mime--latin1 (bytes)
  (nl-mime--collect (lambda (emit)
                      (dotimes (i (length bytes))
                        (funcall emit (aref bytes i))))))

(defun nl-mime--guess (bytes)
  "Decode BYTES that carry no usable charset label."
  (cond ((string-search "\e$" bytes) (nl-mime--japanese bytes 'jis nil))
        (t (or (nl-mime--utf8 bytes t)
               (nl-mime--japanese bytes 'sjis t)
               (nl-mime--japanese bytes 'euc t)
               (nl-mime--latin1 bytes)))))

(defun nl-mime-decode-text (bytes charset)
  "Decode the unibyte string BYTES labelled CHARSET (a string or nil)."
  (let* ((name (downcase (string-trim (or charset ""))))
         (name (or (cdr (assoc name nl-mime--aliases)) name)))
    (cond
     ((member name '("" "us-ascii" "ascii")) (nl-mime--guess bytes))
     ((equal name "utf-8") (nl-mime--utf8 bytes nil))
     ((equal name "shift_jis") (nl-mime--japanese bytes 'sjis nil))
     ((equal name "euc-jp") (nl-mime--japanese bytes 'euc nil))
     ((equal name "iso-2022-jp") (nl-mime--japanese bytes 'jis nil))
     (t (let ((map (cond ((string-match "\\`iso-8859-\\([0-9]+\\)\\'" name)
                          (concat "8859-" (match-string 1 name)))
                         ((string-match "\\`windows-\\(125[0-8]\\)\\'" name)
                          (concat "CP" (match-string 1 name))))))
          (if (and map (setq map (nl-mime--map map)))
              (nl-mime--single bytes map)
            (nl-mime--utf8 bytes nil)))))))

;;;; Text

(defconst nl-mime--control-regexp
  (concat "[" (string 0) "-" (string 9) (string 11) "-" (string 31)
          (string 127) "-" (string 159) (string #x200e #x200f)
          (string #x202a) "-" (string #x202e) (string #x2066) "-" (string #x2069)
          (string #xfeff) "]"))

(defun nl-mime--clean (text)
  "Normalize line ends of TEXT and drop controls and direction overrides."
  (replace-regexp-in-string
   nl-mime--control-regexp ""
   (replace-regexp-in-string
    "\t" "    " (replace-regexp-in-string "\r\n?" "\n" text t t) t t)
   t t))

(defun nl-mime--one-line (text)
  (string-trim (replace-regexp-in-string "[ \t\n]+" " " (nl-mime--clean text) t t)))

(defun nl-mime--raw-text (value)
  "Decode the unibyte header VALUE if it holds raw 8-bit or ISO-2022 bytes."
  (if (string-match-p "\\`[\0-\032\034-\177]*\\'" value)
      (decode-coding-string value 'utf-8-unix)
    (nl-mime--guess value)))

(defun nl-mime--unescape (value mark)
  "Replace MARK followed by two hex digits in VALUE with that byte."
  (let ((parts nil) (start 0)
        (regexp (concat mark "[0-9A-Fa-f][0-9A-Fa-f]")))
    (while (string-match regexp value start)
      (let ((at (match-beginning 0)))
        (push (substring value start at) parts)
        (push (unibyte-string (string-to-number (substring value (1+ at) (+ at 3)) 16))
              parts)
        (setq start (+ at 3))))
    (push (substring value start) parts)
    (apply #'concat (nreverse parts))))

(defun nl-mime--base64 (data)
  "Decode base64 DATA, ignoring what is not part of the alphabet."
  (let* ((s (replace-regexp-in-string "[^A-Za-z0-9+/=]+" "" data t t))
         (end (string-search "=" s)))
    (when end (setq s (substring s 0 end)))
    (when (= (% (length s) 4) 1)
      (setq s (substring s 0 -1)))
    (setq s (concat s (make-string (% (- 4 (% (length s) 4)) 4) ?=)))
    (base64-decode-string s)))

(defun nl-mime--quoted-printable (data)
  "Decode DATA with the GNU decoder, after dropping trailing blanks.
RFC 2045 asks for that and `quoted-printable-decode-region' keeps them."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert (replace-regexp-in-string "[ \t\r]+\n" "\n" data t t))
    ;; Malformed input is kept as it is; do not report it for each line.
    (let ((inhibit-message t)
          (message-log-max nil))
      (quoted-printable-decode-region (point-min) (point-max)))
    (buffer-string)))

(defun nl-mime--transfer-decode (body encoding)
  (let ((name (downcase (string-trim (or encoding "")))))
    (cond ((equal name "base64") (nl-mime--base64 body))
          ((equal name "quoted-printable") (nl-mime--quoted-printable body))
          (t body))))

(defun nl-mime-decode-words (value)
  "Decode the RFC 2047 encoded words in the string VALUE.
Adjacent words of one charset are joined before decoding."
  (let ((out nil) (last 0) (charset nil) (bytes nil))
    (cl-flet ((flush () (when charset
                          (push (nl-mime-decode-text
                                 (apply #'concat (nreverse bytes)) charset)
                                out)
                          (setq charset nil bytes nil))))
      (while (string-match
              "=\\?\\([^? \t\r\n]+\\)\\?\\([bBqQ]\\)\\?\\([^?\r\n]*\\)\\?=" value last)
        (let* ((begin (match-beginning 0))
               (end (match-end 0))
               (label (match-string 1 value))
               (kind (downcase (match-string 2 value)))
               (text (match-string 3 value))
               (between (substring value last begin))
               (name (downcase (car (split-string label "\\*"))))
               (data (encode-coding-string text 'utf-8)))
          (when (or (not charset) (not (string-match-p "\\`[ \t\r\n]*\\'" between)))
            (flush)
            (push between out))
          (setq data (if (equal kind "b")
                         (nl-mime--base64 data)
                       (nl-mime--unescape
                        (replace-regexp-in-string "_" " " data t t) "=")))
          (when (and charset (not (equal charset name)))
            (flush))
          (setq charset name)
          (push data bytes)
          (setq last end)))
      (flush))
    (push (substring value last) out)
    (apply #'concat (nreverse out))))

;;;; Headers

(defun nl-mime--split (source)
  "Split the unibyte entity SOURCE into (FIELDS . BODY).
FIELDS is an alist of the first value of each field, names in lower case."
  (let ((head source) (body ""))
    (cond
     ((string-match "\\`\r?\n" source)
      (setq head "" body (substring source (match-end 0))))
     ((string-match "\r?\n\r?\n" source)
      (setq head (substring source 0 (match-beginning 0))
            body (substring source (match-end 0)))))
    (when (> (length head) nl-mime-max-header)
      (setq head (substring head 0 nl-mime-max-header)))
    (let ((fields nil) (count 0) (current nil))
      (dolist (line (split-string head "\r?\n"))
        (if (string-match-p "\\`[ \t]" line)
            (when current (push line (cdr current)))
          (let ((colon (string-search ":" line)))
            (when (and colon (> colon 0) (< count nl-mime-max-fields))
              (setq count (1+ count)
                    current (list (downcase (string-trim (substring line 0 colon)))
                                  (substring line (1+ colon))))
              (push current fields)))))
      (let ((out nil) (seen (make-hash-table :test 'equal)))
        (dolist (field (nreverse fields))
          (unless (gethash (car field) seen)
            (puthash (car field) t seen)
            (push (cons (car field)
                        (string-trim (apply #'concat (reverse (cdr field)))))
                  out)))
        (cons (nreverse out) body)))))

(defun nl-mime--field (fields name)
  (cdr (assoc name fields)))

(defun nl-mime--pieces (header)
  "Split HEADER at unquoted semicolons, removing quotes and escapes."
  (let ((pieces nil) (piece nil) (count 0) (start 0) (quoted nil)
        (n (length header)))
    (while (and (< start n) (< count 100))
      (let ((at (string-match "[\\\";]" header start)))
        (if (not at)
            (progn (push (substring header start) piece) (setq start n))
          (let ((c (aref header at)))
            (push (substring header start at) piece)
            (setq start (1+ at))
            (cond
             ((and quoted (= c ?\\))
              (when (< start n)
                (push (substring header start (1+ start)) piece)
                (setq start (1+ start))))
             ((= c ?\") (setq quoted (not quoted)))
             ((and (= c ?\;) (not quoted))
              (push (apply #'concat (nreverse piece)) pieces)
              (setq piece nil count (1+ count)))
             (t (push (string c) piece)))))))
    (push (apply #'concat (nreverse piece)) pieces)
    (nreverse pieces)))

(defun nl-mime-parse-parameters (header)
  "Parse \"value; a=b; c*0*=...\" with RFC 2231 continuations.
HEADER is a unibyte string.  Return (VALUE . ((NAME . DECODED) ...))."
  (let* ((pieces (nl-mime--pieces header))
         (value (downcase (string-trim (pop pieces))))
         (params nil) (extended nil))
    (dolist (item pieces)
      (let ((equals (string-search "=" item)))
        (when (and equals (> equals 0))
          (let ((key (downcase (string-trim (substring item 0 equals))))
                (text (string-trim (substring item (1+ equals)))))
            (if (string-match "\\`\\([^*]+\\)\\(\\*\\([0-9]+\\)\\)?\\(\\*\\)?\\'" key)
                (let ((name (match-string 1 key))
                      (index (match-string 3 key))
                      (encoded (match-string 4 key)))
                  (if (or index encoded)
                      (let ((entry (assoc name extended)))
                        (unless entry
                          (setq entry (list name))
                          (push entry extended))
                        (push (list (string-to-number (or index "0")) encoded text)
                              (cdr entry)))
                    (push (cons name (nl-mime-decode-words (nl-mime--raw-text text)))
                          params)))
              (push (cons key (nl-mime-decode-words (nl-mime--raw-text text)))
                    params))))))
    (dolist (entry extended)
      (let ((charset nil) (bytes nil) (first t))
        (dolist (part (sort (reverse (cdr entry))
                            (lambda (a b) (< (car a) (car b)))))
          (let ((text (nth 2 part)))
            (when (nth 1 part)
              (when (and first (string-match "\\`\\([^']*\\)'[^']*'" text))
                (setq charset (match-string 1 text)
                      text (substring text (match-end 0))))
              (setq text (nl-mime--unescape text "%")))
            (setq first nil)
            (push text bytes)))
        ;; An extended parameter wins over the plain one.
        (push (cons (car entry)
                    (nl-mime-decode-text (apply #'concat (nreverse bytes)) charset))
              params)
        (setq params (cons (car params)
                           (cl-remove (car entry) (cdr params)
                                      :key #'car :test #'equal)))))
    (cons value params)))

(defun nl-mime--mailbox (item)
  (let ((text (string-trim item)) name address)
    (if (string-match "<\\([^<>]*\\)>[^<>]*\\'" text)
        (setq address (match-string 1 text)
              name (substring text 0 (match-beginning 0)))
      (if (string-match "\\`\\([^()]*\\)(\\(.*\\))[^()]*\\'" text)
          (setq address (match-string 1 text) name (match-string 2 text))
        (setq address text name "")))
    (setq name (string-trim name))
    (when (string-match "\\`\"\\(\\(.\\|\n\\)*\\)\"\\'" name)
      (setq name (replace-regexp-in-string "\\\\\\(.\\)" "\\1" (match-string 1 name))))
    (cons (nl-mime--one-line (nl-mime-decode-words name))
          (nl-mime--one-line address))))

(defun nl-mime-parse-addresses (header)
  "Return a list of (NAME . ADDRESS) from the unibyte string HEADER."
  (if (not header)
      nil
    (let* ((text (nl-mime--raw-text
                  (substring header 0 (min (length header) nl-mime-max-header))))
           (n (length text)) (start 0) (count 0)
           (items nil) (item nil) (quoted nil) (angle nil) (comment 0))
      (while (and (< start n) (< count nl-mime-max-addresses))
        (let ((at (string-match "[\"()<>,;:\\]" text start)))
          (if (not at)
              (progn (push (substring text start) item) (setq start n))
            (let ((c (aref text at)) (keep t))
              (push (substring text start at) item)
              (setq start (1+ at))
              (cond
               ((and (= c ?\\) (< start n))
                (push (string c) item)
                (setq c (aref text start) start (1+ start)))
               ((and (= c ?\") (= comment 0)) (setq quoted (not quoted)))
               (quoted)
               ((= c ?\() (setq comment (1+ comment)))
               ((and (= c ?\)) (> comment 0)) (setq comment (1- comment)))
               ((> comment 0))
               ((= c ?<) (setq angle t))
               ((= c ?>) (setq angle nil))
               (angle)
               ;; The name of a group.
               ((= c ?:) (setq item nil keep nil))
               ((memq c '(?, ?\;))
                (let ((done (string-trim (apply #'concat (nreverse item)))))
                  (unless (equal done "")
                    (push (nl-mime--mailbox done) items)
                    (setq count (1+ count))))
                (setq item nil keep nil)))
              (when keep (push (string c) item))))))
      (let ((done (string-trim (apply #'concat (nreverse item)))))
        (unless (or (equal done "") (>= count nl-mime-max-addresses))
          (push (nl-mime--mailbox done) items)))
      (nreverse items))))

(defun nl-mime--identifiers (header)
  "Return the <...> tokens of an identification HEADER, the last 30."
  (let ((start 0) (out nil))
    (while (and header (string-match "<[!-;=?-~]+>" header start))
      (let ((token (match-string 0 header)))
        (setq start (match-end 0))
        (when (<= (length token) 252)
          (push (decode-coding-string token 'utf-8-unix) out))))
    (nreverse (butlast out (max 0 (- (length out) 30))))))

(defun nl-mime-header-text (fields name)
  "Return the decoded one line text of the field NAME in FIELDS."
  (nl-mime--one-line
   (nl-mime-decode-words (nl-mime--raw-text (or (nl-mime--field fields name) "")))))

;;;; Bodies

(defun nl-mime--parts (body boundary)
  "Return the parts of BODY between BOUNDARY lines, at most the part limit."
  (let ((mark (concat "--" (encode-coding-string boundary 'utf-8)))
        (parts nil) (count 0) (from nil) (at 0) (n (length body)) (more t))
    (cl-flet ((take (stop)
                (when from
                  (when (and (> stop 0) (= (aref body (1- stop)) ?\n))
                    (setq stop (1- stop)))
                  (when (and (> stop 0) (= (aref body (1- stop)) ?\r))
                    (setq stop (1- stop)))
                  (push (substring body from (max from stop)) parts)
                  (setq count (1+ count)))))
      (while (and more (< count nl-mime-max-parts))
        (let ((found (string-search mark body at)))
          (if (not found)
              (progn (take n) (setq more nil))
            (setq at (+ found (length mark)))
            (when (or (= found 0) (= (aref body (1- found)) ?\n))
              (let* ((closing (and (< (1+ at) n) (= (aref body at) ?-)
                                   (= (aref body (1+ at)) ?-)))
                     (end (if closing (+ at 2) at)))
                (while (and (< end n) (memq (aref body end) '(?\s ?\t ?\r)))
                  (setq end (1+ end)))
                (when (or (>= end n) (= (aref body end) ?\n))
                  (take found)
                  (if closing
                      (setq more nil)
                    (setq from (min n (1+ end))))))))))
    (nreverse parts))))

(defvar nl-mime--count 0)
(defvar nl-mime--files nil)
(defvar nl-mime--html nil)

(defun nl-mime--walk (source depth fallback)
  "Return the plain text parts of SOURCE as a list; collect files and HTML."
  (setq nl-mime--count (1+ nl-mime--count))
  (if (or (> nl-mime--count nl-mime-max-parts) (> depth nl-mime-max-depth))
      nil
    (let* ((split (nl-mime--split source))
           (fields (car split))
           (body (cdr split))
           (content-type (nl-mime--field fields "content-type"))
           (type (nl-mime-parse-parameters (or content-type fallback)))
           (disposition (nl-mime-parse-parameters
                         (or (nl-mime--field fields "content-disposition") "")))
           (kind (if (string-search "/" (car type))
                     (decode-coding-string (car type) 'utf-8-unix)
                   "text/plain"))
           (boundary (cdr (assoc "boundary" (cdr type))))
           (encoding (nl-mime--field fields "content-transfer-encoding")))
      (if (and (string-prefix-p "multipart/" kind) boundary
               (> (length boundary) 0) (<= (length boundary) 200))
          (let ((children nil) (htmls nil)
                (alternative (equal kind "multipart/alternative")))
            (dolist (part (nl-mime--parts body boundary))
              (let* ((before nl-mime--html)
                     (plain (nl-mime--walk part (1+ depth)
                                           (if (equal kind "multipart/digest")
                                               "message/rfc822"
                                             "text/plain"))))
                (push plain children)
                (push (not (eq before nl-mime--html)) htmls)))
            (setq children (nreverse children))
            (if alternative
                (let ((found nil))
                  (dolist (child children)
                    (when (and (not found)
                               (cl-some (lambda (s) (not (equal (string-trim s) ""))) child))
                      (setq found child)))
                  found)
              (apply #'append children)))
        (let* ((name (nl-mime--one-line
                      (or (cdr (assoc "filename" (cdr disposition)))
                          (cdr (assoc "name" (cdr type)))
                          "")))
               (textual (or (member kind '("text/plain" "text/html"))
                            (and (not content-type) (equal kind fallback))))
               (attached (equal (car disposition) "attachment")))
          (if (and (not attached) (equal name "")
                   (or textual (string-prefix-p "multipart/" kind)))
              (let ((text (nl-mime-decode-text
                           (nl-mime--transfer-decode body encoding)
                           (cdr (assoc "charset" (cdr type))))))
                (if (equal kind "text/html")
                    (progn (push text nl-mime--html) nil)
                  (list text)))
            (when (< (length nl-mime--files) nl-mime-max-attachments)
              (let ((data (nl-mime--transfer-decode body encoding))
                    (id (or (nl-mime--field fields "content-id") "")))
                (push (list :name (cond ((not (equal name "")) name)
                                        ((equal kind "message/rfc822") "message.eml")
                                        (t "attachment"))
                            :type kind
                            :size (length data)
                            :data data
                            :content-id (if (string-match "\\`[ \t]*<?\\([^<> \t]+\\)>?" id)
                                            (decode-coding-string (match-string 1 id) 'utf-8-unix)
                                          "")
                            :inline (not attached))
                      nl-mime--files)))
            nil))))))

(defun nl-mime--cut (text limit)
  (if (> (length text) limit) (substring text 0 limit) text))

(defun nl-mime-parse (bytes)
  "Parse the message in the unibyte string BYTES into a plist.
Keys are :headers, :subject, :from, :to, :cc, :reply-to, :date,
:message-id, :in-reply-to, :references, :text, :html, :attachments and
:truncated.  :headers holds raw unibyte values.  :text is made of the
text/plain parts only; HTML is returned in :html and not converted."
  (when (multibyte-string-p bytes)
    (if (string-match-p "[^\0-\177]" bytes)
        (signal 'nl-mime-error (list "message must be a unibyte string"))
      (setq bytes (encode-coding-string bytes 'utf-8))))
  (let ((long (> (length bytes) nl-mime-max-input)))
    (when long (setq bytes (substring bytes 0 nl-mime-max-input)))
    (let* ((fields (car (nl-mime--split bytes)))
           (nl-mime--count 0)
           (nl-mime--files nil)
           (nl-mime--html nil)
           (plain (nl-mime--walk bytes 0 "text/plain"))
           (text (string-trim (nl-mime--clean (mapconcat #'identity plain "\n\n"))
                              "\n+" "\n+")))
      (list :headers fields
            :subject (nl-mime-header-text fields "subject")
            :from (nl-mime-parse-addresses (nl-mime--field fields "from"))
            :to (nl-mime-parse-addresses (nl-mime--field fields "to"))
            :cc (nl-mime-parse-addresses (nl-mime--field fields "cc"))
            :reply-to (nl-mime-parse-addresses (nl-mime--field fields "reply-to"))
            :date (nl-mime-header-text fields "date")
            :message-id (car (nl-mime--identifiers (nl-mime--field fields "message-id")))
            :in-reply-to (car (nl-mime--identifiers (nl-mime--field fields "in-reply-to")))
            :references (nl-mime--identifiers (nl-mime--field fields "references"))
            :text (nl-mime--cut text nl-mime-max-text)
            :html (nl-mime--cut (mapconcat #'identity (nreverse nl-mime--html) "\n")
                                nl-mime-max-html)
            :attachments (nreverse nl-mime--files)
            :truncated (or long (> (length text) nl-mime-max-text)
                           (> nl-mime--count nl-mime-max-parts))))))

;;;; Composing

(defconst nl-mime--types
  '(("pdf" . "application/pdf") ("png" . "image/png") ("jpg" . "image/jpeg")
    ("jpeg" . "image/jpeg") ("gif" . "image/gif") ("txt" . "text/plain")
    ("csv" . "text/csv") ("zip" . "application/zip")
    ("xlsx" . "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet")
    ("docx" . "application/vnd.openxmlformats-officedocument.wordprocessingml.document")))

(defconst nl-mime--header-control-regexp
  (concat "[" (string 0) "-" (string 31) (string 127) "-" (string 159)
          (string #x2028 #x2029) "]"))

(defun nl-mime--refuse (what)
  (signal 'nl-mime-invalid (list what)))

(defun nl-mime--safe (value)
  (let ((text (or value "")))
    (when (string-match-p nl-mime--header-control-regexp text)
      (nl-mime--refuse "line break or control character in a header"))
    text))

(defun nl-mime-valid-address-p (value)
  "Non-nil if the string VALUE is one plain mail address."
  (and (stringp value)
       (<= (length value) 254)
       (let ((case-fold-search nil)
             (at (string-search "@" value)))
         (and at (> at 0) (<= at 64)
              (string-match-p "\\`[A-Za-z0-9!#$%&'*+/=?^_`{|}~.-]+\\'"
                              (substring value 0 at))
              (let ((labels (split-string (substring value (1+ at)) "\\.")))
                (and (cdr labels)
                     (cl-every (lambda (label)
                                 (and (<= (length label) 63)
                                      (string-match-p
                                       "\\`[A-Za-z0-9]\\([A-Za-z0-9-]*[A-Za-z0-9]\\)?\\'"
                                       label)))
                               (butlast labels))
                     (let ((top (car (last labels))))
                       (and (<= 2 (length top)) (<= (length top) 63)
                            (string-match-p "\\`[A-Za-z0-9-]+\\'" top)))))))))

(defun nl-mime--utf8-bytes (text)
  (encode-coding-string text 'utf-8))

(defun nl-mime--encoded-words (text)
  "RFC 2047 words of at most 39 bytes of TEXT, never splitting a character."
  (let ((words nil) (chunk nil) (size 0))
    (cl-flet ((flush () (when chunk
                          (push (concat "=?UTF-8?B?"
                                        (base64-encode-string
                                         (nl-mime--utf8-bytes
                                          (apply #'string (nreverse chunk)))
                                         t)
                                        "?=")
                                words)
                          (setq chunk nil size 0))))
      (dotimes (i (length text))
        (let* ((c (aref text i))
               (width (length (nl-mime--utf8-bytes (string c)))))
          (when (> (+ size width) 39) (flush))
          (push c chunk)
          (setq size (+ size width))))
      (flush))
    (mapconcat #'identity (nreverse words) "\r\n ")))

(defun nl-mime--plain-p (text)
  (and (string-match-p "\\`[ -~]*\\'" text) (not (string-search "=?" text))))

(defun nl-mime--mailbox-text (mailbox)
  (let* ((address (cdr mailbox))
         (name (string-trim (nl-mime--safe (car mailbox)))))
    (unless (nl-mime-valid-address-p address)
      (nl-mime--refuse "address"))
    (cond
     ((or (equal name "") (equal name address)) address)
     (t (concat (if (and (nl-mime--plain-p name) (<= (length name) 60))
                    (concat "\"" (replace-regexp-in-string "[\"\\]" "\\\\\\&" name) "\"")
                  (nl-mime--encoded-words name))
                "\r\n <" address ">")))))

(defun nl-mime--identifier (value)
  (let ((case-fold-search nil))
    (unless (and (stringp value) (<= (length value) 252)
                 (string-match-p "\\`<[!-;=?-~]+>\\'" value))
      (nl-mime--refuse "message identifier"))
    value))

(defun nl-mime--date (time zone)
  (let* ((offset (or zone (car (current-time-zone time))))
         (d (decode-time time offset))
         (minutes (/ (abs offset) 60)))
    (format "%s, %02d %s %d %02d:%02d:%02d %s%02d%02d"
            (nth (nth 6 d) '("Sun" "Mon" "Tue" "Wed" "Thu" "Fri" "Sat"))
            (nth 3 d)
            (nth (1- (nth 4 d))
                 '("Jan" "Feb" "Mar" "Apr" "May" "Jun"
                   "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))
            (nth 5 d) (nth 2 d) (nth 1 d) (nth 0 d)
            (if (< offset 0) "-" "+") (/ minutes 60) (% minutes 60))))

(defun nl-mime--wrapped (bytes)
  "Base64 of BYTES in lines of 76, each complete line ending in CRLF."
  (let* ((s (base64-encode-string bytes t))
         (n (length s)) (i 0) (lines nil))
    (while (<= (+ i 76) n)
      (push (substring s i (+ i 76)) lines)
      (push "\r\n" lines)
      (setq i (+ i 76)))
    (push (substring s i) lines)
    (apply #'concat (nreverse lines))))

(defun nl-mime--filename (name)
  (nl-mime--safe name)
  (if (let ((case-fold-search nil))
        (and (<= (length name) 60)
             (string-match-p "\\`[A-Za-z0-9 ._()+-]+\\'" name)))
      (concat " filename=\"" name "\"")
    (let ((parts nil) (part ""))
      (dotimes (i (length name))
        (let* ((c (string (aref name i)))
               (encoded (if (string-match-p "[A-Za-z0-9._-]" c)
                            c
                          (mapconcat (lambda (b) (format "%%%02X" b))
                                     (nl-mime--utf8-bytes c) ""))))
          (when (> (+ (length part) (length encoded)) 54)
            (push part parts)
            (setq part ""))
          (setq part (concat part encoded))))
      (push part parts)
      (let ((index -1))
        (mapconcat (lambda (p)
                     (setq index (1+ index))
                     (format " filename*%d*=%s%s" index (if (= index 0) "utf-8''" "") p))
                   (nreverse parts) ";\r\n")))))

(defvar nl-mime--serial 0)

(defun nl-mime--unique ()
  (setq nl-mime--serial (1+ nl-mime--serial))
  (format "%x.%x.%x.%06x%06x" (floor (float-time)) (emacs-pid) nl-mime--serial
          (random #x1000000) (random #x1000000)))

(cl-defun nl-mime-build (&key from to cc subject text attachments in-reply-to
                              references date zone random)
  "Return an ASCII MIME message with CRLF line ends as a unibyte string.
FROM is (NAME . ADDRESS), TO and CC are lists of them.  ATTACHMENTS is a
list of (FILENAME . UNIBYTE-DATA).  DATE is a time value, ZONE an offset
in seconds, RANDOM a function returning a fresh token.  Signal
`nl-mime-invalid' rather than write a header that was not asked for."
  (unless (or to cc) (nl-mime--refuse "no recipient"))
  (let* ((random (or random #'nl-mime--unique))
         (sender (nl-mime--mailbox-text from))
         (domain (downcase (car (last (split-string (cdr from) "@")))))
         (lines (list (concat "From: " sender)
                      (concat "Date: " (nl-mime--date (or date (current-time)) zone)))))
    (when to
      (push (concat "To: " (mapconcat #'nl-mime--mailbox-text to ",\r\n ")) lines))
    (when cc
      (push (concat "Cc: " (mapconcat #'nl-mime--mailbox-text cc ",\r\n ")) lines))
    (let ((s (nl-mime--safe subject)))
      (push (concat "Subject: " (if (and (nl-mime--plain-p s) (<= (length s) 66))
                                    s
                                  (nl-mime--encoded-words s)))
            lines))
    (push (format "Message-ID: <%s@%s>" (funcall random) domain) lines)
    (when (and in-reply-to (not (equal in-reply-to "")))
      (push (concat "In-Reply-To: " (nl-mime--identifier in-reply-to)) lines))
    (when references
      (let ((kept (if (> (length references) 20)
                      (cons (car references) (last references 19))
                    references)))
        (push (concat "References: "
                      (mapconcat #'nl-mime--identifier kept "\r\n "))
              lines)))
    (push "MIME-Version: 1.0" lines)
    (let* ((normal (replace-regexp-in-string "\r\n\\|\r\\|\n" "\r\n" (or text "") t t))
           (normal (replace-regexp-in-string (string 0) "" normal t t))
           (body (list "Content-Type: text/plain; charset=UTF-8"
                       "Content-Transfer-Encoding: base64" ""
                       (nl-mime--wrapped (nl-mime--utf8-bytes normal))))
           (tail nil))
      (if (not attachments)
          (setq tail (append body (list "")))
        (let ((boundary (concat "=_" (funcall random))))
          (setq tail (append (list (format "Content-Type: multipart/mixed; boundary=\"%s\"" boundary)
                                   "" (concat "--" boundary))
                             body))
          (dolist (item attachments)
            (let* ((name (car item))
                   (ext (and (string-match "\\.\\([A-Za-z0-9]+\\)\\'" name)
                             (downcase (match-string 1 name))))
                   (type (or (cdr (assoc ext nl-mime--types)) "application/octet-stream")))
              (when (multibyte-string-p (cdr item))
                (nl-mime--refuse "attachment data must be unibyte"))
              (setq tail (append tail
                                 (list (concat "--" boundary)
                                       (concat "Content-Type: " type)
                                       "Content-Transfer-Encoding: base64"
                                       (concat "Content-Disposition: attachment;\r\n"
                                               (nl-mime--filename name))
                                       "" (nl-mime--wrapped (cdr item)))))))
          (setq tail (append tail (list (concat "--" boundary "--") "")))))
      (let ((all (append (reverse lines) tail)))
        (nl-mime--utf8-bytes (mapconcat #'identity all "\r\n"))))))

(provide 'nl-mime)
;;; nl-mime.el ends here
