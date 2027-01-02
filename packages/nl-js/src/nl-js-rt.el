;;; nl-js-rt.el --- values, objects and operators of nl-js -*- lexical-binding: t; -*-

;; JavaScript values are represented as follows.
;;   undefined  :undefined          null     :null
;;   true/false t / nil             number   fixnum or float
;;   string     Lisp string whose characters are UTF-16 code units
;;   symbol     record (nl-js-sym nil nil nil nil nil DESC SERIAL)
;;   object     record (nl-js-obj PROPS PROTO CLASS FN KEYS DATA EXT LEN)
;; A property is stored as the value itself (writable, enumerable,
;; configurable) or as a descriptor vector [VALUE-OR-GETTER SETTER ACCESSOR
;; WRITABLE ENUMERABLE CONFIGURABLE].  No JavaScript value is a Lisp vector,
;; so `vectorp' identifies descriptors.

;;; Code:

(require 'cl-lib)

(define-error 'nl-js-error "JavaScript exception")
;; A limit must not be catchable by JavaScript nor by `(error ...)' handlers.
(put 'nl-js-limit 'error-conditions '(nl-js-limit))
(put 'nl-js-limit 'error-message "JavaScript execution limit")

(defconst nl-js--absent (make-symbol "absent"))
(defconst nl-js--hole (make-symbol "hole"))
(defconst nl-js--done (make-symbol "done"))
(defconst nl-js--max-safe 9007199254740992)
(defconst nl-js--inf 1.0e+INF)
(defconst nl-js--nan 0.0e+NaN)

(defvar nl-js--steps 1000000000 "Loop iterations and calls left.")
(defvar nl-js--deadline nil "Absolute `float-time' limit, or nil.")
(defvar nl-js--steps-reserve 0)
(defvar nl-js--depth 0)
(defvar nl-js--max-depth 1500)
(defvar nl-js--new-target :undefined)
(defvar nl-js--realm nil)

(defvar nl-js--object-proto nil)
(defvar nl-js--function-proto nil)
(defvar nl-js--array-proto nil)
(defvar nl-js--string-proto nil)
(defvar nl-js--number-proto nil)
(defvar nl-js--boolean-proto nil)
(defvar nl-js--symbol-proto nil)
(defvar nl-js--iterator-proto nil)
(defvar nl-js--global nil)
(defvar nl-js--error-protos nil "Alist of (NAME . PROTOTYPE).")

(defvar nl-js--serial 0)
(defun nl-js--new-symbol (desc)
  (record 'nl-js-sym nil nil nil nil nil desc (cl-incf nl-js--serial)))
(defvar nl-js--sym-iterator (nl-js--new-symbol "Symbol.iterator"))
(defvar nl-js--sym-has-instance (nl-js--new-symbol "Symbol.hasInstance"))
(defvar nl-js--sym-to-primitive (nl-js--new-symbol "Symbol.toPrimitive"))
(defvar nl-js--sym-to-string-tag (nl-js--new-symbol "Symbol.toStringTag"))
(defvar nl-js--sym-async-iterator (nl-js--new-symbol "Symbol.asyncIterator"))
(defvar nl-js--sym-species (nl-js--new-symbol "Symbol.species"))
(defvar nl-js--sym-match (nl-js--new-symbol "Symbol.match"))
(defvar nl-js--sym-match-all (nl-js--new-symbol "Symbol.matchAll"))
(defvar nl-js--sym-replace (nl-js--new-symbol "Symbol.replace"))
(defvar nl-js--sym-search (nl-js--new-symbol "Symbol.search"))
(defvar nl-js--sym-split (nl-js--new-symbol "Symbol.split"))
(defvar nl-js--function-kinds nil
  "Prototypes of generator, async and async generator functions.")
(defvar nl-js--eval-forbidden nil
  "Non-nil in a realm that makes no functions from strings.")
(defvar nl-js--registered-symbols (make-hash-table :test 'eq :weakness 'key)
  "The symbols that `Symbol.for' made.")

;;;; Limits

(defun nl-js--out-of-steps ()
  (if (and (> nl-js--steps-reserve 0)
           (or (null nl-js--deadline) (< (float-time) nl-js--deadline)))
      (let ((n (min 10000 nl-js--steps-reserve)))
        (setq nl-js--steps-reserve (- nl-js--steps-reserve n)
              nl-js--steps n))
    (setq nl-js--steps 0 nl-js--steps-reserve 0)
    (signal 'nl-js-limit (list "step or time limit reached"))))

(defsubst nl-js--tick ()
  (when (< (setq nl-js--steps (1- nl-js--steps)) 0) (nl-js--out-of-steps)))

;;;; Float decomposition

(defun nl-js--frexp (x)
  "Return (M . E) with X = M * 2^E and 0.5 <= |M| < 1."
  (if (fboundp 'frexp) (frexp x)
    (let ((a (abs (float x))) (e 0))
      (cond ((or (= a 0) (/= a a) (= a 1.0e+INF)) (cons x 0))
            (t (while (>= a 4294967296.0) (setq a (/ a 4294967296.0) e (+ e 32)))
               (while (< a (/ 1.0 4294967296.0)) (setq a (* a 4294967296.0) e (- e 32)))
               (while (>= a 1.0) (setq a (/ a 2.0) e (1+ e)))
               (while (< a 0.5) (setq a (* a 2.0) e (1- e)))
               (cons (if (< x 0) (- a) a) e))))))

;;;; Object construction

(defsubst nl-js--make (proto class)
  (record 'nl-js-obj (make-hash-table :test 'equal :size 4) proto class nil nil nil t 0))

(defsubst nl-js--objectp (v)
  (and (recordp v) (eq (aref v 0) 'nl-js-obj)))
(defsubst nl-js--symbolp (v)
  (and (recordp v) (eq (aref v 0) 'nl-js-sym)))
(defsubst nl-js--functionp (v)
  (and (recordp v) (aref v 4) t))

(defun nl-js--new-object () (nl-js--make nl-js--object-proto 'Object))

(defun nl-js--array-from-vector (vec len &optional proto)
  (let ((a (nl-js--make (or proto nl-js--array-proto) 'Array)))
    (aset a 6 vec)
    (aset a 8 len)
    a))

(defun nl-js--array (list)
  (let ((v (vconcat list)))
    (nl-js--array-from-vector v (length v))))

(defun nl-js--array-n (&rest items) (nl-js--array items))

;;;; Errors

(defun nl-js--throw (value)
  (signal 'nl-js-error (list value)))

(defun nl-js--make-error (name message)
  (let ((e (nl-js--make (cdr (assoc name nl-js--error-protos)) 'Error)))
    (nl-js--define e "message" message t nil t)
    (nl-js--define e "stack" (concat name ": " message) t nil t)
    e))

(defun nl-js--throw-error (name fmt &rest args)
  (nl-js--throw (nl-js--make-error name (apply #'format fmt args))))

(defun nl-js--type-error (fmt &rest args)
  (apply #'nl-js--throw-error "TypeError" fmt args))
(defun nl-js--range-error (fmt &rest args)
  (apply #'nl-js--throw-error "RangeError" fmt args))

(defun nl-js--stack-overflow ()
  (nl-js--range-error "Maximum call stack size exceeded"))

(defun nl-js--exception (err)
  "Turn the Lisp condition ERR into the JavaScript value being thrown."
  (cond ((eq (car err) 'nl-js-error) (cadr err))
        ((memq (car err) '(excessive-lisp-nesting excessive-variable-binding))
         (nl-js--make-error "RangeError" "Maximum call stack size exceeded"))
        ((memq (car err) '(arith-error range-error overflow-error))
         (nl-js--make-error "RangeError" (format "%S" err)))
        (t (nl-js--make-error "TypeError" (format "internal: %S" err)))))

(defun nl-js--tdz (value name)
  (if (eq value :tdz)
      (nl-js--throw-error "ReferenceError" "Cannot access '%s' before initialization" name)
    value))

(defvar nl-js--named-globals nil
  "Function naming the globals that no script defined, or nil.")

(defsubst nl-js--named-global (name)
  "The value the host gives the undefined global NAME, or nil."
  (and nl-js--named-globals (funcall nl-js--named-globals name)))

(defun nl-js--gref (cell name)
  "Read global CELL called NAME."
  (let ((v (symbol-value cell)))
    (cond ((eq v :unbound)
           (or (nl-js--named-global name)
               (nl-js--throw-error "ReferenceError" "%s is not defined" name)))
          ((eq v :tdz) (nl-js--tdz v name))
          (t v))))

(defun nl-js--const-assign (_value)
  (nl-js--type-error "Assignment to constant variable."))

;;;; Conversions

(defsubst nl-js--truthy (v)
  (cond ((eq v t) t)
        ((null v) nil)
        ((numberp v) (not (or (= v 0) (/= v v))))
        ((stringp v) (not (string= v "")))
        (t (not (memq v '(:undefined :null))))))

(defun nl-js--typeof (v)
  (cond ((numberp v) "number")
        ((stringp v) "string")
        ((or (eq v t) (null v)) "boolean")
        ((eq v :undefined) "undefined")
        ((eq v :null) "object")
        ((nl-js--symbolp v) "symbol")
        ((nl-js--functionp v) "function")
        (t "object")))

(defsubst nl-js--norm (x)
  "Return the fixnum equal to float X when exact, else X."
  (if (and (floatp x) (< x 9.0e15) (> x -9.0e15) (= x (ftruncate x))
           (not (and (= x 0.0) (< (/ 1.0 x) 0))))
      (truncate x)
    x))

(defsubst nl-js--int (r)
  (if (and (<= r 9007199254740992) (>= r -9007199254740992)) r (float r)))

(defun nl-js--number-to-string (n)
  (cond ((integerp n) (number-to-string n))
        ((/= n n) "NaN")
        ((= n 1.0e+INF) "Infinity")
        ((= n -1.0e+INF) "-Infinity")
        ((= n 0) "0")
        ((< n 0) (concat "-" (nl-js--number-to-string (- n))))
        ((and (< n 9007199254740992.0) (= n (ftruncate n))) (number-to-string (truncate n)))
        ;; The shortest digits which read back as N, like those of JavaScript:
        ;; "0.25", "1e-07" or "1.5e+22".
        (t (let* ((s (number-to-string n))
                  (epos (string-search "e" s))
                  (mantissa (if epos (substring s 0 epos) s))
                  (dot (or (string-search "." mantissa) (length mantissa)))
                  (digits (concat (substring mantissa 0 dot)
                                  (if (< dot (length mantissa)) (substring mantissa (1+ dot)) "")))
                  (e (+ (1- dot)
                        (if epos
                            (string-to-number
                             (substring s (+ epos (if (eq (aref s (1+ epos)) ?+) 2 1))))
                          0)))
                  (k (length digits))
                  (z 0))
             (while (eq (aref digits z) ?0) (setq z (1+ z)))
             (while (eq (aref digits (1- k)) ?0) (setq k (1- k)))
             (setq digits (substring digits z k) e (- e z) k (- k z))
             (let ((point (1+ e)))
               (cond ((and (<= k point) (<= point 21)) (concat digits (make-string (- point k) ?0)))
                     ((and (< 0 point) (<= point 21))
                      (concat (substring digits 0 point) "." (substring digits point)))
                     ((and (< -6 point) (<= point 0)) (concat "0." (make-string (- point) ?0) digits))
                     (t (concat (substring digits 0 1) (if (> k 1) (concat "." (substring digits 1)) "")
                                "e" (if (< e 0) "-" "+") (number-to-string (abs e))))))))))

(defun nl-js--trim (s)
  (let ((ws "[ \t\n\r\f\v\u00a0\u2028\u2029\ufeff\u1680\u2000-\u200a\u202f\u205f\u3000]*"))
    (when (string-match (concat "\\`" ws) s) (setq s (substring s (match-end 0))))
    (when (string-match (concat ws "\\'") s) (setq s (substring s 0 (match-beginning 0))))
    s))

(defun nl-js--parse-digits (s radix)
  "Value of digit string S in RADIX, or nil."
  (let ((n 0) (i 0) (len (length s)) (ok (> (length s) 0)))
    (while (and ok (< i len))
      (let* ((c (aref s i))
             (d (cond ((and (>= c ?0) (<= c ?9)) (- c ?0))
                      ((and (>= c ?a) (<= c ?z)) (- c ?a -10))
                      ((and (>= c ?A) (<= c ?Z)) (- c ?A -10))
                      (t 99))))
        (if (< d radix) (setq n (+ (* n radix) d) i (1+ i)) (setq ok nil))))
    (and ok (nl-js--int n))))

(defun nl-js--decimal-value (s)
  "Value of the decimal literal S (already validated)."
  (let ((v (if (string-match-p "\\`[+-]?[0-9]+\\'" s)
               (let ((i (string-to-number s)))
                 (if (and (eql i 0) (eq (aref s 0) ?-)) -0.0 (nl-js--int i)))
             (when (string-match "\\`\\([+-]?\\)\\." s)
               (setq s (concat (match-string 1 s) "0." (substring s (match-end 0)))))
             (when (string-match "\\.\\([eE]\\|\\'\\)" s)
               (setq s (concat (substring s 0 (match-beginning 0)) ".0" (substring s (match-beginning 1)))))
             (nl-js--norm (float (string-to-number s))))))
    v))

(defun nl-js--string-to-number (s)
  (setq s (nl-js--trim s))
  (cond ((string= s "") 0)
        ((string-match-p "\\`0[xX][0-9a-fA-F]+\\'" s) (nl-js--parse-digits (substring s 2) 16))
        ((string-match-p "\\`0[oO][0-7]+\\'" s) (nl-js--parse-digits (substring s 2) 8))
        ((string-match-p "\\`0[bB][01]+\\'" s) (nl-js--parse-digits (substring s 2) 2))
        ((string-match-p "\\`[+-]?Infinity\\'" s) (if (eq (aref s 0) ?-) -1.0e+INF 1.0e+INF))
        ((string-match-p "\\`[+-]?\\([0-9]+\\(\\.[0-9]*\\)?\\|\\.[0-9]+\\)\\([eE][+-]?[0-9]+\\)?\\'" s)
         (nl-js--decimal-value s))
        (t 0.0e+NaN)))

(defun nl-js--to-primitive (v &optional hint)
  (if (not (nl-js--objectp v)) v
    (let ((exotic (nl-js--get v nl-js--sym-to-primitive)))
      (if (nl-js--functionp exotic)
          (let ((r (funcall (aref exotic 4) v (or hint "default"))))
            (if (nl-js--objectp r) (nl-js--type-error "Cannot convert object to primitive value") r))
        (let ((names (if (or (equal hint "string") (and (null hint) (eq (aref v 3) 'Date)))
                         '("toString" "valueOf") '("valueOf" "toString")))
              (result nl-js--absent))
          (while (and names (eq result nl-js--absent))
            (let ((f (nl-js--get v (car names))))
              (when (nl-js--functionp f)
                (let ((r (funcall (aref f 4) v)))
                  (unless (nl-js--objectp r) (setq result r)))))
            (setq names (cdr names)))
          (if (eq result nl-js--absent)
              (nl-js--type-error "Cannot convert object to primitive value")
            result))))))

(defun nl-js--to-number (v)
  (cond ((numberp v) v)
        ((stringp v) (nl-js--string-to-number v))
        ((eq v t) 1)
        ((null v) 0)
        ((eq v :null) 0)
        ((eq v :undefined) 0.0e+NaN)
        ((nl-js--symbolp v) (nl-js--type-error "Cannot convert a Symbol value to a number"))
        (t (nl-js--to-number (nl-js--to-primitive v "number")))))

(defun nl-js--to-string (v)
  (cond ((stringp v) v)
        ((numberp v) (nl-js--number-to-string v))
        ((eq v t) "true")
        ((null v) "false")
        ((eq v :null) "null")
        ((eq v :undefined) "undefined")
        ((nl-js--symbolp v) (nl-js--type-error "Cannot convert a Symbol value to a string"))
        (t (nl-js--to-string (nl-js--to-primitive v "string")))))

(defun nl-js--to-key (k)
  (cond ((stringp k) k)
        ((and (integerp k) (>= k 0)) (number-to-string k))
        ((nl-js--symbolp k) k)
        ((nl-js--objectp k) (nl-js--to-key (nl-js--to-primitive k "string")))
        (t (nl-js--to-string k))))

(defun nl-js--to-integer (v)
  (let ((n (nl-js--to-number v)))
    (cond ((integerp n) n)
          ((/= n n) 0)
          ((or (= n 1.0e+INF) (= n -1.0e+INF)) n)
          (t (truncate n)))))

(defun nl-js--to-uint32 (v)
  (let ((n (nl-js--to-number v)))
    (cond ((integerp n) (logand n #xffffffff))
          ((or (/= n n) (= n 1.0e+INF) (= n -1.0e+INF)) 0)
          (t (logand (truncate n) #xffffffff)))))

(defsubst nl-js--to-int32 (v)
  (if (and (integerp v) (<= v 2147483647) (>= v -2147483648)) v
    (let ((u (nl-js--to-uint32 v)))
      (if (> u 2147483647) (- u 4294967296) u))))

(defun nl-js--to-object (v)
  (cond ((nl-js--objectp v) v)
        ((memq v '(:undefined :null)) (nl-js--type-error "Cannot convert undefined or null to object"))
        (t (let ((o (nl-js--make (nl-js--proto-of-primitive v) 'Primitive)))
             (aset o 6 v)
             (when (stringp v)
               (dotimes (i (length v))
                 (nl-js--define o (number-to-string i) (substring v i (1+ i)) nil t nil))
               (nl-js--define o "length" (length v) nil nil nil))
             o))))

(defun nl-js--proto-of-primitive (v)
  (cond ((stringp v) nl-js--string-proto)
        ((numberp v) nl-js--number-proto)
        ((or (eq v t) (null v)) nl-js--boolean-proto)
        ((nl-js--symbolp v) nl-js--symbol-proto)
        (t nl-js--object-proto)))

;;;; Array index helpers

(defun nl-js--index (key)
  "KEY as an array index, or nil."
  (cond ((integerp key) (and (>= key 0) (< key 4294967295) key))
        ((floatp key) (let ((n (nl-js--norm key))) (and (integerp n) (nl-js--index n))))
        ((stringp key)
         (let ((len (length key)))
           (and (> len 0) (< len 11)
                (let ((c (aref key 0))) (and (>= c ?0) (<= c ?9) (or (= len 1) (/= c ?0))))
                (nl-js--parse-digits key 10))))
        (t nil)))

(defvar nl-js--typed-get nil "Function (OBJECT INDEX) for typed arrays.")
(defvar nl-js--typed-set nil "Function (OBJECT INDEX VALUE) for typed arrays.")
(defvar nl-js--lazy-prop nil "Function (FUNCTION KEY) materializing lazy properties.")

;;;; Property access

(defun nl-js--own (o key)
  "Raw own property of object O for KEY, or `nl-js--absent'."
  (let ((class (aref o 3)) i)
    (cond
     ((eq class 'Proxy) (nl-js--proxy-own o key))
     ((and (eq class 'Array) (setq i (nl-js--index key)))
      (if (< i (aref o 8))
          (let ((v (aref (aref o 6) i))) (if (eq v nl-js--hole) nl-js--absent v))
        nl-js--absent))
     ((and (eq class 'Array) (equal key "length"))
      (vector (aref o 8) nil nil t nil nil))
     ((and (eq class 'TypedArray) (setq i (nl-js--index key)))
      (funcall nl-js--typed-get o i))
     (t
      (when (numberp key) (setq key (nl-js--to-key key)))
      (let ((v (gethash key (aref o 1) nl-js--absent)))
        (cond ((not (eq v nl-js--absent)) v)
              ((and (aref o 4) (funcall nl-js--lazy-prop o key)) (gethash key (aref o 1) nl-js--absent))
              ((eq class 'Global) (nl-js--global-own key))
              (t nl-js--absent)))))))

(defvar nl-js--global-cells nil "Hash table NAME -> symbol holding a global.")

(defun nl-js--global-cell (name)
  "The symbol holding global NAME, created unbound when new."
  (or (gethash name nl-js--global-cells)
      (let ((cell (make-symbol name)))
        (set cell :unbound)
        (puthash name cell nl-js--global-cells))))

(defun nl-js--global-own (key)
  (let ((cell (and (stringp key) (gethash key nl-js--global-cells))))
    (if (and cell (not (memq (symbol-value cell) '(:unbound :tdz))))
        (vector (symbol-value cell) nil nil t t t)
      (let ((named (and (stringp key)
                        (or (not cell) (eq (symbol-value cell) :unbound))
                        (nl-js--named-global key))))
        (if named (vector named nil nil t nil t) nl-js--absent)))))

(defun nl-js--get-from (o key this)
  "Look KEY up along the prototype chain of O with receiver THIS."
  (let ((v nl-js--absent))
    (while (and o (if (eq (aref o 3) 'Proxy)
                      (progn (setq v (nl-js--proxy-get o key this)) nil)
                    (eq (setq v (nl-js--own o key)) nl-js--absent)))
      (setq o (aref o 2)))
    (cond ((eq v nl-js--absent) :undefined)
          ((and o (eq (aref o 3) 'Proxy)) v)
          ((vectorp v)
           (if (aref v 2)
               (let ((g (aref v 0)))
                 (if (eq g :undefined) :undefined (funcall (aref g 4) this)))
             (aref v 0)))
          (t v))))

(defun nl-js--get (o key)
  "Value of property KEY of any value O."
  (cond
   ((nl-js--objectp o) (nl-js--get-from o key o))
   ((stringp o)
    (let ((i (nl-js--index key)))
      (cond (i (if (< i (length o)) (substring o i (1+ i)) :undefined))
            ((equal key "length") (length o))
            (t (nl-js--get-from nl-js--string-proto (nl-js--to-key key) o)))))
   ((memq o '(:undefined :null))
    (nl-js--type-error "Cannot read properties of %s (reading '%s')"
                       (nl-js--to-string o)
                       (if (nl-js--symbolp key) "symbol" (nl-js--to-string key))))
   (t (nl-js--get-from (nl-js--proto-of-primitive o) (nl-js--to-key key) o))))

(defsubst nl-js--getp (o key)
  "Get the string property KEY of O, fast for plain data properties."
  (if (and (recordp o) (aref o 1))
      (let ((v (gethash key (aref o 1) nl-js--absent)))
        (if (or (eq v nl-js--absent) (vectorp v)) (nl-js--get o key) v))
    (nl-js--get o key)))

(defsubst nl-js--elt (o key)
  "Read element KEY of O, inline for arrays and typed arrays."
  (if (and (recordp o) (integerp key) (>= key 0))
      (let ((class (aref o 3)))
        (cond
         ((eq class 'Array)
          (if (< key (aref o 8))
              (let ((v (aref (aref o 6) key)))
                (if (eq v nl-js--hole) (nl-js--get o key) v))
            (nl-js--elt-slow o key)))
         ((eq class 'TypedArray)
          ;; A view is [KIND BUFFER OFFSET LENGTH SIZE START LOW HIGH].
          (let* ((d (aref o 6)) (b (aref (aref d 1) 6)))
            (if (and (< key (aref d 3)) (eq (aref b 0) (aref d 0)))
                (aref (aref b 1) (+ (aref d 5) key))
              (nl-js--elt-slow o key))))
         (t (nl-js--elt-slow o key))))
    (nl-js--elt-slow o key)))

(defun nl-js--elt-slow (o key)
  ;; A float with an integral value is the same index as the integer.
  (when (and (floatp key) (>= key 0) (< key 4294967295) (= key (ftruncate key)))
    (setq key (truncate key)))
  (cond ((and (floatp key) (nl-js--objectp o) (eq (aref o 3) 'TypedArray)) :undefined)
        ((and (recordp o) (integerp key) (>= key 0) (eq (aref o 3) 'TypedArray))
         (let ((v (funcall nl-js--typed-get o key)))
           (if (eq v nl-js--absent) :undefined v)))
        ((or (nl-js--objectp o) (stringp o))
         (nl-js--get o (if (and (integerp key) (>= key 0)) key (nl-js--to-key key))))
        (t (nl-js--get o (nl-js--to-key key)))))

(defvar nl-js--length-patched nil
  "Non-nil once a script has defined `length' on a typed array or its prototype.")

(defsubst nl-js--len (o)
  (if (recordp o)
      (let ((class (aref o 3)) proto)
        (cond ((eq class 'Array) (aref o 8))
              ((and (eq class 'TypedArray) (not nl-js--length-patched)
                    (setq proto (aref o 2)) (eq (aref proto 3) 'TypedProto))
               (aref (aref o 6) 3))
              (t (nl-js--get o "length"))))
    (if (stringp o) (length o) (nl-js--get o "length"))))

(defsubst nl-js--note-length (o key)
  (when (and (memq (aref o 3) '(TypedArray TypedProto)) (equal key "length"))
    (setq nl-js--length-patched t)))

(defun nl-js--add-key (o key) (aset o 5 (cons key (aref o 5))))

(defun nl-js--define (o key value writable enumerable configurable)
  "Define data property KEY of O with the given attributes."
  (nl-js--note-length o key)
  (unless (gethash key (aref o 1)) (when (eq (gethash key (aref o 1) nl-js--absent) nl-js--absent) (nl-js--add-key o key)))
  (puthash key (if (and writable enumerable configurable) value
                 (vector value nil nil writable enumerable configurable))
           (aref o 1)))

(defun nl-js--define-accessor (o key getter setter enumerable)
  (nl-js--note-length o key)
  (let ((old (gethash key (aref o 1) nl-js--absent)))
    (if (and (vectorp old) (aref old 2))
        (progn (when getter (aset old 0 getter)) (when setter (aset old 1 setter)))
      (when (eq old nl-js--absent) (nl-js--add-key o key))
      (puthash key (vector (or getter :undefined) (or setter :undefined) t nil enumerable t) (aref o 1)))))

(defun nl-js--array-ensure (a n)
  "Give array A room for N elements."
  (let ((v (aref a 6)))
    (when (> n (length v))
      (when (> n 16000000) (nl-js--range-error "Array too large"))
      (let ((new (make-vector (max n (* 2 (length v)) 4) nl-js--hole))
            (i 0) (len (aref a 8)))
        (while (< i len) (aset new i (aref v i)) (setq i (1+ i)))
        (aset a 6 new)))))

(defun nl-js--array-set-length (a n)
  (let ((len (aref a 8)))
    (if (< n len)
        (let ((v (aref a 6)) (i n))
          (while (< i len) (aset v i nl-js--hole) (setq i (1+ i))))
      (nl-js--array-ensure a n))
    (aset a 8 n)))

(defun nl-js--push (a value)
  (let ((len (aref a 8)))
    (nl-js--array-ensure a (1+ len))
    (aset (aref a 6) len value)
    (aset a 8 (1+ len))))

(defun nl-js--put (o key value &optional strict this)
  "Assign VALUE to property KEY of O.  Return VALUE."
  (cond
   ((nl-js--objectp o)
    (let ((class (aref o 3)) i done)
      (cond
       ((eq class 'Proxy) (nl-js--proxy-set o key value strict this))
       ((and (eq class 'Array) (setq i (nl-js--index key)) (not this))
        (cond ((and (< i (aref o 8)) (not (eq (aref (aref o 6) i) nl-js--hole))) (if (eq (aref o 7) 'frozen) (when strict (nl-js--type-error "Cannot assign to read only property '%s'" i)) (aset (aref o 6) i value)))
              ((not (eq (aref o 7) t)) (when strict (nl-js--type-error "Cannot add property %s, object is not extensible" i)))
              (t (nl-js--array-ensure o (1+ i))
                 (aset (aref o 6) i value)
                 (when (>= i (aref o 8)) (aset o 8 (1+ i))))))
       ((and (eq class 'Array) (equal key "length"))
        (let ((n (nl-js--to-number value)))
          (unless (and (= n (nl-js--to-uint32 n))) (nl-js--range-error "Invalid array length"))
          (if (eq (aref o 7) 'frozen)
              (when strict (nl-js--type-error "Cannot assign to read only property 'length'"))
            (nl-js--array-set-length o (nl-js--to-uint32 n)))))
       ((and (eq class 'TypedArray) (setq i (nl-js--index key)))
        (funcall nl-js--typed-set o i value))
       (t
        (when (numberp key) (setq key (nl-js--to-key key)))
        (when (and (aref o 4) (not (gethash key (aref o 1)))) (funcall nl-js--lazy-prop o key))
        (let ((target (or this o))
              (v (gethash key (aref o 1) nl-js--absent)))
          (cond
           ((and (not this) (not (eq v nl-js--absent)) (not (vectorp v)))
            (puthash key value (aref o 1)) (setq done t))
           ((and (eq class 'Global) (stringp key) (eq v nl-js--absent))
            (set (nl-js--global-cell key) value) (setq done t)))
          (unless done
            (let ((p o))
              (while (and p (eq (setq v (nl-js--own p key)) nl-js--absent)) (setq p (aref p 2)))
            (cond
             ((and (vectorp v) (aref v 2))
              (if (eq (aref v 1) :undefined)
                  (when strict (nl-js--type-error "Cannot set property %s which has only a getter" key))
                (funcall (aref (aref v 1) 4) target value)))
             ((and (vectorp v) (not (aref v 3)))
              (when strict (nl-js--type-error "Cannot assign to read only property '%s'" (if (stringp key) key "symbol"))))
             ((not (nl-js--objectp target))
              (when strict (nl-js--type-error "Cannot create property on a primitive")))
             (t
              (let ((own (nl-js--own target key)))
                (cond ((eq own nl-js--absent)
                       (if (not (eq (aref target 7) t))
                           (when strict (nl-js--type-error "Cannot add property %s, object is not extensible" (if (stringp key) key "symbol")))
                         (if (and (eq (aref target 3) 'Array) (or (nl-js--index key) (equal key "length")))
                             (nl-js--put target key value strict)
                           (nl-js--add-key target key)
                           (puthash key value (aref target 1)))))
                      ((and (eq (aref target 3) 'Array) (or (nl-js--index key) (equal key "length")))
                       (nl-js--put target key value strict))
                      ((vectorp own)
                       (cond ((or (aref own 2) (not (aref own 3))) (when strict (nl-js--type-error "Cannot assign to read only property")))
                             (t (aset own 0 value) (puthash key own (aref target 1)))))
                      (t (puthash key value (aref target 1))))))))))))))
   ((memq o '(:undefined :null))
    (nl-js--type-error "Cannot set properties of %s" (nl-js--to-string o)))
   (strict (nl-js--type-error "Cannot create property on a primitive")))
  value)

(defsubst nl-js--putp (o key value strict)
  "Assign the string property KEY, fast for existing plain data properties."
  (if (and (recordp o) (aref o 1))
      (let ((v (gethash key (aref o 1) nl-js--absent)))
        (if (or (eq v nl-js--absent) (vectorp v)) (nl-js--put o key value strict)
          (puthash key value (aref o 1))
          value))
    (nl-js--put o key value strict)))

(defsubst nl-js--set-elt (o key value strict)
  "Assign element KEY of O, inline for arrays and typed arrays."
  (if (and (recordp o) (integerp key) (>= key 0))
      (let ((class (aref o 3)))
        (cond
         ((eq class 'Array)
          (if (and (< key (aref o 8)) (eq (aref o 7) t))
              (aset (aref o 6) key value)
            (nl-js--set-elt-slow o key value strict)))
         ((eq class 'TypedArray)
          (let* ((d (aref o 6)) (b (aref (aref d 1) 6)) (low (aref d 6)))
            (if (and (< key (aref d 3)) (eq (aref b 0) (aref d 0))
                     ;; LOW nil: any number is stored as it is (Float64).
                     (if low (and (integerp value) (>= value low) (<= value (aref d 7)))
                       (numberp value)))
                (aset (aref b 1) (+ (aref d 5) key) value)
              (nl-js--set-elt-slow o key value strict))))
         (t (nl-js--set-elt-slow o key value strict))))
    (nl-js--set-elt-slow o key value strict)))

(defun nl-js--set-elt-slow (o key value strict)
  (when (and (floatp key) (>= key 0) (< key 4294967295) (= key (ftruncate key)))
    (setq key (truncate key)))
  (cond ((and (floatp key) (nl-js--objectp o) (eq (aref o 3) 'TypedArray)) value)
        ((and (recordp o) (integerp key) (>= key 0) (eq (aref o 3) 'TypedArray))
         (funcall nl-js--typed-set o key value) value)
        (t (nl-js--put o (if (and (integerp key) (>= key 0)) key (nl-js--to-key key)) value strict))))

(defun nl-js--delete (o key &optional strict)
  (cond
   ((and (nl-js--objectp o) (eq (aref o 3) 'Proxy)) (nl-js--proxy-delete o (nl-js--to-key key) strict))
   ((nl-js--objectp o)
    (let ((i (and (eq (aref o 3) 'Array) (nl-js--index key))))
      (if i
          (progn (when (< i (aref o 8)) (aset (aref o 6) i nl-js--hole)) t)
        (setq key (nl-js--to-key key))
        (when (aref o 4) (funcall nl-js--lazy-prop o key))
        (let ((v (gethash key (aref o 1) nl-js--absent)))
          (cond ((eq v nl-js--absent)
                 (when (and (eq (aref o 3) 'Global) (gethash key nl-js--global-cells))
                   (set (gethash key nl-js--global-cells) :unbound))
                 t)
                ((and (vectorp v) (not (aref v 5)))
                 (when strict (nl-js--type-error "Cannot delete property '%s'" key)) nil)
                (t (remhash key (aref o 1)) (aset o 5 (delete key (aref o 5))) t))))))
   ((memq o '(:undefined :null)) (nl-js--type-error "Cannot convert undefined or null to object"))
   (t t)))

(defun nl-js--own-keys (o)
  "All own property keys of object O in specification order."
  (let (indices strings symbols)
    (when (eq (aref o 3) 'Proxy) (setq symbols (nl-js--proxy-own-keys o)))
    (dolist (k (reverse (aref o 5)))
      (cond ((not (stringp k)) (push k symbols))
            ((nl-js--index k) (push k indices))
            (t (push k strings))))
    (setq indices (sort indices (lambda (a b) (< (string-to-number a) (string-to-number b))))
          strings (nreverse strings)
          symbols (nreverse symbols))
    (cond ((eq (aref o 3) 'Proxy) (nreverse symbols))
          ((eq (aref o 3) 'Array)
           (let (a (i (aref o 8)))
             (while (> i 0)
               (setq i (1- i))
               (unless (eq (aref (aref o 6) i) nl-js--hole) (push (number-to-string i) a)))
             (nconc a indices (list "length") strings symbols)))
          ((eq (aref o 3) 'TypedArray)
           (let (a (i (nl-js--get o "length")))
             (while (> i 0) (setq i (1- i)) (push (number-to-string i) a))
             (nconc a indices strings symbols)))
          ((eq (aref o 3) 'Global)
           (maphash (lambda (k cell)
                      (unless (or (memq (symbol-value cell) '(:unbound :tdz)) (member k strings))
                        (push k strings)))
                    nl-js--global-cells)
           (nconc indices strings symbols))
          (t (nconc indices strings symbols)))))

(defun nl-js--enumerablep (o key)
  (let ((v (nl-js--own o key)))
    (and (not (eq v nl-js--absent)) (or (not (vectorp v)) (aref v 4)))))

(defun nl-js--enumerable-keys (o)
  "Own enumerable string keys of O."
  (cl-loop for k in (nl-js--own-keys o)
           when (and (stringp k) (nl-js--enumerablep o k)) collect k))

(defun nl-js--forin-keys (o)
  "Keys visited by for-in over O."
  (if (memq o '(:undefined :null)) nil
    (let ((p (nl-js--to-object o)) (seen (make-hash-table :test 'equal)) out)
      (while p
        (dolist (k (nl-js--own-keys p))
          (when (and (stringp k) (not (gethash k seen)))
            (puthash k t seen)
            (when (nl-js--enumerablep p k) (push k out))))
        (setq p (aref p 2)))
      (nreverse out))))

(defun nl-js--has (o key)
  (let ((found nil))
    (setq key (nl-js--to-key key))
    (while (and o (not (setq found (if (eq (aref o 3) 'Proxy)
                                       (progn (setq found (nl-js--proxy-has o key))
                                              (unless found (setq o nil))
                                              found)
                                     (not (eq (nl-js--own o key) nl-js--absent))))))
      (setq o (and o (aref o 2))))
    found))

(defun nl-js--in (key o)
  (unless (nl-js--objectp o) (nl-js--type-error "Cannot use 'in' operator on a primitive"))
  (nl-js--has o key))

(defun nl-js--instanceof (v f)
  (unless (nl-js--objectp f) (nl-js--type-error "Right-hand side of 'instanceof' is not callable"))
  (let ((h (nl-js--get f nl-js--sym-has-instance)))
    (if (and (nl-js--functionp h) (not (eq (aref h 6) 'default-has-instance)))
        (nl-js--truthy (funcall (aref h 4) f v))
      (unless (aref f 4) (nl-js--type-error "Right-hand side of 'instanceof' is not callable"))
      (nl-js--ordinary-instanceof v f))))

(defun nl-js--ordinary-instanceof (v f)
  (cond
   ((not (nl-js--functionp f)) nil)
   ((not (nl-js--objectp v)) nil)
   (t (let ((proto (nl-js--get f "prototype")) (p (aref v 2)))
        (unless (nl-js--objectp proto) (nl-js--type-error "Function has non-object prototype"))
        (while (and p (not (eq p proto))) (setq p (aref p 2)))
        (and p t)))))

;;;; Functions

;; The DATA slot of a function is [CONSTRUCTOR NAME LENGTH].  CONSTRUCTOR is
;; nil (not a constructor), (base . BODY), (derived . BODY) or
;; (native . FN) where FN takes NEW-TARGET and the arguments.

(defun nl-js--make-fn (fn name length &optional ctor)
  (record 'nl-js-obj (make-hash-table :test 'equal :size 2) nl-js--function-proto 'Function
          fn nil (vector ctor name length) t 0))

(defun nl-js--closure (fn name length)
  "An arrow function or method (not a constructor)."
  (record 'nl-js-obj (make-hash-table :test 'equal :size 2) nl-js--function-proto 'Function
          fn nil (vector nil name length) t 0))

(defun nl-js--function (fn name length)
  "An ordinary function, usable with `new'."
  (record 'nl-js-obj (make-hash-table :test 'equal :size 2) nl-js--function-proto 'Function
          fn nil (vector (cons 'base fn) name length) t 0))

(defun nl-js--materialize (f key)
  "Create the lazy property KEY of function F; non-nil if it did."
  (let ((d (aref f 6)))
    (when (and (vectorp d) (stringp key))
      (cond
       ((and (string= key "name") (aref d 1)) (nl-js--define f "name" (aref d 1) nil nil t) (aset d 1 nil) t)
       ((and (string= key "length") (aref d 2)) (nl-js--define f "length" (aref d 2) nil nil t) (aset d 2 nil) t)
       ((and (string= key "prototype") (aref d 0) (not (eq (car (aref d 0)) 'native)))
        (let ((p (nl-js--new-object)))
          (nl-js--define p "constructor" f t nil t)
          (nl-js--define f "prototype" p t nil nil)
          t))))))
(setq nl-js--lazy-prop #'nl-js--materialize)

(defsubst nl-js--fnof (f)
  (or (and (recordp f) (aref f 4)) (nl-js--not-function f)))

(defun nl-js--not-function (f)
  (nl-js--type-error "%s is not a function"
                     (if (nl-js--objectp f) "object"
                       (if (nl-js--symbolp f) "symbol" (nl-js--to-string f)))))

(defun nl-js--method (o key)
  "The Lisp function of method KEY of O."
  (let ((f (nl-js--get o key)))
    (or (and (recordp f) (aref f 4))
        (nl-js--type-error "%s is not a function" (if (stringp key) key (nl-js--typeof f))))))

(defsubst nl-js--methodp (o key)
  "Like `nl-js--method' with a fast path for objects with own methods."
  (let ((f (nl-js--getp o key)))
    (or (and (recordp f) (aref f 4))
        (nl-js--type-error "%s is not a function" key))))

(defun nl-js--call (f this &rest args)
  (apply (nl-js--fnof f) this args))

(defun nl-js--constructorp (f)
  (and (nl-js--functionp f) (vectorp (aref f 6)) (aref (aref f 6) 0) t))

(defun nl-js--proto-for (new-target default)
  (let ((p (nl-js--get new-target "prototype")))
    (if (nl-js--objectp p) p default)))

(defun nl-js--construct (f args &optional new-target)
  (let ((ctor (and (recordp f) (aref f 4) (vectorp (aref f 6)) (aref (aref f 6) 0)))
        (nt (or new-target f)))
    (unless ctor (nl-js--type-error "%s is not a constructor" (if (nl-js--objectp f) "value" (nl-js--to-string f))))
    (cond
     ((eq (car ctor) 'base)
      (let* ((obj (nl-js--make (nl-js--proto-for nt nl-js--object-proto) 'Object))
             (r (let ((nl-js--new-target nt)) (apply (cdr ctor) obj args))))
        (if (nl-js--objectp r) r obj)))
     ((eq (car ctor) 'derived)
      (let ((nl-js--new-target nt)) (apply (cdr ctor) :tdz args)))
     (t (let ((nl-js--new-target nt)) (apply (cdr ctor) nt args))))))

(defun nl-js--new (f &rest args) (nl-js--construct f args))

(defun nl-js--super-construct (parent args this)
  (unless (eq this :tdz) (nl-js--throw-error "ReferenceError" "Super constructor may only be called once"))
  (nl-js--construct parent args nl-js--new-target))

(defun nl-js--derived-result (result this)
  (cond ((nl-js--objectp result) result)
        ((eq this :tdz)
         (nl-js--throw-error "ReferenceError" "Must call super constructor in derived class before returning"))
        (t this)))

;;;; Operators

(defconst nl-js--max-string (- (ash 1 29) 24)
  "Longest string a script can build, as in V8.")

;; A rope is a string under construction: [CHUNKS-NEWEST-FIRST LENGTH].  Only
;; variables that are targets of += hold one, and reading them flattens it, so
;; no other part of the engine sees a rope.
(defconst nl-js--rope-from 512
  "Length from which += on a variable stops copying the whole string.")

(defun nl-js--flatten-rope (r)
  (let ((chunks (aref r 1)))
    (if (null (cdr chunks)) (car chunks)
      (let ((s (mapconcat #'identity (reverse chunks) "")))
        (aset r 1 (list s))
        s))))

(defsubst nl-js--sread (v)
  "The value of a variable that may hold a rope."
  (if (and (recordp v) (eq (aref v 0) 'nl-js-rope)) (nl-js--flatten-rope v) v))

(defsubst nl-js--append (a b)
  "A += B for a variable; A may be a rope and so may the result."
  (if (and (numberp a) (numberp b))
      (let ((r (+ a b))) (if (integerp r) (nl-js--int r) r))
    (nl-js--append-slow a b)))

(defun nl-js--append-slow (a b)
  (cond
   ((and (recordp a) (eq (aref a 0) 'nl-js-rope))
    (let ((s (nl-js--to-string (nl-js--to-primitive b))))
      (if (= (length s) 0) a
        (let ((n (+ (aref a 2) (length s))))
          (nl-js--check-length n)
          (record 'nl-js-rope (cons s (aref a 1)) n)))))
   ((and (stringp a) (>= (length a) nl-js--rope-from))
    (let* ((s (nl-js--to-string (nl-js--to-primitive b)))
           (n (+ (length a) (length s))))
      (nl-js--check-length n)
      (record 'nl-js-rope (list s a) n)))
   (t (nl-js--add a b))))

(defsubst nl-js--check-length (n)
  (when (> n nl-js--max-string) (nl-js--range-error "Invalid string length")))

(defun nl-js--concat2 (a b)
  (nl-js--check-length (+ (length a) (length b)))
  (concat a b))

(defun nl-js--concat (&rest strings)
  "Concatenate STRINGS, refusing a result over `nl-js--max-string'."
  (let ((n 0) (l strings))
    (while l (setq n (+ n (length (car l))) l (cdr l)))
    (nl-js--check-length n)
    (apply #'concat strings)))

(defun nl-js--repeat-string (s count)
  "S repeated COUNT times."
  (let ((len (length s)))
    (nl-js--check-length (* count len))
    (cond ((or (= count 0) (= len 0)) "")
          ((= len 1) (make-string count (aref s 0)))
          (t (let ((out s) (n 1))
               (while (<= (* 2 n) count) (setq out (concat out out) n (* 2 n)))
               (if (< n count) (concat out (nl-js--repeat-string s (- count n))) out))))))

(defun nl-js--add-slow (a b)
  (cond ((and (stringp a) (stringp b)) (nl-js--concat2 a b))
        ((and (numberp a) (numberp b)) (nl-js--int (+ a b)))
        (t (let ((x (nl-js--to-primitive a)) (y (nl-js--to-primitive b)))
             (if (or (stringp x) (stringp y))
                 (nl-js--concat2 (nl-js--to-string x) (nl-js--to-string y))
               (nl-js--int (+ (nl-js--to-number x) (nl-js--to-number y))))))))

(defsubst nl-js--add (a b)
  (if (and (numberp a) (numberp b))
      (let ((r (+ a b))) (if (integerp r) (nl-js--int r) r))
    (nl-js--add-slow a b)))

(defsubst nl-js--sub (a b)
  (if (and (numberp a) (numberp b))
      (let ((r (- a b))) (if (integerp r) (nl-js--int r) r))
    (nl-js--int (- (nl-js--to-number a) (nl-js--to-number b)))))

(defun nl-js--mul-slow (a b)
  (let ((x (nl-js--to-number a)) (y (nl-js--to-number b)))
    (if (and (integerp x) (integerp y))
        (let ((r (* x y)))
          (if (and (eql r 0) (or (< x 0) (< y 0))) -0.0 (nl-js--int r)))
      (* x y))))

(defsubst nl-js--mul (a b)
  (if (and (numberp a) (numberp b))
      (let ((r (* a b)))
        (cond ((floatp r) r)
              ;; An integer zero may have to be -0.
              ((eql r 0) (nl-js--mul-slow a b))
              (t (nl-js--int r))))
    (nl-js--mul-slow a b)))

(defun nl-js--div-slow (a b)
  (unless (numberp a) (setq a (nl-js--to-number a)))
  (unless (numberp b) (setq b (nl-js--to-number b)))
  (cond ((and (integerp a) (integerp b) (/= b 0) (= (% a b) 0) (not (and (= a 0) (< b 0)))) (/ a b))
        (t (/ (float a) (float b)))))

(defsubst nl-js--div (a b)
  (if (and (floatp a) (floatp b)) (/ a b)
    (nl-js--div-slow a b)))

(defun nl-js--mod (a b)
  (unless (numberp a) (setq a (nl-js--to-number a)))
  (unless (numberp b) (setq b (nl-js--to-number b)))
  (cond ((and (integerp a) (integerp b) (/= b 0))
         (let ((r (% a b))) (if (and (= r 0) (< a 0)) -0.0 r)))
        ((or (/= a a) (/= b b) (= b 0) (= a 1.0e+INF) (= a -1.0e+INF)) 0.0e+NaN)
        ((or (= b 1.0e+INF) (= b -1.0e+INF)) a)
        ((= a 0) a)
        (t (let ((r (mod (abs (float a)) (abs (float b)))))
             (if (< a 0) (- r) r)))))

(defun nl-js--pow (a b)
  (setq a (nl-js--to-number a) b (nl-js--to-number b))
  (cond ((/= b b) 0.0e+NaN)
        ((= b 0) 1)
        ((and (or (= b 1.0e+INF) (= b -1.0e+INF)) (= (abs a) 1)) 0.0e+NaN)
        ((and (integerp a) (integerp b) (> b 0) (< b 64))
         (nl-js--int (expt a b)))
        (t (nl-js--norm (expt (float a) (float b))))))

(defun nl-js--neg (a)
  (setq a (nl-js--to-number a))
  (if (eql a 0) -0.0 (- a)))

(defsubst nl-js--inc (a)
  (if (integerp a) (nl-js--int (1+ a)) (1+ (nl-js--to-number a))))
(defsubst nl-js--dec (a)
  (if (integerp a) (nl-js--int (1- a)) (1- (nl-js--to-number a))))

(defsubst nl-js--seq (a b)
  (cond ((numberp a) (and (numberp b) (= a b)))
        ((stringp a) (and (stringp b) (string= a b)))
        (t (eq a b))))

(defun nl-js--eq (a b)
  "Abstract equality."
  (cond ((nl-js--seq a b) t)
        ((memq a '(:undefined :null)) (and (memq b '(:undefined :null)) t))
        ((memq b '(:undefined :null)) nil)
        ((and (numberp a) (numberp b)) nil)
        ((and (stringp a) (stringp b)) nil)
        ((numberp a) (cond ((stringp b) (= a (nl-js--to-number b)))
                           ((or (eq b t) (null b) ) (= a (nl-js--to-number b)))
                           ((nl-js--objectp b) (nl-js--eq a (nl-js--to-primitive b)))
                           (t nil)))
        ((or (eq a t) (null a)) (nl-js--eq (nl-js--to-number a) b))
        ((or (eq b t) (null b)) (nl-js--eq a (nl-js--to-number b)))
        ((stringp a) (cond ((numberp b) (= (nl-js--to-number a) b))
                           ((nl-js--objectp b) (nl-js--eq a (nl-js--to-primitive b)))
                           (t nil)))
        ((and (nl-js--objectp a) (or (numberp b) (stringp b) (nl-js--symbolp b)))
         (nl-js--eq (nl-js--to-primitive a) b))
        (t nil)))

(defun nl-js--compare (a b)
  "Return (A B) as comparable values: two numbers or two strings."
  (let* ((x (nl-js--to-primitive a "number"))
         (y (nl-js--to-primitive b "number")))
    (if (and (stringp x) (stringp y)) (cons x y)
      (cons (nl-js--to-number x) (nl-js--to-number y)))))

(defsubst nl-js--lt (a b)
  (if (and (numberp a) (numberp b)) (< a b)
    (let ((c (nl-js--compare a b)))
      (if (stringp (car c)) (string< (car c) (cdr c)) (< (car c) (cdr c))))))
(defsubst nl-js--gt (a b)
  (if (and (numberp a) (numberp b)) (> a b)
    (let ((c (nl-js--compare a b)))
      (if (stringp (car c)) (string< (cdr c) (car c)) (> (car c) (cdr c))))))
(defsubst nl-js--le (a b)
  (if (and (numberp a) (numberp b)) (<= a b)
    (let ((c (nl-js--compare a b)))
      (if (stringp (car c)) (not (string< (cdr c) (car c))) (<= (car c) (cdr c))))))
(defsubst nl-js--ge (a b)
  (if (and (numberp a) (numberp b)) (>= a b)
    (let ((c (nl-js--compare a b)))
      (if (stringp (car c)) (not (string< (car c) (cdr c))) (>= (car c) (cdr c))))))

(defsubst nl-js--i32 (r)
  "Wrap the integer R to a signed 32 bit value."
  (let ((u (logand r #xffffffff)))
    (if (> u 2147483647) (- u 4294967296) u)))

(defsubst nl-js--bitand (a b) (logand (nl-js--to-int32 a) (nl-js--to-int32 b)))
(defsubst nl-js--bitor (a b) (logior (nl-js--to-int32 a) (nl-js--to-int32 b)))
(defsubst nl-js--bitxor (a b) (logxor (nl-js--to-int32 a) (nl-js--to-int32 b)))
(defun nl-js--bitnot (a) (lognot (nl-js--to-int32 a)))
(defun nl-js--shl (a b) (nl-js--i32 (ash (nl-js--to-int32 a) (logand (nl-js--to-uint32 b) 31))))
(defun nl-js--shr (a b) (ash (nl-js--to-int32 a) (- (logand (nl-js--to-uint32 b) 31))))
(defun nl-js--ushr (a b) (ash (nl-js--to-uint32 a) (- (logand (nl-js--to-uint32 b) 31))))

(defsubst nl-js--nullish (v) (or (eq v :undefined) (eq v :null)))

;;;; Iteration

(defvar nl-js--array-values nil "The built-in Array.prototype.values function.")

(defun nl-js--array-iterable-p (v)
  (and (recordp v) (eq (aref v 3) 'Array)
       (eq (nl-js--get v nl-js--sym-iterator) nl-js--array-values)))

(defun nl-js--iterator (v)
  "Return (NEXT . CLOSE) for iterable V.
NEXT returns the next value or `nl-js--done'."
  (cond
   ((nl-js--array-iterable-p v)
    (let ((i 0))
      (cons (lambda ()
              (if (< i (aref v 8))
                  (prog1 (let ((x (aref (aref v 6) i))) (if (eq x nl-js--hole) :undefined x))
                    (setq i (1+ i)))
                nl-js--done))
            #'ignore)))
   (t
    (let ((m (and (not (memq v '(:undefined :null))) (nl-js--get v nl-js--sym-iterator))))
      (unless (nl-js--functionp m) (nl-js--type-error "value is not iterable"))
      (let* ((it (funcall (aref m 4) v))
             (next (progn (unless (nl-js--objectp it) (nl-js--type-error "iterator is not an object"))
                          (nl-js--get it "next")))
             (finished nil))
        (cons (lambda ()
                (if finished nl-js--done
                  (let ((r (funcall (nl-js--fnof next) it)))
                    (unless (nl-js--objectp r) (nl-js--type-error "iterator result is not an object"))
                    (if (nl-js--truthy (nl-js--get r "done"))
                        (progn (setq finished t) nl-js--done)
                      (nl-js--get r "value")))))
              (lambda ()
                (unless finished
                  (setq finished t)
                  (let ((ret (nl-js--get it "return")))
                    (when (nl-js--functionp ret) (funcall (aref ret 4) it)))))))))))

(defun nl-js--iterate-list (v)
  "All values of iterable V as a Lisp list."
  (if (nl-js--array-iterable-p v)
      (let (out (i (aref v 8)))
        (while (> i 0)
          (setq i (1- i))
          (let ((x (aref (aref v 6) i))) (push (if (eq x nl-js--hole) :undefined x) out)))
        out)
    (let ((next (car (nl-js--iterator v))) out x)
      (while (not (eq (setq x (funcall next)) nl-js--done))
        (nl-js--tick)
        (push x out))
      (nreverse out))))

(defun nl-js--iter-result (value done)
  (let ((o (nl-js--new-object)))
    (nl-js--put o "value" value)
    (nl-js--put o "done" done)
    o))

;;;; Literals and classes

(defun nl-js--obj (&rest kvs)
  "Object literal from KEY VALUE pairs with distinct or repeated string keys."
  (let* ((o (nl-js--new-object)) (h (aref o 1)) keys)
    (while kvs
      (let ((k (car kvs)))
        (when (eq (gethash k h nl-js--absent) nl-js--absent) (push k keys))
        (puthash k (cadr kvs) h))
      (setq kvs (cddr kvs)))
    (aset o 5 keys)
    o))

(defun nl-js--copy-data (target source &optional excluded)
  "Copy own enumerable properties of SOURCE into TARGET (spread)."
  (unless (memq source '(:undefined :null))
    (let ((o (nl-js--to-object source)))
      (dolist (k (nl-js--own-keys o))
        (when (and (nl-js--enumerablep o k) (not (member k excluded)))
          (nl-js--define target k (nl-js--get o k) t t t)))))
  target)

(defun nl-js--set-name (f key &optional prefix)
  (when (and (nl-js--functionp f) (vectorp (aref f 6)) (member (aref (aref f 6) 1) '("" nil))
             (not (gethash "name" (aref f 1))))
    (aset (aref f 6) 1 (concat (or prefix "") (if (nl-js--symbolp key) (format "[%s]" (aref key 6)) (nl-js--to-string key)))))
  f)

(defun nl-js--priv-get (o key)
  (let ((v (if (nl-js--objectp o) (gethash key (aref o 1) nl-js--absent) nl-js--absent)))
    (cond ((eq v nl-js--absent) (nl-js--type-error "Cannot read private member from an object whose class did not declare it"))
          ((and (vectorp v) (aref v 2))
           (if (eq (aref v 0) :undefined) (nl-js--type-error "private accessor has no getter")
             (funcall (aref (aref v 0) 4) o)))
          ((vectorp v) (aref v 0))
          (t v))))

(defun nl-js--priv-set (o key value)
  (let ((v (if (nl-js--objectp o) (gethash key (aref o 1) nl-js--absent) nl-js--absent)))
    (cond ((eq v nl-js--absent) (nl-js--type-error "Cannot write private member to an object whose class did not declare it"))
          ((and (vectorp v) (aref v 2))
           (if (eq (aref v 1) :undefined) (nl-js--type-error "private accessor has no setter")
             (funcall (aref (aref v 1) 4) o value)))
          ((vectorp v) (nl-js--type-error "private method is not writable"))
          (t (puthash key value (aref o 1))))
    value))

(defun nl-js--priv-add (o key value)
  (when (not (eq (gethash key (aref o 1) nl-js--absent) nl-js--absent))
    (nl-js--type-error "Cannot initialize private member twice on the same object"))
  (puthash key value (aref o 1)))

(defun nl-js--priv-has (o key)
  (unless (nl-js--objectp o) (nl-js--type-error "Cannot use 'in' operator on a primitive"))
  (not (eq (gethash key (aref o 1) nl-js--absent) nl-js--absent)))

(defun nl-js--class-setup (ctor parent has-parent)
  "Link class CTOR to PARENT and return its prototype object."
  (let ((proto-parent nl-js--object-proto))
    (when has-parent
      (cond ((eq parent :null) (setq proto-parent nil))
            ((nl-js--constructorp parent)
             (setq proto-parent (nl-js--get parent "prototype"))
             (unless (nl-js--objectp proto-parent) (setq proto-parent nil))
             (aset ctor 2 parent))
            (t (nl-js--type-error "Class extends value is not a constructor or null"))))
    (let ((p (nl-js--make proto-parent 'Object)))
      (nl-js--define p "constructor" ctor t nil t)
      (nl-js--define ctor "prototype" p nil nil nil)
      p)))

(defun nl-js--add-method (o key f kind)
  "Define class member F on O.  KIND is method, get or set."
  (cond ((eq kind 'method) (nl-js--set-name f key) (nl-js--define o key f t nil t))
        ((eq kind 'get) (nl-js--set-name f key "get ") (nl-js--define-accessor o key f nil nil))
        (t (nl-js--set-name f key "set ") (nl-js--define-accessor o key nil f nil))))

(defun nl-js--class-call-error (&rest _)
  (nl-js--type-error "Class constructor cannot be invoked without 'new'"))

(defun nl-js--template-object (cooked raw)
  (let ((c (nl-js--array cooked)) (r (nl-js--array raw)))
    (nl-js--define c "raw" r nil nil nil)
    (aset r 7 'frozen)
    (aset c 7 'frozen)
    c))

(provide 'nl-js-rt)
;;; nl-js-rt.el ends here
