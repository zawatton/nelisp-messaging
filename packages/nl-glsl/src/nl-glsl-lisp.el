;;; nl-glsl-lisp.el --- Lisp back end for typed GLSL -*- lexical-binding: t; -*-

;; This file is part of nl-glsl.

;; nl-glsl is free software: you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by the
;; Free Software Foundation, either version 3 of the License, or (at your
;; option) any later version.
;;
;; nl-glsl is distributed in the hope that it will be useful, but WITHOUT
;; ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
;; FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License
;; for more details.
;;
;; You should have received a copy of the GNU General Public License along
;; with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Every value is split into scalars.  An expression compiles into one Lisp
;; form per scalar, free of side effects; side effects are emitted before
;; them as statements.  Scalars live in "slots": local variables of the
;; generated function, and, past `nl-glsl--max-locals', a preallocated
;; vector (the byte code of NeLisp addresses at most 255 stack places).
;; Arrays, and values indexed by a variable, live in preallocated vectors.
;; User functions are inlined.  Calling the result conses nothing but the
;; floats of the Lisp arithmetic.

;;; Code:

(require 'cl-lib)
(require 'nl-glsl-types)
(require 'nl-glsl-ir)
;; Loaded before `byte-compile-warnings' is bound, which must be dynamic.
(require 'bytecomp nil t)

(defconst nl-glsl--max-locals 160 "Slots kept in local variables.")
(defconst nl-glsl--max-slots 4096 "Largest number of slots.")
(defconst nl-glsl--max-memory (ash 1 18) "Largest number of scalars in vectors.")
(defconst nl-glsl--max-forms 100000 "Largest number of statements generated.")
(defconst nl-glsl--depth-offset 16
  "Where a fragment function writes gl_FragDepth in its output vector.")

(defvar nl-glsl--code nil "Statements emitted so far, newest first.")
(defvar nl-glsl--forms 0 "Statements emitted in all.")
(defvar nl-glsl--sp 0 "First free slot.")
(defvar nl-glsl--high 0 "Number of slots used.")
(defvar nl-glsl--peak 0 "Highest slot in use since a capture began.")
(defvar nl-glsl--mems nil "List of (SYMBOL . SIZE) for the vectors.")
(defvar nl-glsl--memory 0 "Scalars in vectors.")
(defvar nl-glsl--store nil "Hash table: variable to its storage.")
(defvar nl-glsl--indexed nil "Hash table of the variables indexed by a variable.")
(defvar nl-glsl--flags nil "Flags the current statement may set.")
(defvar nl-glsl--ret nil "Nil, or (FLAG-SLOT . RESULT-SLOTS) of the function.")
(defvar nl-glsl--jumps nil "Nil, or (BREAK-SLOT . CONTINUE-SLOT) of the loop.")
(defvar nl-glsl--sites 0 "Derivative sites so far.")
(defvar nl-glsl--loop-limit 65536 "Loop iterations allowed to one invocation.")

(defun nl-glsl--emit (form)
  "Add the statement FORM."
  (setq nl-glsl--forms (1+ nl-glsl--forms))
  (when (> nl-glsl--forms nl-glsl--max-forms)
    (nl-glsl--fail 0 "'' : shader is too large to compile"))
  (push form nl-glsl--code))

(defmacro nl-glsl--capture (&rest body)
  "Run BODY; return (VALUE . STATEMENTS) without emitting them.
The slots BODY used are not reused by the current statement, so that
statements emitted before the captured ones cannot be overwritten."
  `(let ((nl-glsl--code nil)
         (value nil)
         (top nl-glsl--sp))
     (let ((nl-glsl--peak nl-glsl--sp))
       (setq value (progn ,@body)
             top nl-glsl--peak))
     (setq nl-glsl--sp (max nl-glsl--sp top)
           nl-glsl--peak (max nl-glsl--peak top))
     (cons value (nreverse nl-glsl--code))))

(defun nl-glsl--splice (forms)
  "Append the captured statements FORMS."
  (dolist (f forms) (push f nl-glsl--code)))

(defun nl-glsl--slot-form (i)
  "Return the form that reads slot I."
  (if (< i nl-glsl--max-locals)
      (intern (format "nlg-r%d" i))
    (list 'aref 'nlg-spill (- i nl-glsl--max-locals))))

(defun nl-glsl--slot ()
  "Allocate a slot."
  (let ((i nl-glsl--sp))
    (setq nl-glsl--sp (1+ i))
    (when (> nl-glsl--sp nl-glsl--peak) (setq nl-glsl--peak nl-glsl--sp))
    (when (> nl-glsl--sp nl-glsl--high)
      (setq nl-glsl--high nl-glsl--sp)
      (when (> nl-glsl--high nl-glsl--max-slots)
        (nl-glsl--fail 0 "'' : shader needs too many registers")))
    (nl-glsl--slot-form i)))

(defun nl-glsl--set (place value)
  "Return the form that stores VALUE in PLACE."
  (if (symbolp place)
      (list 'setq place value)
    (list 'aset (nth 1 place) (nth 2 place) value)))

(defun nl-glsl--memory (size)
  "Allocate a vector of SIZE scalars and return its name."
  (setq nl-glsl--memory (+ nl-glsl--memory size))
  (when (> nl-glsl--memory nl-glsl--max-memory)
    (nl-glsl--fail 0 "'' : shader needs too much memory"))
  (let ((sym (intern (format "nlg-m%d" (length nl-glsl--mems)))))
    (push (cons sym size) nl-glsl--mems)
    sym))

(defun nl-glsl--atom-p (form)
  "Non-nil if FORM is cheap and may be written twice."
  (or (not (consp form))
      (and (eq (car form) 'aref) (memq (nth 1 form) '(nlg-spill nlg-u nlg-v nlg-in))
           (integerp (nth 2 form)))))

(defun nl-glsl--stable-p (form)
  "Non-nil if no statement can change the value of FORM."
  (or (numberp form) (memq form '(t nil))
      (and (consp form) (eq (car form) 'aref) (memq (nth 1 form) '(nlg-u nlg-v nlg-in))
           (integerp (nth 2 form)))))

(defun nl-glsl--temp (form)
  "Store FORM in a new slot and return the slot."
  (let ((slot (nl-glsl--slot)))
    (nl-glsl--emit (nl-glsl--set slot form))
    slot))

(defun nl-glsl--atom (form)
  "Return FORM, or a slot holding it, so that it may be used twice."
  (if (nl-glsl--atom-p form) form (nl-glsl--temp form)))

(defun nl-glsl--atoms (forms)
  "Apply `nl-glsl--atom' to FORMS."
  (mapcar #'nl-glsl--atom forms))

(defun nl-glsl--stabilize (forms)
  "Copy the values of FORMS that later statements could change."
  (mapcar (lambda (f) (if (nl-glsl--stable-p f) f (nl-glsl--temp f))) forms))

(defun nl-glsl--deep-p (form n)
  "Non-nil if FORM nests more than N levels."
  (and (consp form)
       (or (= n 0)
           (let ((args (cdr form)) (deep nil))
             (while (and args (not deep))
               (setq deep (nl-glsl--deep-p (car args) (1- n)) args (cdr args)))
             deep))))

(defun nl-glsl--shallow (forms)
  "Keep FORMS from nesting too deeply."
  (mapcar (lambda (f) (if (nl-glsl--deep-p f 8) (nl-glsl--temp f) f)) forms))

(defun nl-glsl--operands (nodes)
  "Compile NODES in order; return a list of lists of forms."
  (let ((done nil))
    (dolist (node nodes)
      (let ((r (nl-glsl--capture (nl-glsl--expr node))))
        (when (cdr r)
          (setq done (mapcar #'nl-glsl--stabilize done))
          (nl-glsl--splice (cdr r)))
        (push (car r) done)))
    (nreverse done)))

;;; Scalar operations

(defun nl-glsl--wrap (base form)
  "Keep FORM, a result of integer kind BASE, within 32 bits."
  (pcase base
    ('int (list '- (list 'logand (list '+ form #x80000000) #xffffffff) #x80000000))
    ('uint (list 'logand form #xffffffff))
    (_ form)))

(defun nl-glsl--f2i (form)
  "Convert the float FORM to an integer."
  (let ((x (nl-glsl--atom form)))
    `(if (and (< ,x 2147483647.5) (> ,x -2147483648.5)) (truncate ,x) 0)))

(defun nl-glsl--convert (from to form)
  "Convert the scalar FORM of kind FROM to kind TO."
  (cond
   ((eq from to) form)
   (t (pcase (list from to)
        (`(,(or 'int 'uint) float) (list 'float form))
        (`(bool float) `(if ,form 1.0 0.0))
        (`(float int) (nl-glsl--f2i form))
        (`(float uint) (list 'logand (nl-glsl--f2i form) #xffffffff))
        (`(bool ,(or 'int 'uint)) `(if ,form 1 0))
        (`(float bool) (list '/= form 0.0))
        (`(,(or 'int 'uint) bool) (list '/= form 0))
        (`(uint int) (nl-glsl--wrap 'int form))
        (`(int uint) (nl-glsl--wrap 'uint form))
        (_ form)))))

(defun nl-glsl--op (base op a b)
  "Return the form of OP on the scalars A and B of kind BASE."
  (if (eq base 'float)
      (list (intern op) a b)
    (pcase op
      ((or "+" "-" "*") (nl-glsl--wrap base (list (intern op) a b)))
      ((or "/" "%")
       (let ((d (nl-glsl--atom b)))
         `(if (eql ,d 0) 0 ,(nl-glsl--wrap base (list (intern op) a d)))))
      ("&" (list 'logand a b))
      ("|" (list 'logior a b))
      ("^" (list 'logxor a b))
      ("<<" (nl-glsl--wrap base (list 'ash a (list 'logand b 31))))
      (_ (list 'ash a (list '- (list 'logand b 31)))))))

(defun nl-glsl--componentwise (base op n a b)
  "Apply OP of kind BASE to the N components of A and B; scalars broadcast."
  (when (and (null (cdr a)) (> n 1)) (setq a (make-list n (nl-glsl--atom (car a)))))
  (when (and (null (cdr b)) (> n 1)) (setq b (make-list n (nl-glsl--atom (car b)))))
  (cl-mapcar (lambda (x y) (nl-glsl--op base op x y)) a b))

(defun nl-glsl--sum (terms)
  "Return the sum of TERMS."
  (if (cdr terms) (cons '+ terms) (car terms)))

(defun nl-glsl--matmul (ta a tb b)
  "Multiply the forms A of type TA by the forms B of type TB."
  (let* ((av (vconcat (nl-glsl--atoms a)))
         (bv (vconcat (nl-glsl--atoms b)))
         (arows (if (nl-glsl--vector-p ta) 1 (nl-glsl--rows ta)))
         (inner (if (nl-glsl--vector-p ta) (nl-glsl--rows ta) (nl-glsl--cols ta)))
         (bcols (if (nl-glsl--vector-p tb) 1 (nl-glsl--cols tb)))
         (brows (nl-glsl--rows tb))
         (out nil))
    (dotimes (j bcols)
      (dotimes (i arows)
        (let ((terms nil))
          (dotimes (k inner)
            (push (list '* (aref av (+ (* k arows) i)) (aref bv (+ (* j brows) k))) terms))
          (push (nl-glsl--sum (nreverse terms)) out))))
    (nreverse out)))

(defun nl-glsl--equality (type a b)
  "Return the form telling whether A and B of TYPE are equal."
  (let ((parts (cl-mapcar (lambda (kind x y) (list (if (eq kind 'bool) 'eq '=) x y))
                          (nl-glsl--leaves type) a b)))
    (if (cdr parts) (cons 'and parts) (car parts))))

;;; Storage

(defun nl-glsl--zero (kind)
  "Return the zero of the scalar KIND."
  (pcase kind ('float 0.0) ('bool nil) (_ 0)))

(defun nl-glsl--new-storage (var)
  "Make the storage of VAR."
  (let* ((type (nl-glsl-var-type var))
         (size (nl-glsl--size type)))
    (puthash var
             (if (or (gethash var nl-glsl--indexed) (> size 24))
                 (list 'mem (nl-glsl--memory size) 0)
               (let ((slots nil))
                 (dotimes (_ size) (push (nl-glsl--slot) slots))
                 (cons 'slots (nreverse slots))))
             nl-glsl--store)))

(defun nl-glsl--extern (vector base kind)
  "Read scalar BASE of VECTOR, a float vector of the caller, as KIND."
  (let ((form (list 'aref vector base)))
    (pcase kind
      ('float form)
      ('bool (list '/= form 0.0))
      ('uint (list 'logand (list 'truncate form) #xffffffff))
      (_ (nl-glsl--f2i (nl-glsl--atom form))))))

(defun nl-glsl--places (node)
  "Return the writable or readable places of the expression NODE, or nil.
The index expressions of NODE are evaluated."
  (pcase node
    (`(var ,type ,var)
     (let ((s (gethash var nl-glsl--store)))
       (pcase s
         (`(slots . ,slots) slots)
         (`(mem ,sym ,base)
          (let ((out nil))
            (dotimes (k (nl-glsl--size type)) (push (list 'aref sym (+ base k)) out))
            (nreverse out))))))
    (`(swizzle ,_ ,e ,indices)
     (let ((all (nl-glsl--places e)))
       (and all (mapcar (lambda (i) (nth i all)) indices))))
    (`(member ,type ,e ,offset)
     (let ((all (nl-glsl--places e)))
       (and all (cl-subseq all offset (+ offset (nl-glsl--size type))))))
    (`(index ,type ,e ,i)
     (let ((size (nl-glsl--size type)))
       (if (eq (car i) 'const)
           (let ((all (nl-glsl--places e))
                 (start (* size (aref (nth 2 i) 0))))
             (and all (cl-subseq all start (+ start size))))
         (let ((address (nl-glsl--address node)))
           (and address
                (memq (car address) (mapcar #'car nl-glsl--mems))
                (let ((out nil))
                  (dotimes (k size)
                    (push (list 'aref (car address) (nl-glsl--plus (cdr address) k)) out))
                  (nreverse out)))))))))

(defun nl-glsl--plus (offset k)
  "Add the integer K to the OFFSET, a form or integer."
  (cond ((integerp offset) (+ offset k))
        ((= k 0) offset)
        (t (nl-glsl--atom (list '+ offset k)))))

(defun nl-glsl--clamped-index (i count)
  "Compile the index expression I of something with COUNT elements."
  (let ((x (nl-glsl--atom (car (nl-glsl--expr i))))
        (last (1- count)))
    (nl-glsl--temp `(if (< ,x 0) 0 (if (> ,x ,last) ,last ,x)))))

(defun nl-glsl--count (type)
  "Number of elements of the indexable TYPE."
  (cond ((nl-glsl--array-p type) (nth 2 type))
        ((nl-glsl--vector-p type) (nl-glsl--rows type))
        (t (nl-glsl--cols type))))

(defun nl-glsl--address (node)
  "Return (VECTOR . OFFSET) if the expression NODE lives in a vector."
  (pcase node
    (`(var ,_ ,var)
     (pcase (gethash var nl-glsl--store)
       (`(mem ,sym ,base) (cons sym base))
       (`(extern ,sym ,base) (cons sym base))))
    (`(member ,_ ,e ,offset)
     (let ((a (nl-glsl--address e)))
       (and a (cons (car a) (nl-glsl--plus (cdr a) offset)))))
    (`(index ,type ,e ,i)
     (let ((a (nl-glsl--address e)))
       (when a
         (let ((stride (nl-glsl--size type)))
           (cons (car a)
                 (if (eq (car i) 'const)
                     (nl-glsl--plus (cdr a) (* stride (aref (nth 2 i) 0)))
                   (let ((k (nl-glsl--clamped-index i (nl-glsl--count (nl-glsl--ty e)))))
                     (nl-glsl--temp
                      (list '+ (cdr a) (if (= stride 1) k (list '* k stride)))))))))))))

(defun nl-glsl--load (address type)
  "Read a value of TYPE at ADDRESS."
  (let ((vector (car address))
        (k 0)
        (extern (memq (car address) '(nlg-u nlg-v nlg-in))))
    (mapcar (lambda (kind)
              (let ((offset (nl-glsl--plus (cdr address) k)))
                (setq k (1+ k))
                (if extern
                    (nl-glsl--extern vector offset kind)
                  (list 'aref vector offset))))
            (nl-glsl--leaves type))))

;;; Expressions

(defun nl-glsl--expr (node)
  "Compile the typed expression NODE into a list of forms."
  (pcase node
    (`(const ,_ ,values) (append values nil))
    (`(var ,type ,var)
     (pcase (gethash var nl-glsl--store)
       (`(slots . ,slots) slots)
       (`(forms . ,forms) forms)
       (_ (nl-glsl--load (nl-glsl--address node) type))))
    (`(swizzle ,_ ,e ,indices)
     (let ((all (nl-glsl--expr e)))
       (unless (= (length indices) (length (cl-remove-duplicates indices)))
         (setq all (nl-glsl--atoms all)))
       (mapcar (lambda (i) (nth i all)) indices)))
    (`(member ,type ,e ,offset)
     (let ((a (nl-glsl--address node)))
       (if a (nl-glsl--load a type)
         (cl-subseq (nl-glsl--expr e) offset (+ offset (nl-glsl--size type))))))
    (`(index ,type ,e ,i) (nl-glsl--index-expr node type e i))
    (`(neg ,type ,e)
     (let ((base (nl-glsl--base type)))
       (nl-glsl--shallow
        (mapcar (lambda (x) (nl-glsl--wrap base (list '- x))) (nl-glsl--expr e)))))
    (`(not ,_ ,e) (mapcar (lambda (x) (list 'not x)) (nl-glsl--expr e)))
    (`(bitnot ,type ,e)
     (mapcar (if (eq (nl-glsl--base type) 'uint)
                 (lambda (x) (list 'logxor x #xffffffff))
               (lambda (x) (list 'lognot x)))
             (nl-glsl--expr e)))
    (`(arith ,type ,op ,a ,b)
     (let ((x (nl-glsl--operands (list a b))))
       (nl-glsl--shallow
        (nl-glsl--componentwise (nl-glsl--base type) op (nl-glsl--size type)
                                (car x) (cadr x)))))
    (`(matmul ,_ ,a ,b)
     (let ((x (nl-glsl--operands (list a b))))
       (nl-glsl--shallow (nl-glsl--matmul (nl-glsl--ty a) (car x) (nl-glsl--ty b) (cadr x)))))
    (`(compare ,_ ,op ,a ,b)
     (let ((x (nl-glsl--operands (list a b))))
       (list (list (intern op) (car (car x)) (car (cadr x))))))
    (`(,(and kind (or 'equal 'nequal)) ,_ ,a ,b)
     (let* ((x (nl-glsl--operands (list a b)))
            (form (nl-glsl--equality (nl-glsl--ty a) (car x) (cadr x))))
       (list (if (eq kind 'equal) form (list 'not form)))))
    (`(,(and kind (or 'and 'or)) ,_ ,a ,b)
     (let ((x (car (nl-glsl--expr a)))
           (y (nl-glsl--capture (nl-glsl--expr b))))
       (if (null (cdr y))
           (list (list kind x (car (car y))))
         (let ((r (nl-glsl--temp x)))
           (nl-glsl--emit `(,(if (eq kind 'and) 'when 'unless) ,r
                            ,@(cdr y) ,(nl-glsl--set r (car (car y)))))
           (list r)))))
    (`(xor ,_ ,a ,b)
     (let ((x (nl-glsl--operands (list a b))))
       (list (list 'not (list 'eq (car (car x)) (car (cadr x)))))))
    (`(cond ,type ,c ,a ,b) (nl-glsl--cond-expr type c a b))
    (`(assign ,_ ,place ,e) (nl-glsl--assign-expr place e))
    (`(opassign ,type ,op ,place ,e ,linear) (nl-glsl--opassign type op place e linear))
    (`(,(and kind (or 'preinc 'postinc)) ,type ,place ,delta)
     (nl-glsl--increment-expr kind type place delta))
    (`(seq ,_ ,a ,b)
     (nl-glsl--expr a)
     (nl-glsl--expr b))
    (`(construct ,type ,args) (nl-glsl--construct-expr type args))
    (`(call ,_ ,fn ,args) (nl-glsl--inline fn args))
    (`(builtin ,type ,name ,args)
     (nl-glsl--builtin type name (mapcar (lambda (a) (nl-glsl--ty a)) args)
                       (nl-glsl--operands args)))))

(defun nl-glsl--index-expr (node type e i)
  "Compile NODE, the element of TYPE at index I of E."
  (let ((size (nl-glsl--size type))
        (address (nl-glsl--address node)))
    (cond
     (address (nl-glsl--load address type))
     ((eq (car i) 'const)
      (let ((start (* size (aref (nth 2 i) 0))))
        (cl-subseq (nl-glsl--expr e) start (+ start size))))
     (t
      ;; Not addressable: copy the whole value into a vector first.
      (let* ((forms (nl-glsl--expr e))
             (sym (nl-glsl--memory (length forms)))
             (n 0))
        (dolist (f forms)
          (nl-glsl--emit (list 'aset sym n f))
          (setq n (1+ n)))
        (let ((k (nl-glsl--clamped-index i (nl-glsl--count (nl-glsl--ty e))))
              (out nil))
          (unless (= size 1) (setq k (nl-glsl--temp (list '* k size))))
          (dotimes (j size)
            (push (list 'aref sym (nl-glsl--plus k j)) out))
          (nreverse out)))))))

(defun nl-glsl--cond-expr (type c a b)
  "Compile the conditional C ? A : B of TYPE."
  (let* ((test (car (nl-glsl--expr c)))
         (x (nl-glsl--capture (nl-glsl--expr a)))
         (y (nl-glsl--capture (nl-glsl--expr b)))
         (size (nl-glsl--size type)))
    (if (and (null (cdr x)) (null (cdr y)) (= size 1))
        (list (list 'if test (car (car x)) (car (car y))))
      (let ((test (if (= size 1) test (nl-glsl--atom test)))
            (slots nil))
        (dotimes (_ size) (push (nl-glsl--slot) slots))
        (setq slots (nreverse slots))
        (nl-glsl--emit
         `(if ,test
              (progn ,@(cdr x) ,@(cl-mapcar #'nl-glsl--set slots (car x)))
            ,@(cdr y) ,@(cl-mapcar #'nl-glsl--set slots (car y))))
        slots))))

(defun nl-glsl--mentions-p (form places)
  "Non-nil if FORM may read one of PLACES."
  (cond ((null form) nil)
        ((symbolp form) (and (memq form places) t))
        ((consp form)
         (if (and (eq (car form) 'aref) (not (memq (nth 1 form) '(nlg-u nlg-v nlg-in))))
             ;; A vector element: compare by vector.
             (or (cl-some (lambda (p) (and (consp p) (eq (nth 1 p) (nth 1 form)))) places)
                 (nl-glsl--mentions-p (nth 2 form) places))
           (cl-some (lambda (f) (nl-glsl--mentions-p f places)) (cdr form))))))

(defun nl-glsl--store-values (places values)
  "Emit the statements storing VALUES in PLACES."
  ;; A value must not read a place written before it.
  (let ((written nil) (safe t) (ps places) (vs values))
    (while (and ps safe)
      (when (and written (nl-glsl--mentions-p (car vs) written)) (setq safe nil))
      (push (car ps) written)
      (setq ps (cdr ps) vs (cdr vs)))
    (unless safe (setq values (nl-glsl--stabilize values))))
  (cl-mapc (lambda (p v) (nl-glsl--emit (nl-glsl--set p v))) places values))

(defun nl-glsl--assign-expr (place e)
  "Compile the assignment of E to PLACE."
  (let* ((places (nl-glsl--places place))
         (values (nl-glsl--expr e)))
    (nl-glsl--store-values places values)
    places))

(defun nl-glsl--opassign (type op place e linear)
  "Compile the compound assignment PLACE OP= E of TYPE; LINEAR for matrices."
  (let* ((places (nl-glsl--places place))
         (rhs (nl-glsl--capture (nl-glsl--expr e)))
         (old places)
         (new nil))
    (when (cdr rhs)
      (setq old (nl-glsl--stabilize old))
      (nl-glsl--splice (cdr rhs)))
    (setq new (if linear
                  (nl-glsl--matmul (nl-glsl--ty place) old (nl-glsl--ty e) (car rhs))
                (nl-glsl--componentwise (nl-glsl--base type) op (nl-glsl--size type)
                                        old (car rhs))))
    (nl-glsl--store-values places new)
    places))

(defun nl-glsl--increment-expr (kind type place delta)
  "Compile the increment by DELTA of PLACE of TYPE; KIND tells which value."
  (let* ((places (nl-glsl--places place))
         (base (nl-glsl--base type))
         (old (and (eq kind 'postinc) (mapcar #'nl-glsl--temp places)))
         (step (if (eq base 'float) (float delta) delta)))
    (cl-mapc (lambda (p)
               (nl-glsl--emit (nl-glsl--set p (nl-glsl--op base "+" p step))))
             places)
    (or old places)))

(defun nl-glsl--construct-expr (type args)
  "Compile the constructor of TYPE with ARGS."
  (let ((lists (nl-glsl--operands args)))
    (if (or (nl-glsl--struct-p type) (nl-glsl--array-p type))
        (apply #'append lists)
      (let ((base (nl-glsl--base type))
            (size (nl-glsl--size type))
            (first (nl-glsl--ty (car args))))
        (cond
         ;; One scalar fills a vector or the diagonal of a matrix.
         ((and (null (cdr args)) (nl-glsl--scalar-p first) (> size 1))
          (let ((v (nl-glsl--atom
                    (nl-glsl--convert first base (car (car lists))))))
            (if (not (nl-glsl--matrix-p type))
                (make-list size v)
              (let ((out nil))
                (dotimes (c (nl-glsl--cols type))
                  (dotimes (r (nl-glsl--rows type)) (push (if (= r c) v 0.0) out)))
                (nreverse out)))))
         ((and (null (cdr args)) (nl-glsl--matrix-p first) (nl-glsl--matrix-p type))
          (let ((from (vconcat (car lists)))
                (rows (nl-glsl--rows first))
                (cols (nl-glsl--cols first))
                (out nil))
            (dotimes (c (nl-glsl--cols type))
              (dotimes (r (nl-glsl--rows type))
                (push (if (and (< r rows) (< c cols)) (aref from (+ (* c rows) r))
                        (if (= r c) 1.0 0.0))
                      out)))
            (nreverse out)))
         (t
          (let ((out nil) (have 0))
            (cl-mapc (lambda (arg forms)
                       (let ((from (nl-glsl--base (nl-glsl--ty arg))))
                         (dolist (f forms)
                           (when (< have size)
                             (push (nl-glsl--convert from base f) out)
                             (setq have (1+ have))))))
                     args lists)
            (nl-glsl--shallow (nreverse out)))))))))

;;; Built-ins

(defconst nl-glsl--pi 3.141592653589793
  "Pi; a NeLisp without its editor image has no `float-pi'.")

(defconst nl-glsl--unary-forms
  `(("radians" . ,(lambda (x) `(* ,x ,(/ nl-glsl--pi 180.0))))
    ("degrees" . ,(lambda (x) `(* ,x ,(/ 180.0 nl-glsl--pi))))
    ("sin" . ,(lambda (x) `(sin ,x)))
    ("cos" . ,(lambda (x) `(cos ,x)))
    ("tan" . ,(lambda (x) `(tan ,x)))
    ("asin" . ,(lambda (x) `(asin ,x)))
    ("acos" . ,(lambda (x) `(acos ,x)))
    ("atan" . ,(lambda (x) `(atan ,x)))
    ("exp" . ,(lambda (x) `(exp ,x)))
    ("log" . ,(lambda (x) `(log ,x)))
    ("exp2" . ,(lambda (x) `(expt 2.0 ,x)))
    ("log2" . ,(lambda (x) `(/ (log ,x) ,(log 2.0))))
    ("sqrt" . ,(lambda (x) `(sqrt ,x)))
    ("inversesqrt" . ,(lambda (x) `(/ 1.0 (sqrt ,x))))
    ("floor" . ,(lambda (x) `(ffloor ,x)))
    ("ceil" . ,(lambda (x) `(fceiling ,x)))
    ("trunc" . ,(lambda (x) `(ftruncate ,x)))
    ("round" . ,(lambda (x) `(fround ,x)))
    ("roundEven" . ,(lambda (x) `(fround ,x)))
    ("fract" . ,(lambda (x) `(- ,x (ffloor ,x))))
    ("sinh" . ,(lambda (x) `(* 0.5 (- (exp ,x) (exp (- ,x))))))
    ("cosh" . ,(lambda (x) `(* 0.5 (+ (exp ,x) (exp (- ,x))))))
    ("tanh" . ,(lambda (x) `(cond ((> ,x 20.0) 1.0) ((< ,x -20.0) -1.0)
                                  (t (/ (- (exp ,x) (exp (- ,x))) (+ (exp ,x) (exp (- ,x))))))))
    ("asinh" . ,(lambda (x) `(if (< ,x 0.0)
                                 (- (log (- (sqrt (+ (* ,x ,x) 1.0)) ,x)))
                               (log (+ ,x (sqrt (+ (* ,x ,x) 1.0)))))))
    ("acosh" . ,(lambda (x) `(log (+ ,x (sqrt (- (* ,x ,x) 1.0))))))
    ("atanh" . ,(lambda (x) `(* 0.5 (log (/ (+ 1.0 ,x) (- 1.0 ,x)))))))
  "Forms of the built-ins of one float argument.")

(defun nl-glsl--dot (a b)
  "Return the dot product of the forms A and B."
  (nl-glsl--sum (cl-mapcar (lambda (x y) (list '* x y)) a b)))

(defun nl-glsl--builtin (type name types args)
  "Compile the built-in NAME of TYPE; TYPES and ARGS describe its arguments."
  (if (string-prefix-p "tex" name)
      (if (and (memq (car types) '(sampler2D samplerCube))
               (not (member name '("texelFetch" "textureSize" "textureGrad"))))
          (nl-glsl--texture name types args)
        (nl-glsl--sample-other name types args))
    (let* ((n (nl-glsl--size type))
           (args (mapcar #'nl-glsl--atoms args))
           (a (nth 0 args))
           (b (nth 1 args))
           (c (nth 2 args))
           (base (nl-glsl--base (car types)))
           (full (lambda (x) (if (and x (null (cdr x)) (> n 1)) (make-list n (car x)) x)))
           (lo (lambda (x y) `(if (< ,y ,x) ,y ,x)))
           (hi (lambda (x y) `(if (< ,x ,y) ,y ,x)))
           (unary (and (null (cdr args)) (cdr (assoc name nl-glsl--unary-forms)))))
      (nl-glsl--shallow
       (cond
        (unary (mapcar unary a))
        (t
         (pcase name
           ("atan" (cl-mapcar (lambda (y x) `(atan ,y ,x)) a b))
           ("pow" (cl-mapcar (lambda (x y) `(expt ,x ,y)) a b))
           ("abs" (mapcar (lambda (x) (nl-glsl--wrap base `(abs ,x))) a))
           ("sign" (let ((z (nl-glsl--zero base))
                         (one (if (eq base 'float) 1.0 1)))
                     (mapcar (lambda (x) `(cond ((> ,x ,z) ,one) ((< ,x ,z) ,(- one)) (t ,z))) a)))
           ("mod" (cl-mapcar (lambda (x y) `(- ,x (* ,y (ffloor (/ ,x ,y))))) a (funcall full b)))
           ("min" (cl-mapcar lo a (funcall full b)))
           ("max" (cl-mapcar hi a (funcall full b)))
           ("clamp" (cl-mapcar lo (nl-glsl--atoms (cl-mapcar hi a (funcall full b)))
                               (funcall full c)))
           ("mix" (if (eq (nl-glsl--base (nth 2 types)) 'bool)
                      (cl-mapcar (lambda (x y s) `(if ,s ,y ,x)) a b c)
                    (cl-mapcar (lambda (x y s) `(+ (* ,x (- 1.0 ,s)) (* ,y ,s)))
                               a b (funcall full c))))
           ("step" (cl-mapcar (lambda (e x) `(if (< ,x ,e) 0.0 1.0)) (funcall full a) b))
           ("smoothstep"
            (cl-mapcar (lambda (e0 e1 x)
                         (let ((s (nl-glsl--temp `(/ (- ,x ,e0) (- ,e1 ,e0)))))
                           (nl-glsl--emit `(if (< ,s 0.0) ,(nl-glsl--set s 0.0)
                                             (if (> ,s 1.0) ,(nl-glsl--set s 1.0))))
                           `(* ,s ,s (- 3.0 (* 2.0 ,s)))))
                       (funcall full a) (funcall full b) c))
           ("length" (list (if (cdr a) `(sqrt ,(nl-glsl--dot a a)) `(abs ,(car a)))))
           ("distance" (let ((d (nl-glsl--atoms (cl-mapcar (lambda (x y) `(- ,x ,y)) a b))))
                         (list (if (cdr d) `(sqrt ,(nl-glsl--dot d d)) `(abs ,(car d))))))
           ("dot" (list (nl-glsl--dot a b)))
           ("cross" (pcase-let ((`(,x ,y ,z) a) (`(,u ,v ,w) b))
                      (list `(- (* ,y ,w) (* ,v ,z))
                            `(- (* ,z ,u) (* ,w ,x))
                            `(- (* ,x ,v) (* ,u ,y)))))
           ("normalize" (let ((len (nl-glsl--temp (if (cdr a) `(sqrt ,(nl-glsl--dot a a))
                                                    `(abs ,(car a))))))
                          (mapcar (lambda (x) `(/ ,x ,len)) a)))
           ("faceforward" (let ((d (nl-glsl--temp (nl-glsl--dot c b))))
                            (mapcar (lambda (x) `(if (< ,d 0.0) ,x (- ,x))) a)))
           ("reflect" (let ((d (nl-glsl--temp `(* 2.0 ,(nl-glsl--dot b a)))))
                        (cl-mapcar (lambda (i m) `(- ,i (* ,d ,m))) a b)))
           ("refract"
            (let* ((eta (car c))
                   (d (nl-glsl--temp (nl-glsl--dot b a)))
                   (k (nl-glsl--temp `(- 1.0 (* ,eta ,eta (- 1.0 (* ,d ,d))))))
                   (s (nl-glsl--temp `(if (< ,k 0.0) 0.0 (+ (* ,eta ,d) (sqrt ,k))))))
              (cl-mapcar (lambda (i m) `(if (< ,k 0.0) 0.0 (- (* ,eta ,i) (* ,s ,m)))) a b)))
           ("matrixCompMult" (cl-mapcar (lambda (x y) `(* ,x ,y)) a b))
           ("transpose" (let ((rows (nl-glsl--rows (car types)))
                              (cols (nl-glsl--cols (car types)))
                              (v (vconcat a)) (out nil))
                          (dotimes (col rows)
                            (dotimes (row cols) (push (aref v (+ (* row rows) col)) out)))
                          (nreverse out)))
           ("outerProduct" (let ((c (nl-glsl--atoms a)) (r (nl-glsl--atoms b)) (out nil))
                             (dolist (y r)
                               (dolist (x c) (push `(* ,x ,y) out)))
                             (nreverse out)))
           ("determinant" (let ((n (nl-glsl--cols (car types)))
                                (v (vconcat (nl-glsl--atoms a))))
                            (list (nl-glsl--temp
                                   (nl-glsl--det v n (number-sequence 0 (1- n))
                                                 (number-sequence 0 (1- n)))))))
           ("inverse" (nl-glsl--inverse (vconcat (nl-glsl--atoms a)) (nl-glsl--cols (car types))))
           ("isnan" (mapcar (lambda (x) `(/= ,x ,x)) (nl-glsl--atoms a)))
           ("isinf" (mapcar (lambda (x) `(and (= ,x ,x) (not (= (- ,x ,x) 0.0))))
                            (nl-glsl--atoms a)))
           ("floatBitsToInt" (mapcar (lambda (x)
                                       (nl-glsl--wrap 'int `(nl-glsl--float-bits ,x)))
                                     a))
           ("floatBitsToUint" (mapcar (lambda (x) `(nl-glsl--float-bits ,x)) a))
           ((or "intBitsToFloat" "uintBitsToFloat")
            (mapcar (lambda (x) `(nl-glsl--bits-float ,x)) a))
           ("lessThan" (cl-mapcar (lambda (x y) `(< ,x ,y)) a b))
           ("lessThanEqual" (cl-mapcar (lambda (x y) `(<= ,x ,y)) a b))
           ("greaterThan" (cl-mapcar (lambda (x y) `(> ,x ,y)) a b))
           ("greaterThanEqual" (cl-mapcar (lambda (x y) `(>= ,x ,y)) a b))
           ((or "equal" "notEqual")
            (let ((eq (if (eq base 'bool) 'eq '=)))
              (cl-mapcar (lambda (x y)
                           (let ((f (list eq x y)))
                             (if (string= name "equal") f (list 'not f))))
                         a b)))
           ("any" (list (cons 'or a)))
           ("all" (list (cons 'and a)))
           ("not" (mapcar (lambda (x) `(not ,x)) a))
           ((or "dFdx" "dFdy" "fwidth")
            (mapcar (lambda (x)
                      (let ((site nl-glsl--sites))
                        (setq nl-glsl--sites (1+ site))
                        (pcase name
                          ("dFdx" `(funcall nlg-deriv ,site 0 ,x))
                          ("dFdy" `(funcall nlg-deriv ,site 1 ,x))
                          (_ `(+ (abs (funcall nlg-deriv ,site 0 ,x))
                                 (abs (funcall nlg-deriv ,site 1 ,x)))))))
                    a))
           (_ (nl-glsl--fail 0 "'%s' : built-in not implemented" name)))))))))

(defun nl-glsl--det (v n rows cols)
  "Return the form of the determinant of the ROWS and COLS of V, N rows high."
  (if (null (cdr rows))
      (aref v (+ (* (car cols) n) (car rows)))
    (let ((terms nil) (sign t))
      (dolist (c cols)
        (let ((term (list '* (aref v (+ (* c n) (car rows)))
                          (nl-glsl--det v n (cdr rows) (remq c cols)))))
          (push (if sign term (list '- term)) terms)
          (setq sign (not sign))))
      (cons '+ (nreverse terms)))))

(defun nl-glsl--inverse (v n)
  "Return the forms of the inverse of the N by N matrix V, column major."
  (let* ((all (number-sequence 0 (1- n)))
         (d (nl-glsl--temp (nl-glsl--det v n all all)))
         (out nil))
    ;; Column C, row R of the inverse is the cofactor of row C, column R.
    (dotimes (c n)
      (dotimes (r n)
        (let ((minor (if (= n 1) 1.0
                       (nl-glsl--det v n (remq c (copy-sequence all))
                                     (remq r (copy-sequence all))))))
          (push (nl-glsl--temp
                 (list '/ (if (= (% (+ r c) 2) 0) minor (list '- minor)) d))
                out))))
    (nreverse out)))

(defun nl-glsl--sample-other (name types args)
  "Compile the texture function NAME the two simple samplers cannot do.
The hook is called as (FUNCTION SAMPLER UNIT X Y Z W LOD OUT)."
  (let* ((sampler (car types))
         (unit (nl-glsl--atom (car (nth 0 args))))
         (function (cond ((string= name "texelFetch") 'fetch)
                         ((string= name "textureSize") 'size)
                         ((string= name "textureGrad") 'grad)
                         ((string-match-p "Lod" name) 'lod)
                         (t 'texture)))
         (coord (and (not (eq function 'size)) (nl-glsl--atoms (nth 1 args))))
         (lod (cond ((eq function 'size) (car (nth 1 args)))
                    ((eq function 'grad) 0.0)
                    ((nth 2 args) (car (nth 2 args)))
                    (t 0.0)))
         (out nil)
         (count (cond ((eq function 'size)
                       (if (memq sampler '(sampler3D isampler3D usampler3D sampler2DArray
                                                      isampler2DArray usampler2DArray
                                                      sampler2DArrayShadow))
                           3 2))
                      ((memq sampler '(sampler2DShadow samplerCubeShadow sampler2DArrayShadow)) 1)
                      (t 4))))
    (when (string-match-p "Proj" name)
      (let ((q (car (last coord)))
            (n (cond ((memq sampler '(sampler3D isampler3D usampler3D sampler2DShadow)) 3)
                     (t 2))))
        (setq coord (cl-loop for k below n collect `(/ ,(nth k coord) ,q)))))
    (when (eq function 'grad)
      (let ((dx (nth 2 args)) (dy (nth 3 args)))
        (dotimes (k 3)
          (nl-glsl--emit `(aset nlg-texel ,k ,(or (nth k dx) 0.0)))
          (nl-glsl--emit `(aset nlg-texel ,(+ 3 k) ,(or (nth k dy) 0.0))))))
    (nl-glsl--emit
     `(funcall nlg-ext ',function ',sampler ,unit
               ,(or (nth 0 coord) 0) ,(or (nth 1 coord) 0) ,(or (nth 2 coord) 0)
               ,(or (nth 3 coord) 0) ,lod nlg-texel))
    (dotimes (i count)
      (push (nl-glsl--temp `(aref nlg-texel ,i)) out))
    (nreverse out)))

(defun nl-glsl--texture (name types args)
  "Compile the texture function NAME with arguments ARGS of TYPES."
  (let* ((cube (eq (car types) 'samplerCube))
         (unit (nl-glsl--atom (car (nth 0 args))))
         (coord (nth 1 args))
         (lod (if (nth 2 args) (car (nth 2 args)) 0.0))
         (out nil))
    (when (string-match-p "Proj" name)
      (let ((q (nl-glsl--atom (car (last coord)))))
        (setq coord (list `(/ ,(nth 0 coord) ,q) `(/ ,(nth 1 coord) ,q)))))
    (nl-glsl--emit
     (if cube
         `(funcall nlg-cube ,unit ,(nth 0 coord) ,(nth 1 coord) ,(nth 2 coord) ,lod nlg-texel)
       `(funcall nlg-tex ,unit ,(nth 0 coord) ,(nth 1 coord) ,lod nlg-texel)))
    (dotimes (i 4)
      (push (nl-glsl--temp `(aref nlg-texel ,i)) out))
    (nreverse out)))

;;; Calls

(defun nl-glsl--early-return-p (body)
  "Non-nil if the block BODY returns anywhere but in its last statement."
  (let ((stmts (cdr body)) (found nil))
    (while (and stmts (not found))
      (let ((s (car stmts)))
        (setq found (if (and (null (cdr stmts)) (eq (car s) 'return))
                        nil
                      (nl-glsl--has-return-p s))
              stmts (cdr stmts))))
    found))

(defun nl-glsl--has-return-p (s)
  "Non-nil if the statement S contains a return."
  (pcase s
    (`(return . ,_) t)
    (`(,(or 'block 'splice) . ,stmts) (cl-some #'nl-glsl--has-return-p stmts))
    (`(if ,_ ,a ,b) (or (nl-glsl--has-return-p a) (and b (nl-glsl--has-return-p b))))
    (`(loop ,_ ,_ ,body ,_) (nl-glsl--has-return-p body))))

(defun nl-glsl--inline (fn args)
  "Compile a call of FN with the argument expressions ARGS, inlined."
  (let ((values nil) (targets nil))
    ;; Evaluate the arguments in order.
    (cl-loop for p in (nl-glsl-function-params fn)
             for a in args
             do (let* ((out (memq (nl-glsl-var-mode p) '(out inout)))
                       (r (nl-glsl--capture
                           (if out
                               (nl-glsl--places a)
                             (nl-glsl--expr a)))))
                  (when (cdr r)
                    (setq values (mapcar (lambda (v) (and v (nl-glsl--stabilize v))) values))
                    (nl-glsl--splice (cdr r)))
                  (push (if out (car r) nil) targets)
                  (push (cond ((not out) (car r))
                              ((eq (nl-glsl-var-mode p) 'inout) (car r)))
                        values)))
    (setq values (nreverse values) targets (nreverse targets))
    ;; Bind the parameters.
    (cl-loop for p in (nl-glsl-function-params fn)
             for v in values
             do (if (and (eq (nl-glsl-var-mode p) 'in)
                         (not (nl-glsl-var-written p))
                         (not (gethash p nl-glsl--indexed))
                         (<= (length v) 24))
                    (puthash p (cons 'forms (nl-glsl--stabilize v)) nl-glsl--store)
                  (let ((s (nl-glsl--new-storage p)))
                    (ignore s)
                    (let ((places (nl-glsl--places (list 'var (nl-glsl-var-type p) p))))
                      (cl-mapc (lambda (place value) (nl-glsl--emit (nl-glsl--set place value)))
                               places
                               (or v (mapcar #'nl-glsl--zero
                                             (nl-glsl--leaves (nl-glsl-var-type p)))))))))
    (let* ((body (nl-glsl-function-body fn))
           (result (mapcar (lambda (kind) (nl-glsl--temp (nl-glsl--zero kind)))
                           (nl-glsl--leaves (nl-glsl-function-return fn))))
           (flag (and (nl-glsl--early-return-p body) (nl-glsl--temp nil))))
      (let ((nl-glsl--ret (cons flag result))
            (nl-glsl--jumps nil)
            (outer nl-glsl--flags)
            (mark nl-glsl--sp))
        (let ((nl-glsl--flags nil))
          (nl-glsl--sequence (cdr body))
          (setq outer (cl-union outer (remq flag nl-glsl--flags))))
        (setq nl-glsl--sp mark)
        (setq nl-glsl--flags outer))
      (cl-loop for p in (nl-glsl-function-params fn)
               for target in targets
               when target
               do (nl-glsl--store-values
                   target (nl-glsl--expr (list 'var (nl-glsl-var-type p) p))))
      result)))

;;; Statements

(defun nl-glsl--sequence (stmts)
  "Compile STMTS, guarding those that follow a possible jump."
  (while stmts
    (let ((mine nil))
      (let ((nl-glsl--flags nil))
        (nl-glsl--statement (car stmts))
        (setq mine nl-glsl--flags))
      (setq stmts (cdr stmts)
            nl-glsl--flags (cl-union nl-glsl--flags mine :test #'equal))
      (when (and mine stmts)
        (let ((rest (cdr (nl-glsl--capture (nl-glsl--sequence stmts)))))
          (nl-glsl--emit `(if (not ,(nl-glsl--any mine)) (progn ,@rest))))
        (setq stmts nil)))))



(defun nl-glsl--any (flags)
  "Return the form testing whether one of FLAGS is set."
  (if (cdr flags) (cons 'or flags) (car flags)))

(defun nl-glsl--declare-var (var init)
  "Allocate VAR and give it the value of INIT, or zero."
  (nl-glsl--new-storage var)
  (let* ((mark nl-glsl--sp)
         (leaves (nl-glsl--leaves (nl-glsl-var-type var)))
         (storage (gethash var nl-glsl--store)))
    (if (and (not init) (eq (car storage) 'mem) (> (length leaves) 24)
             (cl-every (lambda (k) (eq k (car leaves))) leaves))
        ;; A large array of one kind is cleared in one statement.
        (nl-glsl--emit (list 'fillarray (nth 1 storage) (nl-glsl--zero (car leaves))))
      (let ((values (if init (nl-glsl--expr init) (mapcar #'nl-glsl--zero leaves))))
        (cl-mapc (lambda (p v) (nl-glsl--emit (nl-glsl--set p v)))
                 (nl-glsl--places (list 'var (nl-glsl-var-type var) var))
                 values)))
    (setq nl-glsl--sp mark)))

(defun nl-glsl--statement (s)
  "Compile the statement S, releasing its temporary slots."
  (if (eq (car s) 'decl)
      (nl-glsl--statement-1 s)
    (if (eq (car s) 'splice)
        (dolist (x (cdr s)) (nl-glsl--statement x))
      (let ((mark nl-glsl--sp))
        (nl-glsl--statement-1 s)
        (setq nl-glsl--sp mark)))))

(defun nl-glsl--block (s)
  "Compile the statement S and return its statements as one list."
  (cdr (nl-glsl--capture (nl-glsl--statement s))))

(defun nl-glsl--flag (flag)
  "Set FLAG and record that the statement may set it."
  (nl-glsl--emit (nl-glsl--set flag t))
  (cl-pushnew flag nl-glsl--flags :test #'equal))

(defun nl-glsl--statement-1 (s)
  "Compile the statement S."
  (pcase s
    (`(block . ,stmts) (nl-glsl--sequence stmts))
    (`(splice . ,stmts) (nl-glsl--sequence stmts))
    (`(expr ,e) (nl-glsl--expr e))
    (`(decl ,var ,init) (nl-glsl--declare-var var init))
    (`(if ,c ,a ,b)
     (let* ((test (car (nl-glsl--expr c)))
            (x (nl-glsl--block a))
            (y (and b (nl-glsl--block b))))
       (nl-glsl--emit `(if ,test (progn ,@x) ,@y))))
    (`(loop ,test ,step ,body ,first) (nl-glsl--loop test step body first))
    (`(return ,value)
     (when value
       (nl-glsl--store-values (cdr nl-glsl--ret) (nl-glsl--expr value)))
     (when (car nl-glsl--ret) (nl-glsl--flag (car nl-glsl--ret))))
    (`(break) (nl-glsl--flag (car nl-glsl--jumps)))
    (`(continue) (nl-glsl--flag (cdr nl-glsl--jumps)))
    (`(discard) (nl-glsl--flag 'nlg-discard))))

(defun nl-glsl--loop (test step body first)
  "Compile a loop with TEST, STEP and BODY; FIRST tests before the first pass."
  (let* ((brk (nl-glsl--slot))
         (cnt (nl-glsl--slot))
         (nl-glsl--jumps (cons brk cnt))
         (outer nl-glsl--flags)
         (inner nil)
         code condition next)
    (nl-glsl--emit (nl-glsl--set brk nil))
    (nl-glsl--emit (nl-glsl--set cnt nil))
    (let ((nl-glsl--flags nil))
      (setq code (nl-glsl--block body))
      (setq condition (nl-glsl--capture (car (nl-glsl--expr test))))
      (setq next (cdr (nl-glsl--capture (and step (nl-glsl--expr step)))))
      (setq inner nl-glsl--flags))
    (let* ((stops (cl-remove cnt inner :test #'equal))
           (guard (and stops `((not ,(nl-glsl--any stops)))))
           (tail `(,@(and (member cnt inner) (list (nl-glsl--set cnt nil)))
                   (if (< ,nl-glsl--loop-limit (setq nlg-loop (1+ nlg-loop)))
                       (nl-glsl--loop-overflow))))
           (again `(and ,@guard (progn ,@(cdr condition) ,(car condition)))))
      (nl-glsl--emit
       (if first
           `(while ,again
              ,@code
              ,@tail
              ,@(if (and next stops) `((if (not ,(nl-glsl--any stops)) (progn ,@next))) next))
         `(while (progn ,@code ,@tail ,again))))
      (setq nl-glsl--flags
            (cl-union outer (cl-remove brk stops :test #'equal) :test #'equal)))))


(defun nl-glsl--loop-overflow ()
  "Signal that a shader looped too long."
  (nl-glsl--fail 0 "'' : loop limit exceeded"))

;;; Analysis

(defun nl-glsl--root (node)
  "Return the variable an access chain NODE starts from, or nil."
  (pcase node
    (`(var ,_ ,var) var)
    (`(,(or 'swizzle 'member 'index) ,_ ,e . ,_) (nl-glsl--root e))))

(defun nl-glsl--find-indexed (node table)
  "Put into TABLE the variables that NODE indexes by a variable."
  (when (consp node)
    (pcase node
      (`(index ,_ ,e ,i)
       (unless (eq (car i) 'const)
         (let ((var (nl-glsl--root e)))
           (when var (puthash var t table))))))
    (while (consp node)
      (nl-glsl--find-indexed (car node) table)
      (setq node (cdr node)))))

;;; Constants

(defun nl-glsl--bindings ()
  "Return the `let' bindings of the slots and vectors used."
  (let ((out nil))
    (dotimes (i (min nl-glsl--high nl-glsl--max-locals))
      (push (list (nl-glsl--slot-form i) 0) out))
    (when (> nl-glsl--high nl-glsl--max-locals)
      (push `(nlg-spill (make-vector ,(- nl-glsl--high nl-glsl--max-locals) 0)) out))
    (dolist (m nl-glsl--mems)
      (push `(,(car m) (make-vector ,(cdr m) 0)) out))
    out))

(defun nl-glsl--eval-constant (node)
  "Return the vector of scalars of the constant expression NODE."
  (let ((nl-glsl--code nil) (nl-glsl--forms 0) (nl-glsl--sp 0) (nl-glsl--high 0)
        (nl-glsl--mems nil) (nl-glsl--memory 0)
        (nl-glsl--store (make-hash-table :test 'eq))
        (nl-glsl--indexed (make-hash-table :test 'eq))
        (nl-glsl--flags nil))
    (let ((forms (nl-glsl--expr node)))
      (eval `(let ,(nl-glsl--bindings) ,@(nreverse nl-glsl--code) (vector ,@forms)) t))))

;;; Whole functions

(defun nl-glsl--global-storage (var plan)
  "Set up the global VAR according to PLAN, emitting its initial value."
  (let ((type (nl-glsl-var-type var))
        (name (nl-glsl-var-name var))
        (place nil))
    (pcase (nl-glsl-var-storage var)
      ('uniform
       (puthash var (list 'extern 'nlg-u
                          (if (nl-glsl-var-block var)
                              (cdr (assq var (plist-get plan :block-vars)))
                            (cdr (assoc name (plist-get plan :uniforms)))))
                nl-glsl--store))
      ('builtin-in
       (puthash var (list 'extern 'nlg-in (pcase name
                                            ("gl_FragCoord" 0) ("gl_FrontFacing" 4)
                                            ("gl_VertexID" (plist-get plan :vertex-id))
                                            ("gl_InstanceID" (1+ (plist-get plan :vertex-id)))
                                            (_ 5)))
                nl-glsl--store))
      ((and 'varying (guard (eq (plist-get plan :stage) 'fragment)))
       (puthash var (list 'extern 'nlg-v (cdr (assoc name (plist-get plan :varyings))))
                nl-glsl--store))
      (storage
       (nl-glsl--new-storage var)
       (setq place (nl-glsl--places (list 'var type var)))
       (if (eq storage 'attribute)
           (let ((location (cdr (assoc name (plist-get plan :attributes))))
                 (rows (nl-glsl--rows type))
                 (kind (nl-glsl--base type))
                 (k 0))
             (dolist (p place)
               (nl-glsl--emit
                (nl-glsl--set p (nl-glsl--extern
                                 'nlg-in (+ (* 4 (+ location (/ k rows))) (% k rows)) kind)))
               (setq k (1+ k))))
         (let ((init (cdr (assq var (plist-get plan :inits)))))
           (cl-mapc (lambda (p v) (nl-glsl--emit (nl-glsl--set p v)))
                    place
                    (if init (append init nil)
                      (mapcar #'nl-glsl--zero (nl-glsl--leaves type))))))))))

(defun nl-glsl--write-output (var vector offset)
  "Emit the statements copying the float global VAR to VECTOR at OFFSET."
  (let ((k 0))
    (dolist (form (nl-glsl--expr (list 'var (nl-glsl-var-type var) var)))
      (nl-glsl--emit
       (list 'aset vector (+ offset k)
             (nl-glsl--convert (nth k (nl-glsl--leaves (nl-glsl-var-type var))) 'float form)))
      (setq k (1+ k)))))

(defun nl-glsl--walk-bodies (main function)
  "Call FUNCTION on the body of MAIN and of every function it reaches."
  (let ((seen (list main))
        (todo (list main)))
    (while todo
      (let ((f (pop todo)))
        (funcall function (nl-glsl-function-body f))
        (dolist (c (nl-glsl-function-calls f))
          (unless (memq c seen)
            (push c seen)
            (push c todo)))))))

(defun nl-glsl--generate-form (shader plan loop-limit)
  "Return the Lisp form of SHADER laid out by PLAN.
The form is a function of the sampler, cube sampler and derivative
functions, which returns the function of one invocation."
  (let* ((nl-glsl--code nil) (nl-glsl--forms 0) (nl-glsl--sp 0) (nl-glsl--high 0)
         (nl-glsl--mems nil) (nl-glsl--memory 0)
         (nl-glsl--store (make-hash-table :test 'eq))
         (nl-glsl--indexed (make-hash-table :test 'eq))
         (nl-glsl--flags nil) (nl-glsl--ret nil) (nl-glsl--jumps nil)
         (nl-glsl--sites 0) (nl-glsl--loop-limit loop-limit)
         (stage (nl-glsl-shader-stage shader))
         (main (nl-glsl-shader-main shader))
         (used (make-hash-table :test 'eq)))
    (nl-glsl--walk-bodies main (lambda (body) (nl-glsl--find-indexed body nl-glsl--indexed)))
    (nl-glsl--walk-bodies main (lambda (body) (nl-glsl--find-used body used)))
    (setq plan (append plan (list :stage stage :inits (nl-glsl-shader-inits shader))))
    (dolist (var (nl-glsl-shader-globals shader))
      (when (or (gethash var used)
                (memq (nl-glsl-var-storage var) '(builtin-out output))
                (and (eq (nl-glsl-var-storage var) 'varying) (eq stage 'vertex)))
        (nl-glsl--global-storage var plan)))
    ;; main
    (let* ((body (nl-glsl-function-body main))
           (flag (and (nl-glsl--early-return-p body) (nl-glsl--temp nil)))
           (nl-glsl--ret (cons flag nil)))
      (nl-glsl--sequence (cdr body)))
    ;; outputs
    (dolist (var (nl-glsl-shader-globals shader))
      (let ((name (nl-glsl-var-name var)))
        (pcase (nl-glsl-var-storage var)
          ('builtin-out
           (cond ((string= name "gl_Position") (nl-glsl--write-output var 'nlg-out 0))
                 ((string= name "gl_FragDepth")
                  (when (and (nl-glsl-var-written var) (gethash var nl-glsl--store))
                    (nl-glsl--write-output var 'nlg-out nl-glsl--depth-offset)))
                 ((string= name "gl_PointSize") (nl-glsl--write-output var 'nlg-out 4))
                 ((or (nl-glsl-var-written var)
                      (and (string= name "gl_FragColor")
                           (not (cl-some (lambda (v) (and (equal (nl-glsl-var-name v) "gl_FragData")
                                                          (nl-glsl-var-written v)))
                                         (nl-glsl-shader-globals shader)))))
                  (when (gethash var nl-glsl--store)
                    (nl-glsl--write-output var 'nlg-out 0)))))
          ('output
           (let ((at (* 4 (cdr (assoc name (plist-get plan :outputs)))))
                 (type (nl-glsl-var-type var)))
             (if (not (nl-glsl--array-p type))
                 (nl-glsl--write-output var 'nlg-out at)
               ;; Each element of an output array has a location.
               (let ((forms (nl-glsl--expr (list 'var type var)))
                     (size (nl-glsl--size (nth 1 type)))
                     (kind (nl-glsl--base (nth 1 type)))
                     (k 0))
                 (dolist (form forms)
                   (nl-glsl--emit
                    (list 'aset 'nlg-out (+ at (* 4 (/ k size)) (% k size))
                          (nl-glsl--convert kind 'float form)))
                   (setq k (1+ k)))))))
          ('varying
           (when (eq stage 'vertex)
             (let ((entry (assoc name (plist-get plan :varyings))))
               (when entry (nl-glsl--write-output var 'nlg-v (cdr entry)))))))))
    (let ((locals nil))
      (dotimes (i (min nl-glsl--high nl-glsl--max-locals))
        (push (list (nl-glsl--slot-form i) 0) locals))
      `(,(max 0 (- nl-glsl--high nl-glsl--max-locals))
        ,(mapcar #'cdr (reverse nl-glsl--mems))
        . (lambda (nlg-spill nlg-texel nlg-tex nlg-cube nlg-deriv nlg-ext
                             ,@(mapcar #'car (reverse nl-glsl--mems)))
         (lambda (nlg-in nlg-u nlg-v nlg-out)
           (let (,@(nreverse locals) (nlg-loop 0) (nlg-discard nil))
             ,@(nreverse nl-glsl--code)
             (not nlg-discard))))))))

(defun nl-glsl--find-used (node table)
  "Put into TABLE the variables that NODE mentions."
  (cond ((nl-glsl-var-p node) (puthash node t table))
        ((consp node)
         (while (consp node)
           (nl-glsl--find-used (car node) table)
           (setq node (cdr node))))))

(defun nl-glsl--generate (shader plan hooks loop-limit)
  "Compile SHADER laid out by PLAN into a function.
HOOKS is (SAMPLER CUBE-SAMPLER DERIVATIVE); LOOP-LIMIT bounds the loop
iterations of one invocation."
  (let ((max-lisp-eval-depth (max max-lisp-eval-depth 20000)))
    (pcase-let* ((`(,spill ,sizes . ,form)
                  (nl-glsl--generate-form shader plan loop-limit))
                 (lexical-binding t)
                 (byte-compile-warnings nil)
                 (outer (condition-case nil
                            (byte-compile form)
                          (error (eval form t)))))
      (apply outer (make-vector spill 0) (make-vector 8 0.0)
             (nth 0 hooks) (nth 1 hooks) (nth 2 hooks) (nth 3 hooks)
             (mapcar (lambda (n) (make-vector n 0)) sizes)))))

(provide 'nl-glsl-lisp)
;;; nl-glsl-lisp.el ends here
