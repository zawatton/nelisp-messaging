;;; nl-js.el --- a JavaScript engine in Emacs Lisp -*- lexical-binding: t; -*-

;; Version: 0.2.0

;;; Commentary:

;; See the package README.  A realm holds the globals of one JavaScript
;; world.  Source text is compiled to Lisp and byte-compiled.  Scripts see
;; only the objects the caller defines; there is no access to Lisp, files,
;; processes or the network.

;;; Code:

(require 'nl-js-gen)
(require 'nl-js-flat)
(require 'nl-js-cache)
(require 'nl-js-lib)
(require 'nl-js-lib2)
(require 'nl-js-lib3)
(require 'nl-js-async)
(require 'nl-js-regexp)
(require 'nl-js-typed)
(require 'nl-js-early)
(require 'nl-js-intl)
(require 'nl-js-reflect)
(require 'nl-js-unit)

(defvar nl-js-byte-compile (not (boundp 'nelisp-version))
  "Byte-compile generated code.
Off on NeLisp, whose compiler takes longer than most programs run.")

(defvar nl-js-function-constructor t
  "Whether scripts may make functions from strings.
This covers `Function' and the constructors of generator and async
functions.  A realm can also forbid it with the option
:function-constructor nil.")

(defvar nl-js-compile-engine t
  "Byte-compile the engine itself when the first realm is made.
Needs `nl-js-byte-compile'.  Engine files loaded compiled are left alone.
On NeLisp this takes about 15 seconds; with it long programs run up to
four times as fast.")

(defconst nl-js--realm-vars
  '(nl-js--object-proto nl-js--function-proto nl-js--array-proto nl-js--string-proto
    nl-js--number-proto nl-js--boolean-proto nl-js--symbol-proto nl-js--iterator-proto
    nl-js--global nl-js--error-protos nl-js--error-ctors nl-js--global-cells
    nl-js--array-values nl-js--microtasks nl-js--generator-proto nl-js--async-generator-proto
    nl-js--promise-proto nl-js--regexp-proto nl-js--buffer-proto nl-js--typed-protos nl-js--clock
    nl-js--function-kinds nl-js--eval-forbidden nl-js--named-globals)
  "Variables holding the state of a realm.")

(cl-defstruct (nl-js-realm (:constructor nl-js--realm-new))
  values                                ; values of `nl-js--realm-vars'
  timers                                ; list of [ID DUE INTERVAL FN ARGS]
  frames                                ; list of (ID . FN), oldest first
  (next-id 0)
  (time 0.0)                            ; milliseconds, set by the host
  step-limit
  time-limit
  max-depth
  modules                               ; alist SPECIFIER . namespace
  loader
  resolver)                             ; function (SPECIFIER URL) or nil

(defvar nl-js--running nil "Non-nil inside a realm.")

(defun nl-js--call-in (realm fn)
  "Call FN with the state of REALM current."
  (if (eq nl-js--realm realm) (funcall fn)
    (let* ((nl-js--realm realm)
           (nl-js--depth 0)
           (nl-js--max-depth (or (nl-js-realm-max-depth realm) 1500))
           (nl-js--new-target :undefined)
           (max-lisp-eval-depth (max max-lisp-eval-depth (* 24 nl-js--max-depth) 40000))
           (nl-js--steps 10000)
           (nl-js--steps-reserve (max 0 (- (or (nl-js-realm-step-limit realm) 2000000000) 10000)))
           (nl-js--deadline (and (nl-js-realm-time-limit realm)
                                 (+ (float-time) (nl-js-realm-time-limit realm)))))
      (let ((old (mapcar #'symbol-value nl-js--realm-vars)))
        (cl-mapc #'set nl-js--realm-vars (nl-js-realm-values realm))
        (unwind-protect (funcall fn)
          (setf (nl-js-realm-values realm) (mapcar #'symbol-value nl-js--realm-vars))
          (cl-mapc #'set nl-js--realm-vars old))))))

(defvar nl-js--runtime-compiled nil)
;; The byte compiler of NeLisp reads this variable without defining it.
(defvar byte-boolean-vars nil)
(defvar byte-compile-warnings)

(defun nl-js--compiler-p ()
  "Non-nil when compiling is wanted and there is a byte compiler.
A plain NeLisp has `byte-compile' as an autoload with no library behind it."
  (and nl-js-byte-compile (fboundp 'byte-compile) (require 'bytecomp nil t)))

(defun nl-js--compile-runtime ()
  "Make the engine run compiled, from the cache or by compiling it."
  (unless nl-js--runtime-compiled
    (cond
     ((nl-js-cache-load) (setq nl-js--runtime-compiled 'cache))
     ((and nl-js-compile-engine (nl-js--compiler-p))
      (setq nl-js--runtime-compiled t)
      (let ((byte-compile-warnings nil)
            names)
        (mapatoms (lambda (s)
                    (when (and (string-prefix-p "nl-js--" (symbol-name s))
                               (fboundp s)
                               (let ((f (symbol-function s)))
                                 (and (not (symbolp f)) (not (eq (car-safe f) 'macro))
                                      (not (byte-code-function-p f))
                                      (not (subrp f)))))
                      (push s names))))
        (dolist (s names)
          (condition-case nil (let ((inhibit-message t)) (byte-compile s)) (error nil)))))
     ;; Nothing to do, and no need to look again.
     (t (setq nl-js--runtime-compiled 'no)))))

(defun nl-js-make-realm (&rest options)
  "Create a realm.
OPTIONS is a plist: :step-limit (loop iterations and calls per entry),
:time-limit (seconds per entry, default 30; nil for none), :max-depth
(nested JavaScript calls),
:console (a function (LEVEL STRING)), :clock (a function returning
milliseconds for `Date'), :module-loader (a function from a module specifier
to its source text), :module-resolver (a function from a specifier and the URL
of the importing module, or nil, to the URL the loader is then given)."
  (nl-js--compile-runtime)
  (let* ((realm (nl-js--realm-new :step-limit (plist-get options :step-limit)
                                  :time-limit (if (plist-member options :time-limit)
                                                  (plist-get options :time-limit)
                                                30)
                                  :max-depth (plist-get options :max-depth)
                                  :loader (plist-get options :module-loader)
                                  :resolver (plist-get options :module-resolver)))
         (op (nl-js--make nil 'Object))
         (fp (nl-js--make op 'Function))
         (cells (make-hash-table :test 'equal)))
    (aset fp 4 (lambda (&rest _) :undefined))
    (aset fp 6 (vector nil "" 0))
    (setf (nl-js-realm-values realm)
          (list op fp nil nil nil nil nil nil nil nil nil cells nil (list nil) nil nil nil nil nil nil
                (plist-get options :clock)
                nil
                (and (plist-member options :function-constructor)
                     (not (plist-get options :function-constructor)))
                nil))
    (nl-js--call-in
     realm
     (lambda ()
       (setq nl-js--array-proto (nl-js--make op 'Array)
             nl-js--string-proto (nl-js--make op 'Primitive)
             nl-js--number-proto (nl-js--make op 'Primitive)
             nl-js--boolean-proto (nl-js--make op 'Primitive)
             nl-js--symbol-proto (nl-js--make op 'Object)
             nl-js--iterator-proto (nl-js--make op 'Object)
             nl-js--global (nl-js--make op 'Global))
       (aset nl-js--array-proto 6 (make-vector 0 nl-js--hole))
       (aset nl-js--string-proto 6 "")
       (aset nl-js--number-proto 6 0)
       (aset nl-js--boolean-proto 6 nil)
       (let ((g nl-js--global))
         (nl-js--init-errors g)
         (nl-js--init-object g)
         (nl-js--init-function g)
         (nl-js--init-array g)
         (nl-js--init-string g)
         (nl-js--init-number g)
         (nl-js--init-symbol g)
         (nl-js--init-math g)
         (nl-js--init-json g)
         (nl-js--init-collections g)
         (nl-js--init-date g)
         (nl-js--init-globals g)
         (nl-js--init-generators)
         (nl-js--init-promise g)
         (nl-js--init-regexp g)
         (nl-js--init-typed g)
         (nl-js--init-intl)
         (nl-js--init-reflect g)
         (nl-js--init-species)
         (nl-js--init-function-kinds))))
    (nl-js--init-host realm (plist-get options :console))
    realm))

;;;; Running code

(define-error 'nl-js-uncaught "Uncaught JavaScript exception")

(defun nl-js--describe (value)
  "One-line text for the thrown VALUE."
  (condition-case nil
      (if (and (nl-js--objectp value) (eq (aref value 3) 'Error))
          (nl-js--to-string value)
        (if (nl-js--symbolp value) "Symbol" (nl-js--to-string value)))
    ((nl-js-error error) "unprintable exception")))

(defun nl-js--enter (realm fn)
  "Run FN in REALM, then the microtasks.
An uncaught exception signals `nl-js-uncaught' with (DESCRIPTION VALUE)."
  (nl-js--call-in
   realm
   (lambda ()
     (condition-case err
         (prog1 (funcall fn)
           (nl-js--run-microtasks))
       (nl-js-error
        (let ((v (cadr err)))
          (signal 'nl-js-uncaught (list (nl-js-from-utf16 (nl-js--describe v)) v))))
       (excessive-lisp-nesting
        (signal 'nl-js-uncaught (list "RangeError: Maximum call stack size exceeded" :undefined)))))))

(defconst nl-js--max-compiled-conses 150000
  "Largest compiled form, in conses, that is worth byte compiling.
Minified libraries are beyond it: the compiler takes a minute on them and
mostly fails on the size of their byte code.")

(defun nl-js--small-p (form)
  "Non-nil when FORM has at most `nl-js--max-compiled-conses' conses."
  (let ((left nl-js--max-compiled-conses)
        (rest (list form))
        x)
    (while (and rest (>= left 0))
      (setq x (pop rest))
      (while (and (consp x) (>= left 0))
        (setq left (1- left))
        (when (consp (car x))
          (push (car x) rest))
        (setq x (cdr x))))
    (>= left 0)))

(defun nl-js--compile (tree &optional module)
  (let ((form (nl-js--compile-program (nl-js--early tree) module)))
    (or (and (nl-js--compiler-p)
             (nl-js--small-p form)
             (let* ((byte-compile-warnings nil)
                    (inhibit-message t)
                    ;; The host may call from dynamically bound code.
                    (lexical-binding t)
                    ;; A script too large for byte code, as a minified
                    ;; library can be, gives an error or no function.
                    (compiled (condition-case nil
                                  (byte-compile (copy-tree form))
                                (error nil))))
               (and (functionp compiled) compiled)))
        ;; A function made from strings, say: no cache, no waiting.
        (and (not nl-js-byte-compile)
             ;; Scripts make such functions in the middle of an
             ;; animation, so only a threshold of 1 compiles them.
             nl-js-tier-threshold
             (<= nl-js-tier-threshold 1)
             (nl-js--tier-fits-p form)
             (nl-js--tier-compile form))
        (eval (nl-js--reuse-names (nl-js--plain-form form)) t))))

;;;; Functions made from strings

(defun nl-js--lone-function (source)
  "The function node of SOURCE, which must hold one function and nothing else."
  (let* ((tree (nl-js--parse source))
         (body (cdr tree))
         (statement (car body))
         (node (and (null (cdr body)) (eq (car statement) 'expr) (cadr statement))))
    (unless (eq (car node) 'fn)
      (nl-js--syntax-error "Invalid function source"))
    (cons tree node)))

(defun nl-js--function-from-strings (prefix args)
  "A function of the kind PREFIX declares, from the constructor's ARGS."
  (when (or nl-js--eval-forbidden (not nl-js-function-constructor))
    (nl-js--throw-error "EvalError" "%s" "Code generation from strings is disallowed"))
  (let* ((strings (mapcar #'nl-js--to-string args))
         (body (if strings (car (last strings)) ""))
         (params (mapconcat #'identity (butlast strings) ",")))
    (nl-js--check-length (+ (length body) (length params)))
    ;; Each part must stand alone, so that none can close the function and
    ;; add something of its own.
    (nl-js--lone-function (concat "(" prefix " anonymous(" params "\n) {\n})"))
    (nl-js--lone-function (concat "(" prefix " anonymous(\n) {\n" body "\n})"))
    (let ((whole (nl-js--lone-function
                  (concat "(" prefix " anonymous(" params "\n) {\n" body "\n})"))))
      ;; The body does not see the name `anonymous'.
      (plist-put (cadr (cdr whole)) :name nil)
      (let ((f (funcall (nl-js--compile (car whole)) nil)))
        (nl-js--define f "name" "anonymous" nil nil t)
        f))))

(defun nl-js--function-kind (name prefix proto)
  "The constructor NAME of the functions PREFIX declares, with PROTO."
  (let* ((make (lambda (args) (nl-js--function-from-strings prefix args)))
         (c (nl-js--closure (lambda (_this &rest args) (funcall make args)) name 1)))
    (aset (aref c 6) 0 (cons 'native (lambda (nt &rest args)
                                       (let ((f (funcall make args)))
                                         (unless (eq nt c)
                                           (aset f 2 (nl-js--proto-for nt proto)))
                                         f))))
    (nl-js--define c "prototype" proto nil nil nil)
    (nl-js--define proto "constructor" c nil nil t)
    c))

(defun nl-js--init-function-kinds ()
  "Give `Function' and its three relatives their constructors."
  (let ((function (nl-js--function-kind "Function" "function" nl-js--function-proto))
        kinds)
    (set (nl-js--global-cell "Function") function)
    ;; `constructor' of Function.prototype is writable, unlike the others.
    (nl-js--define nl-js--function-proto "constructor" function t nil t)
    (dolist (spec `(("GeneratorFunction" "function*" ,nl-js--generator-proto)
                    ("AsyncFunction" "async function" nil)
                    ("AsyncGeneratorFunction" "async function*" ,nl-js--async-generator-proto)))
      (pcase-let ((`(,name ,prefix ,made) spec))
        (let* ((proto (nl-js--make nl-js--function-proto 'Object))
               (c (nl-js--function-kind name prefix proto)))
          (aset c 2 function)
          (nl-js--define proto nl-js--sym-to-string-tag name nil nil t)
          (when made
            (nl-js--define proto "prototype" made nil nil t)
            (nl-js--define made "constructor" proto nil nil t))
          (push proto kinds))))
    (setq nl-js--function-kinds (apply #'vector (nreverse kinds)))))

(defun nl-js-run (realm source)
  "Run SOURCE, a script, in REALM; return the value of its last expression."
  (unwind-protect
      (nl-js--enter realm (lambda () (nl-js--load source nil nil)))
    (nl-js--flush-programs)))

;;;; Modules

(defun nl-js--import-meta ()
  "The `import.meta' object; `url' is a stand-in, sources come from the host."
  (let ((o (nl-js--new-object)))
    (nl-js--define o "url" "file:///module.mjs" t t t)
    o))

(defconst nl-js--max-modules 500
  "Most modules of one realm.")

(defvar nl-js--module-url nil
  "The URL of the module whose body is running, or nil.")

(defun nl-js--import-module (specifier)
  (let* ((resolve (nl-js-realm-resolver nl-js--realm))
         (url (if resolve (funcall resolve specifier nl-js--module-url) specifier))
         (found (assoc url (nl-js-realm-modules nl-js--realm))))
    (if found (cdr found)
      (let ((loader (nl-js-realm-loader nl-js--realm))
            (ns (nl-js--make nil 'Object)))
        (unless loader (nl-js--type-error "No module loader for '%s'" specifier))
        (when (>= (length (nl-js-realm-modules nl-js--realm)) nl-js--max-modules)
          (nl-js--range-error "Too many modules"))
        (push (cons url ns) (nl-js-realm-modules nl-js--realm))
        (nl-js--load-module (funcall loader url) ns url)
        ns))))

(defun nl-js--load-module (source ns &optional url)
  (let ((nl-js--module-url url))
    (nl-js--load source t ns)))

(defun nl-js--forward (exports name from key)
  "Export as NAME in EXPORTS the live binding KEY of the namespace FROM."
  (nl-js--define-accessor exports name
                          (nl-js--closure (lambda (&rest _) (nl-js--get from key)) "" 0)
                          nil t))

(defun nl-js--reexport (exports from specs)
  (dolist (s specs)
    (cond ((not (equal (car s) "*")) (nl-js--forward exports (cdr s) from (car s)))
          ((cdr s) (nl-js--define exports (cdr s) from t t t))
          (t (dolist (k (nl-js--own-keys from))
               (when (and (stringp k) (not (equal k "default"))
                          (eq (nl-js--own exports k) nl-js--absent))
                 (nl-js--forward exports k from k)))))))

(defun nl-js-run-module (realm source &optional url)
  "Run SOURCE as a module in REALM and return its namespace object.
URL names the module: its imports are resolved against it, and one that was
loaded already is not run again."
  (unwind-protect
      (nl-js--enter realm (lambda ()
                          (let ((found (and url (assoc url (nl-js-realm-modules realm))))
                                (ns (nl-js--make nil 'Object)))
                            (if found (cdr found)
                              (when url
                                (push (cons url ns) (nl-js-realm-modules realm)))
                              (nl-js--load-module source ns url)
                              ns))))
    (nl-js--flush-programs)))

;;;; Conversions for the host

(defun nl-js-to-utf16 (s) "Lisp string S as a JavaScript string." (nl-js--utf16 s))
(defun nl-js-from-utf16 (s) "JavaScript string S as a Lisp string." (nl-js--from-utf16 s))

(defun nl-js-to-js (realm value)
  "Convert the Lisp VALUE to a JavaScript value of REALM.
nil is false, t is true, `:null' and `:undefined' are themselves, strings and
numbers convert, vectors and lists become arrays, hash tables and plists with
keyword keys become objects, functions become functions of their arguments."
  (nl-js--call-in realm (lambda () (nl-js--from-lisp value))))

(defun nl-js--from-lisp (v)
  (cond ((or (eq v t) (null v) (memq v '(:null :undefined))) v)
        ((stringp v) (nl-js--utf16 v))
        ((numberp v) v)
        ((recordp v) v)
        ((functionp v) (nl-js--host-function "" v))
        ((vectorp v) (nl-js--array (mapcar #'nl-js--from-lisp v)))
        ((hash-table-p v)
         (let ((o (nl-js--new-object)))
           (maphash (lambda (k x) (nl-js--define o (nl-js--utf16 (format "%s" k)) (nl-js--from-lisp x) t t t)) v)
           o))
        ((keywordp (car-safe v))
         (let ((o (nl-js--new-object)))
           (while v
             (nl-js--define o (substring (symbol-name (pop v)) 1) (nl-js--from-lisp (pop v)) t t t))
           o))
        ((listp v) (nl-js--array (mapcar #'nl-js--from-lisp v)))
        (t (nl-js--type-error "Value cannot cross into JavaScript"))))

(defun nl-js-to-lisp (realm value)
  "Convert the JavaScript VALUE of REALM to Lisp.
Arrays and typed arrays become vectors, plain objects alists, functions Lisp
functions; `:null' and `:undefined' stay."
  (nl-js--call-in realm (lambda () (nl-js--to-lisp value 0))))

(defun nl-js--to-lisp (v depth)
  (cond ((> depth 100) (nl-js--range-error "Value too deeply nested"))
        ((stringp v) (nl-js--from-utf16 v))
        ((not (nl-js--objectp v)) v)
        ((memq (aref v 3) '(Array TypedArray))
         (vconcat (mapcar (lambda (x) (nl-js--to-lisp x (1+ depth))) (nl-js--like-list v))))
        ((aref v 4) (let ((realm nl-js--realm))
                      (lambda (&rest args) (apply #'nl-js-call realm v args))))
        (t (mapcar (lambda (k) (cons (nl-js--from-utf16 k) (nl-js--to-lisp (nl-js--get v k) (1+ depth))))
                   (nl-js--enumerable-keys v)))))

(defun nl-js-set-named-globals (realm function)
  "Let FUNCTION name the globals of REALM that no script defined.
It is called with a name and returns the JavaScript value of that name, or nil
when there is none.  Declared and assigned globals shadow it, as named access
on the window object does in browsers.  A nil FUNCTION removes it."
  (nl-js--call-in realm (lambda () (setq nl-js--named-globals function))))

(defun nl-js-get (realm name)
  "Value of the global NAME of REALM."
  (nl-js--call-in realm (lambda ()
                          (let ((v (symbol-value (nl-js--global-cell name))))
                            (if (memq v '(:unbound :tdz)) :undefined v)))))

(defun nl-js-set (realm name value)
  "Set the global NAME of REALM to the Lisp VALUE."
  (nl-js--call-in realm (lambda () (set (nl-js--global-cell name) (nl-js--from-lisp value)))))

(defun nl-js-call (realm function &rest args)
  "Call FUNCTION, a JavaScript function or a global name, with ARGS.
Arguments are converted with `nl-js-to-js'; the result is a JavaScript value."
  (nl-js--enter
   realm
   (lambda ()
     (let ((f (if (stringp function) (nl-js--gref (nl-js--global-cell function) function) function)))
       (apply (nl-js--fnof f) :undefined (mapcar #'nl-js--from-lisp args))))))

;;;; Host objects

(defun nl-js--host-function (name fn)
  "A JavaScript function running the Lisp function FN on the arguments."
  (nl-js--closure (lambda (_this &rest args) (nl-js--from-lisp (apply fn args))) name 0))

(defun nl-js-define-function (realm name fn &optional object)
  "Define the host function NAME calling FN with the JavaScript arguments.
It is a global, or a property of OBJECT."
  (nl-js--call-in
   realm
   (lambda ()
     (let ((f (nl-js--host-function name fn)))
       (if object (nl-js--define object name f t nil t)
         (set (nl-js--global-cell name) f))
       f))))

(defun nl-js--host-members (o methods accessors)
  (dolist (m methods)
    (let ((fn (cdr m)))
      (nl-js--define o (car m)
                     (nl-js--closure (lambda (this &rest args) (nl-js--from-lisp (apply fn this args))) (car m) 0)
                     t nil t)))
  (dolist (a accessors)
    (pcase-let ((`(,name ,get ,set) a))
      (nl-js--define-accessor
       o name
       (and get (nl-js--closure (lambda (this &rest _) (nl-js--from-lisp (funcall get this))) name 0))
       (and set (nl-js--closure (lambda (this &rest args) (funcall set this (car args)) :undefined) name 1))
       t))))

(cl-defun nl-js-define-object (realm name &key methods accessors properties)
  "Define and return the global host object NAME.
METHODS is an alist (NAME . FN) with FN called as (THIS ARG...); ACCESSORS a
list (NAME GETTER SETTER) called as (THIS) and (THIS VALUE); PROPERTIES an
alist (NAME . VALUE).  A nil NAME creates an object without a global."
  (nl-js--call-in
   realm
   (lambda ()
     (let ((o (nl-js--new-object)))
       (nl-js--host-members o methods accessors)
       (dolist (p properties)
         (nl-js--define o (car p) (nl-js--from-lisp (cdr p)) t t t))
       (when name (set (nl-js--global-cell name) o))
       o))))

(cl-defun nl-js-define-class (realm name &key construct methods accessors)
  "Define and return the global host class NAME.
CONSTRUCT is called as (THIS ARG...) on each new object; see
`nl-js-define-object' for METHODS and ACCESSORS, which go on the prototype."
  (nl-js--call-in
   realm
   (lambda ()
     (let* ((proto (nl-js--new-object))
            (c (nl-js--closure #'nl-js--class-call-error name 0)))
       (aset (aref c 6) 0
             (cons 'base (lambda (this &rest args)
                           (when construct (apply construct this args))
                           :undefined)))
       (nl-js--define c "prototype" proto nil nil nil)
       (nl-js--define proto "constructor" c t nil t)
       (nl-js--host-members proto methods accessors)
       (set (nl-js--global-cell name) c)
       c))))

(defun nl-js-host-data (object)
  "Lisp data the host attached to OBJECT."
  (get-text-property 0 'nl-js-data (or (gethash "\0host" (aref object 1)) " ")))

(defun nl-js-set-host-data (object data)
  "Attach Lisp DATA to OBJECT, invisible to scripts."
  (puthash "\0host" (propertize " " 'nl-js-data data) (aref object 1))
  data)

;;;; Console, timers and animation frames

(defun nl-js--format (args)
  (mapconcat (lambda (a) (nl-js--inspect a 0 nil)) args " "))

(defun nl-js--inspect (v depth seen)
  "Text of V as console.log shows it (a subset of the usual rules)."
  (cond
   ((stringp v) (if (= depth 0) v (concat "'" v "'")))
   ((and (floatp v) (= v 0) (< (/ 1.0 v) 0)) "-0")
   ((nl-js--symbolp v) (format "Symbol(%s)" (aref v 6)))
   ((not (nl-js--objectp v)) (nl-js--to-string v))
   ((aref v 4) (let ((n (nl-js--get v "name"))) (if (equal n "") "[Function (anonymous)]" (format "[Function: %s]" n))))
   ((memq v seen) "[Circular *1]")
   ((eq (aref v 3) 'Error)
    (let ((s (nl-js--get v "stack"))) (if (= depth 0) (nl-js--to-string v) (format "[%s]" s))))
   ((eq (aref v 3) 'RegExp) (format "/%s/%s" (aref (aref v 6) 1) (aref (aref v 6) 2)))
   (t
    (let* ((seen (cons v seen))
           (class (aref v 3))
           (array (memq class '(Array TypedArray)))
           parts prefix)
      (cond
       ((> depth 2) (if array "[Array]" "[Object]"))
       ((memq class '(Map Set))
        (let ((c (aref v 6)) (i 0))
          (while (< i (aref c 4))
            (let ((e (aref (aref c 3) i)))
              (when (aref e 2)
                (push (if (eq class 'Set) (nl-js--inspect (aref e 0) (1+ depth) seen)
                        (concat (nl-js--inspect (aref e 0) (1+ depth) seen) " => " (nl-js--inspect (aref e 1) (1+ depth) seen)))
                      parts)))
            (setq i (1+ i)))
          (format "%s(%d) {%s}" class (aref c 5)
                  (if parts (concat " " (mapconcat #'identity (nreverse parts) ", ") " ") ""))))
       (t
        (when array
          (let ((n (nl-js--length-of v)) (i 0))
            (while (< i (min n 100))
              (let ((x (nl-js--own v i)))
                (push (if (eq x nl-js--absent) "<1 empty item>"
                        (nl-js--inspect (nl-js--get v i) (1+ depth) seen))
                      parts))
              (setq i (1+ i)))
            (when (> n 100) (push (format "... %d more items" (- n 100)) parts))
            (when (eq class 'TypedArray) (setq prefix (format "%s(%d) " (aref (aref v 6) 0) n)))))
        (dolist (k (nl-js--own-keys v))
          (when (and (nl-js--enumerablep v k) (not (and array (stringp k) (nl-js--index k))))
            (let ((d (nl-js--own v k)))
              (push (concat (cond ((nl-js--symbolp k) (format "[Symbol(%s)]" (aref k 6)))
                                  ((string-match-p "\\`[A-Za-z_$][A-Za-z0-9_$]*\\'" k) k)
                                  (t (concat "'" k "'")))
                            ": "
                            (if (and (vectorp d) (aref d 2)) "[Getter/Setter]"
                              (nl-js--inspect (nl-js--get v k) (1+ depth) seen)))
                    parts))))
        (setq parts (nreverse parts))
        (unless array
          (let ((ctor (and (aref v 2) (nl-js--get v "constructor"))))
            (when (and (nl-js--functionp ctor) (not (member (nl-js--get ctor "name") '("Object" ""))))
              (setq prefix (concat (nl-js--get ctor "name") " ")))))
        (concat (or prefix "")
                (cond ((null parts) (if array "[]" "{}"))
                      (t (concat (if array "[ " "{ ") (mapconcat #'identity parts ", ") (if array " ]" " }")))))))))))

(defun nl-js--init-host (realm console)
  (nl-js--call-in
   realm
   (lambda ()
     (let ((c (nl-js--new-object)))
       (set (nl-js--global-cell "console") c)
       (dolist (level '("log" "info" "warn" "error" "debug" "trace"))
         (let ((level level))
           (nl-js--define
            c level
            (nl-js--closure (lambda (_this &rest args)
                              (when console
                                (funcall console (intern level) (nl-js--from-utf16 (nl-js--format args))))
                              :undefined)
                            level 0)
            t nil t))))
     (cl-flet ((global (name fn) (set (nl-js--global-cell name) (nl-js--closure fn name 1))))
       (dolist (spec '(("setTimeout" nil) ("setInterval" t)))
         (pcase-let ((`(,name ,repeat) spec))
           (global name
                   (lambda (_this &rest args)
                     (let* ((fn (nl-js--callable (if args (car args) :undefined)))
                            (ms (nl-js--to-number (or (cadr args) 0)))
                            (ms (if (/= ms ms) 0 (max (if repeat 1 0) ms)))
                            (id (cl-incf (nl-js-realm-next-id realm))))
                       (setf (nl-js-realm-timers realm)
                             (nconc (nl-js-realm-timers realm)
                                    (list (vector id (+ (nl-js-realm-time realm) ms) (and repeat ms) fn (cddr args)))))
                       id)))))
       (dolist (name '("clearTimeout" "clearInterval"))
         (global name (lambda (_this &rest args)
                        (setf (nl-js-realm-timers realm)
                              (cl-remove-if (lambda (tm) (equal (aref tm 0) (car args))) (nl-js-realm-timers realm)))
                        :undefined)))
       (global "requestAnimationFrame"
               (lambda (_this &rest args)
                 (let ((fn (nl-js--callable (if args (car args) :undefined)))
                       (id (cl-incf (nl-js-realm-next-id realm))))
                   (setf (nl-js-realm-frames realm) (nconc (nl-js-realm-frames realm) (list (cons id fn))))
                   id)))
       (global "cancelAnimationFrame"
               (lambda (_this &rest args)
                 (setf (nl-js-realm-frames realm)
                       (cl-remove-if (lambda (f) (equal (car f) (car args))) (nl-js-realm-frames realm)))
                 :undefined)))
     (let ((perf (nl-js--new-object)))
       (set (nl-js--global-cell "performance") perf)
       (nl-js--define perf "now" (nl-js--closure (lambda (&rest _) (nl-js-realm-time realm)) "now" 0) t nil t)))))

(defun nl-js-run-timers (realm now)
  "Advance the clock of REALM to NOW milliseconds and run the due timers.
Timers run in order of due time.  Return the number of timers run."
  (let ((count 0) (go t))
    (while go
      (let (next)
        (dolist (tm (nl-js-realm-timers realm))
          (when (and (<= (aref tm 1) now) (or (not next) (< (aref tm 1) (aref next 1))))
            (setq next tm)))
        (if (or (not next) (>= count 10000)) (setq go nil)
          (setf (nl-js-realm-time realm) (max (nl-js-realm-time realm) (aref next 1)))
          (if (aref next 2)
              (aset next 1 (+ (aref next 1) (aref next 2)))
            (setf (nl-js-realm-timers realm) (delq next (nl-js-realm-timers realm))))
          (setq count (1+ count))
          (nl-js--enter realm (lambda () (apply (aref next 3) :undefined (aref next 4)))))))
    (setf (nl-js-realm-time realm) (max (nl-js-realm-time realm) now))
    count))

(defun nl-js-run-frame (realm now)
  "Run the animation frame callbacks of REALM with timestamp NOW.
Callbacks requested meanwhile run in the next frame.  Return how many ran."
  (setf (nl-js-realm-time realm) (max (nl-js-realm-time realm) now))
  (let ((frames (nl-js-realm-frames realm)))
    (setf (nl-js-realm-frames realm) nil)
    (dolist (f frames)
      (nl-js--enter realm (lambda () (funcall (cdr f) :undefined now))))
    (length frames)))

(defun nl-js-pending-p (realm)
  "Non-nil while REALM has timers or animation frames queued."
  (and (or (nl-js-realm-timers realm) (nl-js-realm-frames realm)) t))

(provide 'nl-js)
;;; nl-js.el ends here
