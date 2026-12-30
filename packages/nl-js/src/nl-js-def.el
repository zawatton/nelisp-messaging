;;; nl-js-def.el --- helpers for defining builtins -*- lexical-binding: t; -*-

;;; Code:

(require 'nl-js-rt)

;;;; Definition helpers

(defmacro nl-js--lambda (args &rest body)
  "A builtin function body.  ARGS is (THIS PARAM... [&rest R]); missing are undefined."
  (declare (indent 1))
  (let ((this (if (eq (car args) '_) (make-symbol "thisv") (car args))) (params (cdr args)) (r (make-symbol "r")) binds)
    (while params
      (if (eq (car params) '&rest)
          (progn (push `(,(cadr params) ,r) binds) (setq params nil))
        (push `(,(pop params) (if ,r (pop ,r) :undefined)) binds)))
    `(lambda (,this &rest ,r)
       (ignore ,this ,r)
       (let* ,(nreverse binds) ,@body))))

(defmacro nl-js--defn (obj name len args &rest body)
  "Define the builtin method NAME of OBJ."
  (declare (indent 4))
  `(nl-js--builtin ,obj ,name (nl-js--lambda ,args ,@body) ,len))

(defun nl-js--builtin (obj name fn len)
  (let ((f (nl-js--closure fn (if (stringp name) name (format "[%s]" (aref name 6))) len)))
    (nl-js--define obj name f t nil t)
    f))

(defun nl-js--getter (obj name fn)
  (nl-js--define-accessor obj name (nl-js--closure (lambda (this &rest _) (funcall fn this)) "" 0) nil nil))

(defun nl-js--constructor (global name len proto call construct)
  "Create the builtin constructor NAME and bind it in GLOBAL."
  (let ((c (nl-js--closure call name len)))
    (aset (aref c 6) 0 (and construct (cons 'native construct)))
    (when proto
      (nl-js--define c "prototype" proto nil nil nil)
      (nl-js--define proto "constructor" c t nil t))
    (set (nl-js--global-cell name) c)
    (ignore global)
    c))

(defun nl-js--callable (f)
  (unless (nl-js--functionp f) (nl-js--type-error "%s is not a function" (nl-js--typeof f)))
  (aref f 4))

(defun nl-js--rel-index (v len default)
  "Resolve the relative index V against LEN."
  (if (eq v :undefined) default
    (let ((n (nl-js--to-integer v)))
      (cond ((< n 0) (truncate (max 0 (+ len n))))
            (t (truncate (min n len)))))))

(provide 'nl-js-def)
;;; nl-js-def.el ends here
