;;; nl-js-flat.el --- shape generated code for an interpreter -*- lexical-binding: t; -*-

;; Version: 0.2.0

;;; Commentary:

;; A NeLisp without its byte compiler evaluates the programs of nl-js as they
;; stand, while the functions of the runtime, loaded from files, are compiled
;; natively.  There a call costs less than the same work written out in the
;; generated code, so the way to speed programs up is to say more per call.
;; `nl-js--plain-form' does that for updates of a property, as in
;; `p.x += p.vx'.

;;; Code:

(require 'nl-js-rt)

(defun nl-js--update (o key op b b-key strict)
  "Replace property KEY of O by (OP old B); return the new value.
With B-KEY, the second operand is that property of B, read after the old
value as the source program does."
  (let ((old (nl-js--getp o key)))
    (nl-js--putp o key (funcall op old (if b-key (nl-js--getp b b-key) b)) strict)))

(defun nl-js--update-form (form)
  "A call of `nl-js--update' meaning FORM, or nil."
  (pcase form
    (`(let* ((,o ,object))
        (nl-js--putp ,o2 ,key (,op (nl-js--getp ,o3 ,key2) ,b) ,strict))
     (when (and (symbolp o) (eq o o2) (eq o o3) (stringp key) (equal key key2)
                (memq op '(nl-js--add nl-js--sub nl-js--mul nl-js--div)))
       (cond
        ;; A constant or a variable: nothing runs between read and write.
        ((or (numberp b) (stringp b) (and (symbolp b) (not (eq b o))))
         (list 'nl-js--update object key (list 'quote op) b nil strict))
        ((and (eq (car-safe b) 'nl-js--getp) (symbolp (nth 1 b)) (not (eq (nth 1 b) o))
              (stringp (nth 2 b)))
         (list 'nl-js--update object key (list 'quote op) (nth 1 b) (nth 2 b) strict)))))))

(defun nl-js--loop-lt (a b)
  "The test of a `for' loop up to B and its tick, in one call."
  (when (if (and (numberp a) (numberp b)) (< a b) (nl-js--lt a b))
    (nl-js--tick)
    t))

(defun nl-js--plain-form (form)
  "Return FORM rewritten to make fewer calls when evaluated."
  (cond
   ((not (consp form)) form)
   ((eq (car form) 'quote) form)
   ((nl-js--update-form form))
   (t (pcase form
        (`(while (nl-js--lt ,a ,b) (nl-js--tick) . ,body)
         (setq form (cons 'while (cons (list 'nl-js--loop-lt a b) body)))))
      (let (out)
        (while (consp form)
          (let ((x (pop form)))
            ;; `ignore' only speaks to the byte compiler.  A nil in its
            ;; place keeps the positions of an `if'.
            (push (if (eq (car-safe x) 'ignore) nil (nl-js--plain-form x)) out)))
        (let ((tail form))
          (while out (setq tail (cons (car out) tail) out (cdr out)))
          tail)))))

;; The compiler gives each binding of a program its own uninterned symbol,
;; and a NeLisp takes time quadratic in the number of different symbols to
;; run a form for the first time: the body of a large library waited most
;; of its load there.  Bindings of one name can share a symbol as long as
;; one inside another does not, as lexical scope then finds the same
;; variable as before.

(defvar nl-js--reuse-pool nil
  "Table of (NAME . LEVEL) to the symbol standing for it, while renaming.")
(defvar nl-js--reuse-levels nil
  "Table of NAME to the number of bindings of that name around a form.")
(defvar nl-js--reuse-map nil
  "Table of an uninterned symbol to the stack of symbols standing for it.")

(defun nl-js--reuse-bind (var)
  "Enter a binding of VAR and return the symbol to bind in its place."
  (if (or (not (symbolp var)) (eq var (intern-soft (symbol-name var))))
      var
    (let* ((name (symbol-name var))
           (level (gethash name nl-js--reuse-levels 0))
           (key (cons name level))
           (new (or (gethash key nl-js--reuse-pool)
                    (puthash key (make-symbol name) nl-js--reuse-pool))))
      (puthash name (1+ level) nl-js--reuse-levels)
      (puthash var (cons new (gethash var nl-js--reuse-map)) nl-js--reuse-map)
      new)))

(defun nl-js--reuse-unbind (var)
  "Leave the binding of VAR that `nl-js--reuse-bind' entered."
  (when (gethash var nl-js--reuse-map)
    (let ((name (symbol-name var)))
      (puthash var (cdr (gethash var nl-js--reuse-map)) nl-js--reuse-map)
      (puthash name (1- (gethash name nl-js--reuse-levels)) nl-js--reuse-levels))))

(defun nl-js--reuse-list (forms)
  "`nl-js--reuse' on each of FORMS, keeping a dotted tail."
  (let (out)
    (while (consp forms)
      (push (nl-js--reuse (car forms)) out)
      (setq forms (cdr forms)))
    (let ((tail (nl-js--reuse forms)))
      (while out (setq tail (cons (car out) tail) out (cdr out)))
      tail)))

(defun nl-js--reuse (form)
  "FORM with its uninterned variables renamed to shared symbols."
  (cond
   ((symbolp form) (if form (or (car (gethash form nl-js--reuse-map)) form)))
   ((not (consp form)) form)
   ((eq (car form) 'quote) form)
   ((memq (car form) '(let let*))
    (let ((sequential (eq (car form) 'let*))
          vars inits bound)
      (dolist (b (nth 1 form))
        (push (if (consp b) (car b) b) vars)
        ;; `let' evaluates every value outside, `let*' inside those before.
        (push (and (consp b) (nl-js--reuse (nth 1 b))) inits)
        (when sequential
          (push (list (nl-js--reuse-bind (car vars)) (car inits)) bound)))
      (unless sequential
        (let ((v (reverse vars))
              (i (reverse inits)))
          (while v
            (push (list (nl-js--reuse-bind (pop v)) (pop i)) bound))))
      (let ((body (nl-js--reuse-list (nthcdr 2 form))))
        (mapc #'nl-js--reuse-unbind vars)
        (cons (car form) (cons (nreverse bound) body)))))
   ((eq (car form) 'lambda)
    (let* ((args (mapcar (lambda (v)
                           (if (memq v '(&rest &optional)) v (nl-js--reuse-bind v)))
                         (nth 1 form)))
           (body (nl-js--reuse-list (nthcdr 2 form))))
      (mapc #'nl-js--reuse-unbind (nth 1 form))
      (cons 'lambda (cons args body))))
   ((eq (car form) 'condition-case)
    (let* ((protected (nl-js--reuse (nth 2 form)))
           (var (and (nth 1 form) (nl-js--reuse-bind (nth 1 form))))
           (handlers (mapcar (lambda (h) (cons (car h) (nl-js--reuse-list (cdr h))))
                             (nthcdr 3 form))))
      (when var (nl-js--reuse-unbind (nth 1 form)))
      (cons 'condition-case (cons var (cons protected handlers)))))
   ;; A macro may bind names of its own, so only its expansion is read.
   ((and (symbolp (car form)) (macrop (car form)))
    (nl-js--reuse (macroexpand form)))
   (t (nl-js--reuse-list form))))

(defun nl-js--reuse-names (form)
  "FORM, a whole program, using as few symbols as its scopes allow."
  (let ((nl-js--reuse-pool (make-hash-table :test 'equal))
        (nl-js--reuse-levels (make-hash-table :test 'equal))
        (nl-js--reuse-map (make-hash-table :test 'eq)))
    (nl-js--reuse form)))

(provide 'nl-js-flat)
;;; nl-js-flat.el ends here
