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

(provide 'nl-js-flat)
;;; nl-js-flat.el ends here
