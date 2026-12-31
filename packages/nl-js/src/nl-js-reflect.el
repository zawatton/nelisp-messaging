;;; nl-js-reflect.el --- Proxy and Reflect -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; A proxy is an object of class `Proxy' whose data slot is
;; [CONSTRUCTOR NAME LENGTH TARGET HANDLER], the first three as for a
;; function.  The runtime calls the functions here when property access
;; reaches such an object.

;;; Code:

(require 'nl-js-rt)
(require 'nl-js-def)
(require 'nl-js-lib)

(defun nl-js--proxy-target (p)
  (aref (aref p 6) 3))

(defun nl-js--trap (p name)
  "The trap NAME of proxy P, or nil."
  (let ((handler (aref (aref p 6) 4)))
    (unless handler (nl-js--type-error "Cannot perform '%s' on a proxy that has been revoked" name))
    (let ((f (nl-js--get handler name)))
      (cond ((memq f '(:undefined :null)) nil)
            ((nl-js--functionp f) (cons (aref f 4) handler))
            (t (nl-js--type-error "%s trap is not a function" name))))))

(defun nl-js--trap-key (key)
  (if (numberp key) (nl-js--to-key key) key))

(defun nl-js--proxy-get (p key this)
  (nl-js--tick)
  (let ((trap (nl-js--trap p "get")) (target (nl-js--proxy-target p)))
    (if trap (funcall (car trap) (cdr trap) target (nl-js--trap-key key) this)
      (nl-js--get-from target key this))))

(defun nl-js--proxy-set (p key value strict this)
  (nl-js--tick)
  (let ((trap (nl-js--trap p "set")) (target (nl-js--proxy-target p)))
    (if trap
        (unless (nl-js--truthy (funcall (car trap) (cdr trap) target (nl-js--trap-key key) value (or this p)))
          (when strict (nl-js--type-error "'set' on proxy: trap returned falsish")))
      (nl-js--put target key value strict (if (eq this target) nil this)))
    value))

(defun nl-js--proxy-has (p key)
  (let ((trap (nl-js--trap p "has")) (target (nl-js--proxy-target p)))
    (if trap (nl-js--truthy (funcall (car trap) (cdr trap) target key))
      (nl-js--has target key))))

(defun nl-js--proxy-delete (p key strict)
  (let ((trap (nl-js--trap p "deleteProperty")) (target (nl-js--proxy-target p)))
    (if trap
        (or (nl-js--truthy (funcall (car trap) (cdr trap) target (nl-js--trap-key key)))
            (progn (when strict (nl-js--type-error "'deleteProperty' on proxy: trap returned falsish")) nil))
      (nl-js--delete target key strict))))

(defun nl-js--proxy-own (p key)
  "Raw own property KEY of the proxy P, as `nl-js--own' gives it."
  (let ((trap (nl-js--trap p "getOwnPropertyDescriptor"))
        (target (nl-js--proxy-target p)))
    (if (not trap) (nl-js--own target key)
      (let ((d (funcall (car trap) (cdr trap) target
                        (if (stringp key) key
                          (if (numberp key) (nl-js--to-key key) key)))))
        (cond ((eq d :undefined) nl-js--absent)
              ((not (nl-js--objectp d))
               (nl-js--type-error "getOwnPropertyDescriptor trap returned no object"))
              (t (let* ((getter (nl-js--get d "get"))
                        (setter (nl-js--get d "set"))
                        (accessor (not (and (eq getter :undefined) (eq setter :undefined)))))
                   (vector (if accessor getter (nl-js--get d "value"))
                           (and accessor setter)
                           accessor
                           (nl-js--truthy (nl-js--get d "writable"))
                           (nl-js--truthy (nl-js--get d "enumerable"))
                           (nl-js--truthy (nl-js--get d "configurable"))))))))))

(defun nl-js--proxy-own-keys (p)
  (let ((trap (nl-js--trap p "ownKeys")) (target (nl-js--proxy-target p)))
    (if trap (nl-js--like-list (funcall (car trap) (cdr trap) target))
      (nl-js--own-keys target))))

(defun nl-js--proxy-define (p key desc)
  (let ((trap (nl-js--trap p "defineProperty")) (target (nl-js--proxy-target p)))
    (if trap
        (unless (nl-js--truthy (funcall (car trap) (cdr trap) target (nl-js--to-key key) desc))
          (nl-js--type-error "'defineProperty' on proxy: trap returned falsish"))
      (nl-js--define-property target (nl-js--to-key key) desc))))

(defun nl-js--proxy-new (target handler)
  (unless (and (nl-js--objectp target) (nl-js--objectp handler))
    (nl-js--type-error "Cannot create proxy with a non-object as target or handler"))
  (let ((p (nl-js--make (aref target 2) 'Proxy))
        (data (vector nil nil nil target handler)))
    (aset p 6 data)
    (when (nl-js--functionp target)
      (aset p 4 (lambda (this &rest args)
                  (let ((trap (nl-js--trap p "apply")))
                    (if trap (funcall (car trap) (cdr trap) target this (nl-js--array args))
                      (apply (aref target 4) this args)))))
      (when (nl-js--constructorp target)
        (aset data 0 (cons 'native
                           (lambda (new-target &rest args)
                             (let ((trap (nl-js--trap p "construct"))
                                   (nt (if (eq new-target p) target new-target)))
                               (if trap
                                   (let ((r (funcall (car trap) (cdr trap) target (nl-js--array args) new-target)))
                                     (unless (nl-js--objectp r)
                                       (nl-js--type-error "proxy [[Construct]] must return an object"))
                                     r)
                                 (nl-js--construct target args nt))))))))
    p))

(defun nl-js--require-object (o name)
  (unless (nl-js--objectp o) (nl-js--type-error "Reflect.%s called on non-object" name))
  o)

(defmacro nl-js--succeeds (&rest body)
  "t when BODY returns, nil when it throws a TypeError."
  `(condition-case err (progn ,@body t)
     (nl-js-error
      (let ((e (cadr err)))
        (if (and (nl-js--objectp e) (eq (aref e 3) 'Error)
                 (equal (nl-js--get e "name") "TypeError"))
            nil
          (signal (car err) (cdr err)))))))

(defun nl-js--init-reflect (g)
  (let* ((ctor (nl-js--constructor
                g "Proxy" 2 nil
                (lambda (&rest _) (nl-js--type-error "Constructor Proxy requires 'new'"))
                (lambda (_nt &optional target handler &rest _) (nl-js--proxy-new target handler))))
         (reflect (nl-js--new-object))
         (object (symbol-value (nl-js--global-cell "Object"))))
    (nl-js--defn ctor "revocable" 2 (_ target handler)
      (let* ((p (nl-js--proxy-new target handler))
             (result (nl-js--new-object)))
        (nl-js--put result "proxy" p)
        (nl-js--put result "revoke" (nl-js--closure (lambda (&rest _) (aset (aref p 6) 4 nil) :undefined) "" 0))
        result))
    (set (nl-js--global-cell "Reflect") reflect)
    (nl-js--defn reflect "get" 2 (_ target key &rest receiver)
      (nl-js--require-object target "get")
      (nl-js--get-from target (nl-js--to-key key) (if receiver (car receiver) target)))
    (nl-js--defn reflect "set" 3 (_ target key value &rest receiver)
      (nl-js--require-object target "set")
      (let ((this (and receiver (not (eq (car receiver) target)) (car receiver))))
        (nl-js--succeeds (nl-js--put target (nl-js--to-key key) value t this))))
    (nl-js--defn reflect "has" 2 (_ target key)
      (nl-js--require-object target "has")
      (nl-js--has target key))
    (nl-js--defn reflect "ownKeys" 1 (_ target)
      (nl-js--require-object target "ownKeys")
      (nl-js--array (nl-js--own-keys target)))
    (nl-js--defn reflect "deleteProperty" 2 (_ target key)
      (nl-js--require-object target "deleteProperty")
      (and (nl-js--delete target (nl-js--to-key key)) t))
    (nl-js--defn reflect "defineProperty" 3 (_ target key desc)
      (nl-js--require-object target "defineProperty")
      (let ((define (nl-js--method object "defineProperty")))
        (nl-js--succeeds (funcall define object target key desc))))
    (nl-js--defn reflect "apply" 3 (_ f this args)
      (apply (nl-js--fnof f) this (nl-js--like-list (nl-js--require-object args "apply"))))
    (nl-js--defn reflect "construct" 2 (_ f args &rest new-target)
      (let ((nt (if new-target (car new-target) f)))
        (unless (nl-js--constructorp nt) (nl-js--type-error "newTarget is not a constructor"))
        (nl-js--construct f (nl-js--like-list (nl-js--require-object args "construct")) nt)))
    (nl-js--defn reflect "isExtensible" 1 (_ target)
      (nl-js--require-object target "isExtensible")
      (and (eq (aref target 7) t) t))
    (nl-js--defn reflect "preventExtensions" 1 (_ target)
      (nl-js--require-object target "preventExtensions")
      (funcall (nl-js--method object "preventExtensions") object target)
      t)
    (nl-js--defn reflect "getPrototypeOf" 1 (_ target)
      (nl-js--require-object target "getPrototypeOf")
      (or (aref target 2) :null))
    (nl-js--defn reflect "setPrototypeOf" 2 (_ target proto)
      (nl-js--require-object target "setPrototypeOf")
      (let ((set (nl-js--method object "setPrototypeOf")))
        (nl-js--succeeds (funcall set object target proto))))
    (nl-js--defn reflect "getOwnPropertyDescriptor" 2 (_ target key)
      (nl-js--require-object target "getOwnPropertyDescriptor")
      (funcall (nl-js--method object "getOwnPropertyDescriptor") object target key))
    (nl-js--define reflect nl-js--sym-to-string-tag "Reflect" nil nil t)))

(provide 'nl-js-reflect)
;;; nl-js-reflect.el ends here
