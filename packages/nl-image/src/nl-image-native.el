;;; nl-image-native.el --- Machine code for the picture decoders -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Helpers for decoders which do their inner loops in x86-64 machine code on
;; NeLisp.  The assembler is that of nl-ndarray; without it, and on GNU Emacs,
;; `nl-image-native-p' is nil and the decoders use their Lisp code.
;;
;; A kernel NAME is the function `nl-image-native--NAME-program', which returns
;; a program for the assembler.  It is called with the address of a parameter
;; block in rdi and returns an integer in rax.

;;; Code:

(require 'nl-ndarray-packed nil t)

(declare-function nl-ndarray-packed-available-p "nl-ndarray-packed")
(declare-function nl-ndarray-packed--assemble "nl-ndarray-packed")
(declare-function nl-ndarray-packed--load "nl-ndarray-packed")
(declare-function nl-ndarray-packed--map "nl-ndarray-packed")
(declare-function ptr-call "ext:nelisp")
(declare-function ptr-read-u32 "ext:nelisp")
(declare-function ptr-read-u8 "ext:nelisp")
(declare-function ptr-write-u64 "ext:nelisp")
(declare-function ptr-write-u8 "ext:nelisp")
(declare-function syscall-direct "ext:nelisp")

(defvar nl-image-native t
  "Nil makes the decoders use Lisp only.")

(defvar nl-image-native--code nil "Alist of kernel names and addresses.")
(defvar nl-image-native--params nil "Address of the parameter block, 4096 bytes.")
(defvar nl-image-native--buffers nil "Alist of names and (ADDRESS . BYTES).")

(defun nl-image-native-p ()
  "Non-nil when decoders may use machine code."
  (and nl-image-native
       (fboundp 'nl-ndarray-packed-available-p)
       (nl-ndarray-packed-available-p)))

(defun nl-image-native--kernel (name)
  "Return the address of the kernel NAME, assembled at its first use."
  (or (cdr (assq name nl-image-native--code))
      (let ((p (nl-ndarray-packed--load
                (nl-ndarray-packed--assemble
                 (funcall (intern (format "nl-image-native--%s-program" name)))))))
        (push (cons name p) nl-image-native--code)
        p)))

(defun nl-image-native--call (name &rest values)
  "Call the kernel NAME with the integers VALUES in the parameter block."
  (let ((params (or nl-image-native--params
                    (setq nl-image-native--params
                          (nl-ndarray-packed--map 4096))))
        (offset 0))
    (dolist (v values)
      (ptr-write-u64 params offset v)
      (setq offset (+ offset 8)))
    (ptr-call (nl-image-native--kernel name) params 0 0 0 0 0)))

(defun nl-image-native--buffer (name bytes)
  "Return the address of at least BYTES of memory kept under NAME.
It holds what was left there; a larger size gives fresh zeroed memory."
  (let ((found (cdr (assq name nl-image-native--buffers))))
    (unless (and found (>= (cdr found) bytes))
      (nl-image-native--release name)
      (let ((size (* 4096 (/ (+ (max bytes 1) 4095) 4096))))
        (setq found (cons (nl-ndarray-packed--map size) size))
        (push (cons name found) nl-image-native--buffers)))
    (car found)))

(defun nl-image-native--release (name)
  "Free the memory kept under NAME."
  (let ((found (assq name nl-image-native--buffers)))
    (when found
      (setq nl-image-native--buffers (delq found nl-image-native--buffers))
      (syscall-direct 11 (cadr found) (cddr found) 0 0 0 0))))

(defun nl-image-native--put-string (address string)
  "Write the unibyte STRING at ADDRESS."
  (let ((i 0) (n (length string)))
    (while (< i n)
      (ptr-write-u8 address i (aref string i))
      (setq i (1+ i)))))

(defun nl-image-native--vector (address count)
  "Return COUNT 32-bit integers from ADDRESS as a vector."
  (let ((v (make-vector count 0)) (i 0) (o 0))
    (while (< i count)
      (aset v i (ptr-read-u32 address o))
      (setq i (1+ i) o (+ o 4)))
    v))

(provide 'nl-image-native)
;;; nl-image-native.el ends here
