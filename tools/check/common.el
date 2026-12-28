;;; common.el --- Seeded random input for the check tools  -*- lexical-binding: t; -*-

;; A linear congruential generator, so that NeLisp and Emacs see the same
;; input for the same seed.  Not for keys.

(defvar nl-check-state (string-to-number (or (getenv "NL_SEED") "20261228")))

(defun nl-check-rand (n)
  "Return a pseudo random integer in 0..N-1, for N up to 65536."
  (setq nl-check-state
        (logand (+ (* nl-check-state 1103515245) 12345) #x7fffffff))
  (% (ash nl-check-state -15) n))

(defun nl-check-bytes (n)
  "Return N pseudo random bytes as a unibyte string."
  (let ((out nil))
    (dotimes (_ n)
      (push (nl-check-rand 256) out))
    (apply #'unibyte-string (nreverse out))))

(defun nl-check-text (n)
  "Return N pseudo random characters, mostly ASCII, some not."
  (let ((out nil))
    (dotimes (_ n)
      (push (if (= (nl-check-rand 8) 0)
                (+ #x3041 (nl-check-rand 80))
              (+ 32 (nl-check-rand 95)))
            out))
    (apply #'string out)))

(provide 'nl-check-common)
