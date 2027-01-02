;;; nl-image-webp-native-test.el --- Machine code WebP decoders -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The machine code must give the pictures and the errors of the Lisp code.
;; The pictures were written by libwebp; the damage is made here from a seed.

;;; Code:

(require 'ert)
(require 'nl-image)
(require 'nl-image-webp)
(require 'nl-image-vp8)

(defconst nl-image-webp-native-test--pictures
  (mapcar
   (lambda (p) (cons (car p) (base64-decode-string (cdr p))))
   '(
    (lossy .
     "UklGRsAAAABXRUJQVlA4ILQAAAAwBgCdASojABsAPpFAmEolo6IiJWzIsBIJZgCsMxMAL7NgB25j\
gH6QYYB6/4BSQfJbrBx1J0ERH/yAAP7xIrR1z8zJqr6xjpXEjF2//4p/52srC2j1EcX+yXe9LfZe\
eOrXJvPelvJszLpTdK2xibd/I7tngAg6cGd4ue5994+8vvQ102AwEE8mfrg1pQZxBvpT+ER0JPhD\
SpIUcKwRem/umyH8v4wmlNS92cZnwxA3FOMgAAA=")
    (lossy-blocks .
     "UklGRsIAAABXRUJQVlA4ILYAAAAwBgCdASowACgAPulgp02pJaOiNVK6qSAdCWwAt+vthnfoN/7x\
mGA8/+8wP+ODIG12VTDzS6nuMgp8AP7wAs/5N/+1Rl//Qad0xalAM0td0TSDLArR5TU9ltQmBOB0\
EhaJjTBtXjweTMnATAU89k1sRJpWP83D/nH7//RFohzklNHfYDy7GrjFwAKw+qYAvPzAEmiFobef\
AVc4fqadh7VtffaBCzvFRrzQpMD52G9JbwVceAAAAA==")
    (lossy-noise .
     "UklGRhADAABXRUJQVlA4IAQDAADwFACdASoTABUAPhkKg0EhBQGqBABhLYATplCOBvQOHP2J7ufs\
dlLLQH9A9gHiAf0DdAfqB/gPUa/VXqTesA/UD2Dv1p9Gn/G/4z4Gv1A/5X9e9lSlmvOPyAyZX2v5\
ZtQB/QMcb/Xvyq8Sv8M+YA/o35gbIB/G/6z/Hf1p/kvuofx34geY7/UPcE/iH8Y/o35H/3P///SB\
1G36AB5t4l5veNnDClF9s+rrGOEKllTEwAD+3FVAxtjUWuRW0jufb7Alfi9z6u/mtwpMMTj9eJ1Q\
D2JjXXG++cxYESccCtQ/1mbjt4UhSjakLapWoBwxjYeWx8dzAkTQ93f+TZzVhFOmXpnC6USDYmVH\
zOoja2IS3O090LLham/+OpR67tf3Ce3b1LnUBtEhvJZwcv/r2pk/2fjsyTRyp/O5hku/gt/QjwAa\
aPdDPWJCaIiIL2pReKDBY3deiEeL/sk4/b8YCzfL/+ayxAk9VcvFL+WONmuEasnkwg66/9Wiilnx\
dvUGNJuP+++HE6TTpb6lPjbcI4828ZfFoIrnC50vnUWzBF3P6oPulpS72Fi0xUjuf+wP+lk+tCt3\
23djn5muoIpyI0X+jPf0e05+xSyD/7TgMulVst7lByKMm7Y5ULCZecdPfhmsVnrqZfFRVkU4fb/3\
ryByvoPwO+I/1IE8akUnU0fzs1caRt+DmGbl1daC30NPPm+2MbErCUu/ocg01wb02owmlhyHe6Y/\
d4s5afxXWqXwYEefHR8b/qXu1WkA/OGZlPcW+kSkLybXFRkRnhebzbja0TZ/nkL1ilD2leGvqG/e\
4e5liXCn/oEu9c9V66gv3jDM/4hCUqvMUSz5Bz//73NSCvocYCfks2T15MBDegL7q7GVaPdaJGI1\
Ni2VyAw4Wv3//DTFYqwP7eh+91kOL8Wf2hD2EwUc3CfpB/9MDgP701ZE1bfBfTP/9weRI0XqtaWE\
9tGofhHUgJZNEYgDI//R9PejN5Jughs86J/YilWIWKMDbBeBCI8OoTl6GEFEC+kwYAAA")
    (lossy-alpha .
     "UklGRrIAAABXRUJQVlA4WAoAAAAQAAAAEQAAEwAAQUxQSBYAAAABuQpE9D9ApG2zCZh/yaeHEROQ\
zNapVlA4IHYAAADwBACdASoSABQAPmUmkEWkIiGb/VQAQAZEsQBOmUI+H2AAGl/8u+oZ7eBYX0Ns\
GAAA/vr9ZmM5o4IDZcnuRw5Qb/8MRinKLE3jXP/q8vy+5L+EhCA/Nx1C4EhHXxCEXYrKvWRASur6\
Sb9RdsLlM+NpFND2gAAA")
    (lossless-alpha .
     "UklGRmwAAABXRUJQVlA4TGAAAAAvFEADELkKRPQ/FiMw8NXvf+CQgVHbSJKKQ/EnO525d/9TBtK2\
2fb4vnUCSVvo9/1Q2LYNosJ4h+jRKRZ0ShNd6S/PIGwIS/Bp3CngU8mgQHxqIjPiqi22Bx3CDnc/\
fxQ=")
    (lossless-noise .
     "UklGRoQCAABXRUJQVlA4THcCAAAvEAACAMfkRgAAs7nYtW3be3/az7hrptq2ous33Ma2rSrvfXfD\
HSKN3L0DSiWiBIYCiNzdHb45DgDAbOLUtm0bPy/QFbuOu0GM2rjr/AeQ3sfwBIKGwelOffphfxJn\
AmtGgzi5+NSf9/Qiqf9gNg2dBCgTRsCAbi8Zpl79/BeoXWP9PfpdcGyPohFrnu9RQ9NI8Q86JMhI\
3hk5F7MVJbnsXMIebALOn4k+pKFYb8T/FwB7BHW20SWYViHKuPcPx21t3neKkYqRQN4rThJcdlP8\
6wyLoALwuAYOMCIRMncqLtiPbnB1fiF49Yw1Ubo/g7RpGdYmtspDmXSzykEgg7vhX9j7QEIkozPl\
B6viNAStSVZaC1M5vPIB1TMXjoLOBfq3hF8hGbtDPSdV5IWGGQviS3GRgI3zknB25I4ZHxVZAg41\
wBZHXWhfQ0JRLM/+5/ccMD8umMLDI4Gpm09bsBNd78Etg4qcFOgTnSeH9p6hIZXdbRc0SSYAXZ5+\
VFyvaUqcEqR0Q6LQ6vvK+b/c1hjjj3axY8C4fuPPgAG8SMG1zN1k2PkC7T+jhuACT7rlVIrzKZI3\
UIuT+pBjS7MSf4Z7H/Vw2fMZRymub8wIrTRdeK4lubQ3dYAYAADBZLZt27Zt2862bbvTI/ofyZaO\
2F6kFwFS2vVo5zbx/xGOiS5wvs+4ljx/dHwe7ILYZyFxzWOmLAcayIX61hPeIZC8wp/LQvnD7AXB\
z1d4++9NKPhtFfaNmdjR4+q04AaySGnID4pq2lBvGrEdVb+0Nhx4s5wvvW2Pq3jsuTL3d6e5q+31\
lZMby9Kf4fDyl+CXMTRzqaiSaY04dw8AAA==")
    (lossless .
     "UklGRsgAAABXRUJQVlA4TLwAAAAvP8ALALkyRPQ/dhHR/wCbRpIcFZnjz9G87Q8/MJC2Tbbf96Vf\
Ydu2DZ3u9v97GwokSWbqTmbE9QjHsAzLMo6xMes3U6ukjiaU2A0CB/M8eNMG2Ix0pEFbA2AAED4B\
OtJgkfgEGekD0Qeq2xoAf18QiUEUOGkXQjgpiIDTgujsFkSB14IYnBa01xIAAAoQnR3rnsGtdc9r\
dU8xTxaDBESxYt3T2Pd034QGRLGPa4pAFOv4b1Yg5t01nUQZCQ==")
    (indexed5 .
     "UklGRjAAAABXRUJQVlA4TCMAAAAvHYACACcQUzIN8x/cNpAFmExhCimkkD9ad0T/A1CTtN32CgA=")
    (indexed40 .
     "UklGRmAAAABXRUJQVlA4TFQAAAAvHcAEAF8gEEjy3J9kCYFAssz+QMkQZNtcoP5s47jA/KfWXAcE\
CBhUxbZN3QhUEIEKIlCBCCoQQQUiiPj8PSei/yFQmgbW0TNE/GhhDna0yoKcuBc=")
    (animation .
     "UklGRrwBAABXRUJQVlA4WAoAAAASAAAADwAACwAAQU5JTQYAAAAAAAAAAABBTk1GkAAAAAAAAAAA\
AA8AAAsAADIAAANBTFBIGwAAAAkXIBBIYascEaEhkE0o79gijuh/9AMAAAAAAABWUDggVAAAABAC\
AJ0BKhAADAABQCYlsAADXw9wL9BhXAAA/vsNMLXdvshnHhMMAm+nVtAGBwfIjUq//+dqTO//lJnf\
/7oF139mSAf//LhfhH/+K1d76OhaJNAAAEFOTUY6AAAAAAAAAAAAAAAAAAAAMgAAAEFMUEgCAAAA\
AABWUDggGAAAADQBAJ0BKgEAAQAAACYlpAADcAD+/TZoAEFOTUa2AAAAAAAAAAAADwAACwAAMgAA\
AkFMUEgYAAAABRcgEEhhAxwRoUGQbeNvshf1BBH9j7AnVlA4IH4AAACwAQCdASoQAAwAAUAmJbAA\
A18UJu4wAP71/n+ctzq/P/4njKMKIDyjuxfi50iv7pZDeTQL//+aLb6738/6x3/nzfzvfkhM//g8\
XD9xexsYvD3/bH/deP/5gP2AfsuDzb/v/H/8wH6XP3XB/Ov+rFv0ufsb6G/7GW/S5+4AAAA="))))

(defvar nl-image-webp-native-test--state 1)

(defun nl-image-webp-native-test--random (n)
  "Return a number below N from the seeded generator."
  (setq nl-image-webp-native-test--state
        (logand (+ (* nl-image-webp-native-test--state 1103515245) 12345) #x7fffffff))
  (% (ash nl-image-webp-native-test--state -8) n))

(defun nl-image-webp-native-test--byte (s at value)
  (concat (substring s 0 at) (unibyte-string value) (substring s (1+ at))))

(defun nl-image-webp-native-test--le32 (n)
  (unibyte-string (logand n 255) (logand (ash n -8) 255)
                  (logand (ash n -16) 255) (logand (ash n -24) 255)))

(defun nl-image-webp-native-test--damage (s)
  "Return a damaged copy of the file S."
  (let ((kind (nl-image-webp-native-test--random 6))
        (n (length s)))
    (cond
     ;; Bytes anywhere behind the container's head, or close to it.
     ((< kind 3)
      (dotimes (_ (1+ (nl-image-webp-native-test--random 4)))
        (let ((at (+ 20 (nl-image-webp-native-test--random
                         (if (= kind 2) (min 48 (- n 20)) (- n 20))))))
          (setq s (nl-image-webp-native-test--byte
                   s at (if (= (nl-image-webp-native-test--random 2) 0)
                            (logxor (aref s at) (ash 1 (nl-image-webp-native-test--random 8)))
                          (nl-image-webp-native-test--random 256))))))
      s)
     ;; The picture chunk cut short, with sizes which agree.
     ((and (= kind 3) (member (substring s 12 16) '("VP8 " "VP8L")))
      (let ((keep (+ 1 (nl-image-webp-native-test--random (- n 21)))))
        (concat "RIFF" (nl-image-webp-native-test--le32 (+ 12 keep (logand keep 1)))
                "WEBP" (substring s 12 16) (nl-image-webp-native-test--le32 keep)
                (substring s 20 (+ 20 keep))
                (if (= (logand keep 1) 1) (unibyte-string 0) ""))))
     ;; A run of one value, and a random tail.
     (t
      (let* ((at (+ 20 (nl-image-webp-native-test--random (- n 20))))
             (len (min (- n at) (1+ (nl-image-webp-native-test--random 40))))
             (v (if (= kind 4) (* 255 (nl-image-webp-native-test--random 2))
                  (nl-image-webp-native-test--random 256))))
        (concat (substring s 0 at)
                (if (= kind 4)
                    (apply #'unibyte-string (make-list len v))
                  (apply #'unibyte-string
                         (let (l) (dotimes (_ len) (push (nl-image-webp-native-test--random 256) l)) l)))
                (substring s (+ at len))))))))

(defun nl-image-webp-native-test--outcome (bytes native limits)
  "Decode BYTES with machine code if NATIVE; return the frames or the error."
  (let ((nl-image-native native))
    (condition-case err
        (cons 'ok (mapcar (lambda (frame)
                            (let ((p (nl-image-frame-picture frame)))
                              (list (nl-image-frame-delay frame)
                                    (nl-image-picture-width p)
                                    (nl-image-picture-height p)
                                    (nl-image-picture-data p))))
                          (apply #'nl-image-frames bytes limits)))
      (error err))))

(defun nl-image-webp-native-test--compare (pictures cases seed)
  "Decode CASES damaged copies of PICTURES both ways.
Return the numbers of the copies which differ and count the errors."
  (setq nl-image-webp-native-test--state seed)
  (let ((differ nil) (errors 0) (k (length pictures)))
    (dotimes (i cases)
      (let* ((s (cdr (nth (% i k) pictures)))
             (limits (cond
                      ;; Budgets which run out at various places.
                      ((= (% i 7) 3) (list :max-work (nl-image-webp-native-test--random 12000)))
                      (t (list :max-pixels 20000 :max-work 2000000))))
             (bad (if (= (% i 7) 3) s (nl-image-webp-native-test--damage s)))
             (lisp (nl-image-webp-native-test--outcome bad nil limits)))
        (unless (eq (car lisp) 'ok) (setq errors (1+ errors)))
        (unless (equal lisp (nl-image-webp-native-test--outcome bad t limits))
          (push i differ))))
    (cons (nreverse differ) errors)))

(defun nl-image-webp-native-test--available ()
  (and (nl-image-webp-native-p) (nl-image-vp8-native-p)))

(ert-deftest nl-image-webp-native-pictures ()
  (skip-unless (nl-image-webp-native-test--available))
  (dolist (p nl-image-webp-native-test--pictures)
    (let ((lisp (nl-image-webp-native-test--outcome (cdr p) nil nil)))
      (should (eq (car lisp) 'ok))
      (should (equal (cons (car p) lisp)
                     (cons (car p) (nl-image-webp-native-test--outcome (cdr p) t nil)))))))

(ert-deftest nl-image-webp-native-damaged ()
  (skip-unless (nl-image-webp-native-test--available))
  (let ((result (nl-image-webp-native-test--compare nl-image-webp-native-test--pictures 200 1)))
    (should-not (car result))
    ;; The damage is such that both errors and pictures occur.
    (should (< 20 (cdr result) 180))))

(provide 'nl-image-webp-native-test)
;;; nl-image-webp-native-test.el ends here
