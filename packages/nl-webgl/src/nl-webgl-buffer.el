;;; nl-webgl-buffer.el --- buffers and vertex attributes -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; Buffer objects hold the data as it was given (a typed view) and convert to
;; little-endian bytes only when another element type is asked for.

;;; Code:

(require 'nl-webgl-core)

(declare-function nl-webgl2--half "nl-webgl2-texture" (bits))
(declare-function nl-webgl2--bind-buffer "nl-webgl2" (gl target buffer))
(declare-function nl-webgl2--unbind-buffer "nl-webgl2" (gl buffer))
(declare-function nl-webgl2--buffer-at "nl-webgl2" (gl target))

(defun nl-webgl--type-size (type)
  "Return the size in bytes of an element of TYPE, or nil."
  (cond ((memql type (list nl-webgl-BYTE nl-webgl-UNSIGNED_BYTE)) 1)
        ((memql type (list nl-webgl-SHORT nl-webgl-UNSIGNED_SHORT #x140B)) 2) ; HALF_FLOAT
        ((memql type (list nl-webgl-FLOAT nl-webgl-INT nl-webgl-UNSIGNED_INT)) 4)))

;; NeLisp has no `frexp' or `ldexp' without its editor image.  Every step
;; below multiplies or divides by a power of two inside the range of normal
;; doubles, so the results are exact.

(defun nl-webgl--scale (x n)
  "Return the float X times 2 to the power N."
  (while (> n 30) (setq x (* x 1073741824.0) n (- n 30)))
  (while (< n -30) (setq x (/ x 1073741824.0) n (+ n 30)))
  (if (< n 0) (/ x (ash 1 (- n))) (* x (ash 1 n))))

(defun nl-webgl--frexp (x)
  "Return (F . E) with the positive finite X = F * 2^E and F in [0.5, 1)."
  (let ((e 0))
    (while (>= x 1073741824.0) (setq x (/ x 1073741824.0) e (+ e 30)))
    (while (< x 9.313225746154785e-10) (setq x (* x 1073741824.0) e (- e 30)))
    (while (>= x 1.0) (setq x (* x 0.5) e (1+ e)))
    (while (< x 0.5) (setq x (* x 2.0) e (1- e)))
    (cons x e)))

(defun nl-webgl--float-bits (x)
  "Return the IEEE single precision bits of the float X."
  (cond ((/= x x) #x7fc00000)
        ((= x 0.0) (if (< (/ 1.0 x) 0) #x80000000 0))
        (t (let ((sign (if (< x 0) #x80000000 0))
                 (a (abs x)))
             (if (>= a 3.4028235677973366e38)
                 (logior sign #x7f800000)
               (let* ((fe (nl-webgl--frexp a))
                      (e (+ (cdr fe) 126)))
                 (if (<= e 0)
                     ;; Denormal; rounding up to 2^23 gives the smallest normal.
                     (logior sign (round (nl-webgl--scale a 149)))
                   (let ((m (round (nl-webgl--scale (- (* (car fe) 2.0) 1.0) 23))))
                     (when (= m #x800000) (setq m 0 e (1+ e)))
                     (if (>= e 255) (logior sign #x7f800000)
                       (logior sign (ash e 23) m))))))))))

(defun nl-webgl--bits-float (bits)
  "Return the float whose IEEE single precision bits are BITS."
  (let* ((e (logand (ash bits -23) 255))
         (m (logand bits #x7fffff))
         (v (cond ((= e 0) (nl-webgl--scale (float m) -149))
                  ((= e 255) (if (= m 0) 1.0e+INF 0.0e+NaN))
                  (t (nl-webgl--scale (float (+ m #x800000)) (- e 150))))))
    (if (= (logand bits #x80000000) 0) v (- v))))

(defun nl-webgl--encode (type data)
  "Return the little-endian bytes of the vector DATA of TYPE."
  (let* ((size (nl-webgl--type-size type))
         (n (length data))
         (bytes (make-vector (* n size) 0))
         (i 0))
    (while (< i n)
      (let ((v (if (= type nl-webgl-FLOAT)
                   (nl-webgl--float-bits (aref data i))
                 (aref data i)))
            (at (* i size)))
        (aset bytes at (logand v 255))
        (when (> size 1)
          (aset bytes (+ at 1) (logand (ash v -8) 255))
          (when (> size 2)
            (aset bytes (+ at 2) (logand (ash v -16) 255))
            (aset bytes (+ at 3) (logand (ash v -24) 255)))))
      (setq i (1+ i)))
    bytes))

(defun nl-webgl--decode (type bytes)
  "Return the vector of elements of TYPE held by the vector BYTES."
  (let* ((size (nl-webgl--type-size type))
         (n (/ (length bytes) size))
         (data (make-vector n 0))
         (signed (memql type (list nl-webgl-BYTE nl-webgl-SHORT nl-webgl-INT)))
         (i 0))
    (while (< i n)
      (let* ((at (* i size))
             (v (cond ((= size 1) (aref bytes at))
                      ((= size 2) (logior (aref bytes at) (ash (aref bytes (+ at 1)) 8)))
                      (t (logior (aref bytes at) (ash (aref bytes (+ at 1)) 8)
                                 (ash (aref bytes (+ at 2)) 16)
                                 (ash (aref bytes (+ at 3)) 24))))))
        (cond ((= type nl-webgl-FLOAT) (setq v (nl-webgl--bits-float v)))
              ((= type #x140B) (setq v (nl-webgl2--half v)))
              ((and signed (>= v (ash 1 (1- (* 8 size)))))
               (setq v (- v (ash 1 (* 8 size))))))
        (aset data i v))
      (setq i (1+ i)))
    data))

(defun nl-webgl--buffer-bytes (buffer)
  "Return the byte vector of BUFFER, making it from the view if needed."
  (or (nl-webgl--buffer-raw buffer)
      (let* ((view (car (nl-webgl--buffer-views buffer)))
             (bytes (nl-webgl--encode (car view) (cdr view))))
        (setf (nl-webgl--buffer-raw buffer) bytes))))

(defun nl-webgl--view (buffer type)
  "Return the vector of elements of TYPE of BUFFER, starting at byte 0."
  (let ((found (assq type (nl-webgl--buffer-views buffer))))
    (if found (cdr found)
      (let ((data (nl-webgl--decode type (nl-webgl--buffer-bytes buffer))))
        (push (cons type data) (nl-webgl--buffer-views buffer))
        data))))

(defun nl-webgl--owned (gl object predicate)
  "Return OBJECT if it satisfies PREDICATE, was made by GL and is not deleted.
Signal for another type; record INVALID_OPERATION and return nil otherwise."
  (unless (funcall predicate object)
    (nl-webgl--fail "wrong kind of WebGL object"))
  (let ((owner (aref object 1))
        (deleted (aref object 2)))
    (if (and (eq owner gl) (not deleted)) object
      (nl-webgl--error gl nl-webgl-INVALID_OPERATION))))

(defun nl-webgl-create-buffer (gl)
  "Return a new buffer object."
  (nl-webgl--check gl)
  (nl-webgl--buffer-make :owner gl))

(defun nl-webgl-is-buffer (gl buffer)
  "Non-nil when BUFFER is a buffer of GL that has been bound and not deleted."
  (nl-webgl--check gl)
  (and (nl-webgl--buffer-p buffer) (eq (nl-webgl--buffer-owner buffer) gl)
       (not (nl-webgl--buffer-deleted buffer))
       (and (nl-webgl--buffer-target buffer) t)))

(defun nl-webgl-bind-buffer (gl target buffer)
  "Bind BUFFER, or nil, to TARGET."
  (nl-webgl--check gl)
  (cond
   ((and (nl-webgl--context-es3 gl) (nl-webgl2--bind-buffer gl target buffer)) nil)
   ((not (memql target (list nl-webgl-ARRAY_BUFFER nl-webgl-ELEMENT_ARRAY_BUFFER)))
    (nl-webgl--error gl nl-webgl-INVALID_ENUM))
   ((and buffer (not (nl-webgl--owned gl buffer #'nl-webgl--buffer-p))) nil)
   ((and buffer (nl-webgl--buffer-target buffer)
         (/= (nl-webgl--buffer-target buffer) target))
    (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
   (t (when buffer (setf (nl-webgl--buffer-target buffer) target))
      (if (= target nl-webgl-ARRAY_BUFFER)
          (setf (nl-webgl--context-array-buffer gl) buffer)
        (setf (nl-webgl--context-element-buffer gl) buffer))
      nil)))

(defun nl-webgl-delete-buffer (gl buffer)
  "Delete BUFFER and unbind it."
  (nl-webgl--check gl)
  (when (and buffer (nl-webgl--buffer-p buffer) (eq (nl-webgl--buffer-owner buffer) gl))
    (nl-webgl--release gl buffer)
    (setf (nl-webgl--buffer-deleted buffer) t
          (nl-webgl--buffer-raw buffer) nil
          (nl-webgl--buffer-views buffer) nil)
    (when (eq (nl-webgl--context-array-buffer gl) buffer)
      (setf (nl-webgl--context-array-buffer gl) nil))
    (when (eq (nl-webgl--context-element-buffer gl) buffer)
      (setf (nl-webgl--context-element-buffer gl) nil))
    (let ((attribs (nl-webgl--context-attribs gl))
          (i 0))
      (while (< i nl-webgl-max-attribs)
        (when (eq (nl-webgl--attrib-buffer (aref attribs i)) buffer)
          (setf (nl-webgl--attrib-buffer (aref attribs i)) nil))
        (setq i (1+ i))))
    (when (nl-webgl--context-es3 gl) (nl-webgl2--unbind-buffer gl buffer))
    nil))

(defun nl-webgl--bound-buffer (gl target)
  "Return the buffer of GL bound to TARGET, or record the error and return nil."
  (cond ((eql target nl-webgl-ARRAY_BUFFER)
         (or (nl-webgl--context-array-buffer gl)
             (nl-webgl--error gl nl-webgl-INVALID_OPERATION)))
        ((eql target nl-webgl-ELEMENT_ARRAY_BUFFER)
         (or (nl-webgl--context-element-buffer gl)
             (nl-webgl--error gl nl-webgl-INVALID_OPERATION)))
        ((nl-webgl--context-es3 gl)
         (or (nl-webgl2--buffer-at gl target)
             (nl-webgl--error gl nl-webgl-INVALID_OPERATION)))
        (t (nl-webgl--error gl nl-webgl-INVALID_ENUM))))

(defun nl-webgl--source (data)
  "Return (TYPE . VECTOR) for DATA: a typed array or a unibyte string."
  (cond ((nl-webgl-array-p data) (cons (nl-webgl--array-type data) (nl-webgl--array-data data)))
        ((and (stringp data) (not (multibyte-string-p data)))
         (when (> (length data) nl-webgl--max-array) (nl-webgl--fail "data too long"))
         (cons nl-webgl-UNSIGNED_BYTE (vconcat data)))
        (t (nl-webgl--fail "data must be a typed array or a unibyte string"))))

(defun nl-webgl-buffer-data (gl target data usage)
  "Set the contents of the buffer bound to TARGET.
DATA is a typed array, a unibyte string or a size in bytes (zero filled).
USAGE is STREAM_DRAW, STATIC_DRAW or DYNAMIC_DRAW."
  (nl-webgl--check gl)
  (let ((buffer (nl-webgl--bound-buffer gl target)))
    (cond
     ((null buffer) nil)
     ((not (or (memql usage (list nl-webgl-STREAM_DRAW nl-webgl-STATIC_DRAW
                                  nl-webgl-DYNAMIC_DRAW))
               ;; The READ and COPY usages of WebGL 2.
               (and (nl-webgl--context-es3 gl)
                    (memql usage '(#x88E1 #x88E2 #x88E5 #x88E6 #x88E9 #x88EA)))))
      (nl-webgl--error gl nl-webgl-INVALID_ENUM))
     ((integerp data)
      (cond ((< data 0) (nl-webgl--error gl nl-webgl-INVALID_VALUE))
            ((> data nl-webgl--max-array) (nl-webgl--error gl nl-webgl-OUT_OF_MEMORY))
            (t (setf (nl-webgl--buffer-raw buffer) (make-vector data 0)
                     (nl-webgl--buffer-views buffer) nil
                     (nl-webgl--buffer-size buffer) data
                     (nl-webgl--buffer-usage buffer) usage)
               (nl-webgl--discard gl buffer))))
     (t (let* ((source (nl-webgl--source data))
               (size (* (length (cdr source)) (nl-webgl--type-size (car source)))))
          (if (> size nl-webgl--max-array)
              (nl-webgl--error gl nl-webgl-OUT_OF_MEMORY)
            (setf (nl-webgl--buffer-raw buffer) nil
                  (nl-webgl--buffer-views buffer)
                  (list (cons (car source) (copy-sequence (cdr source))))
                  (nl-webgl--buffer-size buffer) size
                  (nl-webgl--buffer-usage buffer) usage)
            (nl-webgl--discard gl buffer)
            nil))))))

(defun nl-webgl-buffer-sub-data (gl target offset data)
  "Overwrite the bytes at OFFSET of the buffer bound to TARGET with DATA."
  (nl-webgl--check gl)
  (setq offset (nl-webgl--int offset))
  (let ((buffer (nl-webgl--bound-buffer gl target)))
    (when buffer
      (let* ((source (nl-webgl--source data))
             (type (car source))
             (values (cdr source))
             (unit (nl-webgl--type-size type)))
        (if (or (< offset 0)
                (> (+ offset (* unit (length values))) (nl-webgl--buffer-size buffer)))
            (nl-webgl--error gl nl-webgl-INVALID_VALUE)
          (let ((views (nl-webgl--buffer-views buffer)))
            (if (and (null (nl-webgl--buffer-raw buffer))
                     (null (cdr views)) (eql (car (car views)) type)
                     (= (% offset unit) 0))
                ;; The only representation: update it in place.
                (let ((view (cdr (car views)))
                      (at (/ offset unit))
                      (i 0))
                  (while (< i (length values))
                    (aset view (+ at i) (aref values i))
                    (setq i (1+ i))))
              (let ((bytes (nl-webgl--buffer-bytes buffer))
                    (new (nl-webgl--encode type values))
                    (i 0))
                (while (< i (length new))
                  (aset bytes (+ offset i) (aref new i))
                  (setq i (1+ i)))
                (setf (nl-webgl--buffer-views buffer) nil))))
          (nl-webgl--discard gl buffer)
          nil)))))

(defun nl-webgl-get-buffer-parameter (gl target pname)
  "Return the BUFFER_SIZE or BUFFER_USAGE (PNAME) of the buffer at TARGET."
  (nl-webgl--check gl)
  (let ((buffer (nl-webgl--bound-buffer gl target)))
    (cond ((null buffer) nil)
          ((eql pname nl-webgl-BUFFER_SIZE) (nl-webgl--buffer-size buffer))
          ((eql pname nl-webgl-BUFFER_USAGE) (nl-webgl--buffer-usage buffer))
          (t (nl-webgl--error gl nl-webgl-INVALID_ENUM)))))

;;;; Vertex attributes.

(defun nl-webgl--attrib (gl index)
  "Return the attribute state of location INDEX, or record INVALID_VALUE."
  (nl-webgl--check gl)
  (if (and (integerp index) (< -1 index nl-webgl-max-attribs))
      (aref (nl-webgl--context-attribs gl) index)
    (nl-webgl--error gl nl-webgl-INVALID_VALUE)))

(defun nl-webgl-enable-vertex-attrib-array (gl index)
  "Read attribute INDEX from its buffer when drawing."
  (let ((a (nl-webgl--attrib gl index)))
    (when a (setf (nl-webgl--attrib-enabled a) t) nil)))

(defun nl-webgl-disable-vertex-attrib-array (gl index)
  "Use the constant value of attribute INDEX when drawing."
  (let ((a (nl-webgl--attrib gl index)))
    (when a (setf (nl-webgl--attrib-enabled a) nil) nil)))

(defun nl-webgl-vertex-attrib-pointer (gl index size type normalized stride offset)
  "Describe where attribute INDEX is read in the bound ARRAY_BUFFER.
SIZE components of TYPE, NORMALIZED to [0,1] or [-1,1] when they are
integers, STRIDE bytes apart (0: tightly packed), from byte OFFSET."
  (let ((a (nl-webgl--attrib gl index))
        (unit (nl-webgl--type-size type)))
    (when a
      (setq size (nl-webgl--int size) stride (nl-webgl--int stride)
            offset (nl-webgl--int offset))
      (cond
       ((not (or (memql type (list nl-webgl-BYTE nl-webgl-UNSIGNED_BYTE nl-webgl-SHORT
                                   nl-webgl-UNSIGNED_SHORT nl-webgl-FLOAT))
                 ;; INT, UNSIGNED_INT and HALF_FLOAT of WebGL 2.
                 (and (nl-webgl--context-es3 gl)
                      (memql type (list nl-webgl-INT nl-webgl-UNSIGNED_INT #x140B)))))
        (nl-webgl--error gl nl-webgl-INVALID_ENUM))
       ((or (< size 1) (> size 4) (< stride 0) (> stride 255) (< offset 0))
        (nl-webgl--error gl nl-webgl-INVALID_VALUE))
       ((or (/= (% stride unit) 0) (/= (% offset unit) 0)
            (and (null (nl-webgl--context-array-buffer gl)) (/= offset 0)))
        (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
       (t (setf (nl-webgl--attrib-size a) size
                (nl-webgl--attrib-type a) type
                (nl-webgl--attrib-normalized a) (and normalized t)
                (nl-webgl--attrib-stride a) stride
                (nl-webgl--attrib-offset a) offset
                (nl-webgl--attrib-buffer a) (nl-webgl--context-array-buffer gl))
          nil)))))

(defun nl-webgl--set-constant (gl index x y z w)
  "Set the constant value of attribute INDEX to X Y Z W."
  (let ((a (nl-webgl--attrib gl index)))
    (when a
      (let ((v (nl-webgl--attrib-current a)))
        (aset v 0 (nl-webgl--num x)) (aset v 1 (nl-webgl--num y))
        (aset v 2 (nl-webgl--num z)) (aset v 3 (nl-webgl--num w)))
      nil)))

(defun nl-webgl-vertex-attrib1f (gl index x)
  "Set the constant value of attribute INDEX to X 0 0 1."
  (nl-webgl--set-constant gl index x 0 0 1))
(defun nl-webgl-vertex-attrib2f (gl index x y)
  "Set the constant value of attribute INDEX to X Y 0 1."
  (nl-webgl--set-constant gl index x y 0 1))
(defun nl-webgl-vertex-attrib3f (gl index x y z)
  "Set the constant value of attribute INDEX to X Y Z 1."
  (nl-webgl--set-constant gl index x y z 1))
(defun nl-webgl-vertex-attrib4f (gl index x y z w)
  "Set the constant value of attribute INDEX to X Y Z W."
  (nl-webgl--set-constant gl index x y z w))

(defun nl-webgl--vector (values count)
  "Return VALUES (typed array, vector or list) as a vector of COUNT or more."
  (let ((v (cond ((nl-webgl-array-p values) (nl-webgl--array-data values))
                 ((vectorp values) values)
                 ((listp values) (vconcat values))
                 (t (nl-webgl--fail "list, vector or typed array expected")))))
    (when (< (length v) count) (nl-webgl--fail "%d values expected" count))
    v))

(defun nl-webgl-vertex-attrib1fv (gl index values)
  "Like `nl-webgl-vertex-attrib1f' with VALUES in a sequence."
  (let ((v (nl-webgl--vector values 1)))
    (nl-webgl-vertex-attrib1f gl index (aref v 0))))
(defun nl-webgl-vertex-attrib2fv (gl index values)
  "Like `nl-webgl-vertex-attrib2f' with VALUES in a sequence."
  (let ((v (nl-webgl--vector values 2)))
    (nl-webgl-vertex-attrib2f gl index (aref v 0) (aref v 1))))
(defun nl-webgl-vertex-attrib3fv (gl index values)
  "Like `nl-webgl-vertex-attrib3f' with VALUES in a sequence."
  (let ((v (nl-webgl--vector values 3)))
    (nl-webgl-vertex-attrib3f gl index (aref v 0) (aref v 1) (aref v 2))))
(defun nl-webgl-vertex-attrib4fv (gl index values)
  "Like `nl-webgl-vertex-attrib4f' with VALUES in a sequence."
  (let ((v (nl-webgl--vector values 4)))
    (nl-webgl-vertex-attrib4f gl index (aref v 0) (aref v 1) (aref v 2) (aref v 3))))

(defun nl-webgl-get-vertex-attrib (gl index pname)
  "Return the property PNAME of attribute INDEX."
  (let ((a (nl-webgl--attrib gl index)))
    (when a
      (cond ((eql pname nl-webgl-VERTEX_ATTRIB_ARRAY_ENABLED) (nl-webgl--attrib-enabled a))
            ;; VERTEX_ATTRIB_ARRAY_DIVISOR_ANGLE
            ((and (eql pname #x88FE)
                  (member "ANGLE_instanced_arrays" (nl-webgl--context-extensions gl)))
             (nl-webgl--attrib-divisor a))
            ((eql pname nl-webgl-VERTEX_ATTRIB_ARRAY_SIZE) (nl-webgl--attrib-size a))
            ((eql pname nl-webgl-VERTEX_ATTRIB_ARRAY_STRIDE) (nl-webgl--attrib-stride a))
            ((eql pname nl-webgl-VERTEX_ATTRIB_ARRAY_TYPE) (nl-webgl--attrib-type a))
            ((eql pname nl-webgl-VERTEX_ATTRIB_ARRAY_NORMALIZED)
             (nl-webgl--attrib-normalized a))
            ((eql pname nl-webgl-VERTEX_ATTRIB_ARRAY_BUFFER_BINDING)
             (nl-webgl--attrib-buffer a))
            ((eql pname nl-webgl-CURRENT_VERTEX_ATTRIB)
             (copy-sequence (nl-webgl--attrib-current a)))
            (t (nl-webgl--error gl nl-webgl-INVALID_ENUM))))))

(defun nl-webgl-get-vertex-attrib-offset (gl index pname)
  "Return the byte offset of attribute INDEX; PNAME is VERTEX_ATTRIB_ARRAY_POINTER."
  (let ((a (nl-webgl--attrib gl index)))
    (when a
      (if (eql pname nl-webgl-VERTEX_ATTRIB_ARRAY_POINTER)
          (nl-webgl--attrib-offset a)
        (nl-webgl--error gl nl-webgl-INVALID_ENUM)))))

(provide 'nl-webgl-buffer)
;;; nl-webgl-buffer.el ends here
