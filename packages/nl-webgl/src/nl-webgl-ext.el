;;; nl-webgl-ext.el --- vertex array objects and instanced drawing -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; The functions of OES_vertex_array_object and ANGLE_instanced_arrays.

;;; Code:

(require 'nl-webgl-core)
(require 'nl-webgl-draw)

(defconst nl-webgl-VERTEX_ARRAY_BINDING_OES #x85B5)
(defconst nl-webgl-VERTEX_ATTRIB_ARRAY_DIVISOR_ANGLE #x88FE)

(defconst nl-webgl--max-instances 65536 "The most instances of one call.")

;;;; Vertex array objects.

(cl-defstruct (nl-webgl--vertex-array (:constructor nl-webgl--vertex-array-make) (:copier nil))
  "A vertex array object: the attribute arrays and the element buffer."
  owner (deleted nil) bound attribs element-buffer)

(defun nl-webgl--new-attribs ()
  "Return the attributes of a new vertex array."
  (let ((attribs (make-vector nl-webgl-max-attribs nil)))
    (dotimes (i nl-webgl-max-attribs)
      (aset attribs i (nl-webgl--attrib-make :current (vector 0.0 0.0 0.0 1.0))))
    attribs))

(defun nl-webgl-create-vertex-array (gl)
  "Return a new vertex array object of GL."
  (nl-webgl--check gl)
  (nl-webgl--vertex-array-make :owner gl :attribs (nl-webgl--new-attribs)))

(defun nl-webgl-bind-vertex-array (gl array)
  "Make ARRAY, or the default array when nil, the vertex array of GL."
  (nl-webgl--check gl)
  (when (or (not array) (nl-webgl--owned gl array #'nl-webgl--vertex-array-p))
    (let ((old (or (nl-webgl--context-vertex-array gl)
                   (setf (nl-webgl--context-default-array gl)
                         (or (nl-webgl--context-default-array gl)
                             (nl-webgl--vertex-array-make :owner gl)))))
          (new (or array (nl-webgl--context-default-array gl) nil)))
      (setf (nl-webgl--vertex-array-attribs old) (nl-webgl--context-attribs gl)
            (nl-webgl--vertex-array-element-buffer old) (nl-webgl--context-element-buffer gl))
      (unless new (setq new old))
      (unless (eq new old)
        ;; The constant values of attributes are state of the context, not
        ;; of the array.
        (dotimes (i nl-webgl-max-attribs)
          (setf (nl-webgl--attrib-current (aref (nl-webgl--vertex-array-attribs new) i))
                (nl-webgl--attrib-current (aref (nl-webgl--context-attribs gl) i))))
        (setf (nl-webgl--context-attribs gl) (nl-webgl--vertex-array-attribs new)
              (nl-webgl--context-element-buffer gl)
              (nl-webgl--vertex-array-element-buffer new)))
      (when array (setf (nl-webgl--vertex-array-bound array) t))
      (setf (nl-webgl--context-vertex-array gl) array)))
  nil)

(defun nl-webgl-delete-vertex-array (gl array)
  "Delete the vertex array ARRAY."
  (nl-webgl--check gl)
  (when (and array (nl-webgl--vertex-array-p array)
             (eq (nl-webgl--vertex-array-owner array) gl)
             (not (nl-webgl--vertex-array-deleted array)))
    (when (eq (nl-webgl--context-vertex-array gl) array)
      (nl-webgl-bind-vertex-array gl nil))
    (setf (nl-webgl--vertex-array-deleted array) t))
  nil)

(defun nl-webgl-is-vertex-array (gl array)
  "Non-nil when ARRAY is a vertex array of GL that has been bound."
  (nl-webgl--check gl)
  (and (nl-webgl--vertex-array-p array)
       (eq (nl-webgl--vertex-array-owner array) gl)
       (not (nl-webgl--vertex-array-deleted array))
       (nl-webgl--vertex-array-bound array)
       t))

;;;; Instances.

(defun nl-webgl-vertex-attrib-divisor (gl index divisor)
  "Advance the attribute INDEX once every DIVISOR instances; 0 for every vertex."
  (nl-webgl--check gl)
  (setq index (nl-webgl--int index) divisor (nl-webgl--int divisor))
  (if (or (< index 0) (>= index nl-webgl-max-attribs) (< divisor 0))
      (nl-webgl--error gl nl-webgl-INVALID_VALUE)
    (setf (nl-webgl--attrib-divisor (aref (nl-webgl--context-attribs gl) index)) divisor))
  nil)

(defun nl-webgl--instanced (gl count primcount draw)
  "Call DRAW once for each of PRIMCOUNT instances of COUNT vertices."
  (setq count (nl-webgl--int count) primcount (nl-webgl--int primcount))
  (let ((program (nl-webgl--context-program gl))
        (arrays 0)
        (each-vertex 0))
    (when program
      (let ((attributes (nl-webgl--program-attributes program)))
        (dotimes (i (length attributes))
          (let ((a (aref (nl-webgl--context-attribs gl) (aref (aref attributes i) 5))))
            (when (nl-webgl--attrib-enabled a)
              (setq arrays (1+ arrays))
              (when (= (nl-webgl--attrib-divisor a) 0)
                (setq each-vertex (1+ each-vertex))))))))
    (cond
     ((< primcount 0) (nl-webgl--error gl nl-webgl-INVALID_VALUE))
     ((and (> arrays 0) (= each-vertex 0)) (nl-webgl--error gl nl-webgl-INVALID_OPERATION))
     ((or (> primcount nl-webgl--max-instances)
          (> (* (max 0 count) primcount) nl-webgl--max-vertices))
      (nl-webgl--fail "too many instances"))
     (t (let ((i 0)
              (errors (length (nl-webgl--context-errors gl))))
          ;; A call which records an error draws nothing more.
          (while (and (< i primcount)
                      (= errors (length (nl-webgl--context-errors gl))))
            (let ((nl-webgl--instance i)) (funcall draw))
            (setq i (1+ i)))))))
  nil)

(defun nl-webgl-draw-arrays-instanced (gl mode first count primcount)
  "Draw PRIMCOUNT instances of `nl-webgl-draw-arrays'."
  (nl-webgl--check gl)
  (nl-webgl--instanced gl count primcount
                       (lambda () (nl-webgl-draw-arrays gl mode first count))))

(defun nl-webgl-draw-elements-instanced (gl mode count type offset primcount)
  "Draw PRIMCOUNT instances of `nl-webgl-draw-elements'."
  (nl-webgl--check gl)
  (nl-webgl--instanced gl count primcount
                       (lambda () (nl-webgl-draw-elements gl mode count type offset))))

(provide 'nl-webgl-ext)
;;; nl-webgl-ext.el ends here
