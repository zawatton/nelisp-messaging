;;; nl-glsl-link.el --- link a vertex and a fragment shader -*- lexical-binding: t; -*-

;; This file is part of nl-glsl.

;; nl-glsl is free software: you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by the
;; Free Software Foundation, either version 3 of the License, or (at your
;; option) any later version.
;;
;; nl-glsl is distributed in the hope that it will be useful, but WITHOUT
;; ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
;; FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License
;; for more details.
;;
;; You should have received a copy of the GNU General Public License along
;; with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Matches the interfaces of two shaders and lays out their data in flat
;; float vectors; README.org describes the layout.
;;
;; The members of uniform blocks are part of the uniform vector too: a caller
;; fills them from its buffers before a draw, as `nl-glsl-program-blocks'
;; says.  That is a list of (NAME SIZE MEMBERS STAGES): NAME is the block's,
;; with [I] for a block array; SIZE the bytes of its std140 layout; STAGES a
;; list of `vertex' and `fragment'; MEMBERS a list of vectors
;; [NAME TYPE COUNT FLOAT-OFFSET BYTE-OFFSET ARRAY-STRIDE MATRIX-STRIDE ROW-MAJOR].

;;; Code:

(require 'cl-lib)
(require 'nl-glsl-types)
(require 'nl-glsl-ir)
(require 'nl-glsl-lisp)

(defconst nl-glsl--max-attributes 16 "Attribute locations of a program.")
(defconst nl-glsl--max-varying-vectors 30 "Varying vectors of a program.")
(defconst nl-glsl--max-uniform-vectors 1024 "Uniform vectors of one stage.")
(defconst nl-glsl--max-textures 32 "Sampler uniforms of a program.")
(defconst nl-glsl--max-outputs 4 "Draw buffers of a 3.00 fragment shader.")
(defconst nl-glsl--max-cost 60000 "Largest syntax tree of a stage after inlining.")

(cl-defstruct (nl-glsl-program (:constructor nl-glsl--make-program) (:copier nil))
  vertex fragment
  ;; Lists of vectors [NAME TYPE SIZE OFFSET-OR-LOCATION].
  attributes uniforms varyings
  ;; Lengths of the float vectors.
  attribute-size uniform-size varying-size
  plan
  blocks)

(defun nl-glsl--link-fail (fmt &rest args)
  "Signal a link error made from FMT and ARGS."
  (signal 'nl-glsl-error (list (format "ERROR: link: %s\n" (apply #'format fmt args)))))

(defun nl-glsl--cost (fn memo)
  "Return the size of FN with its calls inlined, using the table MEMO."
  (or (gethash fn memo)
      (let ((total 0))
        (cl-labels ((walk (x)
                      (when (consp x)
                        (setq total (1+ total))
                        (when (and (eq (car x) 'call) (nl-glsl-function-p (nth 2 x)))
                          (setq total (+ total (nl-glsl--cost (nth 2 x) memo))))
                        (when (> total nl-glsl--max-cost)
                          (nl-glsl--link-fail "shader is too large after inlining"))
                        (while (consp x)
                          (walk (car x))
                          (setq x (cdr x))))))
          (walk (nl-glsl-function-body fn)))
        (puthash fn total memo))))

(defun nl-glsl--used-globals (shader)
  "Return a table of the globals that code reachable from main mentions."
  (let ((table (make-hash-table :test 'eq)))
    (nl-glsl--walk-bodies (nl-glsl-shader-main shader)
                          (lambda (body) (nl-glsl--find-used body table)))
    table))

(defun nl-glsl--globals-of (shader storage)
  "Return the globals of SHADER with STORAGE."
  (cl-remove-if-not (lambda (v) (eq (nl-glsl-var-storage v) storage))
                    (nl-glsl-shader-globals shader)))

(defun nl-glsl--same-type (a b)
  "Non-nil if the types A and B of two shaders match."
  (pcase a
    (`(array ,elt ,n)
     (and (nl-glsl--array-p b) (= n (nth 2 b)) (nl-glsl--same-type elt (nth 1 b))))
    (`(struct ,name ,fields ,_)
     (and (nl-glsl--struct-p b)
          (equal name (nth 1 b))
          (= (length fields) (length (nth 2 b)))
          (cl-every (lambda (x y) (and (equal (car x) (car y))
                                       (nl-glsl--same-type (cdr x) (cdr y))))
                    fields (nth 2 b))))
    (_ (eq a b))))

(defun nl-glsl--find-var (name list)
  "Return the variable called NAME in LIST."
  (cl-find name list :key #'nl-glsl-var-name :test #'equal))

(defun nl-glsl--vectors (type)
  "Return the number of vec4 registers TYPE takes."
  (pcase type
    (`(array ,elt ,n) (* n (nl-glsl--vectors elt)))
    (`(struct ,_ ,fields ,_)
     (cl-loop for f in fields sum (nl-glsl--vectors (cdr f))))
    (_ (if (nl-glsl--matrix-p type) (nl-glsl--cols type) 1))))

(defun nl-glsl--entries (name type offset)
  "Return the active entries of the uniform NAME of TYPE at OFFSET."
  (pcase type
    ((and `(array ,elt ,n) (guard (nl-glsl--base elt)))
     (list (vector (concat name "[0]") elt n offset)))
    (`(array ,elt ,n)
     (let ((size (nl-glsl--size elt)) (out nil))
       (dotimes (i n)
         (push (nl-glsl--entries (format "%s[%d]" name i) elt (+ offset (* i size))) out))
       (apply #'append (nreverse out))))
    (`(struct ,_ ,fields ,_)
     (let ((out nil))
       (dolist (f fields (apply #'append (nreverse out)))
         (push (nl-glsl--entries (concat name "." (car f)) (cdr f) offset) out)
         (setq offset (+ offset (nl-glsl--size (cdr f)))))))
    (_ (list (vector name type 1 offset)))))

(defun nl-glsl--link-varyings (vs fs vused fused capture)
  "Match the varyings of the shaders VS and FS with used tables VUSED and FUSED.
Outputs named in CAPTURE are passed on too.
Return the list of those passed on, with their offsets, and the total size."
  (ignore vused)
  (let ((outputs (nl-glsl--globals-of vs 'varying))
        (inputs (nl-glsl--globals-of fs 'varying))
        (list nil) (offset 0) (vectors 0))
    (dolist (in inputs)
      (let ((out (nl-glsl--find-var (nl-glsl-var-name in) outputs)))
        (cond
         (out
          (unless (nl-glsl--same-type (nl-glsl-var-type in) (nl-glsl-var-type out))
            (nl-glsl--link-fail "types of varying '%s' differ" (nl-glsl-var-name in)))
          (unless (eq (and (nl-glsl-var-invariant in) t) (and (nl-glsl-var-invariant out) t))
            (when (< (nl-glsl-shader-version vs) 300)
              (nl-glsl--link-fail "invariance of varying '%s' differs" (nl-glsl-var-name in))))
          (unless (eq (eq (nl-glsl-var-interp in) 'flat) (eq (nl-glsl-var-interp out) 'flat))
            (nl-glsl--link-fail "interpolation of varying '%s' differs" (nl-glsl-var-name in))))
         ((nl-glsl-var-used in)
          (nl-glsl--link-fail "varying '%s' is not declared in the vertex shader"
                              (nl-glsl-var-name in))))))
    (dolist (out outputs)
      (let ((in (nl-glsl--find-var (nl-glsl-var-name out) inputs))
            (name (nl-glsl-var-name out))
            (type (nl-glsl-var-type out)))
        (when (or (and in (gethash in fused)) (member name capture))
          (push (vector name
                        (if (nl-glsl--array-p type) (nth 1 type) type)
                        (if (nl-glsl--array-p type) (nth 2 type) 1)
                        offset
                        (eq (nl-glsl-var-interp out) 'flat))
                list)
          (setq offset (+ offset (nl-glsl--size type))
                vectors (+ vectors (nl-glsl--vectors type))))))
    (when (> vectors nl-glsl--max-varying-vectors)
      (nl-glsl--link-fail "too many varyings"))
    (cons (nreverse list) offset)))

(defun nl-glsl--std140-shape (type row-major)
  "Return (ALIGNMENT . BYTES) of TYPE in a std140 block with ROW-MAJOR matrices."
  (pcase type
    (`(array ,elt ,n)
     (let* ((e (nl-glsl--std140-shape elt row-major))
            (align (* 16 (/ (+ (car e) 15) 16)))
            (stride (* align (/ (+ (cdr e) align -1) align))))
       (cons align (* n stride))))
    (`(struct ,_ ,fields ,_)
     (let ((align 16) (at 0))
       (dolist (f fields)
         (let ((s (nl-glsl--std140-shape (cdr f) row-major)))
           (setq align (max align (car s))
                 at (+ (* (car s) (/ (+ at (car s) -1) (car s))) (cdr s)))))
       (cons align (* align (/ (+ at align -1) align)))))
    (_ (if (nl-glsl--matrix-p type)
           (cons 16 (* 16 (if row-major (nl-glsl--rows type) (nl-glsl--cols type))))
         (pcase (nl-glsl--rows type)
           (1 (cons 4 4)) (2 (cons 8 8)) (n (cons 16 (* 4 n))))))))

(defun nl-glsl--std140-members (name type row-major float byte)
  "Return the member vectors of NAME of TYPE at FLOAT and BYTE offsets."
  (pcase type
    ((and `(array ,elt ,n) (guard (nl-glsl--base elt)))
     (let ((stride (/ (cdr (nl-glsl--std140-shape type row-major)) n)))
       (list (vector (concat name "[0]") elt n float byte stride
                     (if (nl-glsl--matrix-p elt) 16 0)
                     (and row-major (nl-glsl--matrix-p elt))))))
    (`(array ,elt ,n)
     (let ((stride (/ (cdr (nl-glsl--std140-shape type row-major)) n))
           (size (nl-glsl--size elt))
           (out nil))
       (dotimes (i n)
         (push (nl-glsl--std140-members (format "%s[%d]" name i) elt row-major
                                        (+ float (* i size)) (+ byte (* i stride)))
               out))
       (apply #'append (nreverse out))))
    (`(struct ,_ ,fields ,_)
     (let ((at byte) (out nil))
       (dolist (f fields (apply #'append (nreverse out)))
         (let ((s (nl-glsl--std140-shape (cdr f) row-major)))
           (setq at (* (car s) (/ (+ at (car s) -1) (car s))))
           (push (nl-glsl--std140-members (concat name "." (car f)) (cdr f) row-major float at)
                 out)
           (setq at (+ at (cdr s))
                 float (+ float (nl-glsl--size (cdr f))))))))
    (_ (list (vector name type 1 float byte 0 (if (nl-glsl--matrix-p type) 16 0)
                     (and row-major (nl-glsl--matrix-p type)))))))

(defun nl-glsl--block-layout (block float)
  "Return (MEMBERS SIZE OFFSETS) of one instance of BLOCK, at FLOAT.
OFFSETS are the float offsets of its members, in order."
  (let ((at 0) (out nil) (offsets nil)
        (prefix (if (plist-get block :instance) (concat (plist-get block :name) ".") "")))
    (cl-loop for f in (plist-get block :members)
             for row-major in (plist-get block :row-major)
             do (let ((s (nl-glsl--std140-shape (cdr f) row-major)))
                  (setq at (* (car s) (/ (+ at (car s) -1) (car s))))
                  (push (nl-glsl--std140-members (concat prefix (car f)) (cdr f)
                                                 row-major float at)
                        out)
                  (push float offsets)
                  (setq at (+ at (cdr s))
                        float (+ float (nl-glsl--size (cdr f))))))
    (list (apply #'append (nreverse out)) (* 16 (/ (+ at 15) 16)) (nreverse offsets))))

(defun nl-glsl--link-blocks (vs fs offset)
  "Lay out the uniform blocks of VS and FS in the uniform vector from OFFSET.
Return (BLOCKS ENTRIES SIZE BLOCK-VARS), BLOCK-VARS an alist of variable to
its float offset."
  (let ((seen nil)                      ; (NAME BLOCK OFFSET VARS STAGES)
        (vars nil))
    (dolist (shader (list vs fs))
      (dolist (var (nl-glsl-shader-globals shader))
        (let ((block (nl-glsl-var-block var)))
          (when block
            (let* ((name (plist-get block :name))
                   (entry (assoc name seen))
                   (stage (nl-glsl-shader-stage shader)))
              (cond
               ((not entry)
                (setq entry (list name block nil nil (list stage)))
                (setq seen (append seen (list entry))))
               (t
                (let ((other (nth 1 entry)))
                  (unless (and (equal (plist-get block :count) (plist-get other :count))
                               (equal (plist-get block :row-major) (plist-get other :row-major))
                               (eq (not (plist-get block :instance))
                                   (not (plist-get other :instance)))
                               (= (length (plist-get block :members))
                                  (length (plist-get other :members)))
                               (cl-every (lambda (a b)
                                           (and (equal (car a) (car b))
                                                (nl-glsl--same-type (cdr a) (cdr b))))
                                         (plist-get block :members) (plist-get other :members)))
                    (nl-glsl--link-fail "definitions of uniform block '%s' differ" name)))
                (unless (memq stage (nth 4 entry))
                  (setcar (nthcdr 4 entry) (append (nth 4 entry) (list stage))))))
              (push var (nth 3 entry)))))))
    (let ((blocks nil) (entries nil))
      (dolist (entry seen)
        (pcase-let* ((`(,name ,block ,_ ,users ,stages) entry)
                     (count (plist-get block :count))
                     (start offset)
                     (offsets nil))
          (dotimes (i (or count 1))
            (pcase-let ((`(,members ,size ,at) (nl-glsl--block-layout block offset)))
              (push (list (if count (format "%s[%d]" name i) name) size members stages) blocks)
              (when (= i 0)
                (setq offsets at)
                (dolist (m members)
                  (push (vector (aref m 0) (aref m 1) (aref m 2) (aref m 3)) entries))))
            (setq offset (+ offset (cl-loop for f in (plist-get block :members)
                                            sum (nl-glsl--size (cdr f))))))
          (when (> offset (* 4 2 nl-glsl--max-uniform-vectors))
            (nl-glsl--link-fail "too many uniforms"))
          (dolist (var users)
            (push (cons var (if (plist-get block :instance)
                                start
                              (let ((k (cl-position (nl-glsl-var-name var)
                                                    (plist-get block :members)
                                                    :key #'car :test #'equal)))
                                (nth k offsets))))
                  vars))))
      (list (nreverse blocks) (nreverse entries) offset vars))))

(defun nl-glsl--link-uniforms (vs fs vused fused)
  "Lay out the uniforms of VS and FS, used as VUSED and FUSED say.
Return (ENTRIES SIZE OFFSETS)."
  (let ((all (cl-remove-if #'nl-glsl-var-block (nl-glsl--globals-of vs 'uniform)))
        (other (cl-remove-if #'nl-glsl-var-block (nl-glsl--globals-of fs 'uniform)))
        (entries nil) (offsets nil) (offset 0) (textures 0)
        (vcount 0) (fcount 0))
    (dolist (f other)
      (let ((v (nl-glsl--find-var (nl-glsl-var-name f) all)))
        (when v
          (unless (nl-glsl--same-type (nl-glsl-var-type v) (nl-glsl-var-type f))
            (nl-glsl--link-fail "types of uniform '%s' differ" (nl-glsl-var-name f)))
          (unless (eq (nl-glsl-var-precision v) (nl-glsl-var-precision f))
            (nl-glsl--link-fail "precisions of uniform '%s' differ" (nl-glsl-var-name f))))))
    (dolist (var (append all (cl-remove-if (lambda (f) (nl-glsl--find-var (nl-glsl-var-name f) all))
                                           other)))
      (let* ((name (nl-glsl-var-name var))
             (type (nl-glsl-var-type var))
             (v (nl-glsl--find-var name all))
             (f (nl-glsl--find-var name other))
             (inv (and v (gethash v vused)))
             (inf (and f (gethash f fused))))
        (when (or inv inf)
          (when inv (setq vcount (+ vcount (nl-glsl--vectors type))))
          (when inf (setq fcount (+ fcount (nl-glsl--vectors type))))
          (when (> (max vcount fcount) nl-glsl--max-uniform-vectors)
            (nl-glsl--link-fail "too many uniforms"))
          (dolist (e (nl-glsl--entries name type offset))
            (when (nl-glsl--sampler-p (aref e 1))
              (setq textures (+ textures (aref e 2)))
              (when (> textures nl-glsl--max-textures)
                (nl-glsl--link-fail "too many samplers")))
            (push e entries))
          (push (cons name offset) offsets)
          (setq offset (+ offset (nl-glsl--size type))))))
    (list (nreverse entries) offset offsets)))

(defun nl-glsl--link-attributes (vs vused bindings)
  "Give the attributes of VS, used as VUSED says, locations.
BINDINGS is an alist of name to location.  Return (ENTRIES SIZE)."
  (let ((taken (make-vector nl-glsl--max-attributes nil))
        (active (cl-remove-if-not (lambda (v) (gethash v vused))
                                  (nl-glsl--globals-of vs 'attribute)))
        (given nil) (entries nil) (top 0))
    (cl-flet ((place (var location)
                (let ((n (nl-glsl--vectors (nl-glsl-var-type var))))
                  (unless (and (integerp location) (>= location 0)
                               (<= (+ location n) nl-glsl--max-attributes))
                    (nl-glsl--link-fail "no room for attribute '%s'" (nl-glsl-var-name var)))
                  (dotimes (k n)
                    (when (aref taken (+ location k))
                      (nl-glsl--link-fail "attribute '%s' aliases another" (nl-glsl-var-name var)))
                    (aset taken (+ location k) t))
                  (setq top (max top (+ location n)))
                  (push (cons var location) given))))
      (dolist (var active)
        (let ((loc (or (nl-glsl-var-location var)
                       (cdr (assoc (nl-glsl-var-name var) bindings)))))
          (when loc (place var loc))))
      (dolist (var active)
        (unless (assq var given)
          (let ((n (nl-glsl--vectors (nl-glsl-var-type var)))
                (location 0) (found nil))
            (while (and (not found) (<= (+ location n) nl-glsl--max-attributes))
              (if (cl-loop for k below n never (aref taken (+ location k)))
                  (setq found location)
                (setq location (1+ location))))
            (place var (or found -1))))))
    (dolist (var active)
      (push (vector (nl-glsl-var-name var) (nl-glsl-var-type var) 1 (cdr (assq var given)))
            entries))
    (list (nreverse entries) (* 4 top))))

(defun nl-glsl--link-outputs (fs)
  "Return the alist of output name to location of the shader FS."
  (let ((outputs (nl-glsl--globals-of fs 'output))
        (taken nil) (out nil))
    (dolist (var outputs)
      (let ((loc (or (nl-glsl-var-location var)
                     (if (cdr outputs)
                         (nl-glsl--link-fail "outputs need locations")
                       0)))
            (n (nl-glsl--vectors (nl-glsl-var-type var))))
        (when (> (+ loc n) nl-glsl--max-outputs)
          (nl-glsl--link-fail "bad location of output '%s'" (nl-glsl-var-name var)))
        (dotimes (k n)
          (when (memql (+ loc k) taken)
            (nl-glsl--link-fail "bad location of output '%s'" (nl-glsl-var-name var)))
          (push (+ loc k) taken))
        (push (cons (nl-glsl-var-name var) loc) out)))
    out))

(defun nl-glsl--link (vs fs bindings &optional capture)
  "Link the shaders VS and FS with the attribute BINDINGS and CAPTURE names."
  (unless (and (nl-glsl-shader-p vs) (eq (nl-glsl-shader-stage vs) 'vertex)
               (nl-glsl-shader-p fs) (eq (nl-glsl-shader-stage fs) 'fragment))
    (nl-glsl--link-fail "a vertex shader and a fragment shader are needed"))
  (unless (= (nl-glsl-shader-version vs) (nl-glsl-shader-version fs))
    (nl-glsl--link-fail "shaders have different versions"))
  (nl-glsl--cost (nl-glsl-shader-main vs) (make-hash-table :test 'eq))
  (nl-glsl--cost (nl-glsl-shader-main fs) (make-hash-table :test 'eq))
  (let* ((vused (nl-glsl--used-globals vs))
         (fused (nl-glsl--used-globals fs))
         (attributes (nl-glsl--link-attributes vs vused bindings))
         (varyings (nl-glsl--link-varyings vs fs vused fused capture))
         (uniforms (nl-glsl--link-uniforms vs fs vused fused))
         (blocks (nl-glsl--link-blocks vs fs (nth 1 uniforms)))
         (ids (cl-loop for v being the hash-keys of vused
                       thereis (member (nl-glsl-var-name v) '("gl_VertexID" "gl_InstanceID"))))
         (size (nth 1 attributes))
         (depth (cl-find "gl_FragDepth" (nl-glsl-shader-globals fs)
                         :key #'nl-glsl-var-name :test #'equal)))
    (nl-glsl--make-program
     :vertex vs :fragment fs
     :attributes (nth 0 attributes) :attribute-size (if ids (+ size 2) size)
     :varyings (car varyings) :varying-size (cdr varyings)
     :uniforms (append (nth 0 uniforms) (nth 1 blocks)) :uniform-size (nth 2 blocks)
     :blocks (car blocks)
     :plan (list :uniforms (nth 2 uniforms)
                 :block-vars (nth 3 blocks)
                 :vertex-id (and ids size)
                 :frag-depth (and depth (nl-glsl-var-written depth))
                 :attributes (mapcar (lambda (e) (cons (aref e 0) (aref e 3)))
                                     (nth 0 attributes))
                 :varyings (mapcar (lambda (e) (cons (aref e 0) (aref e 3))) (car varyings))
                 :outputs (nl-glsl--link-outputs fs)))))

(provide 'nl-glsl-link)
;;; nl-glsl-link.el ends here
