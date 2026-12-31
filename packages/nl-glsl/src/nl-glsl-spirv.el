;;; nl-glsl-spirv.el --- SPIR-V 1.0 from the typed form -*- lexical-binding: t; -*-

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

;; (nl-glsl-spirv PROGRAM &rest OPTIONS) turns a linked GLSL ES 1.00 or 3.00
;; program into a vertex and a fragment module of SPIR-V 1.0 for Vulkan 1.0.
;; The capability is Shader, and ImageQuery in a module that uses textureSize.
;; For a 3.00 program that this cannot translate the result is nil; a 1.00 one
;; signals `nl-glsl-error'.  OPTIONS is a plist: :loop-limit, the loop iterations
;; of one invocation (default 65536); a loop past it is left.
;;
;; The result is a plist:
;;   :vertex, :fragment    unibyte strings, entry point "main"
;;   :attributes           list of (NAME TYPE LOCATION COLUMNS): vec4 inputs
;;                         at LOCATION ... LOCATION+COLUMNS-1.  LOCATION is the
;;                         attribute location of the link (the GL one).
;;   :uniform-block-size   bytes, 0 when there is no plain uniform
;;   :uniforms             one plist per plain uniform of the block at set 0
;;                         binding 0: :name :type :count :offset (bytes)
;;                         :array-stride :matrix-stride (16 or nil) and
;;                         :float-offset (in the program's uniform vector).
;;                         int and bool members are 32 bit integers.
;;   :samplers             list of (NAME TYPE BINDING), bindings from 1 in the
;;                         order of the sampler uniforms, arrays element by
;;                         element; combined image samplers of set 0
;;   :push-constant-size   16 when the fragment module reads the push constant,
;;                         else 0
;;
;; Varyings take one location per vector or matrix column, smooth unless the
;; shader says flat.  The fragment colour of 1.00 is at location 0; the outputs
;; of 3.00 are at their locations.  The members of uniform blocks are members
;; of the one block too, filled from the program's uniform vector; uint members
;; are 32 bit unsigned integers.  gl_VertexID and gl_InstanceID are VertexIndex
;; and InstanceIndex.  A vertex attribute of an integer type is an integer
;; input.  Block arrays with an instance name and structure varyings are not
;; translated.
;;
;; The vertex module stores gl_Position with z replaced by (z + w) / 2 and y
;; unchanged: the server draws with a flipped viewport for the drawing buffer.
;;
;; Push constant, a vec4 at offset 0 of the fragment stage:
;;   x  height of the target in pixels
;;   y  0 for a target whose first row is the top (the drawing buffer), 1 for
;;      one whose first row is the bottom (a framebuffer of nl-webgl)
;;   z, w  not used
;; gl_FragCoord.y is x - y_vk when y is 0, else y_vk.  When y is 1 dFdy keeps
;; its sign and gl_PointCoord.y is 1 - s; when y is 0 dFdy is negated.  For a
;; target with y = 1 the server must draw with a viewport that is not flipped,
;; and exchange the front face.
;;
;; A sampler array may only be indexed by a constant; structures holding
;; samplers are refused.  Errors signal `nl-glsl-error'.

;;; Code:

(require 'cl-lib)
(require 'nl-glsl-types)
(require 'nl-glsl-ir)
(require 'nl-glsl-link)

;;;; The module being built.

(defconst nl-glsl-spirv--max-block 16384 "Largest uniform block in bytes.")
(defconst nl-glsl-spirv--max-samplers 16 "Most samplers.")

(defvar nl-glsl-spirv--id 0 "Last id used.")
(defvar nl-glsl-spirv--cache nil "Hash table: key of a type or constant to its id.")
(defvar nl-glsl-spirv--globals nil "Types, constants and global variables, newest first.")
(defvar nl-glsl-spirv--decorations nil "Decorations, newest first.")
(defvar nl-glsl-spirv--functions nil "Finished functions, newest first.")
(defvar nl-glsl-spirv--interface nil "Ids of the Input and Output variables.")
(defvar nl-glsl-spirv--code nil "Instructions of the current function, newest first.")
(defvar nl-glsl-spirv--locals nil "Variables of the current function, newest first.")
(defvar nl-glsl-spirv--dead nil "Non-nil after the current block has ended.")
(defvar nl-glsl-spirv--loops nil "Stack of (CONTINUE . MERGE) labels.")
(defvar nl-glsl-spirv--places nil "Hash table: variable to its place.")
(defvar nl-glsl-spirv--called nil "Hash table: function to its id.")
(defvar nl-glsl-spirv--shader nil)
(defvar nl-glsl-spirv--stage nil)
(defvar nl-glsl-spirv--program nil)
(defvar nl-glsl-spirv--layout nil "Plists of the block members, in order.")
(defvar nl-glsl-spirv--block nil "Id of the uniform block variable, or nil.")
(defvar nl-glsl-spirv--samplers nil "Hash table: name of a sampler to its variable.")
(defvar nl-glsl-spirv--push nil "Id of the push constant variable, or nil.")
(defvar nl-glsl-spirv--import nil "Id of GLSL.std.450.")
(defvar nl-glsl-spirv--counter nil "Variable counting loop iterations, or nil.")
(defvar nl-glsl-spirv--limit 65536)
(defvar nl-glsl-spirv--query nil "Non-nil when the module asks for the size of an image.")
(defvar nl-glsl-spirv--depth nil "Non-nil when the module writes the depth.")

(defun nl-glsl-spirv--fail (fmt &rest args)
  "Signal `nl-glsl-error' with a message made from FMT and ARGS."
  (apply #'nl-glsl--fail 0 (concat "spirv: " fmt) args))

(defsubst nl-glsl-spirv--new ()
  "Return a new id."
  (setq nl-glsl-spirv--id (1+ nl-glsl-spirv--id)))

(defsubst nl-glsl-spirv--emit (op &rest words)
  "Add the instruction OP WORDS to the current block."
  (push (cons op words) nl-glsl-spirv--code))

(defun nl-glsl-spirv--op (op type &rest words)
  "Emit OP of result TYPE with operands WORDS; return the result id."
  (let ((id (nl-glsl-spirv--new)))
    (push (cons op (cons type (cons id words))) nl-glsl-spirv--code)
    id))

(defun nl-glsl-spirv--decorate (id decoration &rest words)
  "Decorate ID."
  (push (cons 71 (cons id (cons decoration words))) nl-glsl-spirv--decorations))

(defun nl-glsl-spirv--member-decorate (id member decoration &rest words)
  "Decorate MEMBER of the structure ID."
  (push (cons 72 (cons id (cons member (cons decoration words))))
        nl-glsl-spirv--decorations))

(defmacro nl-glsl-spirv--cached (key &rest body)
  "Return the id cached under KEY, or make one with BODY and cache it."
  (declare (indent 1))
  (let ((k (make-symbol "key")))
    `(let ((,k ,key))
       (or (gethash ,k nl-glsl-spirv--cache)
           (puthash ,k (progn ,@body) nl-glsl-spirv--cache)))))

(defun nl-glsl-spirv--global (op &rest words)
  "Add OP WORDS with a new id as its first operand; return the id."
  (let ((id (nl-glsl-spirv--new)))
    (push (cons op (cons id words)) nl-glsl-spirv--globals)
    id))

;;;; Types.

(defun nl-glsl-spirv--type (type)
  "Return the id of the SPIR-V type of the GLSL TYPE."
  (nl-glsl-spirv--cached (list 'type type)
    (pcase type
      ('void (nl-glsl-spirv--global 19))
      ('bool (nl-glsl-spirv--global 20))
      ('int (nl-glsl-spirv--global 21 32 1))
      ('uint (nl-glsl-spirv--global 21 32 0))
      ('float (nl-glsl-spirv--global 22 32))
      ((pred nl-glsl--sampler-p)
       (nl-glsl-spirv--global 27 (nl-glsl-spirv--image-type type)))
      (`(array ,elt ,n)
       (let ((e (nl-glsl-spirv--type elt))
             (len (nl-glsl-spirv--int n)))
         (nl-glsl-spirv--global 28 e len)))
      (`(struct ,_ ,fields ,_)
       (apply #'nl-glsl-spirv--global 30
              (mapcar (lambda (f) (nl-glsl-spirv--type (cdr f))) fields)))
      (_ (cond
          ((nl-glsl--vector-p type)
           (let ((b (nl-glsl-spirv--type (nl-glsl--base type))))
             (nl-glsl-spirv--global 23 b (nl-glsl--rows type))))
          ((nl-glsl--matrix-p type)
           (let ((c (nl-glsl-spirv--type
                     (nl-glsl--vector-of 'float (nl-glsl--rows type)))))
             (nl-glsl-spirv--global 24 c (nl-glsl--cols type))))
          (t (nl-glsl-spirv--fail "type %S" type)))))))

(defun nl-glsl-spirv--sampler-shape (type)
  "Return (DIM KIND ARRAYED DEPTH) of the sampler TYPE."
  (let ((name (symbol-name type)))
    (list (cond ((string-match-p "3D" name) 2) ((string-match-p "Cube" name) 3) (t 1))
          (cond ((string-prefix-p "i" name) 'int) ((string-prefix-p "u" name) 'uint)
                (t 'float))
          (if (string-match-p "Array" name) 1 0)
          (if (string-suffix-p "Shadow" name) 1 0))))

(defun nl-glsl-spirv--image-type (type)
  "Return the id of the image type the sampler TYPE samples."
  (pcase-let ((`(,dim ,kind ,arrayed ,depth) (nl-glsl-spirv--sampler-shape type)))
    (nl-glsl-spirv--cached (list 'image dim kind arrayed depth)
      ;; 1 sample, sampled, unknown format
      (let ((k (nl-glsl-spirv--type kind)))
        (nl-glsl-spirv--global 25 k dim depth arrayed 0 1 0)))))

(defun nl-glsl-spirv--pointer (class type-id)
  "Return the id of a pointer of storage CLASS to TYPE-ID."
  (nl-glsl-spirv--cached (list 'pointer class type-id)
    (let ((id (nl-glsl-spirv--new)))
      (push (list 32 id class type-id) nl-glsl-spirv--globals)
      id)))

;;;; Constants.

(defun nl-glsl-spirv--constant (type word)
  "Return the id of the constant of scalar TYPE with the bits WORD."
  (nl-glsl-spirv--cached (list 'constant type word)
    (let ((tid (nl-glsl-spirv--type type))
          (id (nl-glsl-spirv--new)))
      (push (list 43 tid id word) nl-glsl-spirv--globals)
      id)))

(defun nl-glsl-spirv--int (n)
  "Return the int constant N."
  (nl-glsl-spirv--constant 'int (logand n #xffffffff)))

(defun nl-glsl-spirv--float (x)
  "Return the float constant X."
  (nl-glsl-spirv--constant 'float (nl-glsl--float-bits x)))

(defun nl-glsl-spirv--scalar (kind value)
  "Return the constant of scalar KIND and VALUE."
  (pcase kind
    ('float (nl-glsl-spirv--float value))
    ('bool (nl-glsl-spirv--cached (list 'constant 'bool (and value t))
             (let ((tid (nl-glsl-spirv--type 'bool))
                   (id (nl-glsl-spirv--new)))
               (push (list (if value 41 42) tid id) nl-glsl-spirv--globals)
               id)))
    (_ (nl-glsl-spirv--constant kind (logand (truncate value) #xffffffff)))))

(defun nl-glsl-spirv--composite (type ids)
  "Return the constant of TYPE made of the constants IDS."
  (nl-glsl-spirv--cached (cons 'composite (cons type ids))
    (let ((tid (nl-glsl-spirv--type type))
          (id (nl-glsl-spirv--new)))
      (push (cons 44 (cons tid (cons id ids))) nl-glsl-spirv--globals)
      id)))

(defun nl-glsl-spirv--null (type)
  "Return the zero of TYPE."
  (nl-glsl-spirv--cached (list 'null type)
    (let ((tid (nl-glsl-spirv--type type))
          (id (nl-glsl-spirv--new)))
      (push (list 46 tid id) nl-glsl-spirv--globals)
      id)))

(defun nl-glsl-spirv--parts (type)
  "Return the types of the parts of the composite TYPE, in order."
  (pcase type
    (`(array ,elt ,n) (make-list n elt))
    (`(struct ,_ ,fields ,_) (mapcar #'cdr fields))
    (_ (cond ((nl-glsl--vector-p type)
              (make-list (nl-glsl--rows type) (nl-glsl--base type)))
             ((nl-glsl--matrix-p type)
              (make-list (nl-glsl--cols type)
                         (nl-glsl--vector-of 'float (nl-glsl--rows type))))))))

(defun nl-glsl-spirv--value-constant (type values)
  "Return the constant of TYPE from the flat vector VALUES."
  (let ((at 0))
    (cl-labels ((build (type)
                  (let ((parts (nl-glsl-spirv--parts type)))
                    (if parts
                        (nl-glsl-spirv--composite type (mapcar #'build parts))
                      (prog1 (nl-glsl-spirv--scalar type (aref values at))
                        (setq at (1+ at)))))))
      (build type))))

(defun nl-glsl-spirv--variable (class type &optional initializer)
  "Return a new global variable of storage CLASS and GLSL TYPE."
  (let* ((pointer (nl-glsl-spirv--pointer class (nl-glsl-spirv--type type)))
         (id (nl-glsl-spirv--new)))
    (push (append (list 59 pointer id class) (and initializer (list initializer)))
          nl-glsl-spirv--globals)
    id))

(defun nl-glsl-spirv--local (type)
  "Return a new variable of TYPE in the current function."
  (let* ((pointer (nl-glsl-spirv--pointer 7 (nl-glsl-spirv--type type)))
         (id (nl-glsl-spirv--new)))
    (push (list 59 pointer id 7) nl-glsl-spirv--locals)
    id))

;;;; Small operations.

(defun nl-glsl-spirv--load (type pointer)
  "Load the value of TYPE at POINTER."
  (nl-glsl-spirv--op 61 (nl-glsl-spirv--type type) pointer))

(defun nl-glsl-spirv--store (pointer value)
  "Store VALUE at POINTER."
  (nl-glsl-spirv--emit 62 pointer value))

(defun nl-glsl-spirv--extract (type composite &rest indices)
  "Return the part of TYPE at INDICES of COMPOSITE."
  (apply #'nl-glsl-spirv--op 81 (nl-glsl-spirv--type type) composite indices))

(defun nl-glsl-spirv--build (type ids)
  "Return the composite of TYPE made of IDS."
  (apply #'nl-glsl-spirv--op 80 (nl-glsl-spirv--type type) ids))

(defun nl-glsl-spirv--ext (type number &rest ids)
  "Apply instruction NUMBER of GLSL.std.450 to IDS, giving TYPE."
  (apply #'nl-glsl-spirv--op 12 (nl-glsl-spirv--type type)
         nl-glsl-spirv--import number ids))

(defun nl-glsl-spirv--splat (type value)
  "Return the vector TYPE with every component VALUE."
  (nl-glsl-spirv--build type (make-list (nl-glsl--rows type) value)))

(defun nl-glsl-spirv--label (id)
  "Start the block ID."
  (nl-glsl-spirv--emit 248 id)
  (setq nl-glsl-spirv--dead nil))

(defun nl-glsl-spirv--end (op &rest words)
  "End the current block with OP WORDS."
  (unless nl-glsl-spirv--dead
    (push (cons op words) nl-glsl-spirv--code)
    (setq nl-glsl-spirv--dead t)))

(defun nl-glsl-spirv--select (test type then else)
  "Return the value of TYPE from THEN or ELSE as the bool id TEST says.
THEN and ELSE are functions; only the one chosen runs."
  (let ((var (nl-glsl-spirv--local type))
        (a (nl-glsl-spirv--new))
        (b (nl-glsl-spirv--new))
        (merge (nl-glsl-spirv--new)))
    (nl-glsl-spirv--emit 247 merge 0)
    (nl-glsl-spirv--end 250 test a b)
    (nl-glsl-spirv--label a)
    (nl-glsl-spirv--store var (funcall then))
    (nl-glsl-spirv--end 249 merge)
    (nl-glsl-spirv--label b)
    (nl-glsl-spirv--store var (funcall else))
    (nl-glsl-spirv--end 249 merge)
    (nl-glsl-spirv--label merge)
    (nl-glsl-spirv--load type var)))

;;;; Arithmetic.

(defun nl-glsl-spirv--binop (op kind)
  "Return the opcode of the operator OP on scalars of KIND."
  (or (cdr (assoc op (pcase kind
                       ('float '(("+" . 129) ("-" . 131) ("*" . 133) ("/" . 136)))
                       ('uint '(("+" . 128) ("-" . 130) ("*" . 132) ("/" . 134) ("%" . 137)
                                ("&" . 199) ("|" . 197) ("^" . 198) ("<<" . 196)
                                (">>" . 194)))
                       (_ '(("+" . 128) ("-" . 130) ("*" . 132) ("/" . 135) ("%" . 138)
                            ("&" . 199) ("|" . 197) ("^" . 198) ("<<" . 196)
                            (">>" . 195))))))
      (nl-glsl-spirv--fail "operator %s" op)))

(defun nl-glsl-spirv--arith (type op a ta b tb)
  "Apply OP component by component to A of type TA and B of TB, giving TYPE."
  (cond
   ((and (nl-glsl--matrix-p type) (equal op "*") (eq tb 'float))
    (nl-glsl-spirv--op 143 (nl-glsl-spirv--type type) a b))
   ((nl-glsl--matrix-p type)
    (let* ((column (nl-glsl--vector-of 'float (nl-glsl--rows type)))
           (part (lambda (x tx i)
                   (cond ((nl-glsl--matrix-p tx) (nl-glsl-spirv--extract column x i))
                         (t (nl-glsl-spirv--splat column x))))))
      (nl-glsl-spirv--build
       type
       (cl-loop for i below (nl-glsl--cols type)
                collect (nl-glsl-spirv--op
                         (nl-glsl-spirv--binop op 'float) (nl-glsl-spirv--type column)
                         (funcall part a ta i) (funcall part b tb i))))))
   (t
    (when (and (nl-glsl--vector-p type) (nl-glsl--scalar-p ta))
      (setq a (nl-glsl-spirv--splat type a)))
    (when (and (nl-glsl--vector-p type) (nl-glsl--scalar-p tb))
      (setq b (nl-glsl-spirv--splat type b)))
    (nl-glsl-spirv--op (nl-glsl-spirv--binop op (nl-glsl--base type))
                       (nl-glsl-spirv--type type) a b))))

(defun nl-glsl-spirv--matmul (type a ta b tb)
  "Return the linear algebraic product of A and B."
  (nl-glsl-spirv--op (cond ((and (nl-glsl--matrix-p ta) (nl-glsl--matrix-p tb)) 146)
                           ((nl-glsl--matrix-p ta) 145)
                           (t 144))
                     (nl-glsl-spirv--type type) a b))

(defun nl-glsl-spirv--equal (type a b)
  "Return the bool saying whether A and B of TYPE are equal."
  (let ((parts (nl-glsl-spirv--parts type))
        (bool (nl-glsl-spirv--type 'bool)))
    (if (not parts)
        (nl-glsl-spirv--op (pcase type ('float 180) ('bool 164) (_ 170)) bool a b)
      (let ((all nil) (i 0))
        (dolist (part parts)
          (let ((same (nl-glsl-spirv--equal part (nl-glsl-spirv--extract part a i)
                                            (nl-glsl-spirv--extract part b i))))
            (setq all (if all (nl-glsl-spirv--op 167 bool all same) same)
                  i (1+ i))))
        all))))

(defun nl-glsl-spirv--convert (from to value)
  "Convert the scalar VALUE of kind FROM to kind TO."
  (if (eq from to) value
    (let ((tid (nl-glsl-spirv--type to)))
      (pcase (cons from to)
        (`(float . bool) (nl-glsl-spirv--op 183 tid value (nl-glsl-spirv--float 0.0)))
        (`(,_ . bool) (nl-glsl-spirv--op 171 tid value (nl-glsl-spirv--scalar from 0)))
        (`(bool . ,_) (nl-glsl-spirv--op 169 tid value (nl-glsl-spirv--scalar to 1)
                                         (nl-glsl-spirv--scalar to 0)))
        (`(float . uint) (nl-glsl-spirv--op 109 tid value))
        (`(float . ,_) (nl-glsl-spirv--op 110 tid value))
        (`(uint . float) (nl-glsl-spirv--op 112 tid value))
        (`(,_ . float) (nl-glsl-spirv--op 111 tid value))
        ;; int and uint have the same bits.
        (_ (nl-glsl-spirv--op 124 tid value))))))

;;;; Uniforms.

(defun nl-glsl-spirv--lay-out (program)
  "Return (MEMBERS . SIZE) for the plain uniforms of PROGRAM."
  (let ((at 0) (out nil))
    (dolist (entry (nl-glsl-program-uniforms program))
      (let ((type (aref entry 1)))
        (unless (nl-glsl--sampler-p type)
          (let* ((count (aref entry 2))
                 (name (aref entry 0))
                 (array (string-suffix-p "[0]" name))
                 (matrix (nl-glsl--matrix-p type))
                 (align (if (or array matrix) 16
                          (pcase (nl-glsl--rows type) (1 4) (2 8) (_ 16))))
                 (stride (and array (if matrix (* 16 (nl-glsl--cols type)) 16)))
                 (size (cond (array (* count stride))
                             (matrix (* 16 (nl-glsl--cols type)))
                             (t (* 4 (nl-glsl--rows type))))))
            (setq at (* align (/ (+ at align -1) align)))
            (push (list :name (if array (substring name 0 -3) name)
                        :type type :count count :offset at
                        :array-stride stride :matrix-stride (and matrix 16)
                        :float-offset (aref entry 3) :array array)
                  out)
            (setq at (+ at size))))))
    (let ((size (* 16 (/ (+ at 15) 16))))
      (when (> size nl-glsl-spirv--max-block)
        (nl-glsl-spirv--fail "uniform block of %d bytes" size))
      (cons (nreverse out) size))))

(defun nl-glsl-spirv--stored (type)
  "Return the type a uniform of TYPE has in the block."
  (cond ((eq type 'bool) 'int)
        ((eq (nl-glsl--base type) 'bool) (nl-glsl--vector-of 'int (nl-glsl--rows type)))
        (t type)))

(defun nl-glsl-spirv--block-variable ()
  "Return the uniform block variable, declaring it."
  (or nl-glsl-spirv--block
      (let ((members nil) (i 0) struct)
        (dolist (m nl-glsl-spirv--layout)
          (let ((type (nl-glsl-spirv--stored (plist-get m :type))))
            (push (if (plist-get m :array)
                      (let ((e (nl-glsl-spirv--type type))
                            (n (nl-glsl-spirv--int (plist-get m :count))))
                        (nl-glsl-spirv--cached (list 'std-array e n)
                          (let ((id (nl-glsl-spirv--global 28 e n)))
                            (nl-glsl-spirv--decorate id 6 (plist-get m :array-stride))
                            id)))
                    (nl-glsl-spirv--type type))
                  members)))
        (setq struct (apply #'nl-glsl-spirv--global 30 (nreverse members)))
        (nl-glsl-spirv--decorate struct 2)
        (dolist (m nl-glsl-spirv--layout)
          (nl-glsl-spirv--member-decorate struct i 35 (plist-get m :offset))
          (when (plist-get m :matrix-stride)
            (nl-glsl-spirv--member-decorate struct i 5)
            (nl-glsl-spirv--member-decorate struct i 7 16))
          (setq i (1+ i)))
        (let ((pointer (nl-glsl-spirv--pointer 2 struct))
              (id (nl-glsl-spirv--new)))
          (push (list 59 pointer id 2) nl-glsl-spirv--globals)
          (nl-glsl-spirv--decorate id 34 0)
          (nl-glsl-spirv--decorate id 33 0)
          (setq nl-glsl-spirv--block id)))))

(defun nl-glsl-spirv--member (name)
  "Return (INDEX . PLIST) of the block member NAME."
  (let ((i 0) (found nil))
    (dolist (m nl-glsl-spirv--layout)
      (when (and (not found) (equal (plist-get m :name) name))
        (setq found (cons i m)))
      (setq i (1+ i)))
    found))

(defun nl-glsl-spirv--member-pointer (name &optional index)
  "Return a pointer to the member NAME, or to its element INDEX."
  (let* ((found (or (nl-glsl-spirv--member name)
                    (nl-glsl-spirv--fail "uniform %s is not linked" name)))
         (stored (nl-glsl-spirv--type (nl-glsl-spirv--stored (plist-get (cdr found) :type))))
         (block (nl-glsl-spirv--block-variable)))
    (apply #'nl-glsl-spirv--op 65 (nl-glsl-spirv--pointer 2 stored) block
           (nl-glsl-spirv--int (car found))
           (and index (list index)))))

(defun nl-glsl-spirv--uniform-load (type pointer)
  "Load the basic uniform of TYPE at POINTER of the block."
  (let* ((stored (nl-glsl-spirv--stored type))
         (value (nl-glsl-spirv--load stored pointer)))
    (cond ((equal stored type) value)
          ((eq type 'bool) (nl-glsl-spirv--convert 'int 'bool value))
          (t (nl-glsl-spirv--op 171 (nl-glsl-spirv--type type) value
                                (nl-glsl-spirv--null stored))))))

(defun nl-glsl-spirv--uniform-name (var)
  "Return the name the layout has for the uniform VAR."
  (let ((block (nl-glsl-var-block var)))
    (cond ((not (and block (plist-get block :instance))) (nl-glsl-var-name var))
          ((plist-get block :count) (nl-glsl-spirv--fail "a uniform block array"))
          (t (plist-get block :name)))))

(defun nl-glsl-spirv--uniform-value (name type)
  "Return the value of the uniform NAME of TYPE, put together."
  (pcase type
    ((and `(array ,elt ,n) (guard (nl-glsl--base elt)))
     (nl-glsl-spirv--build
      type
      (cl-loop for i below n
               collect (if (and (nl-glsl-spirv--member name)
                                (< i (plist-get (cdr (nl-glsl-spirv--member name)) :count)))
                           (nl-glsl-spirv--uniform-load
                            elt (nl-glsl-spirv--member-pointer name (nl-glsl-spirv--int i)))
                         (nl-glsl-spirv--null elt)))))
    (`(array ,elt ,n)
     (nl-glsl-spirv--build
      type (cl-loop for i below n
                    collect (nl-glsl-spirv--uniform-value (format "%s[%d]" name i) elt))))
    (`(struct ,_ ,fields ,_)
     (nl-glsl-spirv--build
      type (mapcar (lambda (f)
                     (nl-glsl-spirv--uniform-value (concat name "." (car f)) (cdr f)))
                   fields)))
    (_ (cond ((nl-glsl--sampler-p type)
              (nl-glsl-spirv--fail "a structure holding a sampler"))
             ((nl-glsl-spirv--member name)
              (nl-glsl-spirv--uniform-load type (nl-glsl-spirv--member-pointer name)))
             (t (nl-glsl-spirv--null type))))))

;;;; Variables and places.

;; A place is [POINTER CLASS TYPE SWIZZLE]; SWIZZLE is nil or a list of
;; components of the vector at POINTER.

(defun nl-glsl-spirv--global-place (var)
  "Make the place of the global VAR."
  (let* ((type (nl-glsl-var-type var))
         (storage (nl-glsl-var-storage var))
         (init (cdr (assq var (nl-glsl-shader-inits nl-glsl-spirv--shader))))
         (value (cond (init (nl-glsl-spirv--value-constant type init))
                      ((and (eq storage 'const) (nl-glsl-var-value var))
                       (nl-glsl-spirv--value-constant type (nl-glsl-var-value var)))
                      (t (nl-glsl-spirv--null type)))))
    (vector (nl-glsl-spirv--variable 6 type value) 6 type nil)))

(defun nl-glsl-spirv--place-of-var (var)
  "Return the place of the variable VAR."
  (or (gethash var nl-glsl-spirv--places)
      (puthash var (nl-glsl-spirv--global-place var) nl-glsl-spirv--places)))

(defun nl-glsl-spirv--uniform-p (var)
  "Non-nil when VAR is a uniform."
  (eq (nl-glsl-var-storage var) 'uniform))

(defun nl-glsl-spirv--direct-p (var)
  "Non-nil when the uniform VAR is read straight from the block."
  (let ((type (nl-glsl-var-type var)))
    (or (and (nl-glsl--base type) (not (nl-glsl--sampler-p type)))
        (and (nl-glsl--array-p type) (nl-glsl--base (nth 1 type))
             (not (nl-glsl--sampler-p (nth 1 type)))))))

(defun nl-glsl-spirv--placeable-p (node)
  "Non-nil when NODE names storage."
  (pcase node
    (`(var ,_ ,var) (not (nl-glsl-spirv--uniform-p var)))
    (`(swizzle ,_ ,e ,_) (nl-glsl-spirv--placeable-p e))
    (`(member ,_ ,e ,_) (nl-glsl-spirv--placeable-p e))
    (`(index ,_ ,e ,_) (nl-glsl-spirv--placeable-p e))))

(defun nl-glsl-spirv--field (type offset)
  "Return the number of the field of the structure TYPE at scalar OFFSET."
  (let ((i 0) (at 0) (found nil))
    (dolist (f (nth 2 type))
      (when (and (not found) (= at offset))
        (setq found i))
      (setq at (+ at (nl-glsl--size (cdr f)))
            i (1+ i)))
    (or found (nl-glsl-spirv--fail "bad member"))))

(defun nl-glsl-spirv--element-count (type)
  "Return how many elements TYPE can be indexed to."
  (pcase type
    (`(array ,_ ,n) n)
    (_ (if (nl-glsl--matrix-p type) (nl-glsl--cols type) (nl-glsl--rows type)))))

(defun nl-glsl-spirv--index (node count)
  "Return (CONSTANT . ID) for the index expression NODE below COUNT."
  (if (eq (car node) 'const)
      (let ((i (max 0 (min (1- count) (truncate (aref (nth 2 node) 0))))))
        (cons i (nl-glsl-spirv--int i)))
    (cons nil (nl-glsl-spirv--ext 'int 45 (nl-glsl-spirv--expr node)
                                  (nl-glsl-spirv--int 0)
                                  (nl-glsl-spirv--int (1- count))))))

(defun nl-glsl-spirv--chain (place type index)
  "Return the place of TYPE at INDEX inside PLACE."
  (let ((class (aref place 1)))
    (vector (nl-glsl-spirv--op 65 (nl-glsl-spirv--pointer class (nl-glsl-spirv--type type))
                               (aref place 0) index)
            class type nil)))

(defun nl-glsl-spirv--place (node)
  "Return the place NODE names."
  (pcase node
    (`(var ,_ ,var) (nl-glsl-spirv--place-of-var var))
    (`(swizzle ,_ ,e ,indices)
     (let ((p (nl-glsl-spirv--place e)))
       (if (nl-glsl--scalar-p (aref p 2)) p
         (vector (aref p 0) (aref p 1) (aref p 2)
                 (mapcar (lambda (i) (if (aref p 3) (nth i (aref p 3)) i))
                         (append indices nil))))))
    (`(member ,type ,e ,offset)
     (let ((p (nl-glsl-spirv--place e)))
       (nl-glsl-spirv--chain p type (nl-glsl-spirv--int
                                     (nl-glsl-spirv--field (aref p 2) offset)))))
    (`(index ,type ,e ,i)
     (let* ((p (nl-glsl-spirv--place e))
            (swizzle (aref p 3))
            (at (nl-glsl-spirv--index
                 i (if swizzle (length swizzle) (nl-glsl-spirv--element-count (aref p 2))))))
       (cond ((not swizzle) (nl-glsl-spirv--chain p type (cdr at)))
             ((car at) (vector (aref p 0) (aref p 1) (aref p 2)
                               (list (nth (car at) swizzle))))
             (t (nl-glsl-spirv--fail "a varying index into a swizzle")))))
    (_ (nl-glsl-spirv--fail "not a place"))))

(defun nl-glsl-spirv--read (place)
  "Return the value of PLACE."
  (let* ((type (aref place 2))
         (swizzle (aref place 3))
         (value (nl-glsl-spirv--load type (aref place 0))))
    (cond ((not swizzle) value)
          ((null (cdr swizzle))
           (nl-glsl-spirv--extract (nl-glsl--base type) value (car swizzle)))
          (t (apply #'nl-glsl-spirv--op 79
                    (nl-glsl-spirv--type
                     (nl-glsl--vector-of (nl-glsl--base type) (length swizzle)))
                    value value swizzle)))))

(defun nl-glsl-spirv--write (place value)
  "Store VALUE into PLACE."
  (let ((type (aref place 2))
        (swizzle (aref place 3)))
    (if (not swizzle)
        (nl-glsl-spirv--store (aref place 0) value)
      (let ((old (nl-glsl-spirv--load type (aref place 0)))
            (base (nl-glsl--base type)))
        (nl-glsl-spirv--store
         (aref place 0)
         (nl-glsl-spirv--build
          type
          (cl-loop for i below (nl-glsl--rows type)
                   collect (let ((k (cl-position i swizzle)))
                             (cond ((not k) (nl-glsl-spirv--extract base old i))
                                   ((null (cdr swizzle)) value)
                                   (t (nl-glsl-spirv--extract base value k)))))))))))

;;;; Expressions.

(defun nl-glsl-spirv--uniform-read (node)
  "Return the value of NODE, part of a uniform, or nil."
  (pcase node
    (`(var ,_ ,var)
     (when (nl-glsl-spirv--uniform-p var)
       (nl-glsl-spirv--uniform-value (nl-glsl-spirv--uniform-name var)
                                     (nl-glsl-var-type var))))
    (`(index ,type (var ,_ ,var) ,i)
     (when (and (nl-glsl-spirv--uniform-p var) (nl-glsl-spirv--direct-p var)
                (nl-glsl--array-p (nl-glsl-var-type var)))
       (let ((m (nl-glsl-spirv--member (nl-glsl-spirv--uniform-name var))))
         (when m
           (nl-glsl-spirv--uniform-load
            type (nl-glsl-spirv--member-pointer
                  (nl-glsl-spirv--uniform-name var)
                  (cdr (nl-glsl-spirv--index i (plist-get (cdr m) :count)))))))))))

(defun nl-glsl-spirv--temporary (type value)
  "Return a place holding VALUE of TYPE."
  (let ((var (nl-glsl-spirv--local type)))
    (nl-glsl-spirv--store var value)
    (vector var 7 type nil)))

(defun nl-glsl-spirv--expr (node)
  "Compile the expression NODE; return the id of its value."
  (or (and (memq (car node) '(var index)) (nl-glsl-spirv--uniform-read node))
      (pcase node
        (`(const ,type ,values) (nl-glsl-spirv--value-constant type values))
        (`(var ,_ ,var) (nl-glsl-spirv--read (nl-glsl-spirv--place-of-var var)))
        (`(swizzle ,type ,e ,indices)
         (let ((v (nl-glsl-spirv--expr e))
               (list (append indices nil))
               (from (nl-glsl--ty e)))
           (cond ((nl-glsl--scalar-p from)
                  (if (cdr list) (nl-glsl-spirv--splat type v) v))
                 ((null (cdr list)) (nl-glsl-spirv--extract type v (car list)))
                 (t (apply #'nl-glsl-spirv--op 79 (nl-glsl-spirv--type type) v v list)))))
        (`(member ,type ,e ,offset)
         (if (nl-glsl-spirv--placeable-p node)
             (nl-glsl-spirv--read (nl-glsl-spirv--place node))
           (let ((v (nl-glsl-spirv--expr e)))
             (nl-glsl-spirv--extract type v (nl-glsl-spirv--field (nl-glsl--ty e) offset)))))
        (`(index ,type ,e ,i)
         (if (nl-glsl-spirv--placeable-p node)
             (nl-glsl-spirv--read (nl-glsl-spirv--place node))
           (let* ((from (nl-glsl--ty e))
                  (v (nl-glsl-spirv--expr e))
                  (at (nl-glsl-spirv--index i (nl-glsl-spirv--element-count from))))
             (cond ((car at) (nl-glsl-spirv--extract type v (car at)))
                   ((nl-glsl--vector-p from)
                    (nl-glsl-spirv--op 77 (nl-glsl-spirv--type type) v (cdr at)))
                   (t (nl-glsl-spirv--read
                       (nl-glsl-spirv--chain (nl-glsl-spirv--temporary from v)
                                             type (cdr at))))))))
        (`(neg ,type ,a)
         (let ((v (nl-glsl-spirv--expr a)))
           (cond ((nl-glsl--matrix-p type)
                  (let ((column (nl-glsl--vector-of 'float (nl-glsl--rows type))))
                    (nl-glsl-spirv--build
                     type (cl-loop for i below (nl-glsl--cols type)
                                   collect (nl-glsl-spirv--op
                                            127 (nl-glsl-spirv--type column)
                                            (nl-glsl-spirv--extract column v i))))))
                 (t (nl-glsl-spirv--op (if (eq (nl-glsl--base type) 'float) 127 126)
                                       (nl-glsl-spirv--type type) v)))))
        (`(bitnot ,type ,a)
         (nl-glsl-spirv--op 200 (nl-glsl-spirv--type type) (nl-glsl-spirv--expr a)))
        (`(not ,type ,a)
         (nl-glsl-spirv--op 168 (nl-glsl-spirv--type type) (nl-glsl-spirv--expr a)))
        (`(arith ,type ,op ,a ,b)
         (let* ((x (nl-glsl-spirv--expr a))
                (y (nl-glsl-spirv--expr b)))
           (nl-glsl-spirv--arith type op x (nl-glsl--ty a) y (nl-glsl--ty b))))
        (`(matmul ,type ,a ,b)
         (let* ((x (nl-glsl-spirv--expr a))
                (y (nl-glsl-spirv--expr b)))
           (nl-glsl-spirv--matmul type x (nl-glsl--ty a) y (nl-glsl--ty b))))
        (`(compare ,_ ,op ,a ,b)
         (let* ((x (nl-glsl-spirv--expr a))
                (y (nl-glsl-spirv--expr b)))
           (nl-glsl-spirv--op (nl-glsl-spirv--comparison op (nl-glsl--ty a))
                              (nl-glsl-spirv--type 'bool) x y)))
        (`(,(and op (or 'equal 'nequal)) ,_ ,a ,b)
         (let* ((x (nl-glsl-spirv--expr a))
                (y (nl-glsl-spirv--expr b))
                (same (nl-glsl-spirv--equal (nl-glsl--ty a) x y)))
           (if (eq op 'equal) same
             (nl-glsl-spirv--op 168 (nl-glsl-spirv--type 'bool) same))))
        (`(,(and op (or 'and 'or)) ,_ ,a ,b)
         (let ((x (nl-glsl-spirv--expr a))
               (second (lambda () (nl-glsl-spirv--expr b)))
               (known (lambda () (nl-glsl-spirv--scalar 'bool (eq op 'or)))))
           (if (eq op 'and)
               (nl-glsl-spirv--select x 'bool second known)
             (nl-glsl-spirv--select x 'bool known second))))
        (`(xor ,_ ,a ,b)
         (let* ((x (nl-glsl-spirv--expr a))
                (y (nl-glsl-spirv--expr b)))
           (nl-glsl-spirv--op 165 (nl-glsl-spirv--type 'bool) x y)))
        (`(cond ,type ,c ,a ,b)
         (nl-glsl-spirv--select (nl-glsl-spirv--expr c) type
                                (lambda () (nl-glsl-spirv--expr a))
                                (lambda () (nl-glsl-spirv--expr b))))
        (`(assign ,_ ,place ,e)
         (let* ((p (nl-glsl-spirv--place place))
                (v (nl-glsl-spirv--expr e)))
           (nl-glsl-spirv--write p v)
           v))
        (`(opassign ,type ,op ,place ,e ,linear)
         (let* ((p (nl-glsl-spirv--place place))
                (v (nl-glsl-spirv--expr e))
                (old (nl-glsl-spirv--read p))
                (new (if linear
                         (nl-glsl-spirv--matmul type old (nl-glsl--ty place)
                                                v (nl-glsl--ty e))
                       (nl-glsl-spirv--arith type op old (nl-glsl--ty place)
                                             v (nl-glsl--ty e)))))
           (nl-glsl-spirv--write p new)
           new))
        (`(,(and op (or 'preinc 'postinc)) ,type ,place ,delta)
         (let* ((p (nl-glsl-spirv--place place))
                (old (nl-glsl-spirv--read p))
                (kind (nl-glsl--base type))
                (new (nl-glsl-spirv--arith type "+" old type
                                           (nl-glsl-spirv--scalar kind delta) kind)))
           (nl-glsl-spirv--write p new)
           (if (eq op 'preinc) new old)))
        (`(seq ,_ ,a ,b) (nl-glsl-spirv--expr a) (nl-glsl-spirv--expr b))
        (`(call ,type ,function ,args) (nl-glsl-spirv--call type function args))
        (`(builtin ,type ,name ,args) (nl-glsl-spirv--builtin type name args))
        (`(construct ,type ,args) (nl-glsl-spirv--construct type args))
        (_ (nl-glsl-spirv--fail "expression %S" (car node))))))

(defun nl-glsl-spirv--comparison (op type)
  "Return the opcode of the comparison OP of scalars of TYPE."
  (let ((i (pcase op ("<" 0) (">" 1) ("<=" 2) (">=" 3)
                  (_ (nl-glsl-spirv--fail "comparison %s" op)))))
    (nth i (pcase type
             ('float '(184 186 188 190))
             ('uint '(176 172 178 174))
             (_ '(177 173 179 175))))))

(defun nl-glsl-spirv--construct (type args)
  "Compile the constructor of TYPE with ARGS."
  (cond
   ((or (nl-glsl--array-p type) (nl-glsl--struct-p type))
    (nl-glsl-spirv--build type (mapcar #'nl-glsl-spirv--expr args)))
   (t
    (let* ((base (nl-glsl--base type))
           (matrix (nl-glsl--matrix-p type))
           (n (nl-glsl--size type))
           (first (nl-glsl--ty (car args))))
      (cond
       ;; A matrix from a scalar is diagonal; from a matrix, its corner.
       ((and matrix (null (cdr args)) (or (nl-glsl--scalar-p first)
                                          (nl-glsl--matrix-p first)))
        (let* ((v (nl-glsl-spirv--expr (car args)))
               (rows (nl-glsl--rows type))
               (column (nl-glsl--vector-of 'float rows)))
          (when (nl-glsl--scalar-p first)
            (setq v (nl-glsl-spirv--convert first 'float v)))
          (nl-glsl-spirv--build
           type
           (cl-loop for c below (nl-glsl--cols type)
                    collect
                    (nl-glsl-spirv--build
                     column
                     (cl-loop for r below rows
                              collect
                              (cond ((and (nl-glsl--matrix-p first)
                                          (< c (nl-glsl--cols first))
                                          (< r (nl-glsl--rows first)))
                                     (nl-glsl-spirv--extract 'float v c r))
                                    ((/= r c) (nl-glsl-spirv--float 0.0))
                                    ((nl-glsl--matrix-p first) (nl-glsl-spirv--float 1.0))
                                    (t v))))))))
       ;; One scalar fills a vector.
       ((and (not matrix) (> n 1) (null (cdr args)) (nl-glsl--scalar-p first))
        (nl-glsl-spirv--splat type (nl-glsl-spirv--convert
                                    first base (nl-glsl-spirv--expr (car args)))))
       (t
        (let ((scalars nil))
          (dolist (arg args)
            (let* ((from (nl-glsl--ty arg))
                   (v (nl-glsl-spirv--expr arg))
                   (kind (nl-glsl--base from)))
              (cond ((nl-glsl--scalar-p from) (push (cons kind v) scalars))
                    ((nl-glsl--vector-p from)
                     (dotimes (i (nl-glsl--rows from))
                       (push (cons kind (nl-glsl-spirv--extract kind v i)) scalars)))
                    (t (dotimes (c (nl-glsl--cols from))
                         (dotimes (r (nl-glsl--rows from))
                           (push (cons 'float (nl-glsl-spirv--extract 'float v c r))
                                 scalars)))))))
          (setq scalars (cl-subseq (nreverse scalars) 0 n))
          (let ((ids (mapcar (lambda (s)
                               (nl-glsl-spirv--convert (car s) base (cdr s)))
                             scalars)))
            (cond ((not matrix) (if (= n 1) (car ids) (nl-glsl-spirv--build type ids)))
                  (t (let* ((rows (nl-glsl--rows type))
                            (column (nl-glsl--vector-of 'float rows)))
                       (nl-glsl-spirv--build
                        type
                        (cl-loop for c below (nl-glsl--cols type)
                                 collect (nl-glsl-spirv--build
                                          column (cl-subseq ids (* c rows)
                                                            (* (1+ c) rows))))))))))))))))

;;;; Built-in functions.

(defconst nl-glsl-spirv--float-functions
  '(("radians" . 11) ("degrees" . 12) ("sin" . 13) ("cos" . 14) ("tan" . 15)
    ("asin" . 16) ("acos" . 17) ("pow" . 26) ("exp" . 27) ("log" . 28)
    ("exp2" . 29) ("log2" . 30) ("sqrt" . 31) ("inversesqrt" . 32)
    ("abs" . 4) ("sign" . 6) ("floor" . 8) ("ceil" . 9) ("fract" . 10)
    ("trunc" . 3) ("round" . 1) ("roundEven" . 2)
    ("sinh" . 19) ("cosh" . 20) ("tanh" . 21) ("asinh" . 22) ("acosh" . 23)
    ("atanh" . 24) ("min" . 37) ("max" . 40) ("clamp" . 43) ("mix" . 46)
    ("step" . 48) ("smoothstep" . 49) ("length" . 66) ("distance" . 67)
    ("cross" . 68) ("normalize" . 69) ("faceforward" . 70) ("reflect" . 71)
    ("refract" . 72))
  "Numbers in GLSL.std.450 of the built-ins on floats.")

(defconst nl-glsl-spirv--int-functions
  '(("abs" . 5) ("sign" . 7) ("min" . 39) ("max" . 42) ("clamp" . 45))
  "Numbers in GLSL.std.450 of the built-ins on ints.")

(defconst nl-glsl-spirv--uint-functions
  '(("min" . 38) ("max" . 41) ("clamp" . 44))
  "Numbers in GLSL.std.450 of the built-ins on unsigned ints.")

(defun nl-glsl-spirv--builtin (type name args)
  "Compile the built-in NAME of result TYPE with ARGS."
  (if (string-prefix-p "tex" name)
      (nl-glsl-spirv--texture name args)
    (let* ((types (mapcar #'nl-glsl--ty args))
           (ids (mapcar #'nl-glsl-spirv--expr args))
           (a (nth 0 ids))
           (b (nth 1 ids))
           (tid (nl-glsl-spirv--type type))
           (base (nl-glsl--base (car types))))
      ;; A scalar beside vectors stands for a vector of it.
      (when (nl-glsl--vector-p type)
        (let ((i 0))
          (setq ids (cl-mapcar
                     (lambda (id from)
                       (prog1 (if (and (nl-glsl--scalar-p from)
                                       (not (and (equal name "refract") (= i 2))))
                                  (nl-glsl-spirv--splat
                                   (nl-glsl--vector-of (nl-glsl--base from)
                                                       (nl-glsl--rows type))
                                   id)
                                id)
                         (setq i (1+ i))))
                     ids types)
                a (nth 0 ids)
                b (nth 1 ids))))
      (pcase name
        ((guard (and (equal name "mix") (eq (nl-glsl--base (nth 2 types)) 'bool)))
         (nl-glsl-spirv--op 169 tid (nth 2 ids) b a))
        ("transpose" (nl-glsl-spirv--op 84 tid a))
        ("outerProduct" (nl-glsl-spirv--op 147 tid a b))
        ("determinant" (nl-glsl-spirv--ext type 33 a))
        ("inverse" (nl-glsl-spirv--ext type 34 a))
        ("isnan" (nl-glsl-spirv--op 156 tid a))
        ("isinf" (nl-glsl-spirv--op 157 tid a))
        ((or "floatBitsToInt" "floatBitsToUint" "intBitsToFloat" "uintBitsToFloat")
         (nl-glsl-spirv--op 124 tid a))
        ("atan" (apply #'nl-glsl-spirv--ext type (if b 25 18) ids))
        ("mod" (nl-glsl-spirv--op 141 tid a b))
        ("dot" (nl-glsl-spirv--op (if (eq (car types) 'float) 133 148) tid a b))
        ("matrixCompMult" (nl-glsl-spirv--arith type "*" a (car types) b (cadr types)))
        ((or "lessThan" "lessThanEqual" "greaterThan" "greaterThanEqual")
         (nl-glsl-spirv--op
          (nl-glsl-spirv--comparison
           (pcase name ("lessThan" "<") ("lessThanEqual" "<=")
                  ("greaterThan" ">") (_ ">="))
           base)
          tid a b))
        ("equal" (nl-glsl-spirv--op (pcase base ('float 180) ('bool 164) (_ 170)) tid a b))
        ("notEqual" (nl-glsl-spirv--op (pcase base ('float 183) ('bool 165) (_ 171))
                                       tid a b))
        ("any" (nl-glsl-spirv--op 154 tid a))
        ("all" (nl-glsl-spirv--op 155 tid a))
        ("not" (nl-glsl-spirv--op 168 tid a))
        ("dFdx" (nl-glsl-spirv--op 207 tid a))
        ("fwidth" (nl-glsl-spirv--op 209 tid a))
        ("dFdy"
         ;; Down the rows of the target, which is up in GL only when the
         ;; first row is the bottom: the sign is 2 y - 1.
         (let* ((float (nl-glsl-spirv--type 'float))
                (d (nl-glsl-spirv--op 208 tid a))
                (twice (nl-glsl-spirv--op 133 float (nl-glsl-spirv--push-component 1)
                                          (nl-glsl-spirv--float 2.0)))
                (sign (nl-glsl-spirv--op 131 float twice (nl-glsl-spirv--float 1.0))))
           (nl-glsl-spirv--op (if (eq type 'float) 133 142) tid d sign)))
        (_ (let ((number (cdr (assoc name (pcase base
                                            ('int nl-glsl-spirv--int-functions)
                                            ('uint nl-glsl-spirv--uint-functions)
                                            (_ nl-glsl-spirv--float-functions))))))
             (unless number (nl-glsl-spirv--fail "built-in %s" name))
             (apply #'nl-glsl-spirv--ext type number ids)))))))

(defun nl-glsl-spirv--sampler (node)
  "Return the pointer to the sampler NODE names."
  (pcase node
    (`(var ,_ ,var)
     (if (nl-glsl-spirv--uniform-p var)
         (nl-glsl-spirv--sampler-variable (nl-glsl-var-name var) (nl-glsl-var-type var))
       (aref (nl-glsl-spirv--place-of-var var) 0)))
    (`(index ,type (var ,_ ,var) (const ,_ ,values))
     (nl-glsl-spirv--sampler-variable
      (format "%s[%d]" (nl-glsl-var-name var) (truncate (aref values 0))) type))
    (_ (nl-glsl-spirv--fail "a sampler chosen while running"))))

(defun nl-glsl-spirv--sampler-bindings (program)
  "Return the list of (NAME TYPE BINDING) of the samplers of PROGRAM."
  (let ((binding 1) (out nil))
    (dolist (entry (nl-glsl-program-uniforms program))
      (let ((name (aref entry 0))
            (type (aref entry 1)))
        (when (nl-glsl--sampler-p type)
          (if (string-suffix-p "[0]" name)
              (dotimes (k (aref entry 2))
                (push (list (format "%s[%d]" (substring name 0 -3) k) type binding) out)
                (setq binding (1+ binding)))
            (push (list name type binding) out)
            (setq binding (1+ binding))))))
    (when (> (1- binding) nl-glsl-spirv--max-samplers)
      (nl-glsl-spirv--fail "more than %d samplers" nl-glsl-spirv--max-samplers))
    (nreverse out)))

(defun nl-glsl-spirv--sampler-variable (name type)
  "Return the variable of the sampler NAME of TYPE, declaring it."
  (or (gethash name nl-glsl-spirv--samplers)
      (let* ((entry (or (assoc name (nl-glsl-spirv--sampler-bindings nl-glsl-spirv--program))
                        (nl-glsl-spirv--fail "sampler %s is not linked" name)))
             (id (nl-glsl-spirv--variable 0 type)))
        (nl-glsl-spirv--decorate id 34 0)
        (nl-glsl-spirv--decorate id 33 (nth 2 entry))
        (puthash name id nl-glsl-spirv--samplers))))

(defun nl-glsl-spirv--leading (from coord n)
  "Return the first N components of COORD, a float vector of type FROM."
  (cond ((= n (nl-glsl--rows from)) coord)
        (t (apply #'nl-glsl-spirv--op 79
                  (nl-glsl-spirv--type (nl-glsl--vector-of 'float n))
                  coord coord (number-sequence 0 (1- n))))))

(defun nl-glsl-spirv--texture (name args)
  "Compile the texture function NAME with ARGS."
  (let* ((type (nl-glsl--ty (car args)))
         (shape (nl-glsl-spirv--sampler-shape type))
         (pointer (nl-glsl-spirv--sampler (car args)))
         (image (nl-glsl-spirv--load type pointer)))
    (pcase name
      ("textureSize"
       (setq nl-glsl-spirv--query t)
       (let ((plain (nl-glsl-spirv--op 100 (nl-glsl-spirv--image-type type) image))
             (lod (nl-glsl-spirv--expr (nth 1 args)))
             (n (+ (if (= (nth 0 shape) 2) 3 2) (nth 2 shape))))
         (nl-glsl-spirv--op 103 (nl-glsl-spirv--type (nl-glsl--vector-of 'int n))
                            plain lod)))
      ("texelFetch"
       (let ((plain (nl-glsl-spirv--op 100 (nl-glsl-spirv--image-type type) image))
             (coord (nl-glsl-spirv--expr (nth 1 args)))
             (lod (nl-glsl-spirv--expr (nth 2 args))))
         (nl-glsl-spirv--op 95 (nl-glsl-spirv--type (nl-glsl--vector-of (nth 1 shape) 4))
                            plain coord 2 lod)))
      (_ (nl-glsl-spirv--sample name args shape image)))))

(defun nl-glsl-spirv--sample (name args shape image)
  "Sample IMAGE of the sampler SHAPE as the function NAME with ARGS says."
  (let* ((from (nl-glsl--ty (nth 1 args)))
         (coord (nl-glsl-spirv--expr (nth 1 args)))
         (rest (mapcar #'nl-glsl-spirv--expr (nthcdr 2 args)))
         (shadow (= (nth 3 shape) 1))
         (n (+ (pcase (nth 0 shape) (1 2) (_ 3)) (nth 2 shape)))
         (result (nl-glsl-spirv--type
                  (if shadow 'float (nl-glsl--vector-of (nth 1 shape) 4))))
         (reference nil)
         operands)
    ;; The depth to compare with follows the coordinates.
    (when shadow
      (setq reference (nl-glsl-spirv--extract 'float coord (max n 2))))
    (cond
     ((string-match-p "Proj" name)
      (let ((q (nl-glsl-spirv--extract 'float coord (1- (nl-glsl--rows from))))
            (divided (nl-glsl--vector-of 'float n)))
        (setq coord (nl-glsl-spirv--op 136 (nl-glsl-spirv--type divided)
                                       (nl-glsl-spirv--leading from coord n)
                                       (nl-glsl-spirv--splat divided q)))
        (when reference
          (setq reference (nl-glsl-spirv--op 136 (nl-glsl-spirv--type 'float)
                                             reference q)))))
     ((< n (nl-glsl--rows from))
      (setq coord (nl-glsl-spirv--leading from coord n))))
    (setq operands
          (cond ((string-match-p "Lod" name) (list 2 (car rest)))
                ((string-match-p "Grad" name) (list 4 (car rest) (cadr rest)))
                ;; Only a fragment shader has a level of detail of its own.
                ((eq nl-glsl-spirv--stage 'vertex) (list 2 (nl-glsl-spirv--float 0.0)))
                (rest (list 1 (car rest)))))
    (let ((explicit (memql (car operands) '(2 4))))
      (apply #'nl-glsl-spirv--op
             (if shadow (if explicit 90 89) (if explicit 88 87))
             result image coord
             (append (and reference (list reference)) operands)))))

(defun nl-glsl-spirv--push-component (i)
  "Return component I of the push constant vector."
  (unless nl-glsl-spirv--push
    (let ((v (nl-glsl-spirv--type 'vec4))
          (struct nil))
      (setq struct (nl-glsl-spirv--global 30 v))
      (nl-glsl-spirv--decorate struct 2)
      (nl-glsl-spirv--member-decorate struct 0 35 0)
      (let ((pointer (nl-glsl-spirv--pointer 9 struct))
            (id (nl-glsl-spirv--new)))
        (push (list 59 pointer id 9) nl-glsl-spirv--globals)
        (setq nl-glsl-spirv--push id))))
  (let* ((float (nl-glsl-spirv--type 'float))
         (at (nl-glsl-spirv--op 65 (nl-glsl-spirv--pointer 9 float) nl-glsl-spirv--push
                                (nl-glsl-spirv--int 0) (nl-glsl-spirv--int i))))
    (nl-glsl-spirv--load 'float at)))

;;;; Functions.

(defun nl-glsl-spirv--function (function)
  "Return the id of the GLSL FUNCTION, compiling it the first time."
  (or (gethash function nl-glsl-spirv--called)
      (let ((id (puthash function (nl-glsl-spirv--new) nl-glsl-spirv--called))
            (nl-glsl-spirv--code nil)
            (nl-glsl-spirv--locals nil)
            (nl-glsl-spirv--dead nil)
            (nl-glsl-spirv--loops nil)
            (return (nl-glsl-function-return function))
            (params nil) (types nil))
        (dolist (var (nl-glsl-function-params function))
          (let* ((type (nl-glsl-var-type var))
                 (sampler (nl-glsl--sampler-p type))
                 (class (if sampler 0 7))
                 (pointer (nl-glsl-spirv--pointer class (nl-glsl-spirv--type type)))
                 (param (nl-glsl-spirv--new)))
            (when (nl-glsl--contains type #'nl-glsl--sampler-p)
              (unless sampler (nl-glsl-spirv--fail "a parameter holding samplers")))
            (push pointer types)
            (push (list 55 pointer param) params)
            (puthash var (vector param class type nil) nl-glsl-spirv--places)))
        (let* ((rid (nl-glsl-spirv--type return))
               (ftype (nl-glsl-spirv--cached (cons 'function (cons rid (reverse types)))
                        (apply #'nl-glsl-spirv--global 33 rid (reverse types)))))
          (nl-glsl-spirv--statement (nl-glsl-function-body function))
          (unless nl-glsl-spirv--dead
            (if (eq return 'void)
                (nl-glsl-spirv--end 253)
              (nl-glsl-spirv--end 254 (nl-glsl-spirv--null return))))
          (push (append (list (list 54 rid id 0 ftype))
                        (nreverse params)
                        (list (list 248 (nl-glsl-spirv--new)))
                        (nreverse nl-glsl-spirv--locals)
                        (nreverse nl-glsl-spirv--code)
                        (list (list 56)))
                nl-glsl-spirv--functions))
        id)))

(defun nl-glsl-spirv--call (type function args)
  "Compile the call of FUNCTION with ARGS, giving TYPE."
  (let ((id (nl-glsl-spirv--function function))
        (params (nl-glsl-function-params function))
        (operands nil)
        (after nil))
    (cl-loop for var in params
             for arg in args
             do (let ((t2 (nl-glsl-var-type var))
                      (mode (nl-glsl-var-mode var)))
                  (if (nl-glsl--sampler-p t2)
                      (push (nl-glsl-spirv--sampler arg) operands)
                    (let ((temp (nl-glsl-spirv--local t2))
                          (place (and (memq mode '(out inout))
                                      (nl-glsl-spirv--place arg))))
                      (cond ((eq mode 'out))
                            (place (nl-glsl-spirv--store temp (nl-glsl-spirv--read place)))
                            (t (nl-glsl-spirv--store temp (nl-glsl-spirv--expr arg))))
                      (when place (push (list place temp t2) after))
                      (push temp operands)))))
    (let ((result (apply #'nl-glsl-spirv--op 57 (nl-glsl-spirv--type type) id
                         (nreverse operands))))
      (dolist (copy (nreverse after))
        (nl-glsl-spirv--write (nth 0 copy) (nl-glsl-spirv--load (nth 2 copy) (nth 1 copy))))
      result)))

;;;; Statements.

(defun nl-glsl-spirv--statement (s)
  "Compile the statement S, unless it cannot be reached."
  (unless nl-glsl-spirv--dead
    (pcase s
      (`(,(or 'block 'splice) . ,statements)
       (mapc #'nl-glsl-spirv--statement statements))
      (`(expr ,e) (nl-glsl-spirv--expr e))
      (`(decl ,var ,init)
       (let* ((type (nl-glsl-var-type var))
              (value (cond (init (nl-glsl-spirv--expr init))
                           ((and (eq (nl-glsl-var-storage var) 'const) (nl-glsl-var-value var))
                            (nl-glsl-spirv--value-constant type (nl-glsl-var-value var)))
                           (t (nl-glsl-spirv--null type))))
              (id (nl-glsl-spirv--local type)))
         (nl-glsl-spirv--store id value)
         (puthash var (vector id 7 type nil) nl-glsl-spirv--places)))
      (`(if ,c ,a ,b)
       (let ((test (nl-glsl-spirv--expr c))
             (then (nl-glsl-spirv--new))
             (else (and b (nl-glsl-spirv--new)))
             (merge (nl-glsl-spirv--new))
             (reached (not b)))
         (nl-glsl-spirv--emit 247 merge 0)
         (nl-glsl-spirv--end 250 test then (or else merge))
         (nl-glsl-spirv--label then)
         (nl-glsl-spirv--statement a)
         (unless nl-glsl-spirv--dead
           (setq reached t)
           (nl-glsl-spirv--end 249 merge))
         (when b
           (nl-glsl-spirv--label else)
           (nl-glsl-spirv--statement b)
           (unless nl-glsl-spirv--dead
             (setq reached t)
             (nl-glsl-spirv--end 249 merge)))
         (nl-glsl-spirv--label merge)
         (unless reached (nl-glsl-spirv--end 255))))
      (`(loop ,test ,step ,body ,first) (nl-glsl-spirv--loop test step body first))
      (`(return ,value)
       (if value
           (nl-glsl-spirv--end 254 (nl-glsl-spirv--expr value))
         (nl-glsl-spirv--end 253)))
      (`(break) (nl-glsl-spirv--end 249 (cdar nl-glsl-spirv--loops)))
      (`(continue) (nl-glsl-spirv--end 249 (caar nl-glsl-spirv--loops)))
      (`(discard) (nl-glsl-spirv--end 252))
      (_ (nl-glsl-spirv--fail "statement %S" (car s))))))

(defun nl-glsl-spirv--count-iteration ()
  "Count one loop iteration; return the bool saying the bound is not passed."
  (unless nl-glsl-spirv--counter
    (setq nl-glsl-spirv--counter
          (nl-glsl-spirv--variable 6 'int (nl-glsl-spirv--null 'int))))
  (let ((n (nl-glsl-spirv--op 128 (nl-glsl-spirv--type 'int)
                              (nl-glsl-spirv--load 'int nl-glsl-spirv--counter)
                              (nl-glsl-spirv--int 1))))
    (nl-glsl-spirv--store nl-glsl-spirv--counter n)
    (nl-glsl-spirv--op 179 (nl-glsl-spirv--type 'bool) n
                       (nl-glsl-spirv--int nl-glsl-spirv--limit))))

(defun nl-glsl-spirv--loop (test step body first)
  "Compile a loop with TEST, STEP and BODY; FIRST tests before the first pass."
  (let ((header (nl-glsl-spirv--new))
        (check (nl-glsl-spirv--new))
        (start (nl-glsl-spirv--new))
        (next (nl-glsl-spirv--new))
        (merge (nl-glsl-spirv--new)))
    (nl-glsl-spirv--end 249 header)
    (nl-glsl-spirv--label header)
    (nl-glsl-spirv--emit 246 merge next 0)
    (nl-glsl-spirv--end 249 (if first check start))
    (when first
      (nl-glsl-spirv--label check)
      (let* ((c (nl-glsl-spirv--expr test))
             (within (nl-glsl-spirv--count-iteration)))
        (nl-glsl-spirv--end 250 (nl-glsl-spirv--op 167 (nl-glsl-spirv--type 'bool) c within)
                            start merge)))
    (nl-glsl-spirv--label start)
    (let ((nl-glsl-spirv--loops (cons (cons next merge) nl-glsl-spirv--loops)))
      (nl-glsl-spirv--statement body))
    (nl-glsl-spirv--end 249 next)
    (nl-glsl-spirv--label next)
    (when step (nl-glsl-spirv--expr step))
    ;; A loop testing first goes back without a condition: lavapipe loses the
    ;; exit of the check block when the back edge has one too.
    (if first
        (nl-glsl-spirv--end 249 header)
      (let* ((again (nl-glsl-spirv--expr test))
             (within (nl-glsl-spirv--count-iteration)))
        (nl-glsl-spirv--end 250 (nl-glsl-spirv--op 167 (nl-glsl-spirv--type 'bool) again within)
                            header merge)))
    (nl-glsl-spirv--label merge)))

;;;; The entry point.

(defun nl-glsl-spirv--io (class type location &optional builtin)
  "Declare an Input or Output of CLASS and TYPE at LOCATION or as BUILTIN."
  (let ((id (nl-glsl-spirv--variable class type)))
    (if builtin
        (nl-glsl-spirv--decorate id 11 builtin)
      (nl-glsl-spirv--decorate id 30 location))
    (push id nl-glsl-spirv--interface)
    id))

(defun nl-glsl-spirv--global-named (name)
  "Return the global variable NAME of the shader, or nil."
  (cl-find name (nl-glsl-shader-globals nl-glsl-spirv--shader)
           :key #'nl-glsl-var-name :test #'equal))

(defun nl-glsl-spirv--used-named (name)
  "Return the global NAME when the code made it a variable."
  (let ((var (nl-glsl-spirv--global-named name)))
    (and var (gethash var nl-glsl-spirv--places) var)))

(defun nl-glsl-spirv--attribute-prologue ()
  "Copy the vertex inputs into their variables."
  (dolist (entry (nl-glsl-program-attributes nl-glsl-spirv--program))
    (let* ((var (nl-glsl-spirv--global-named (aref entry 0)))
           (type (aref entry 1))
           (location (aref entry 3))
           (columns (nl-glsl--cols type))
           (rows (nl-glsl--rows type))
           (kind (nl-glsl--base type))
           (part (if (= rows 1) kind (nl-glsl--vector-of kind rows)))
           (four (nl-glsl--vector-of kind 4))
           (values nil))
      (unless (<= (+ location columns) 16)
        (nl-glsl-spirv--fail "attribute location %d" location))
      (when (and var (gethash var nl-glsl-spirv--places))
        (dotimes (c columns)
          (let ((v (nl-glsl-spirv--load
                    four (nl-glsl-spirv--io 1 four (+ location c)))))
            (push (cond ((= rows 4) v)
                        ((= rows 1) (nl-glsl-spirv--extract kind v 0))
                        (t (apply #'nl-glsl-spirv--op 79 (nl-glsl-spirv--type part) v v
                                  (number-sequence 0 (1- rows)))))
                  values)))
        (nl-glsl-spirv--store (aref (nl-glsl-spirv--place-of-var var) 0)
                              (if (= columns 1) (car values)
                                (nl-glsl-spirv--build type (nreverse values)))))))
  (dolist (builtin '(("gl_VertexID" . 42) ("gl_InstanceID" . 43)))
    (let ((var (nl-glsl-spirv--used-named (car builtin))))
      (when var
        (nl-glsl-spirv--store
         (aref (nl-glsl-spirv--place-of-var var) 0)
         (nl-glsl-spirv--load
          'int (nl-glsl-spirv--io 1 'int nil (cdr builtin))))))))

(defun nl-glsl-spirv--varyings (class)
  "Move the linked varyings between their variables and locations of CLASS."
  (let ((location 0))
    (dolist (entry (nl-glsl-program-varyings nl-glsl-spirv--program))
      (let* ((var (nl-glsl-spirv--global-named (aref entry 0)))
             (type (nl-glsl-var-type var))
             (place (aref (nl-glsl-spirv--place-of-var var) 0))
             (elements (if (nl-glsl--array-p type) (nth 2 type) 1))
             (element (if (nl-glsl--array-p type) (nth 1 type) type))
             (columns (nl-glsl--cols element))
             (part (if (nl-glsl--matrix-p element)
                       (nl-glsl--vector-of 'float (nl-glsl--rows element))
                     element))
             (flat (aref entry 4))
             (whole (progn
                      (when (nl-glsl--struct-p element)
                        (nl-glsl-spirv--fail "a structure varying"))
                      (and (= class 3) (nl-glsl-spirv--load type place))))
             (values nil))
        (dotimes (e elements)
          (let ((columns-read nil))
            (dotimes (c columns)
              (let ((io (nl-glsl-spirv--io class part location))
                    (path (append (and (nl-glsl--array-p type) (list e))
                                  (and (nl-glsl--matrix-p element) (list c)))))
                (setq location (1+ location))
                (when flat (nl-glsl-spirv--decorate io 14))
                (if (= class 3)
                    (nl-glsl-spirv--store
                     io (if path (apply #'nl-glsl-spirv--extract part whole path) whole))
                  (push (nl-glsl-spirv--load part io) columns-read))))
            (when (= class 1)
              (push (if (nl-glsl--matrix-p element)
                        (nl-glsl-spirv--build element (nreverse columns-read))
                      (car columns-read))
                    values))))
        (when (= class 1)
          (nl-glsl-spirv--store place (if (nl-glsl--array-p type)
                                          (nl-glsl-spirv--build type (nreverse values))
                                        (car values))))))))

(defun nl-glsl-spirv--vertex-epilogue ()
  "Write the outputs of the vertex stage."
  (let* ((float (nl-glsl-spirv--type 'float))
         (position (nl-glsl-spirv--global-named "gl_Position"))
         (v (nl-glsl-spirv--load 'vec4 (aref (nl-glsl-spirv--place-of-var position) 0)))
         (z (nl-glsl-spirv--extract 'float v 2))
         (w (nl-glsl-spirv--extract 'float v 3))
         (sum (nl-glsl-spirv--op 129 float z w))
         (depth (nl-glsl-spirv--op 133 float sum (nl-glsl-spirv--float 0.5))))
    (nl-glsl-spirv--store
     (nl-glsl-spirv--io 3 'vec4 nil 0)
     (nl-glsl-spirv--build 'vec4 (list (nl-glsl-spirv--extract 'float v 0)
                                       (nl-glsl-spirv--extract 'float v 1)
                                       depth w)))
    (let ((size (nl-glsl-spirv--used-named "gl_PointSize")))
      (nl-glsl-spirv--store
       (nl-glsl-spirv--io 3 'float nil 1)
       (if size
           (nl-glsl-spirv--load 'float (aref (nl-glsl-spirv--place-of-var size) 0))
         (nl-glsl-spirv--float 1.0))))
    (nl-glsl-spirv--varyings 3)))

(defun nl-glsl-spirv--fragment-prologue ()
  "Copy the fragment inputs into their variables."
  (nl-glsl-spirv--varyings 1)
  (let ((float (nl-glsl-spirv--type 'float))
        (coord (nl-glsl-spirv--used-named "gl_FragCoord"))
        (front (nl-glsl-spirv--used-named "gl_FrontFacing"))
        (point (nl-glsl-spirv--used-named "gl_PointCoord")))
    (when coord
      (let* ((v (nl-glsl-spirv--load 'vec4 (nl-glsl-spirv--io 1 'vec4 nil 15)))
             (y (nl-glsl-spirv--extract 'float v 1))
             ;; height - y, or y itself when the first row is the bottom
             (down (nl-glsl-spirv--op 131 float (nl-glsl-spirv--push-component 0) y))
             (gl (nl-glsl-spirv--ext 'float 46 down y (nl-glsl-spirv--push-component 1))))
        (nl-glsl-spirv--store
         (aref (nl-glsl-spirv--place-of-var coord) 0)
         (nl-glsl-spirv--build 'vec4 (list (nl-glsl-spirv--extract 'float v 0) gl
                                           (nl-glsl-spirv--extract 'float v 2)
                                           (nl-glsl-spirv--extract 'float v 3))))))
    (when front
      (nl-glsl-spirv--store
       (aref (nl-glsl-spirv--place-of-var front) 0)
       (nl-glsl-spirv--load 'bool (nl-glsl-spirv--io 1 'bool nil 17))))
    (when point
      (let* ((v (nl-glsl-spirv--load 'vec2 (nl-glsl-spirv--io 1 'vec2 nil 16)))
             (t0 (nl-glsl-spirv--extract 'float v 1))
             (flip (nl-glsl-spirv--op 131 float (nl-glsl-spirv--float 1.0) t0))
             (t1 (nl-glsl-spirv--ext 'float 46 t0 flip (nl-glsl-spirv--push-component 1))))
        (nl-glsl-spirv--store
         (aref (nl-glsl-spirv--place-of-var point) 0)
         (nl-glsl-spirv--build 'vec2 (list (nl-glsl-spirv--extract 'float v 0) t1)))))))

(defun nl-glsl-spirv--fragment-epilogue ()
  "Write the fragment colour, or the outputs of 3.00."
  (if (= (nl-glsl-shader-version nl-glsl-spirv--shader) 100)
      (let* ((data (nl-glsl-spirv--used-named "gl_FragData"))
             (var (or data (nl-glsl-spirv--used-named "gl_FragColor")))
             (out (nl-glsl-spirv--io 3 'vec4 0)))
        (nl-glsl-spirv--store
         out
         (cond ((not var) (nl-glsl-spirv--null 'vec4))
               (data (nl-glsl-spirv--extract
                      'vec4 (nl-glsl-spirv--load (nl-glsl-var-type data)
                                                 (aref (nl-glsl-spirv--place-of-var data) 0))
                      0))
               (t (nl-glsl-spirv--load 'vec4 (aref (nl-glsl-spirv--place-of-var var) 0))))))
    (nl-glsl-spirv--outputs)))

(defun nl-glsl-spirv--outputs ()
  "Write the outputs a 3.00 fragment shader declares, and gl_FragDepth."
  (pcase-dolist (`(,name . ,location)
                 (plist-get (nl-glsl-program-plan nl-glsl-spirv--program) :outputs))
    (let ((var (nl-glsl-spirv--used-named name)))
      (when var
        (let* ((type (nl-glsl-var-type var))
               (value (nl-glsl-spirv--load type (aref (nl-glsl-spirv--place-of-var var) 0))))
          (if (nl-glsl--array-p type)
              (dotimes (i (nth 2 type))
                (nl-glsl-spirv--store
                 (nl-glsl-spirv--io 3 (nth 1 type) (+ location i))
                 (nl-glsl-spirv--extract (nth 1 type) value i)))
            (nl-glsl-spirv--store (nl-glsl-spirv--io 3 type location) value))))))
  (let ((depth (nl-glsl-spirv--used-named "gl_FragDepth")))
    (when depth
      (setq nl-glsl-spirv--depth t)
      (nl-glsl-spirv--store
       (nl-glsl-spirv--io 3 'float nil 22)
       (nl-glsl-spirv--load 'float (aref (nl-glsl-spirv--place-of-var depth) 0))))))

;;;; Modules.

(defun nl-glsl-spirv--string (s)
  "Return the words of the literal string S."
  (let ((bytes (append (string-to-list s) (list 0)))
        (words nil))
    (while bytes
      (let ((w 0))
        (dotimes (i 4)
          (when bytes
            (setq w (logior w (ash (pop bytes) (* 8 i))))))
        (push w words)))
    (nreverse words)))

(defun nl-glsl-spirv--assemble (instructions)
  "Return the unibyte module made of INSTRUCTIONS, each (OPCODE . WORDS)."
  (let ((words (list 0 (1+ nl-glsl-spirv--id) 0 #x00010000 #x07230203)))
    (dolist (i instructions)
      (push (logior (ash (length i) 16) (car i)) words)
      (dolist (w (cdr i))
        (push w words)))
    (mapconcat (lambda (w)
                 (unibyte-string (logand w 255) (logand (ash w -8) 255)
                                 (logand (ash w -16) 255) (logand (ash w -24) 255)))
               (nreverse words) "")))

(defun nl-glsl-spirv--module (program stage layout)
  "Return (MODULE . PUSH) for STAGE of PROGRAM with the block LAYOUT."
  (let* ((nl-glsl-spirv--id 0)
         (nl-glsl-spirv--cache (make-hash-table :test 'equal))
         (nl-glsl-spirv--globals nil)
         (nl-glsl-spirv--decorations nil)
         (nl-glsl-spirv--functions nil)
         (nl-glsl-spirv--interface nil)
         (nl-glsl-spirv--places (make-hash-table :test 'eq))
         (nl-glsl-spirv--called (make-hash-table :test 'eq))
         (nl-glsl-spirv--samplers (make-hash-table :test 'equal))
         (nl-glsl-spirv--program program)
         (nl-glsl-spirv--stage stage)
         (nl-glsl-spirv--shader (if (eq stage 'vertex) (nl-glsl-program-vertex program)
                                  (nl-glsl-program-fragment program)))
         (nl-glsl-spirv--layout layout)
         (nl-glsl-spirv--block nil)
         (nl-glsl-spirv--push nil)
         (nl-glsl-spirv--counter nil)
         (nl-glsl-spirv--query nil)
         (nl-glsl-spirv--depth nil)
         (nl-glsl-spirv--import (nl-glsl-spirv--new))
         (entry (nl-glsl-spirv--new))
         (void (nl-glsl-spirv--type 'void))
         (ftype (nl-glsl-spirv--cached (list 'function void)
                  (nl-glsl-spirv--global 33 void)))
         (body (nl-glsl-spirv--function (nl-glsl-shader-main nl-glsl-spirv--shader)))
         (nl-glsl-spirv--code nil)
         (nl-glsl-spirv--locals nil)
         (nl-glsl-spirv--dead nil)
         (start (nl-glsl-spirv--new))
         before after)
    ;; The epilogue first decides which variables exist, the prologue then
    ;; which inputs are read.
    (when (eq stage 'fragment) (nl-glsl-spirv--fragment-prologue))
    (when (eq stage 'vertex) (nl-glsl-spirv--attribute-prologue))
    (setq before (nreverse nl-glsl-spirv--code)
          nl-glsl-spirv--code nil)
    (nl-glsl-spirv--op 57 void body)
    (if (eq stage 'vertex)
        (nl-glsl-spirv--vertex-epilogue)
      (nl-glsl-spirv--fragment-epilogue))
    (setq after (nreverse nl-glsl-spirv--code))
    (cons
     (nl-glsl-spirv--assemble
      (append
       (list (list 17 1))
       (and nl-glsl-spirv--query (list (list 17 50)))
       (list (cons 11 (cons nl-glsl-spirv--import (nl-glsl-spirv--string "GLSL.std.450")))
             (list 14 0 1)
             (cons 15 (append (list (if (eq stage 'vertex) 0 4) entry)
                              (nl-glsl-spirv--string "main")
                              (reverse nl-glsl-spirv--interface))))
       (and (eq stage 'fragment) (list (list 16 entry 7)))
       (and nl-glsl-spirv--depth (list (list 16 entry 12)))
       (reverse nl-glsl-spirv--decorations)
       (reverse nl-glsl-spirv--globals)
       (list (list 54 void entry 0 ftype) (list 248 start))
       before after
       (list (list 253) (list 56))
       (apply #'append (reverse nl-glsl-spirv--functions))))
     (and nl-glsl-spirv--push t))))

(defun nl-glsl-spirv--translate (program options)
  "Translate PROGRAM with the plist OPTIONS."
  (let* ((max-lisp-eval-depth (max max-lisp-eval-depth 20000))
         (nl-glsl-spirv--limit (or (plist-get options :loop-limit) 65536))
         (laid (nl-glsl-spirv--lay-out program))
         (samplers (nl-glsl-spirv--sampler-bindings program))
         (vertex (nl-glsl-spirv--module program 'vertex (car laid)))
         (fragment (nl-glsl-spirv--module program 'fragment (car laid))))
    (list :vertex (car vertex)
          :fragment (car fragment)
          :attributes (mapcar (lambda (e)
                                (list (aref e 0) (aref e 1) (aref e 3)
                                      (nl-glsl--cols (aref e 1))))
                              (nl-glsl-program-attributes program))
          :uniform-block-size (cdr laid)
          :uniforms (mapcar (lambda (m)
                              (cl-loop for key in '(:name :type :count :offset :array-stride
                                                          :matrix-stride :float-offset)
                                       append (list key (plist-get m key))))
                            (car laid))
          :samplers samplers
          :push-constant-size (if (cdr fragment) 16 0))))

(defun nl-glsl-spirv (program &rest options)
  "Return the SPIR-V modules of the linked PROGRAM and how to feed them.
See the commentary of nl-glsl-spirv.el for OPTIONS and the plist returned."
  (unless (nl-glsl-program-p program)
    (nl-glsl-spirv--fail "not a linked program"))
  (if (= (nl-glsl-shader-version (nl-glsl-program-vertex program)) 100)
      (nl-glsl-spirv--translate program options)
    (condition-case nil
        (nl-glsl-spirv--translate program options)
      (nl-glsl-error nil))))

(provide 'nl-glsl-spirv)
;;; nl-glsl-spirv.el ends here
