;;; nl-canvas-host-js.el --- Host objects for nl-js  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The host record, the helpers that make JavaScript classes and objects
;; directly from Lisp functions of fixed arity, and the conversions of
;; arguments.  Every function that creates JavaScript values must run while
;; the realm of the host is current.

;;; Code:

(require 'nl-canvas-host-gpu2d)
(require 'cl-lib)
(require 'nl-js)
(require 'nl-canvas)

(define-error 'nl-canvas-host-error "nl-canvas-host error")

(defun nl-canvas-host--error (format &rest args)
  "Signal `nl-canvas-host-error' with FORMAT applied to ARGS."
  (signal 'nl-canvas-host-error (list (apply #'format format args))))

;; NeLisp has no `get-char-code-property', `frexp' and so on; none are used.
;; The plain start of NeLisp has no `float-pi' either.
(defconst nl-canvas-host--pi 3.14159265358979323846
  "The number pi.")

(cl-defstruct (nl-canvas-host (:constructor nl-canvas-host--make) (:copier nil))
  realm                          ; the nl-js realm
  root                           ; directory the page may read below, or nil
  console                        ; function (LEVEL STRING)
  errors                         ; function (STRING)
  (time 0.0)                     ; milliseconds reached
  (vsync 0.0)                    ; time of the next animation frame
  tasks                          ; queued functions, newest first
  (warned nil)                   ; names already warned about
  fonts                          ; alist (FAMILY . FILE), families in lower case
  (window-width 800)
  (window-height 600)
  nodes                          ; every node ever attached, newest first
  by-id                          ; hash table id -> node
  document body                  ; nodes
  (contexts 0)                   ; canvases created
  (pixels 0)                     ; pixels held by all canvases
  (mouse-x 0) (mouse-y 0) (buttons 0)
  keys                           ; names of the keys held down
  focus                          ; node that has the focus
  hover                          ; node under the mouse
  protos                         ; alist (NAME . prototype)
  webgl                          ; value of `nl-canvas-host-webgl-function'
  webgl-classes                  ; the WebGL prototypes of the realm
  webgl-drawn                    ; WebGL canvas nodes to be shown
  (ready-state "loading")        ; document.readyState
  shown)                         ; node whose picture was last returned

(defvar nl-canvas-host--current nil
  "The host whose JavaScript is running.")

(defun nl-canvas-host--report (host message)
  "Give the error MESSAGE to the error function of HOST."
  (let ((fn (nl-canvas-host-errors host)))
    (when fn (funcall fn message))))

(defun nl-canvas-host--warn-once (host name)
  "Warn once that NAME is only a silent stand-in in HOST."
  (unless (member name (nl-canvas-host-warned host))
    (push name (nl-canvas-host-warned host))
    (let ((fn (nl-canvas-host-console host)))
      (when fn (funcall fn 'warn (format "%s is not available; it does nothing" name))))))

;;;; Values

(defsubst nl-canvas-host--num (v)
  "Return the JavaScript value V as a Lisp number."
  (if (numberp v) v (nl-js--to-number (if (null v) 0 v))))

(defsubst nl-canvas-host--finite (n)
  "Non-nil when the number N is neither a NaN nor infinite."
  (and (= n n) (< n 1.0e+INF) (> n -1.0e+INF)))

(defsubst nl-canvas-host--fin (n)
  "Non-nil when N is finite and small enough for the rasterizer."
  (and (< n 1e12) (> n -1e12)))

(defun nl-canvas-host--str (v)
  "Return the JavaScript value V as a Lisp string."
  (nl-js--from-utf16 (nl-js--to-string v)))

(defsubst nl-canvas-host--js-string (s)
  "Return the Lisp string S as a JavaScript string."
  (nl-js--utf16 s))

(defsubst nl-canvas-host--given (v)
  "Non-nil when the optional argument V was passed and is not undefined."
  (and v (not (eq v :undefined))))

;;;; Exceptions

(defun nl-canvas-host--type-error (format &rest args)
  "Throw a JavaScript TypeError."
  (apply #'nl-js--type-error format args))

(defun nl-canvas-host--range-error (format &rest args)
  "Throw a JavaScript RangeError."
  (apply #'nl-js--range-error format args))

(defconst nl-canvas-host--dom-codes
  '(("IndexSizeError" . 1) ("InvalidStateError" . 11) ("SyntaxError" . 12)
    ("NotSupportedError" . 9) ("SecurityError" . 18) ("DataError" . 0)
    ("EncodingError" . 0) ("NotFoundError" . 8))
  "Legacy codes of the DOMException names.")

(defun nl-canvas-host--dom-error (name format &rest args)
  "Throw a DOMException called NAME with the message FORMAT and ARGS."
  (let* ((message (apply #'format format args))
         (proto (cdr (assq 'DOMException (nl-canvas-host-protos nl-canvas-host--current))))
         (e (nl-js--make proto 'Error)))
    (nl-js--define e "name" name t nil t)
    (nl-js--define e "message" (nl-js--utf16 message) t nil t)
    (nl-js--define e "code" (or (cdr (assoc name nl-canvas-host--dom-codes)) 0) t nil t)
    (nl-js--define e "stack" (concat name ": " message) t nil t)
    (nl-js--throw e)))

(defun nl-canvas-host--index-error (format &rest args)
  "Throw an IndexSizeError."
  (apply #'nl-canvas-host--dom-error "IndexSizeError" format args))

(defun nl-canvas-host--state-error (format &rest args)
  "Throw an InvalidStateError."
  (apply #'nl-canvas-host--dom-error "InvalidStateError" format args))

(defmacro nl-canvas-host--guard (&rest body)
  "Run BODY; turn an `nl-canvas-error' into a JavaScript Error."
  (declare (indent 0) (debug t))
  `(condition-case err
       (progn ,@body)
     (nl-canvas-error
      (nl-canvas-host--canvas-failed err))))

(defun nl-canvas-host--canvas-failed (err)
  "Throw the JavaScript error for the `nl-canvas-error' ERR."
  (let ((code (nth 1 err)) (text (format "%s" (nth 2 err))))
    (cond ((eq code 'limit) (nl-canvas-host--range-error "%s" text))
          ((eq code 'bad-argument) (nl-canvas-host--type-error "%s" text))
          (t (nl-canvas-host--dom-error "InvalidStateError" "%s" text)))))

;;;; Classes and objects

(defun nl-canvas-host--method (object name fn)
  "Define the method NAME of OBJECT as the Lisp function FN.
FN gets `this' followed by the arguments."
  (nl-js--define object name (nl-js--closure fn name 0) t nil t))

(defun nl-canvas-host--accessor (object name get &optional set)
  "Define the property NAME of OBJECT with the getter GET and setter SET.
GET gets `this'; SET gets `this' and the value."
  (nl-js--define-accessor
   object name
   (nl-js--closure (lambda (this &rest _) (funcall get this)) name 0)
   (and set (nl-js--closure (lambda (this &optional v &rest _)
                              (funcall set this v) :undefined)
                            name 1))
   t))

(defun nl-canvas-host--class (host name &optional construct parent)
  "Define the global class NAME in HOST and return its prototype.
CONSTRUCT is called with the arguments of `new' and returns the object; without
it the class cannot be constructed.  PARENT is the prototype inherited from."
  (let* ((proto (nl-js--make (or parent nl-js--object-proto) 'Object))
         (call (lambda (&rest _)
                 (nl-js--type-error "Failed to construct '%s': Please use the 'new' operator" name)))
         (c (nl-js--closure call name 0)))
    (aset (aref c 6) 0
          (cons 'native
                (lambda (new-target &rest args)
                  (unless construct (nl-js--type-error "Illegal constructor"))
                  (let ((object (apply construct args))
                        (p (nl-js--get new-target "prototype")))
                    ;; A subclass keeps its own prototype.
                    (when (and (nl-js--objectp p) (not (eq p proto))) (aset object 2 p))
                    object))))
    (nl-js--define c "prototype" proto nil nil nil)
    (nl-js--define proto "constructor" c t nil t)
    (set (nl-js--global-cell name) c)
    (push (cons (intern name) proto) (nl-canvas-host-protos host))
    proto))

(defsubst nl-canvas-host--proto (name)
  "Prototype of the class NAME (a symbol) of the running host."
  (cdr (assq name (nl-canvas-host-protos nl-canvas-host--current))))

(defsubst nl-canvas-host--wrap (proto data)
  "Return a new JavaScript object with the prototype PROTO holding DATA."
  (let ((o (nl-js--make proto 'Object)))
    (aset o 6 data)
    o))

(defsubst nl-canvas-host--data (value)
  "Return the Lisp data of the JavaScript VALUE, or nil."
  (and (nl-js--objectp value) (eq (aref value 3) 'Object) (aref value 6)))

(defun nl-canvas-host--plain (&rest pairs)
  "Return a plain object with the properties of PAIRS, NAME VALUE ..."
  (let ((o (nl-js--new-object)))
    (while pairs
      (nl-js--define o (pop pairs) (pop pairs) t t t))
    o))

(defun nl-canvas-host--set (object name value)
  "Set the plain property NAME of OBJECT to VALUE."
  (nl-js--define object name value t t t))

(defun nl-canvas-host--array (list)
  "Return a JavaScript array of the elements of LIST."
  (nl-js--array list))

(defun nl-canvas-host--elements (value)
  "Return the elements of the array or array-like VALUE as a list, or nil."
  (when (nl-js--objectp value)
    (let ((n (truncate (nl-canvas-host--num (nl-js--get value "length"))))
          (i 0) out)
      (when (> n 100000) (nl-canvas-host--range-error "Array too long"))
      (while (< i n)
        (push (nl-js--elt value i) out)
        (setq i (1+ i)))
      (nreverse out))))

(defun nl-canvas-host--function (name fn)
  "Define the global function NAME running FN on the arguments."
  (set (nl-js--global-cell name)
       (nl-js--closure (lambda (_this &rest args) (apply fn args)) name 0)))

(defun nl-canvas-host--invoke (host function this &rest args)
  "Call the JavaScript FUNCTION on THIS with ARGS; report what it throws.
Do nothing when FUNCTION is not a function."
  (when (and (nl-js--objectp function) (aref function 4))
    (condition-case err
        (nl-js--enter (nl-canvas-host-realm host)
                      (lambda () (apply (aref function 4) this args)))
      (nl-js-uncaught (nl-canvas-host--report host (format "Uncaught %s" (nth 1 err)))))))

(defun nl-canvas-host--queue (host function)
  "Run FUNCTION as a task of HOST at the next frame."
  (push function (nl-canvas-host-tasks host)))

;;;; Nodes and their pictures

(cl-defstruct (nl-canvas-host-node (:constructor nl-canvas-host-node--make)
                                   (:copier nil))
  tag                            ; lower case tag name
  id
  attrs                          ; alist (NAME . VALUE)
  listeners                      ; alist (TYPE . LIST-OF-(FUNCTION CAPTURE ONCE))
  children parent
  object                         ; the JavaScript object
  style                          ; the style object
  (text "")                      ; textContent
  pic                            ; nl-canvas picture, or nil when empty
  (width 0) (height 0)
  dirty                          ; nil, t (all) or [X0 Y0 X1 Y1]
  context                        ; JavaScript context object
  context-type                   ; "2d", "webgl", "webgl2", "bitmaprenderer" or nil
  context-data                   ; record of the 2d context
  broken                         ; an image that failed to load
  data ; data of the image element
  gpu)                           ; of a 2d canvas: `gpu', `native' or why not

(defconst nl-canvas-host--max-canvas-pixels (* 4096 4096)
  "Most pixels of one canvas.")

(defconst nl-canvas-host--max-total-pixels (* 32 1024 1024)
  "Most pixels of all canvases of a host together.")

(defun nl-canvas-host-gpu2d-node (node)
  "Choose where the 2d canvas NODE, with a new picture, is drawn."
  (when (and (equal (nl-canvas-host-node-context-type node) "2d")
             (nl-canvas-host-node-pic node)
             (not (eq (nl-canvas-host-node-gpu node) 'reads-often)))
    (setf (nl-canvas-host-node-gpu node)
          (nl-canvas-host-gpu2d-attach (nl-canvas-host-node-pic node)
                                       (eq (nl-canvas-host-node-gpu node) 'gpu)))))

(defun nl-canvas-host--resize-node (host node width height)
  "Give the canvas NODE of HOST a new transparent picture of WIDTH by HEIGHT."
  (let ((n (* width height))
        (old (if (nl-canvas-host-node-pic node)
                 (* (nl-canvas-host-node-width node) (nl-canvas-host-node-height node))
               0)))
    (when (or (> width nl-canvas-max-dimension) (> height nl-canvas-max-dimension)
              (> n nl-canvas-host--max-canvas-pixels)
              (> (+ (- (nl-canvas-host-pixels host) old) n) nl-canvas-host--max-total-pixels))
      (nl-canvas-host--range-error "Canvas of %dx%d is too large" width height))
    (if (and (nl-canvas-host-node-pic node) (> n 0)
             (= width (nl-canvas-host-node-width node))
             (= height (nl-canvas-host-node-height node)))
        ;; Same size: clear in place, so that nothing is allocated per frame.
        (nl-canvas-reset (nl-canvas-host-node-pic node))
      (nl-canvas-host-gpu2d-discard (nl-canvas-host-node-pic node))
      (setf (nl-canvas-host-pixels host) (+ (- (nl-canvas-host-pixels host) old) n)
            (nl-canvas-host-node-pic node)
            ;; An empty canvas keeps one hidden pixel to hold the drawing state.
            (nl-canvas-create (max 1 width) (max 1 height)))
      (nl-canvas-host-gpu2d-node node))
    (setf (nl-canvas-host-node-width node) width
          (nl-canvas-host-node-height node) height
          (nl-canvas-host-node-dirty node) t)))

(defun nl-canvas-host--damage (node x0 y0 x1 y1)
  "Add the device rectangle X0 Y0 X1 Y1 to what changed in NODE."
  (let ((d (nl-canvas-host-node-dirty node)))
    (cond ((null d) (setf (nl-canvas-host-node-dirty node) (vector x0 y0 x1 y1)))
          ((vectorp d)
           (when (< x0 (aref d 0)) (aset d 0 x0))
           (when (< y0 (aref d 1)) (aset d 1 y0))
           (when (> x1 (aref d 2)) (aset d 2 x1))
           (when (> y1 (aref d 3)) (aset d 3 y1))))))

(provide 'nl-canvas-host-js)
;;; nl-canvas-host-js.el ends here
