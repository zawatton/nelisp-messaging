;;; nl-canvas-host-dom.el --- A small document, elements and events  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The part of the DOM that canvas programs use, kept in this one file so that
;; a fuller module can replace it.  The rest of the package reaches it through:
;;
;;   `nl-canvas-host-dom-install'   define document, window and the classes
;;   `nl-canvas-host-dom-create'    a new element node
;;   `nl-canvas-host-dom-append'    attach a node to a parent
;;   `nl-canvas-host-dom-dispatch'  send an event to a node or the window
;;   `nl-canvas-host-dom-resize'    change the size of the window
;;
;; Timers and `requestAnimationFrame' are those of nl-js.  All canvases sit at
;; the top left corner of the page.

;;; Code:

(require 'cl-lib)
(require 'nl-canvas-host-js)
(require 'nl-canvas-host-css)
(require 'nl-canvas-host-res)
(require 'nl-canvas-host-2d)

(defconst nl-canvas-host-dom--max-nodes 20000
  "Most element nodes of one host.")

;;;; Nodes

(defun nl-canvas-host-dom--node (this)
  "The node of the element THIS, else throw."
  (let ((d (nl-canvas-host--data this)))
    (if (nl-canvas-host-node-p d) d
      (nl-canvas-host--type-error "Illegal invocation"))))

(defun nl-canvas-host-dom--proto-name (tag)
  "The class of an element TAG."
  (pcase tag
    ("canvas" 'HTMLCanvasElement)
    ("img" 'HTMLImageElement)
    ("offscreen" 'OffscreenCanvas)
    ("bitmap" 'ImageBitmap)
    (_ 'HTMLElement)))

(defun nl-canvas-host-dom-attribute (node name)
  "Value of the attribute NAME of NODE, or nil."
  (cdr (assoc name (nl-canvas-host-node-attrs node))))

(defun nl-canvas-host-dom--size (value default)
  "The canvas size for VALUE, a number or an attribute string, else DEFAULT."
  (let ((n (cond ((null value) default)
                 ((stringp value)
                  (if (string-match "\\`[ \t\n\r]*\\+?\\([0-9]+\\)" value)
                      (string-to-number (match-string 1 value))
                    default))
                 (t (if (nl-canvas-host--finite value) (truncate value) 0)))))
    (if (or (< n 0) (> n 2147483647)) default n)))

(defun nl-canvas-host-dom-create (host tag &optional attrs)
  "A new element node of HOST with the name TAG and the attributes ATTRS."
  (when (>= (length (nl-canvas-host-nodes host)) nl-canvas-host-dom--max-nodes)
    (nl-canvas-host--range-error "Too many elements"))
  (let* ((node (nl-canvas-host-node--make :tag tag :attrs attrs
                                          :id (cdr (assoc "id" attrs))))
         (object (nl-canvas-host--wrap
                  (nl-canvas-host--proto (nl-canvas-host-dom--proto-name tag)) node)))
    (setf (nl-canvas-host-node-object node) object)
    (when (nl-canvas-host-node-id node)
      (unless (gethash (nl-canvas-host-node-id node) (nl-canvas-host-by-id host))
        (puthash (nl-canvas-host-node-id node) node (nl-canvas-host-by-id host))))
    (when (member tag '("canvas" "offscreen"))
      (nl-canvas-host--resize-node
       host node
       (nl-canvas-host-dom--size (nl-canvas-host-dom-attribute node "width") 300)
       (nl-canvas-host-dom--size (nl-canvas-host-dom-attribute node "height") 150))
      (setf (nl-canvas-host-contexts host) (1+ (nl-canvas-host-contexts host))))
    ;; Images and offscreen canvases that are never attached are not kept.
    (unless (member tag '("img" "offscreen" "bitmap"))
      (push node (nl-canvas-host-nodes host)))
    node))

(defun nl-canvas-host-dom-append (host parent child)
  "Make CHILD the last child of PARENT in HOST."
  (let ((old (nl-canvas-host-node-parent child))
        (p parent) (n 0))
    (while (and p (< n 200))
      (when (eq p child)
        (nl-canvas-host--dom-error "NotFoundError" "The new child contains the parent"))
      (setq p (nl-canvas-host-node-parent p) n (1+ n)))
    (when old
      (setf (nl-canvas-host-node-children old) (delq child (nl-canvas-host-node-children old))))
    (setf (nl-canvas-host-node-parent child) parent
          (nl-canvas-host-node-children parent)
          (nconc (nl-canvas-host-node-children parent) (list child)))
    (ignore host)))

(defun nl-canvas-host-dom--remove (child)
  "Detach CHILD from its parent."
  (let ((p (nl-canvas-host-node-parent child)))
    (when p
      (setf (nl-canvas-host-node-children p) (delq child (nl-canvas-host-node-children p))
            (nl-canvas-host-node-parent child) nil))))

(defun nl-canvas-host-dom-walk (node function)
  "Call FUNCTION on NODE and its descendants in document order."
  (funcall function node)
  (dolist (child (nl-canvas-host-node-children node))
    (nl-canvas-host-dom-walk child function)))

(defun nl-canvas-host-dom-find (host test)
  "The elements of the document of HOST for which TEST is non-nil."
  (let (out)
    (nl-canvas-host-dom-walk (nl-canvas-host-document host)
                             (lambda (n) (when (funcall test n) (push n out))))
    (nreverse out)))

(defun nl-canvas-host-dom--classes (node)
  "The class names of NODE."
  (split-string (or (nl-canvas-host-dom-attribute node "class") "") "[ \t\n\r]+" t))

(defun nl-canvas-host-dom--set-attribute (node name value)
  "Set the attribute NAME of NODE to the string VALUE."
  (let ((cell (assoc name (nl-canvas-host-node-attrs node))))
    (if cell (setcdr cell value)
      (push (cons name value) (nl-canvas-host-node-attrs node))))
  (when (equal name "id")
    (setf (nl-canvas-host-node-id node) value)
    (puthash value node (nl-canvas-host-by-id nl-canvas-host--current))))

(defun nl-canvas-host-dom--matches (selector)
  "A test for the simple SELECTOR: a name, #id, .class or name#id."
  (let (tests)
    (dolist (one (split-string selector "," t "[ \t\n]+"))
      (when (string-match "\\`\\([a-zA-Z0-9]*\\|\\*\\)\\(\\(?:[#.][-_a-zA-Z0-9]+\\)*\\)\\'" one)
        (let ((tag (downcase (match-string 1 one)))
              (rest (match-string 2 one))
              (pos 0) ids classes)
          (while (string-match "\\([#.]\\)\\([-_a-zA-Z0-9]+\\)" rest pos)
            (setq pos (match-end 0))
            (if (equal (match-string 1 rest) "#")
                (push (match-string 2 rest) ids)
              (push (match-string 2 rest) classes)))
          (push (lambda (n)
                  (and (or (member tag '("" "*")) (equal tag (nl-canvas-host-node-tag n)))
                       (cl-every (lambda (i) (equal i (nl-canvas-host-node-id n))) ids)
                       (cl-every (lambda (c) (member c (nl-canvas-host-dom--classes n))) classes)))
                tests))))
    (lambda (n) (cl-some (lambda (f) (funcall f n)) tests))))

;;;; Events

(defun nl-canvas-host-dom--listen (node type function options)
  "Add FUNCTION as a listener of TYPE on NODE with OPTIONS."
  (when (and (nl-js--objectp function) type)
    (let* ((name (nl-canvas-host--str type))
           (object (and (nl-js--objectp options) options))
           (capture (nl-js--truthy (if object (nl-js--get object "capture") options)))
           (once (and object (nl-js--truthy (nl-js--get object "once"))))
           (cell (or (assoc name (nl-canvas-host-node-listeners node))
                     (car (push (list name) (nl-canvas-host-node-listeners node))))))
      (when (> (length cell) 1000)
        (nl-canvas-host--range-error "Too many listeners"))
      (unless (cl-some (lambda (l) (and (eq (car l) function) (eq (nth 1 l) capture))) (cdr cell))
        (setcdr cell (nconc (cdr cell) (list (list function capture once))))))))

(defun nl-canvas-host-dom--unlisten (node type function options)
  "Remove the listener FUNCTION of TYPE from NODE."
  (when type
    (let ((cell (assoc (nl-canvas-host--str type) (nl-canvas-host-node-listeners node)))
          (capture (nl-js--truthy (if (nl-js--objectp options) (nl-js--get options "capture") options))))
      (when cell
        (setcdr cell (cl-remove-if (lambda (l) (and (eq (car l) function) (eq (nth 1 l) capture)))
                                   (cdr cell)))))))

(defun nl-canvas-host-dom--handler (host node type)
  "The function in the property on<TYPE> of NODE."
  (let ((name (concat "on" type)))
    (if (equal (nl-canvas-host-node-tag node) "#window")
        (let ((v (symbol-value (nl-js--global-cell name))))
          (and (nl-js--objectp v) v))
      (ignore host)
      (nl-js--get (nl-canvas-host-node-object node) name))))

(defun nl-canvas-host-dom--fire (host node event type phase)
  "Run on NODE the listeners of EVENT, of TYPE, for PHASE (capture, target, bubble)."
  (let ((cell (assoc type (nl-canvas-host-node-listeners node)))
        (object (nl-canvas-host-node-object node)))
    (nl-js--define event "currentTarget" object t t t)
    (unless (eq phase 'capture)
      (let ((h (nl-canvas-host-dom--handler host node type)))
        (when (and (nl-js--objectp h) (aref h 4))
          (nl-canvas-host--invoke host h object event))))
    (dolist (l (copy-sequence (cdr cell)))
      (when (or (eq phase 'target) (eq (nth 1 l) (eq phase 'capture)))
        (when (nth 2 l)
          (setcdr cell (delq l (cdr cell))))
        (let ((f (car l)))
          (if (aref f 4)
              (nl-canvas-host--invoke host f object event)
            (nl-canvas-host--invoke host (nl-js--get f "handleEvent") f event)))))))

(defun nl-canvas-host-dom--send (host node event type bubbles)
  "Send EVENT of TYPE to NODE; it rises to its parents when BUBBLES."
  (let ((window (cdr (assq 'window (nl-canvas-host-protos host))))
        (flags (aref event 6))
        path (p (nl-canvas-host-node-parent node)) (n 0))
    (while (and p (< n 200))
      (push p path)
      (setq p (nl-canvas-host-node-parent p) n (1+ n)))
    (unless (eq node window)
      (push window path))
    (nl-js--define event "target" (nl-canvas-host-node-object node) t t t)
    (dolist (a path)
      (unless (aref flags 1)
        (nl-canvas-host-dom--fire host a event type 'capture)))
    (unless (aref flags 1)
      (nl-canvas-host-dom--fire host node event type 'target))
    (when bubbles
      (dolist (a (reverse path))
        (unless (aref flags 1)
          (nl-canvas-host-dom--fire host a event type 'bubble))))
    (not (aref flags 0))))

(defun nl-canvas-host-dom--event (type &optional class)
  "A new event object of TYPE and the class CLASS."
  (let ((e (nl-canvas-host--wrap (nl-canvas-host--proto (or class 'Event))
                                 ;; default prevented, stopped
                                 (vector nil nil))))
    (nl-js--define e "type" (nl-canvas-host--js-string type) t t t)
    (nl-js--define e "target" :null t t t)
    (nl-js--define e "currentTarget" :null t t t)
    e))

(defun nl-canvas-host-dom-dispatch (host node type &optional class properties bubbles)
  "Send the event TYPE of the class CLASS to NODE, nil being the window.
PROPERTIES is a list NAME VALUE ... for the event.  Return nil when a listener
prevented the default action."
  (let ((node (or node (cdr (assq 'window (nl-canvas-host-protos host)))))
        result)
    (nl-js--call-in
     (nl-canvas-host-realm host)
     (lambda ()
       (let* ((nl-canvas-host--current host)
              (e (nl-canvas-host-dom--event type class)))
         (nl-js--define e "timeStamp" (nl-canvas-host-time host) t t t)
         (while properties
           (nl-js--define e (pop properties) (pop properties) t t t))
         (setq result (nl-canvas-host-dom--send host node e type bubbles)))))
    result))

(defun nl-canvas-host-dom--init-events (host)
  "Define the event classes of HOST."
  (let* ((event (nl-canvas-host--class
                 host "Event"
                 (lambda (&optional type options &rest _)
                   (unless type (nl-canvas-host--type-error "Failed to construct 'Event'"))
                   (let ((e (nl-canvas-host-dom--event (nl-canvas-host--str type))))
                     (nl-js--define e "bubbles" (and (nl-js--objectp options)
                                                     (nl-js--truthy (nl-js--get options "bubbles"))
                                                     t)
                                    t t t)
                     e)))))
    (nl-canvas-host--method
     event "preventDefault" (lambda (this &rest _) (let ((f (aref this 6))) (when f (aset f 0 t))) :undefined))
    (nl-canvas-host--method
     event "stopPropagation" (lambda (this &rest _) (let ((f (aref this 6))) (when f (aset f 1 t))) :undefined))
    (nl-canvas-host--method
     event "stopImmediatePropagation"
     (lambda (this &rest _) (let ((f (aref this 6))) (when f (aset f 1 t))) :undefined))
    (nl-canvas-host--accessor
     event "defaultPrevented" (lambda (this) (let ((f (aref this 6))) (and f (aref f 0)))))
    (nl-canvas-host--class
     host "CustomEvent"
     (lambda (&optional type options &rest _)
       (unless type (nl-canvas-host--type-error "Failed to construct 'CustomEvent'"))
       (let ((e (nl-canvas-host-dom--event (nl-canvas-host--str type) 'CustomEvent)))
         (nl-js--define e "detail" (if (nl-js--objectp options) (nl-js--get options "detail") :null) t t t)
         e))
     event)
    (dolist (name '("UIEvent" "MouseEvent" "PointerEvent" "KeyboardEvent" "WheelEvent"))
      (nl-canvas-host--class host name nil event))))

;;;; The element classes

(defun nl-canvas-host-dom--target-methods (proto node-of)
  "Define the listener methods on PROTO; NODE-OF gives the node of `this'."
  (nl-canvas-host--method
   proto "addEventListener"
   (lambda (this &optional type f options &rest _)
     (nl-canvas-host-dom--listen (funcall node-of this) type f options)
     :undefined))
  (nl-canvas-host--method
   proto "removeEventListener"
   (lambda (this &optional type f options &rest _)
     (nl-canvas-host-dom--unlisten (funcall node-of this) type f options)
     :undefined))
  (nl-canvas-host--method
   proto "dispatchEvent"
   (lambda (this &optional event &rest _)
     (unless (and (nl-js--objectp event) (vectorp (aref event 6)))
       (nl-canvas-host--type-error "dispatchEvent: parameter is not of type 'Event'"))
     (aset (aref event 6) 1 nil)
     (nl-canvas-host-dom--send nl-canvas-host--current (funcall node-of this) event
                               (nl-canvas-host--str (nl-js--get event "type"))
                               (nl-js--truthy (nl-js--get event "bubbles"))))))

(defun nl-canvas-host-dom--attribute-accessor (proto name)
  "Reflect the attribute NAME as a property of PROTO."
  (let ((attribute (if (equal name "className") "class" (downcase name))))
    (nl-canvas-host--accessor
     proto name
     (lambda (this)
       (nl-canvas-host--js-string
        (or (nl-canvas-host-dom-attribute (nl-canvas-host-dom--node this) attribute) "")))
     (lambda (this v)
       (nl-canvas-host-dom--set-attribute (nl-canvas-host-dom--node this) attribute
                                          (nl-canvas-host--str v))))))

(defun nl-canvas-host-dom--rect (node)
  "The DOMRect of NODE."
  (let ((w (nl-canvas-host-node-width node)) (h (nl-canvas-host-node-height node)))
    (nl-canvas-host--plain "x" 0 "y" 0 "left" 0 "top" 0 "width" w "height" h "right" w "bottom" h)))

(defun nl-canvas-host-dom--child (this value)
  "Check and return the node of VALUE, a child given to THIS."
  (ignore this)
  (let ((d (nl-canvas-host--data value)))
    (unless (nl-canvas-host-node-p d)
      (nl-canvas-host--type-error "Parameter is not of type 'Node'"))
    d))

(defun nl-canvas-host-dom--lazy-object (this slot make)
  "The object of THIS kept in SLOT of its attribute list, made by MAKE."
  (let* ((node (nl-canvas-host-dom--node this))
         (cell (assq slot (nl-canvas-host-node-data node))))
    (unless cell
      (setq cell (cons slot (funcall make node)))
      (push cell (nl-canvas-host-node-data node)))
    (cdr cell)))

(defun nl-canvas-host-dom--class-list (node)
  "The classList object of NODE."
  (let ((o (nl-js--new-object))
        (set (lambda (names)
               (nl-canvas-host-dom--set-attribute node "class" (mapconcat #'identity names " ")))))
    (nl-canvas-host--method
     o "contains" (lambda (_ &optional n &rest _)
                    (and (member (nl-canvas-host--str n) (nl-canvas-host-dom--classes node)) t)))
    (nl-canvas-host--method
     o "add" (lambda (_ &rest names)
               (dolist (n names)
                 (let ((s (nl-canvas-host--str n)))
                   (unless (member s (nl-canvas-host-dom--classes node))
                     (funcall set (append (nl-canvas-host-dom--classes node) (list s))))))
               :undefined))
    (nl-canvas-host--method
     o "remove" (lambda (_ &rest names)
                  (dolist (n names)
                    (funcall set (delete (nl-canvas-host--str n) (nl-canvas-host-dom--classes node))))
                  :undefined))
    (nl-canvas-host--method
     o "toggle" (lambda (_ &optional n &rest _)
                  (let* ((s (nl-canvas-host--str n))
                         (have (member s (nl-canvas-host-dom--classes node))))
                    (funcall set (if have (delete s (nl-canvas-host-dom--classes node))
                                   (append (nl-canvas-host-dom--classes node) (list s))))
                    (not have))))
    o))

(defun nl-canvas-host-dom--insert (parent child before)
  "Make CHILD a child of PARENT ahead of the node BEFORE, else its last."
  (nl-canvas-host-dom-append nl-canvas-host--current parent child)
  (let ((children (delq child (nl-canvas-host-node-children parent))))
    (setf (nl-canvas-host-node-children parent)
          (if (memq before children)
              (let (out)
                (dolist (c children (nreverse out))
                  (when (eq c before) (push child out))
                  (push c out)))
            (append children (list child))))))

(defun nl-canvas-host-dom--style (&rest _)
  "A style object: nothing is laid out, so it only keeps what a page sets."
  (let ((style (nl-js--new-object)))
    (nl-canvas-host--method
     style "setProperty"
     (lambda (_this &optional name value &rest _)
       (nl-js--putp style (nl-canvas-host--str name) (nl-canvas-host--str value) nil)
       :undefined))
    (nl-canvas-host--method
     style "getPropertyValue"
     (lambda (_this &optional name &rest _)
       (let ((v (nl-js--getp style (nl-canvas-host--str name))))
         (if (eq v :undefined) "" v))))
    (nl-canvas-host--method
     style "removeProperty"
     (lambda (_this &optional name &rest _)
       (nl-js--putp style (nl-canvas-host--str name) "" nil)
       :undefined))
    style))

(defun nl-canvas-host-dom--init-element (host)
  "Define EventTarget, HTMLElement and the document methods of HOST."
  (let* ((target (nl-canvas-host--class host "EventTarget"))
         (element (nl-canvas-host--class host "HTMLElement" nil target)))
    (nl-canvas-host-dom--target-methods target #'nl-canvas-host-dom--node)
    (dolist (name '("id" "className" "title"))
      (nl-canvas-host-dom--attribute-accessor element name))
    (nl-canvas-host--accessor
     element "tagName"
     (lambda (this) (upcase (nl-canvas-host-node-tag (nl-canvas-host-dom--node this)))))
    (nl-canvas-host--accessor
     element "nodeName"
     (lambda (this) (upcase (nl-canvas-host-node-tag (nl-canvas-host-dom--node this)))))
    (dolist (name '("textContent" "innerText" "innerHTML" "value"))
      (nl-canvas-host--accessor
       element name
       (lambda (this) (nl-canvas-host--js-string (nl-canvas-host-node-text (nl-canvas-host-dom--node this))))
       (lambda (this v)
         (let ((s (nl-canvas-host--str v)))
           (when (> (length s) 100000) (nl-canvas-host--range-error "Text too long"))
           (setf (nl-canvas-host-node-text (nl-canvas-host-dom--node this)) s)))))
    (nl-canvas-host--accessor
     element "style"
     (lambda (this) (nl-canvas-host-dom--lazy-object this 'style #'nl-canvas-host-dom--style)))
    (nl-canvas-host--accessor
     element "dataset"
     (lambda (this) (nl-canvas-host-dom--lazy-object this 'dataset (lambda (_) (nl-js--new-object)))))
    (nl-canvas-host--accessor
     element "classList"
     (lambda (this) (nl-canvas-host-dom--lazy-object this 'classes #'nl-canvas-host-dom--class-list)))
    (nl-canvas-host--accessor
     element "ownerDocument"
     (lambda (_) (nl-canvas-host-node-object
                  (nl-canvas-host-document nl-canvas-host--current))))
    (nl-canvas-host--accessor
     element "parentNode"
     (lambda (this) (let ((p (nl-canvas-host-node-parent (nl-canvas-host-dom--node this))))
                      (if p (nl-canvas-host-node-object p) :null))))
    (nl-canvas-host--accessor
     element "parentElement"
     (lambda (this) (let ((p (nl-canvas-host-node-parent (nl-canvas-host-dom--node this))))
                      (if p (nl-canvas-host-node-object p) :null))))
    (nl-canvas-host--accessor
     element "children"
     (lambda (this) (nl-canvas-host--array
                     (mapcar #'nl-canvas-host-node-object
                             (nl-canvas-host-node-children (nl-canvas-host-dom--node this))))))
    (dolist (spec '(("clientWidth" . t) ("offsetWidth" . t) ("scrollWidth" . t)
                    ("clientHeight") ("offsetHeight") ("scrollHeight")))
      (let ((wide (cdr spec)))
        (nl-canvas-host--accessor
         element (car spec)
         (lambda (this)
           (let ((n (nl-canvas-host-dom--node this)))
             (cond ((member (nl-canvas-host-node-tag n) '("body" "html"))
                    (if wide (nl-canvas-host-window-width nl-canvas-host--current)
                      (nl-canvas-host-window-height nl-canvas-host--current)))
                   (wide (nl-canvas-host-node-width n))
                   (t (nl-canvas-host-node-height n))))))))
    (dolist (name '("offsetLeft" "offsetTop" "clientLeft" "clientTop" "scrollLeft" "scrollTop"))
      (nl-canvas-host--accessor element name (lambda (_) 0)))
    (nl-canvas-host--method
     element "appendChild"
     (lambda (this &optional child &rest _)
       (nl-canvas-host-dom-append nl-canvas-host--current (nl-canvas-host-dom--node this)
                                  (nl-canvas-host-dom--child this child))
       child))
    (nl-canvas-host--method
     element "append"
     (lambda (this &rest children)
       (dolist (child children)
         (when (nl-canvas-host-node-p (nl-canvas-host--data child))
           (nl-canvas-host-dom-append nl-canvas-host--current (nl-canvas-host-dom--node this)
                                      (nl-canvas-host--data child))))
       :undefined))
    (nl-canvas-host--method
     element "prepend"
     (lambda (this &optional child &rest _)
       (let ((p (nl-canvas-host-dom--node this))
             (c (nl-canvas-host-dom--child this child)))
         (nl-canvas-host-dom-append nl-canvas-host--current p c)
         (setf (nl-canvas-host-node-children p)
               (cons c (delq c (nl-canvas-host-node-children p)))))
       :undefined))
    (nl-canvas-host--method
     element "insertBefore"
     (lambda (this &optional child before &rest _)
       (nl-canvas-host-dom--insert (nl-canvas-host-dom--node this)
                                   (nl-canvas-host-dom--child this child)
                                   (nl-canvas-host--data before))
       child))
    (nl-canvas-host--method
     element "replaceChild"
     (lambda (this &optional child old &rest _)
       (let ((gone (nl-canvas-host-dom--child this old)))
         (unless (eq gone (nl-canvas-host-dom--child this child))
           (nl-canvas-host-dom--insert (nl-canvas-host-dom--node this)
                                       (nl-canvas-host-dom--child this child) gone)
           (nl-canvas-host-dom--remove gone)))
       old))
    (nl-canvas-host--method
     element "removeChild"
     (lambda (this &optional child &rest _)
       (nl-canvas-host-dom--remove (nl-canvas-host-dom--child this child))
       child))
    (nl-canvas-host--method
     element "remove"
     (lambda (this &rest _) (nl-canvas-host-dom--remove (nl-canvas-host-dom--node this)) :undefined))
    (nl-canvas-host--method
     element "setAttribute"
     (lambda (this &optional name value &rest _)
       (let ((node (nl-canvas-host-dom--node this))
             (n (downcase (nl-canvas-host--str name)))
             (v (nl-canvas-host--str value)))
         (nl-canvas-host-dom--set-attribute node n v)
         (when (member n '("width" "height"))
           (nl-canvas-host-dom--resize-canvas
            node (and (equal n "width") v) (and (equal n "height") v)))
         (when (and (equal n "src") (equal (nl-canvas-host-node-tag node) "img"))
           (nl-canvas-host-dom--load nl-canvas-host--current node v)))
       :undefined))
    (nl-canvas-host--method
     element "getAttribute"
     (lambda (this &optional name &rest _)
       (let ((v (nl-canvas-host-dom-attribute (nl-canvas-host-dom--node this)
                                              (downcase (nl-canvas-host--str name)))))
         (if v (nl-canvas-host--js-string v) :null))))
    (nl-canvas-host--method
     element "hasAttribute"
     (lambda (this &optional name &rest _)
       (and (nl-canvas-host-dom-attribute (nl-canvas-host-dom--node this)
                                          (downcase (nl-canvas-host--str name)))
            t)))
    (nl-canvas-host--method
     element "removeAttribute"
     (lambda (this &optional name &rest _)
       (let ((node (nl-canvas-host-dom--node this))
             (n (downcase (nl-canvas-host--str name))))
         (setf (nl-canvas-host-node-attrs node)
               (assoc-delete-all n (nl-canvas-host-node-attrs node))))
       :undefined))
    (nl-canvas-host--method
     element "getBoundingClientRect"
     (lambda (this &rest _) (nl-canvas-host-dom--rect (nl-canvas-host-dom--node this))))
    (dolist (name '("focus" "blur" "scrollIntoView" "requestPointerLock" "requestFullscreen"
                    "setPointerCapture" "releasePointerCapture"))
      (nl-canvas-host--method element name (lambda (&rest _) :undefined)))
    (nl-canvas-host--method
     element "click"
     (lambda (this &rest _)
       (nl-canvas-host-dom--send nl-canvas-host--current (nl-canvas-host-dom--node this)
                                 (nl-canvas-host-dom--event "click" 'MouseEvent) "click" t)
       :undefined))
    (dolist (spec '(("querySelector" nil "") ("querySelectorAll" t "")
                    ("getElementsByTagName" t "") ("getElementsByClassName" t ".")))
      (let ((all (nth 1 spec))
            (prefix (nth 2 spec)))
        (nl-canvas-host--method
         element (car spec)
         (lambda (this &optional selector &rest _)
           (let ((test (nl-canvas-host-dom--matches
                        (concat prefix (nl-canvas-host--str selector))))
                 (root (nl-canvas-host-dom--node this))
                 out)
             (nl-canvas-host-dom-walk
              root (lambda (n) (when (and (not (eq n root)) (funcall test n)) (push n out))))
             (setq out (nreverse out))
             (cond (all (nl-canvas-host--array (mapcar #'nl-canvas-host-node-object out)))
                   (out (nl-canvas-host-node-object (car out)))
                   (t :null)))))))
    element))

;;;; Canvas elements, images and pictures

(defun nl-canvas-host-dom--resize-canvas (node width height)
  "Give the canvas NODE the WIDTH or HEIGHT that is non-nil, resetting it."
  (when (member (nl-canvas-host-node-tag node) '("canvas" "offscreen"))
    (nl-canvas-host--resize-node
     nl-canvas-host--current node
     (if width (nl-canvas-host-dom--size width 300) (nl-canvas-host-node-width node))
     (if height (nl-canvas-host-dom--size height 150) (nl-canvas-host-node-height node)))
    (nl-canvas-host-2d-resized node)
    (nl-canvas-host-webgl-resized node)))

(defun nl-canvas-host-dom--data-url (node)
  "The data: address of the PNG of the canvas NODE."
  (if (or (= (nl-canvas-host-node-width node) 0) (= (nl-canvas-host-node-height node) 0))
      "data:,"
    (nl-canvas-host--guard (nl-canvas-to-data-url (nl-canvas-host-webgl-source node)))))

(defun nl-canvas-host-dom--blob (node)
  "A Blob object for the PNG of the canvas NODE, or null when it is empty."
  (if (or (= (nl-canvas-host-node-width node) 0) (= (nl-canvas-host-node-height node) 0))
      :null
    (let ((png (nl-canvas-host--guard (nl-canvas-to-png (nl-canvas-host-webgl-source node)))))
      (nl-canvas-host--plain "size" (length png) "type" "image/png"))))

(defun nl-canvas-host-dom--size-accessors (proto)
  "Define width and height of the canvases on PROTO."
  (nl-canvas-host--accessor
   proto "width"
   (lambda (this) (nl-canvas-host-node-width (nl-canvas-host-dom--node this)))
   (lambda (this v)
     (nl-canvas-host-dom--resize-canvas (nl-canvas-host-dom--node this)
                                        (nl-canvas-host--num v) nil)))
  (nl-canvas-host--accessor
   proto "height"
   (lambda (this) (nl-canvas-host-node-height (nl-canvas-host-dom--node this)))
   (lambda (this v)
     (nl-canvas-host-dom--resize-canvas (nl-canvas-host-dom--node this)
                                        nil (nl-canvas-host--num v))))
  (nl-canvas-host--method
   proto "getContext"
   (lambda (this &optional type attributes &rest _)
     (nl-canvas-host-get-context (nl-canvas-host-dom--node this) type attributes))))

(defun nl-canvas-host-dom--init-canvas (host element)
  "Define HTMLCanvasElement, OffscreenCanvas and ImageBitmap in HOST."
  (let ((canvas (nl-canvas-host--class host "HTMLCanvasElement" nil element))
        (offscreen
         (nl-canvas-host--class
          host "OffscreenCanvas"
          (lambda (&optional w h &rest _)
            (unless h (nl-canvas-host--type-error "OffscreenCanvas: 2 arguments required"))
            (nl-canvas-host-node-object
             (nl-canvas-host-dom-create
              nl-canvas-host--current "offscreen"
              (list (cons "width" (number-to-string (max 0 (truncate (nl-canvas-host-objects--long w)))))
                    (cons "height" (number-to-string (max 0 (truncate (nl-canvas-host-objects--long h)))))))))))
        (bitmap (nl-canvas-host--class host "ImageBitmap")))
    (nl-canvas-host-dom--size-accessors canvas)
    (nl-canvas-host-dom--size-accessors offscreen)
    (nl-canvas-host--method
     canvas "toDataURL"
     (lambda (this &rest _)
       (nl-canvas-host-dom--data-url (nl-canvas-host-dom--node this))))
    (nl-canvas-host--method
     canvas "toBlob"
     (lambda (this &optional callback &rest _)
       (unless (and (nl-js--objectp callback) (aref callback 4))
         (nl-canvas-host--type-error "toBlob: the callback is not a function"))
       (let ((blob (nl-canvas-host-dom--blob (nl-canvas-host-dom--node this)))
             (host nl-canvas-host--current))
         (nl-canvas-host--queue host (lambda () (nl-canvas-host--invoke host callback :undefined blob))))
       :undefined))
    (nl-canvas-host--function
     "__nlBlob" (lambda (c &rest _) (nl-canvas-host-dom--blob (nl-canvas-host-dom--node c))))
    (nl-canvas-host--method
     offscreen "transferToImageBitmap"
     (lambda (this &rest _)
       (let* ((node (nl-canvas-host-dom--node this))
              (b (nl-canvas-host-dom-create nl-canvas-host--current "bitmap")))
         (unless (nl-canvas-host-node-context node)
           (nl-canvas-host--state-error "The OffscreenCanvas has no context"))
         (setf (nl-canvas-host-node-pic b) (nl-canvas-host-node-pic node)
               (nl-canvas-host-node-width b) (nl-canvas-host-node-width node)
               (nl-canvas-host-node-height b) (nl-canvas-host-node-height node))
         ;; The canvas goes on with a new blank picture; its state stays.
         (let ((old (nl-canvas-host-node-pic node)))
           (when (> (nl-canvas-host-node-width node) 0)
             (let ((new (nl-canvas-create (max 1 (nl-canvas-host-node-width node))
                                          (max 1 (nl-canvas-host-node-height node)))))
               (setf (nl-canvas--canvas-state new) (nl-canvas--canvas-state old)
                     (nl-canvas--canvas-stack new) (nl-canvas--canvas-stack old)
                     (nl-canvas-host-node-pic node) new))
             (nl-canvas-host-gpu2d-node node)))
         (nl-canvas-host-node-object b))))
    (nl-canvas-host--accessor
     bitmap "width" (lambda (this) (nl-canvas-host-node-width (nl-canvas-host-dom--node this))))
    (nl-canvas-host--accessor
     bitmap "height" (lambda (this) (nl-canvas-host-node-height (nl-canvas-host-dom--node this))))
    (nl-canvas-host--method
     bitmap "close"
     (lambda (this &rest _)
       (let ((n (nl-canvas-host-dom--node this)))
         (setf (nl-canvas-host-node-width n) 0 (nl-canvas-host-node-height n) 0))
       :undefined))
    (nl-canvas-host--function "__nlBitmap" #'nl-canvas-host-dom--bitmap)))

(defun nl-canvas-host-dom--bitmap (&optional source a b c d &rest _)
  "What createImageBitmap(SOURCE, A B C D) resolves to."
  (let* ((data (nl-canvas-host--data source))
         (pic (if (nl-canvas-host-image-data-p data)
                  (let ((p (nl-canvas-create (nl-canvas-host-image-data-width data)
                                             (nl-canvas-host-image-data-height data))))
                    (nl-canvas-put-image-data
                     p (nl-canvas--image-data-make
                        :width (nl-canvas-host-image-data-width data)
                        :height (nl-canvas-host-image-data-height data)
                        :data (nl-canvas-host-objects--bytes (nl-canvas-host-image-data-array data)))
                     0 0)
                    p)
                (let ((node (nl-canvas-host-2d-source source)))
                  (unless node (nl-canvas-host--state-error "The image has not loaded"))
                  (nl-canvas-host-webgl-source node))))
         (crop (and (nl-canvas-host--given a)
                    (mapcar #'nl-canvas-host-objects--long (list a b c d))))
         (w (if crop (abs (nth 2 crop)) (nl-canvas-width pic)))
         (h (if crop (abs (nth 3 crop)) (nl-canvas-height pic)))
         (bitmap (nl-canvas-host-dom-create nl-canvas-host--current "bitmap")))
    (nl-canvas-host-objects--check-size w h)
    (let ((out (nl-canvas-create w h)))
      (nl-canvas-host--guard
        (if crop
            (apply #'nl-canvas-draw-image out pic (append crop (list 0 0 w h)))
          (nl-canvas-draw-image out pic 0 0)))
      (setf (nl-canvas-host-node-pic bitmap) out
            (nl-canvas-host-node-width bitmap) w
            (nl-canvas-host-node-height bitmap) h))
    (nl-canvas-host-node-object bitmap)))

;; The data of an image node holds (complete . BOOL) and (generation . N).
(defun nl-canvas-host-dom--load (host node url)
  "Load URL into the image NODE; the load or error event follows as a task."
  (let ((generation (1+ (or (cdr (assq 'generation (nl-canvas-host-node-data node))) 0)))
        (picture (nl-canvas-host-res-picture
                  (nl-canvas-host-res-read (nl-canvas-host-root host) url))))
    (setf (nl-canvas-host-node-data node)
          (append (list (cons 'complete nil) (cons 'generation generation))
                  (cl-remove-if (lambda (c) (memq (car c) '(complete generation)))
                                (nl-canvas-host-node-data node)))
          (nl-canvas-host-node-pic node) nil
          (nl-canvas-host-node-width node) 0
          (nl-canvas-host-node-height node) 0
          (nl-canvas-host-node-broken node) nil)
    (nl-canvas-host--queue
     host
     (lambda ()
       (when (= generation (cdr (assq 'generation (nl-canvas-host-node-data node))))
         (setcdr (assq 'complete (nl-canvas-host-node-data node)) t)
         (if picture
             (setf (nl-canvas-host-node-pic node) picture
                   (nl-canvas-host-node-width node) (nl-canvas-width picture)
                   (nl-canvas-host-node-height node) (nl-canvas-height picture))
           (setf (nl-canvas-host-node-broken node) t)
           (nl-canvas-host--report host (format "Image could not be loaded: %.80s" url)))
         (nl-canvas-host-dom-dispatch host node (if picture "load" "error")))))))

(defun nl-canvas-host-dom--init-image (host element)
  "Define HTMLImageElement and Image in HOST."
  (let ((image (nl-canvas-host--class host "HTMLImageElement" nil element)))
    (nl-canvas-host--accessor
     image "src"
     (lambda (this) (nl-canvas-host--js-string
                     (or (nl-canvas-host-dom-attribute (nl-canvas-host-dom--node this) "src") "")))
     (lambda (this v)
       (let ((node (nl-canvas-host-dom--node this))
             (url (nl-canvas-host--str v)))
         (nl-canvas-host-dom--set-attribute node "src" url)
         (nl-canvas-host-dom--load nl-canvas-host--current node url))))
    (dolist (spec '(("width" . "width") ("height" . "height")
                    ("naturalWidth") ("naturalHeight")))
      (let ((name (car spec)) (attribute (cdr spec))
            (wide (string-suffix-p "idth" (car spec))))
        (nl-canvas-host--accessor
         image name
         (lambda (this)
           (let* ((node (nl-canvas-host-dom--node this))
                  (set (and attribute (nl-canvas-host-dom-attribute node attribute))))
             (cond (set (nl-canvas-host-dom--size set 0))
                   (wide (nl-canvas-host-node-width node))
                   (t (nl-canvas-host-node-height node)))))
         (and attribute
              (lambda (this v)
                (nl-canvas-host-dom--set-attribute
                 (nl-canvas-host-dom--node this) attribute
                 (number-to-string (truncate (let ((n (nl-canvas-host--num v)))
                                               (if (nl-canvas-host--finite n) n 0))))))))
        (ignore wide)))
    (nl-canvas-host--accessor
     image "complete"
     (lambda (this)
       (let ((c (assq 'complete (nl-canvas-host-node-data (nl-canvas-host-dom--node this)))))
         (if c (cdr c) t))))
    (nl-canvas-host--class
     host "Image"
     (lambda (&optional w h &rest _)
       (nl-canvas-host-node-object
        (nl-canvas-host-dom-create
         nl-canvas-host--current "img"
         (append (and (nl-canvas-host--given w)
                      (list (cons "width" (nl-canvas-host--str w))))
                 (and (nl-canvas-host--given h)
                      (list (cons "height" (nl-canvas-host--str h))))))))
     element)
    (nl-js--define (symbol-value (nl-js--global-cell "Image")) "prototype" image nil nil nil)))

;;;; Document and window

(defun nl-canvas-host-dom--init-document (host element)
  "Define document in HOST."
  (let* ((html (nl-canvas-host-dom-create host "html"))
         (head (nl-canvas-host-dom-create host "head"))
         (body (nl-canvas-host-dom-create host "body"))
         (document (nl-canvas-host-node--make :tag "#document"))
         (proto (nl-canvas-host--class host "HTMLDocument" nil element))
         (object (nl-canvas-host--wrap proto document)))
    (setf (nl-canvas-host-node-object document) object
          (nl-canvas-host-document host) document
          (nl-canvas-host-body host) body)
    (nl-canvas-host-dom-append host document html)
    (nl-canvas-host-dom-append host html head)
    (nl-canvas-host-dom-append host html body)
    (set (nl-js--global-cell "document") object)
    (nl-canvas-host--method
     proto "createElement"
     (lambda (_this &optional tag &rest _)
       (nl-canvas-host-node-object
        (nl-canvas-host-dom-create nl-canvas-host--current
                                   (downcase (nl-canvas-host--str tag))))))
    (nl-canvas-host--method
     proto "createElementNS"
     (lambda (_this &optional _namespace tag &rest _)
       (nl-canvas-host-node-object
        (nl-canvas-host-dom-create nl-canvas-host--current
                                   (downcase (nl-canvas-host--str tag))))))
    (nl-canvas-host--method
     proto "createTextNode"
     (lambda (_this &optional text &rest _)
       (let ((n (nl-canvas-host-dom-create nl-canvas-host--current "#text")))
         (setf (nl-canvas-host-node-text n) (nl-canvas-host--str text))
         (nl-canvas-host-node-object n))))
    (nl-canvas-host--method
     proto "getElementById"
     (lambda (_this &optional id &rest _)
       (let ((n (gethash (nl-canvas-host--str id) (nl-canvas-host-by-id nl-canvas-host--current))))
         (if n (nl-canvas-host-node-object n) :null))))
    (dolist (spec '(("getElementsByTagName" . "") ("getElementsByClassName" . ".")))
      (let ((prefix (cdr spec)))
        (nl-canvas-host--method
         proto (car spec)
         (lambda (_this &optional name &rest _)
           (nl-canvas-host--array
            (mapcar #'nl-canvas-host-node-object
                    (nl-canvas-host-dom-find
                     nl-canvas-host--current
                     (nl-canvas-host-dom--matches (concat prefix (nl-canvas-host--str name))))))))))
    (nl-canvas-host--accessor proto "defaultView" (lambda (_) nl-js--global))
    (nl-canvas-host--accessor proto "body" (lambda (_) (nl-canvas-host-node-object body)))
    (nl-canvas-host--accessor proto "head" (lambda (_) (nl-canvas-host-node-object head)))
    (nl-canvas-host--accessor proto "documentElement" (lambda (_) (nl-canvas-host-node-object html)))
    (nl-canvas-host--accessor
     proto "readyState" (lambda (_) (nl-canvas-host-ready-state nl-canvas-host--current)))
    (nl-canvas-host--method proto "hasFocus" (lambda (&rest _) t))
    (nl-canvas-host--accessor proto "hidden" (lambda (_) nil))
    (nl-canvas-host--accessor proto "visibilityState" (lambda (_) "visible"))
    (nl-canvas-host--accessor
     proto "activeElement"
     (lambda (_) (nl-canvas-host-node-object
                  (or (nl-canvas-host-focus nl-canvas-host--current) body))))))

(defun nl-canvas-host-dom--storage ()
  "A storage object kept in memory."
  (let ((o (nl-js--new-object))
        (table (make-hash-table :test 'equal))
        (size 0))
    (nl-canvas-host--method
     o "getItem" (lambda (_ &optional k &rest _)
                   (gethash (nl-canvas-host--str k) table :null)))
    (nl-canvas-host--method
     o "setItem" (lambda (_ &optional k v &rest _)
                   (let ((s (nl-js--to-string v)))
                     (setq size (+ size (length s)))
                     (when (> size 1000000) (nl-canvas-host--dom-error "DataError" "Storage is full"))
                     (puthash (nl-canvas-host--str k) s table))
                   :undefined))
    (nl-canvas-host--method
     o "removeItem" (lambda (_ &optional k &rest _)
                      (remhash (nl-canvas-host--str k) table) :undefined))
    (nl-canvas-host--method o "clear" (lambda (_ &rest _) (clrhash table) :undefined))
    o))

(defun nl-canvas-host-dom--init-window (host)
  "Define window and the other globals of a browser in HOST."
  (let ((window (nl-canvas-host-node--make :tag "#window"))
        (global nl-js--global))
    (setf (nl-canvas-host-node-object window) global)
    (push (cons 'window window) (nl-canvas-host-protos host))
    (dolist (name '("window" "self" "top" "parent" "globalThis"))
      (set (nl-js--global-cell name) global))
    (set (nl-js--global-cell "innerWidth") (nl-canvas-host-window-width host))
    (set (nl-js--global-cell "innerHeight") (nl-canvas-host-window-height host))
    (set (nl-js--global-cell "devicePixelRatio") 1)
    (let ((width (nl-canvas-host-window-width host))
          (height (nl-canvas-host-window-height host)))
      (set (nl-js--global-cell "screen")
           (nl-canvas-host--plain "width" width "height" height
                                  "availWidth" width "availHeight" height
                                  "colorDepth" 24 "pixelDepth" 24)))
    (set (nl-js--global-cell "scrollX") 0)
    (set (nl-js--global-cell "scrollY") 0)
    (nl-canvas-host--function
     "addEventListener"
     (lambda (&optional type f options &rest _)
       (nl-canvas-host-dom--listen window type f options) :undefined))
    (nl-canvas-host--function
     "removeEventListener"
     (lambda (&optional type f options &rest _)
       (nl-canvas-host-dom--unlisten window type f options) :undefined))
    (nl-canvas-host--function
     "dispatchEvent"
     (lambda (&optional event &rest _)
       (unless (and (nl-js--objectp event) (vectorp (aref event 6)))
         (nl-canvas-host--type-error "dispatchEvent: parameter is not of type 'Event'"))
       (nl-canvas-host-dom--send nl-canvas-host--current window event
                                 (nl-canvas-host--str (nl-js--get event "type")) nil)))
    (set (nl-js--global-cell "localStorage") (nl-canvas-host-dom--storage))
    (set (nl-js--global-cell "sessionStorage") (nl-canvas-host-dom--storage))
    (nl-canvas-host--function
     "alert"
     (lambda (&optional text &rest _)
       (let ((fn (nl-canvas-host-console nl-canvas-host--current)))
         (when fn (funcall fn 'log (nl-canvas-host--str (or text :undefined)))))
       :undefined))
    (nl-canvas-host--function "confirm" (lambda (&rest _) nil))
    (nl-canvas-host--function "prompt" (lambda (&rest _) :null))
    (nl-canvas-host--function
     "getComputedStyle" (lambda (&rest _) (nl-canvas-host--plain "getPropertyValue" :undefined)))
    (set (nl-js--global-cell "navigator")
         (nl-canvas-host--plain "userAgent" "nl-canvas-host" "language" "en-US"
                                "platform" "" "maxTouchPoints" 0))
    (set (nl-js--global-cell "location")
         (nl-canvas-host--plain "href" "about:blank" "search" "" "hash" "" "protocol" "about:"))))

(defun nl-canvas-host-dom-resize (host width height)
  "Change the window of HOST to WIDTH by HEIGHT and fire resize."
  (setf (nl-canvas-host-window-width host) width
        (nl-canvas-host-window-height host) height)
  (nl-js--call-in
   (nl-canvas-host-realm host)
   (lambda ()
     (set (nl-js--global-cell "innerWidth") width)
     (set (nl-js--global-cell "innerHeight") height)))
  (nl-canvas-host-dom-dispatch host nil "resize"))

(defun nl-canvas-host-dom--named (host name)
  "The JavaScript object of the element of the document of HOST with id NAME.
Return nil when there is none."
  (declare-function nl-canvas-host-webgl-global "nl-canvas-host-webgl")
  (let* ((node (and (not (equal name "")) (gethash name (nl-canvas-host-by-id host))))
         (p node) (n 0))
    (while (and p (not (eq p (nl-canvas-host-document host))) (< n 200))
      (setq p (nl-canvas-host-node-parent p) n (1+ n)))
    (if (and p (equal (nl-canvas-host-node-id node) name))
        (nl-canvas-host-node-object node)
      (nl-canvas-host-webgl-global host name))))

(defun nl-canvas-host-dom-install (host)
  "Define the DOM of HOST.  Its realm must be current."
  (setf (nl-canvas-host-by-id host) (make-hash-table :test 'equal))
  (nl-js-set-named-globals (nl-canvas-host-realm host)
                           (lambda (name) (nl-canvas-host-dom--named host name)))
  (nl-canvas-host-dom--init-events host)
  (let ((element (nl-canvas-host-dom--init-element host)))
    (nl-canvas-host-dom--init-canvas host element)
    (nl-canvas-host-dom--init-image host element)
    (nl-canvas-host-dom--init-window host)
    (nl-canvas-host-dom--init-document host element)))

(provide 'nl-canvas-host-dom)
;;; nl-canvas-host-dom.el ends here
