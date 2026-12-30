;;; nl-canvas-worker.el --- Draw pictures for another program  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; A batch process: one JSON request per line on stdin, one JSON answer per
;; line on stdout.
;;
;;   nelisp -Q --batch -L DIR -l DIR/nl-canvas-worker.el -f nl-canvas-worker-main
;;
;; NeLisp does not search the load path for -l, so the file name is needed.
;;
;; request: {"id":1,"width":W,"height":H,"background":"#fff",
;;           "commands":[["fillRect",0,0,10,10],...],"output":"FILE.png"}
;; answer:  {"id":1,"ok":true}  or  {"id":1,"error":"CODE"}
;;
;; CODE is bad-json, bad-request, unknown-command, bad-argument, limit, font,
;; png, io or failed.  The picture is written under a temporary name and then
;; renamed.  A request can name files to be read (fonts, pictures) and the
;; file to be written, so only a trusted program may send requests.
;; With NL_CANVAS_COMPILE=1 the inner loops are byte compiled at start.

;;; Code:

(require 'nl-canvas)

(defconst nl-canvas-worker-max-line (* 16 1024 1024))
(defconst nl-canvas-worker-max-commands 100000)

(defconst nl-canvas-worker--commands
  '(("save" . nl-canvas-save)
    ("restore" . nl-canvas-restore)
    ("translate" . nl-canvas-translate)
    ("scale" . nl-canvas-scale)
    ("rotate" . nl-canvas-rotate)
    ("transform" . nl-canvas-transform)
    ("setTransform" . nl-canvas-set-transform)
    ("resetTransform" . nl-canvas-reset-transform)
    ("beginPath" . nl-canvas-begin-path)
    ("moveTo" . nl-canvas-move-to)
    ("lineTo" . nl-canvas-line-to)
    ("quadraticCurveTo" . nl-canvas-quadratic-curve-to)
    ("bezierCurveTo" . nl-canvas-bezier-curve-to)
    ("arc" . nl-canvas-arc)
    ("ellipse" . nl-canvas-ellipse)
    ("rect" . nl-canvas-rect)
    ("roundRect" . nl-canvas-round-rect)
    ("closePath" . nl-canvas-close-path)
    ("fill" . nl-canvas-fill)
    ("stroke" . nl-canvas-stroke)
    ("fillRect" . nl-canvas-fill-rect)
    ("strokeRect" . nl-canvas-stroke-rect)
    ("clearRect" . nl-canvas-clear-rect)
    ("clip" . nl-canvas-clip)
    ("fillStyle" . nl-canvas-set-fill-style)
    ("strokeStyle" . nl-canvas-set-stroke-style)
    ("lineWidth" . nl-canvas-set-line-width)
    ("lineCap" . nl-canvas-set-line-cap)
    ("lineJoin" . nl-canvas-set-line-join)
    ("miterLimit" . nl-canvas-set-miter-limit)
    ("setLineDash" . nl-canvas-set-line-dash)
    ("lineDashOffset" . nl-canvas-set-line-dash-offset)
    ("globalAlpha" . nl-canvas-set-global-alpha)
    ("font" . nl-canvas-set-font)
    ("textAlign" . nl-canvas-set-text-align)
    ("textBaseline" . nl-canvas-set-text-baseline)
    ("imageSmoothingEnabled" . nl-canvas-set-image-smoothing)
    ("fillText" . nl-canvas-fill-text)
    ("strokeText" . nl-canvas-stroke-text)
    ("drawImage" . nl-canvas-draw-image))
  "Canvas 2D names and the functions they call.")

(defun nl-canvas-worker--get (object key)
  (cdr (assq key object)))

(defun nl-canvas-worker--style (value)
  "Turn the JSON VALUE of a style into a colour string or a gradient."
  (if (not (and (consp value) (consp (car value))))
      value
    (let* ((type (nl-canvas-worker--get value 'type))
           (coords (nl-canvas-worker--get value 'coords))
           (gradient
            (cond ((and (equal type "linear") (= (length coords) 4))
                   (apply #'nl-canvas-create-linear-gradient coords))
                  ((and (equal type "radial") (= (length coords) 6))
                   (apply #'nl-canvas-create-radial-gradient coords))
                  (t (nl-canvas--error 'bad-argument "bad gradient")))))
      (dolist (stop (nl-canvas-worker--get value 'stops))
        (unless (= (length stop) 2)
          (nl-canvas--error 'bad-argument "bad colour stop"))
        (nl-canvas-add-color-stop gradient (car stop) (cadr stop)))
      gradient)))

(defun nl-canvas-worker--run (canvas command)
  "Run one COMMAND, a list (NAME ARGUMENT...), on CANVAS."
  (unless (and (consp command) (stringp (car command)))
    (nl-canvas--error 'bad-argument "a command is a list starting with its name"))
  (let ((function (cdr (assoc (car command) nl-canvas-worker--commands)))
        (args (mapcar (lambda (a) (if (eq a :null) nil a)) (cdr command))))
    (unless function
      (nl-canvas--error 'unknown-command "unknown command %s" (car command)))
    (cond
     ((member (car command) '("fillStyle" "strokeStyle"))
      (setq args (mapcar #'nl-canvas-worker--style args)))
     ((equal (car command) "font")
      (when (cadr args)
        (setq args (list (car args)
                         (mapcar (lambda (f) (if (consp f) (cons (car f) (cadr f)) f))
                                 (cadr args))))))
     ((equal (car command) "drawImage")
      ;; Only a file name: a request holds no picture bytes.
      (unless (stringp (car args))
        (nl-canvas--error 'bad-argument "drawImage needs a file name"))))
    (apply function canvas args)))

(defun nl-canvas-worker--write (canvas output)
  (let ((temporary (make-temp-name (concat output ".tmp-")))
        (done nil))
    (unwind-protect
        ;; NeLisp does not report every write failure as `file-error'.
        (let ((png (nl-canvas-to-png canvas)))
          (condition-case nil
              (let ((coding-system-for-write 'binary))
                (write-region png nil temporary nil 'silent)
                (rename-file temporary output t))
            (error (nl-canvas--error 'io "cannot write %s" output)))
          (setq done t))
      (unless done
        (ignore-errors (delete-file temporary))))))

(defun nl-canvas-worker--draw (request)
  "Carry out REQUEST, an alist; return the number of pixels used."
  (let ((width (nl-canvas-worker--get request 'width))
        (height (nl-canvas-worker--get request 'height))
        (background (nl-canvas-worker--get request 'background))
        (commands (nl-canvas-worker--get request 'commands))
        (output (nl-canvas-worker--get request 'output)))
    (unless (and (stringp output) (> (length output) 0) (listp commands))
      (nl-canvas--error 'bad-request "commands and output are needed"))
    (when (> (length commands) nl-canvas-worker-max-commands)
      (nl-canvas--error 'limit "too many commands"))
    (let ((canvas (nl-canvas-create width height (if (eq background :null) nil background))))
      (dolist (command commands)
        (nl-canvas-worker--run canvas command))
      (nl-canvas-worker--write canvas output)
      (* width height))))

(defun nl-canvas-worker-handle (line)
  "Answer the request in LINE.  Return (ANSWER-LINE . PIXELS)."
  (let ((id :null)
        (code nil)
        (pixels 0))
    (condition-case err
        (let ((request
               (progn
                 (when (> (length line) nl-canvas-worker-max-line)
                   (nl-canvas--error 'limit "request too long"))
                 (condition-case nil
                     (json-parse-string line :object-type 'alist :array-type 'list
                                        :null-object :null :false-object :false)
                   (error (nl-canvas--error 'bad-json "not JSON"))))))
          (unless (and (consp request) (consp (car request)))
            (nl-canvas--error 'bad-request "not an object"))
          (let ((given (nl-canvas-worker--get request 'id)))
            (when (or (numberp given) (stringp given))
              (setq id given)))
          (setq pixels (nl-canvas-worker--draw request)))
      (nl-canvas-error (setq code (symbol-name (nth 1 err))))
      (file-error (setq code "io"))
      ((wrong-type-argument wrong-number-of-arguments args-out-of-range)
       (setq code "bad-argument"))
      (error (setq code "failed")))
    (cons (decode-coding-string
           (json-serialize (if code
                               (list :id id :error code)
                             (list :id id :ok t))
                           :null-object :null :false-object :false)
           'utf-8)
          pixels)))

(defun nl-canvas-worker-main ()
  "Serve requests from stdin until it ends."
  (when (equal (getenv "NL_CANVAS_COMPILE") "1")
    (nl-canvas-compile))
  (let ((line nil)
        (spent 0))
    (while (setq line (condition-case nil (read-from-minibuffer "") (error nil)))
      (unless (string-blank-p line)
        (let ((answer (nl-canvas-worker-handle line)))
          (princ (concat (car answer) "\n"))
          (setq spent (+ spent (cdr answer)))
          ;; NeLisp does not collect soon enough between large canvases.
          (when (> spent 4000000)
            (setq spent 0)
            (garbage-collect)))))))

(provide 'nl-canvas-worker)
;;; nl-canvas-worker.el ends here
