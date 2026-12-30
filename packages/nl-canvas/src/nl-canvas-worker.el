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
;; Commands that ask (measureText, isPointInPath, ...) add "results" to it.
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
    ("drawImage" . nl-canvas-draw-image)
    ("globalCompositeOperation" . nl-canvas-set-global-composite-operation)
    ("putImageData" . nl-canvas-put-image-data)
    ("copyImageData" . nl-canvas-worker--copy-image-data)
    ("arcTo" . nl-canvas-arc-to)
    ("isPointInPath" . nl-canvas-is-point-in-path)
    ("isPointInStroke" . nl-canvas-is-point-in-stroke)
    ("getLineDash" . nl-canvas-get-line-dash)
    ("getTransform" . nl-canvas-get-transform)
    ("reset" . nl-canvas-reset)
    ("shadowColor" . nl-canvas-set-shadow-color)
    ("shadowBlur" . nl-canvas-set-shadow-blur)
    ("shadowOffsetX" . nl-canvas-set-shadow-offset-x)
    ("shadowOffsetY" . nl-canvas-set-shadow-offset-y)
    ("filter" . nl-canvas-set-filter)
    ("letterSpacing" . nl-canvas-set-letter-spacing)
    ("wordSpacing" . nl-canvas-set-word-spacing)
    ("fontKerning" . nl-canvas-set-font-kerning)
    ("measureText" . nl-canvas-measure-text)
    ("imageSmoothingQuality" . nl-canvas-set-image-smoothing-quality))
  "Canvas 2D names and the functions they call.")

(defun nl-canvas-worker--get (object key)
  (cdr (assq key object)))

;; Commands whose value is put in the answer.
(defconst nl-canvas-worker--queries
  '("isPointInPath" "isPointInStroke" "getLineDash" "getTransform" "measureText"))

(defun nl-canvas-worker--style (value)
  "Turn the JSON VALUE of a style into a colour, a gradient or a pattern."
  (if (not (and (consp value) (consp (car value))))
      value
    (let ((type (nl-canvas-worker--get value 'type))
          (coords (nl-canvas-worker--get value 'coords)))
      (if (equal type "pattern")
          (let* ((image (nl-canvas-worker--get value 'image))
                 (matrix (nl-canvas-worker--get value 'transform)))
            ;; Only a file name, as for drawImage.
            (unless (stringp image)
              (nl-canvas--error 'bad-argument "a pattern needs a file name"))
            (let ((pattern (nl-canvas-create-pattern
                            image (nl-canvas-worker--get value 'repeat))))
              (when (consp matrix)
                (apply #'nl-canvas-pattern-set-transform pattern matrix))
              pattern))
        (let ((gradient
               (cond ((and (equal type "linear") (= (length coords) 4))
                      (apply #'nl-canvas-create-linear-gradient coords))
                     ((and (equal type "radial") (= (length coords) 6))
                      (apply #'nl-canvas-create-radial-gradient coords))
                     ((and (equal type "conic") (= (length coords) 3))
                      (apply #'nl-canvas-create-conic-gradient coords))
                     (t (nl-canvas--error 'bad-argument "bad gradient")))))
          (dolist (stop (nl-canvas-worker--get value 'stops))
            (unless (= (length stop) 2)
              (nl-canvas--error 'bad-argument "bad colour stop"))
            (nl-canvas-add-color-stop gradient (car stop) (cadr stop)))
          gradient)))))

(defconst nl-canvas-worker--path-methods
  '(("moveTo" . nl-canvas-path2d-move-to) ("lineTo" . nl-canvas-path2d-line-to)
    ("closePath" . nl-canvas-path2d-close-path)
    ("quadraticCurveTo" . nl-canvas-path2d-quadratic-curve-to)
    ("bezierCurveTo" . nl-canvas-path2d-bezier-curve-to)
    ("arc" . nl-canvas-path2d-arc) ("arcTo" . nl-canvas-path2d-arc-to)
    ("ellipse" . nl-canvas-path2d-ellipse) ("rect" . nl-canvas-path2d-rect)
    ("roundRect" . nl-canvas-path2d-round-rect)))

(defun nl-canvas-worker--path (value &optional depth)
  "Turn {\"path\": SVG or commands} into a Path2D; return other VALUEs as they are."
  (if (not (and (consp value) (consp (car value)) (assq 'path value)))
      value
    (let ((spec (nl-canvas-worker--get value 'path))
          (depth (or depth 0)))
      (when (> depth 8)
        (nl-canvas--error 'limit "paths nested too deeply"))
      (if (stringp spec)
          (nl-canvas-create-path2d spec)
        (let ((path (nl-canvas-create-path2d)))
          (dolist (command spec)
            (if (equal (car command) "addPath")
                (nl-canvas-path2d-add-path
                 path (nl-canvas-worker--path (nth 1 command) (1+ depth)) (nth 2 command))
              (let ((function (cdr (assoc (car command) nl-canvas-worker--path-methods))))
                (unless function
                  (nl-canvas--error 'unknown-command "unknown path command"))
                (apply function path (cdr command)))))
          path)))))

(defun nl-canvas-worker--image-data (value)
  "Turn {\"width\": W, \"height\": H, \"data\": [...]} into image data."
  (let* ((image (nl-canvas-create-image-data (nl-canvas-worker--get value 'width)
                                             (nl-canvas-worker--get value 'height)))
         (data (vconcat (nl-canvas-worker--get value 'data))))
    (unless (= (length data) (length (nl-canvas-image-data-data image)))
      (nl-canvas--error 'bad-argument "data has the wrong length"))
    (setf (nl-canvas-image-data-data image) data)
    image))

(defun nl-canvas-worker--copy-image-data (canvas sx sy width height dx dy &rest dirty)
  "getImageData of a rectangle, then putImageData at DX, DY."
  (apply #'nl-canvas-put-image-data canvas
         (nl-canvas-get-image-data canvas sx sy width height) dx dy dirty))

(defun nl-canvas-worker--metrics (metrics)
  "Return METRICS with the names of `TextMetrics'."
  (let ((out nil))
    (dolist (pair '((width . :width)
                    (actualBoundingBoxLeft . :actual-bounding-box-left)
                    (actualBoundingBoxRight . :actual-bounding-box-right)
                    (actualBoundingBoxAscent . :actual-bounding-box-ascent)
                    (actualBoundingBoxDescent . :actual-bounding-box-descent)
                    (fontBoundingBoxAscent . :font-bounding-box-ascent)
                    (fontBoundingBoxDescent . :font-bounding-box-descent)
                    (emHeightAscent . :em-height-ascent)
                    (emHeightDescent . :em-height-descent)
                    (hangingBaseline . :hanging-baseline)
                    (alphabeticBaseline . :alphabetic-baseline)
                    (ideographicBaseline . :ideographic-baseline)))
      (push (cons (car pair) (plist-get metrics (cdr pair))) out))
    (nreverse out)))

(defun nl-canvas-worker--run (canvas command)
  "Run one COMMAND, a list (NAME ARGUMENT...), on CANVAS.
Return a list holding the value of a query, else nil."
  (unless (and (consp command) (stringp (car command)))
    (nl-canvas--error 'bad-argument "a command is a list starting with its name"))
  (let* ((name (car command))
         (function (cdr (assoc name nl-canvas-worker--commands)))
         (args (mapcar (lambda (a) (if (memq a '(:null :false)) nil a)) (cdr command))))
    (unless function
      (nl-canvas--error 'unknown-command "unknown command %s" name))
    (cond
     ((member name '("fillStyle" "strokeStyle"))
      (setq args (mapcar #'nl-canvas-worker--style args)))
     ((member name '("fill" "stroke" "clip" "isPointInPath" "isPointInStroke"))
      (setq args (mapcar #'nl-canvas-worker--path args)))
     ((equal name "putImageData")
      (setq args (cons (nl-canvas-worker--image-data (car args)) (cdr args))))
     ((equal name "font")
      (when (cadr args)
        (setq args (list (car args)
                         (mapcar (lambda (f) (if (consp f) (cons (car f) (cadr f)) f))
                                 (cadr args))))))
     ((equal name "drawImage")
      ;; Only a file name: a request holds no picture bytes.
      (unless (stringp (car args))
        (nl-canvas--error 'bad-argument "drawImage needs a file name"))))
    (let ((value (apply function canvas args)))
      (when (member name nl-canvas-worker--queries)
        (list (cond ((equal name "measureText") (nl-canvas-worker--metrics value))
                    ((equal name "getTransform") (vconcat value))
                    ((equal name "getLineDash") (vconcat value))
                    (value t)
                    (t :false)))))))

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
    (let ((canvas (nl-canvas-create width height (if (eq background :null) nil background)))
          (results nil))
      (dolist (command commands)
        (let ((value (nl-canvas-worker--run canvas command)))
          (when value
            (push (car value) results))))
      (nl-canvas-worker--write canvas output)
      (cons (* width height) (nreverse results)))))

(defun nl-canvas-worker-handle (line)
  "Answer the request in LINE.  Return (ANSWER-LINE . PIXELS)."
  (let ((id :null)
        (code nil)
        (pixels 0)
        (results nil))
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
          (let ((done (nl-canvas-worker--draw request)))
            (setq pixels (car done) results (cdr done))))
      (nl-canvas-error (setq code (symbol-name (nth 1 err))))
      (file-error (setq code "io"))
      ((wrong-type-argument wrong-number-of-arguments args-out-of-range)
       (setq code "bad-argument"))
      (error (setq code "failed")))
    (cons (decode-coding-string
           (json-serialize (if code
                               (list :id id :error code)
                             (append (list :id id :ok t)
                                     (and results (list :results (vconcat results)))))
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
