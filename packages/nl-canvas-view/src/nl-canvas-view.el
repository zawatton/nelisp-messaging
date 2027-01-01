;;; nl-canvas-view.el --- Run a canvas page live in a buffer -*- lexical-binding: t; -*-

;;; Commentary:

;; `nl-canvas-view-file' runs an HTML page or script with `nl-canvas-host'
;; and shows its first canvas in a buffer: animation from one timer, keys and
;; mouse sent to the page, console and errors in a log buffer.

;;; Code:

(require 'cl-lib)
(require 'nl-canvas)
(require 'nl-canvas-image)
(require 'nl-canvas-host)


(defgroup nl-canvas-view nil
  "Canvas pages in a buffer."
  :group 'multimedia)

(defcustom nl-canvas-view-fps 60
  "Wanted frames per second."
  :type 'number)

(defcustom nl-canvas-view-scale 1
  "Image pixels per canvas pixel."
  :type 'number)

(defcustom nl-canvas-view-data-type 'vector
  "Pixel data of canvas images, see `nl-canvas-image-data-type'.
In nemacs a vector is converted natively, about 70 times faster than a string."
  :type '(choice (const vector) (const string)))

(defcustom nl-canvas-view-ready-data-type
  (if (boundp 'nelisp-version) 'opaque 'string)
  "Image data used for pictures whose bytes are ready, see `nl-canvas-image'.
With `string' the frames of the GPU go to the image without a loop over the
pixels.  `opaque' does so only for frames known to be opaque and takes a vector
for others: putting a translucent frame over its background is slower with
strings in nemacs, where this is the default."
  :type '(choice (const vector) (const string) (const opaque)))

(defun nl-canvas-view--data-type (picture)
  "The image data type for PICTURE, `vector' or `string'."
  (cond ((not (nl-canvas--ready-p picture)) nl-canvas-view-data-type)
        ((and (not (eq nl-canvas-view-ready-data-type 'vector))
              (nl-canvas--over-p picture))
         'string)
        ((not (eq nl-canvas-view-ready-data-type 'opaque)) nl-canvas-view-ready-data-type)
        ((eq t (nth 2 (nl-canvas--canvas-frame picture))) 'string)
        (t 'vector)))

(defcustom nl-canvas-view-gc-threshold (* 64 1024 1024)
  "`gc-cons-threshold' while a page is opened or playing in a window, or nil.
Every frame is a new string (2 MB at 800x600, 8 MB at 1920x1080), so the usual
threshold collects garbage at each frame.  The value in force before comes back
when no page plays: paused, stopped, not shown or killed.  A larger value of the
user is never lowered.  Emacs may use about this much more memory meanwhile."
  :type '(choice (const :tag "Leave it alone" nil) integer))

(defcustom nl-canvas-view-load-time-limit 30
  "Seconds the scripts of a page may take while it loads."
  :type 'number)

(defcustom nl-canvas-view-frame-time-limit 2
  "Seconds one later entry into the page (frame, timer, event) may take."
  :type 'number)

(defcustom nl-canvas-view-key-release '(0.6 . 0.15)
  "Seconds without repeat after which keyup is sent: (FIRST . REPEATING)."
  :type '(cons number number))

(defcustom nl-canvas-view-compile t
  "Non-nil to byte compile the drawing loops when a page is opened."
  :type 'boolean)

(defvar nl-canvas-view-visible-function #'nl-canvas-view--window-p
  "Function (BUFFER) telling whether the page in BUFFER is on screen.")

(defconst nl-canvas-view--max-step 100.0
  "Most page milliseconds that one tick advances.")

(cl-defstruct (nl-canvas-view--state (:constructor nl-canvas-view--state-make)
                                     (:copier nil))
  host buffer log timer image picture
  (time 0.0)                            ; page time, milliseconds
  last                                  ; clock of the previous running tick
  paused stopped errored
  (frames 0)
  releases                              ; (KEY CODE MODIFIERS DEADLINE)
  click)                                ; (CLOCK X Y) of the last left click

(defvar-local nl-canvas-view--state nil)
(defvar-local nl-canvas-view--source nil
  "(FILE-OR-SOURCE . OPTIONS) of the page, for reload.")

;;;; The log

(defun nl-canvas-view--log (log text)
  "Append TEXT to the buffer LOG, keeping its size bounded."
  (when (buffer-live-p log)
    (with-current-buffer log
      (let ((inhibit-read-only t))
        (goto-char (point-max))
        (insert text "\n")
        (when (> (buffer-size) 200000)
          (delete-region (point-min) (- (point-max) 100000)))))))

;;;; Scheduling

(defun nl-canvas-view--delay (period elapsed)
  "Seconds to wait after a tick that took ELAPSED, for ticks every PERIOD.
The wait is never zero, so late frames are dropped and input gets its turn:
events are read before the next timer runs."
  (max (- period elapsed) 0.001))

(defun nl-canvas-view--window-p (buffer)
  "Return non-nil when some window shows BUFFER."
  (condition-case nil
      (get-buffer-window buffer t)
    (error t)))

(defun nl-canvas-view--advance (state now)
  "Advance the page of STATE to the clock value NOW (seconds).
At most one animation frame runs; a long gap is not made up."
  (let* ((host (nl-canvas-view--state-host state))
         (last (nl-canvas-view--state-last state))
         (step (if last
                   (max 0.0 (min nl-canvas-view--max-step (* 1000.0 (- now last))))
                 (/ 1000.0 nl-canvas-view-fps)))
         (time (+ (nl-canvas-view--state-time state) step))
         (skip (1- (floor (/ time nl-canvas-host--frame-ms)))))
    (setf (nl-canvas-view--state-last state) now
          (nl-canvas-view--state-time state) time)
    (when (> skip (nl-canvas-host-vsync host))
      (setf (nl-canvas-host-vsync host) skip))
    (nl-canvas-host-frame host time)))

(defun nl-canvas-view--fail (state message)
  "Stop the animation of STATE and say MESSAGE once."
  (unless (nl-canvas-view--state-stopped state)
    (setf (nl-canvas-view--state-stopped state) t)
    (nl-canvas-view--log (nl-canvas-view--state-log state)
                         (format "Animation stopped: %s" message))
    (message "nl-canvas-view: animation stopped (C-c C-l for the log): %s"
             message)))

(defun nl-canvas-view--release-keys (state now)
  "Send keyup for the keys of STATE whose deadline is before NOW."
  (let (keep due)
    (dolist (r (nl-canvas-view--state-releases state))
      (if (> (nth 3 r) now) (push r keep) (push r due)))
    (setf (nl-canvas-view--state-releases state) (nreverse keep))
    (dolist (r due)
      (nl-canvas-host-key (nl-canvas-view--state-host state)
                          'up (nth 0 r) (nth 1 r) (nth 2 r)))))

(defvar nl-canvas-view--states nil
  "The states of the pages which have a buffer.")

(defvar nl-canvas-view--gc nil
  "(BEFORE . SET) while `gc-cons-threshold' is raised, else nil.")

(defun nl-canvas-view--playing-p (state)
  (let ((buffer (nl-canvas-view--state-buffer state)))
    (and (buffer-live-p buffer)
         (nl-canvas-view--state-timer state)
         (not (nl-canvas-view--state-paused state))
         (not (nl-canvas-view--state-stopped state))
         (funcall nl-canvas-view-visible-function buffer))))

(defun nl-canvas-view--gc-update ()
  "Raise `gc-cons-threshold' while a page plays, else put it back."
  (if (and nl-canvas-view-gc-threshold
           (cl-some #'nl-canvas-view--playing-p nl-canvas-view--states))
      (unless nl-canvas-view--gc
        (when (< gc-cons-threshold nl-canvas-view-gc-threshold)
          (setq nl-canvas-view--gc
                (cons gc-cons-threshold nl-canvas-view-gc-threshold)
                gc-cons-threshold nl-canvas-view-gc-threshold)))
    (when nl-canvas-view--gc
      ;; A value which somebody else set meanwhile stays.
      (when (= gc-cons-threshold (cdr nl-canvas-view--gc))
        (setq gc-cons-threshold (car nl-canvas-view--gc)))
      (setq nl-canvas-view--gc nil))))

(defun nl-canvas-view--step (state now)
  "Do the work of one tick of STATE at the clock value NOW."
  (condition-case err
      (progn
        (nl-canvas-view--release-keys state now)
        (if (or (nl-canvas-view--state-paused state)
                (nl-canvas-view--state-stopped state))
            (setf (nl-canvas-view--state-last state) nil)
          (setf (nl-canvas-view--state-errored state) nil)
          (nl-canvas-view--advance state now)
          (when (nl-canvas-view--state-errored state)
            (nl-canvas-view--fail state (nl-canvas-view--state-errored state))))
        (nl-canvas-view--render state))
    ((error quit)
     (nl-canvas-view--fail state (error-message-string err))))
  (nl-canvas-view--gc-update))

(defun nl-canvas-view--schedule (state delay)
  "Run the next tick of STATE after DELAY seconds."
  (let ((timer (nl-canvas-view--state-timer state)))
    (when timer (cancel-timer timer)))
  (setf (nl-canvas-view--state-timer state)
        (run-with-timer delay nil #'nl-canvas-view--tick state)))

(defun nl-canvas-view--tick (state)
  "Timer function of STATE."
  (let ((buffer (nl-canvas-view--state-buffer state)))
    (if (not (buffer-live-p buffer))
        ;; Where killing a buffer runs no hook.
        (progn (setq nl-canvas-view--states (delq state nl-canvas-view--states))
               (nl-canvas-view--gc-update))
      (if (not (funcall nl-canvas-view-visible-function buffer))
          (progn (setf (nl-canvas-view--state-last state) nil)
                 (nl-canvas-view--gc-update)
                 (nl-canvas-view--schedule state 0.25))
        (let ((start (float-time)))
          (nl-canvas-view--step state start)
          (nl-canvas-view--schedule
           state (nl-canvas-view--delay (/ 1.0 nl-canvas-view-fps)
                                        (- (float-time) start))))))))

(defun nl-canvas-view--stop-timer ()
  "End the timer of the current buffer."
  (let ((state nl-canvas-view--state))
    (when state
      (when (nl-canvas-view--state-timer state)
        (cancel-timer (nl-canvas-view--state-timer state)))
      (setf (nl-canvas-view--state-timer state) nil
            (nl-canvas-view--state-buffer state) nil)
      (setq nl-canvas-view--states (delq state nl-canvas-view--states))
      (nl-canvas-view--gc-update))))

;;;; Display

(defun nl-canvas-view--render (state)
  "Bring the image in the buffer of STATE up to date."
  (let ((shown (nl-canvas-host-canvas (nl-canvas-view--state-host state)))
        (buffer (nl-canvas-view--state-buffer state)))
    (when (and shown (plist-get shown :changed) (buffer-live-p buffer))
      (let* ((picture (plist-get shown :picture))
             (image (nl-canvas-view--state-image state))
             (data-type (nl-canvas-view--data-type picture))
             (same (and image (eq picture (nl-canvas-view--state-picture state))
                        ;; A string takes either kind of picture.
                        (or (and (eq data-type 'vector)
                                 (not (and (eq nl-canvas-view-ready-data-type 'opaque)
                                           (stringp (plist-get (cdr image) :data)))))
                            (stringp (plist-get (cdr image) :data))
                            (not (eq (plist-get (cdr image) :type) 'canvas)))
                        (eql (plist-get (cdr image) :data-width)
                             (plist-get shown :width))
                        (eql (plist-get (cdr image) :data-height)
                             (plist-get shown :height)))))
        (cl-incf (nl-canvas-view--state-frames state))
        (if same
            (apply #'nl-canvas-image-refresh image picture (plist-get shown :rect))
          (let ((nl-canvas-image-data-type data-type))
            (setq image (nl-canvas-image picture :scale nl-canvas-view-scale
                                         :pointer 'arrow)))
          (setf (nl-canvas-view--state-image state) image
                (nl-canvas-view--state-picture state) picture)
          (with-current-buffer buffer
            (let ((inhibit-read-only t))
              (erase-buffer)
              (insert (propertize "#" 'display image 'rear-nonsticky '(display)))
              (goto-char (point-min)))))
        (when (fboundp 'force-window-update)
          (force-window-update buffer))))))

;;;; Events

;; Parsed from the names, so that this also works without the event functions.
(defun nl-canvas-view--split (head)
  "Return (BASIC . MODIFIERS) of the event symbol HEAD."
  (let ((name (symbol-name head))
        (mods nil))
    (while (string-match "\\`\\(S\\|C\\|M\\|down\\|drag\\|double\\|triple\\)-" name)
      (push (cdr (assoc (match-string 1 name)
                        '(("S" . shift) ("C" . ctrl) ("M" . meta) ("down" . down)
                          ("drag" . drag) ("double" . double)
                          ("triple" . triple))))
            mods)
      (setq name (substring name (match-end 0))))
    (cons (intern name) (nreverse mods))))

;;;; Keys

(defconst nl-canvas-view--named-keys
  '((left . "ArrowLeft") (right . "ArrowRight") (up . "ArrowUp")
    (down . "ArrowDown") (return . "Enter") (tab . "Tab")
    (backspace . "Backspace") (delete . "Delete") (deletechar . "Delete")
    (escape . "Escape") (home . "Home") (end . "End") (prior . "PageUp")
    (next . "PageDown") (insert . "Insert"))
  "DOM key values of Emacs function keys.")

(defun nl-canvas-view--key (event)
  "Return (KEY CODE MODIFIERS) of the DOM for the keyboard EVENT, or nil."
  (let (key mods)
    (cond ((memq event '(13 return kp-enter)) (setq key "Enter"))
          ((memq event '(9 tab)) (setq key "Tab"))
          ((memq event '(127 backspace)) (setq key "Backspace"))
          ((memq event '(27 escape)) (setq key "Escape"))
          ((symbolp event)
           (let ((split (nl-canvas-view--split event)))
             (setq key (cdr (assq (car split) nl-canvas-view--named-keys))
                   mods (cdr split))))
          ((and (integerp event) (>= event 32) (< event #x110000))
           (setq key (char-to-string event))
           (unless (equal key (downcase key)) (setq mods '(shift)))))
    (and key (list key nil mods))))

(defun nl-canvas-view--press (state key now)
  "Send keydown of KEY, a list (KEY CODE MODIFIERS), to STATE at NOW."
  (let* ((name (car key))
         (old (assoc name (nl-canvas-view--state-releases state)))
         (wait (if old (cdr nl-canvas-view-key-release)
                 (car nl-canvas-view-key-release))))
    (setf (nl-canvas-view--state-releases state)
          (cons (list name (nth 1 key) (nth 2 key) (+ now wait))
                (delq old (nl-canvas-view--state-releases state))))
    (nl-canvas-host-key (nl-canvas-view--state-host state)
                        'down name (nth 1 key) (nth 2 key))))

(defun nl-canvas-view-send-key ()
  "Send the key just typed to the page."
  (interactive)
  (let ((state nl-canvas-view--state)
        (key (nl-canvas-view--key last-command-event)))
    (when (and state key (not (nl-canvas-view--state-paused state)))
      (nl-canvas-view--press state key (float-time)))))

;;;; Mouse

(defun nl-canvas-view--position (posn scale &optional size)
  "Return (X . Y) canvas coordinates of POSN at image SCALE, or nil off the image.
SIZE is (WIDTH . HEIGHT) of the image on screen.  nemacs reports the size of
the object under the pointer but not the image, so SIZE identifies it there."
  (let ((xy (and (or (and (fboundp 'posn-image) (posn-image posn))
                     (and size (equal (nth 9 posn) size)))
                 (posn-object-x-y posn))))
    (and xy (cons (/ (car xy) scale) (/ (cdr xy) scale)))))

(defun nl-canvas-view--size (state)
  "Return (WIDTH . HEIGHT) of the image of STATE on screen, or nil."
  (let ((image (nl-canvas-view--state-image state)))
    (and image
         (cons (round (* nl-canvas-view-scale
                         (plist-get (cdr image) :data-width)))
               (round (* nl-canvas-view-scale
                         (plist-get (cdr image) :data-height)))))))

(defun nl-canvas-view--mouse (state type x y &optional button modifiers count)
  "Send the mouse TYPE (move down up wheel) at X, Y to STATE.
BUTTON is the button, or for `wheel' the vertical delta.  COUNT is the click
count of a release."
  (let ((host (nl-canvas-view--state-host state)))
    (if (eq type 'wheel)
        (nl-canvas-host-wheel host x y button nil modifiers)
      (nl-canvas-host-mouse host type x y button modifiers count))))

(defun nl-canvas-view--click (state x y now)
  "Note a left click at X, Y of STATE at NOW and return its click count.
nemacs makes no double click events, so they are timed here."
  (let ((old (nl-canvas-view--state-click state)))
    (if (and old (< (- now (nth 0 old)) 0.4)
             (< (abs (- x (nth 1 old))) 5) (< (abs (- y (nth 2 old))) 5))
        (progn (setf (nl-canvas-view--state-click state) nil)
               2)
      (setf (nl-canvas-view--state-click state) (list now x y))
      1)))

(defun nl-canvas-view-mouse (event)
  "Send the mouse EVENT to the page under it."
  (interactive "e")
  (let* ((head (if (consp event) (car event) event))
         (split (nl-canvas-view--split head))
         (basic (car split))
         (mods (cdr split))
         (posn (if (eq head 'mouse-movement) (event-start event) (event-end event)))
         (window (posn-window posn))
         (buffer (if (windowp window) (window-buffer window) (current-buffer)))
         (state (buffer-local-value 'nl-canvas-view--state buffer)))
    (when (and (windowp window) (memq 'down mods)
               (not (eq window (selected-window))))
      (select-window window))
    (when (and state (not (nl-canvas-view--state-paused state)))
      (let ((xy (nl-canvas-view--position posn nl-canvas-view-scale
                                          (nl-canvas-view--size state)))
            (keys (cl-remove-if-not (lambda (m) (memq m '(shift ctrl meta))) mods))
            (button (pcase basic ('mouse-2 1) ('mouse-3 2) (_ 0))))
        (when xy
          (let ((x (car xy)) (y (cdr xy)))
            (cond ((eq head 'mouse-movement)
                   (nl-canvas-view--mouse state 'move x y nil keys))
                  ((memq basic '(wheel-up mouse-4))
                   (nl-canvas-view--mouse state 'wheel x y -100))
                  ((memq basic '(wheel-down mouse-5))
                   (nl-canvas-view--mouse state 'wheel x y 100))
                  ((memq 'down mods)
                   (nl-canvas-view--mouse state 'down x y button keys))
                  (t (nl-canvas-view--mouse state 'move x y nil keys)
                     (nl-canvas-view--mouse
                      state 'up x y button keys
                      (and (= button 0)
                           (nl-canvas-view--click state x y (float-time))))))))))))

;;;; The mode

(defun nl-canvas-view-toggle-pause ()
  "Pause or continue the page."
  (interactive)
  (let ((state nl-canvas-view--state))
    (when state
      (setf (nl-canvas-view--state-paused state)
            (not (nl-canvas-view--state-paused state)))
      (nl-canvas-view--gc-update)
      (message "nl-canvas-view: %s"
               (if (nl-canvas-view--state-paused state) "paused" "running")))))

(defun nl-canvas-view-show-log ()
  "Show the console and error log of the page."
  (interactive)
  (when nl-canvas-view--state
    (display-buffer (nl-canvas-view--state-log nl-canvas-view--state))))

(defun nl-canvas-view-reload ()
  "Run the page of this buffer again."
  (interactive)
  (nl-canvas-view--stop-timer)
  (nl-canvas-view--start (car nl-canvas-view--source)
                         (cdr nl-canvas-view--source)))

(defvar nl-canvas-view-mode-map
  (let ((map (make-sparse-keymap))
        (i 32))
    (while (< i 127)
      (define-key map (vector i) #'nl-canvas-view-send-key)
      (setq i (1+ i)))
    (define-key map [remap self-insert-command] #'nl-canvas-view-send-key)
    (dolist (k (append (mapcar #'car nl-canvas-view--named-keys) '(kp-enter)))
      (dolist (prefix '("" "S-" "C-"))
        (define-key map (vector (intern (concat prefix (symbol-name k))))
                    #'nl-canvas-view-send-key)))
    (dolist (c '(9 13 127))
      (define-key map (vector c) #'nl-canvas-view-send-key))
    (dolist (button '("mouse-1" "mouse-2" "mouse-3"))
      (dolist (prefix '("" "down-" "drag-" "double-" "double-down-"
                        "double-drag-" "triple-" "triple-down-" "S-" "S-down-"
                        "C-" "C-down-"))
        (define-key map (vector (intern (concat prefix button)))
                    #'nl-canvas-view-mouse)))
    (dolist (e '(mouse-movement wheel-up wheel-down mouse-4 mouse-5
                                double-wheel-up double-wheel-down
                                triple-wheel-up triple-wheel-down))
      (define-key map (vector e) #'nl-canvas-view-mouse))
    (define-key map (kbd "C-c C-p") #'nl-canvas-view-toggle-pause)
    (define-key map (kbd "C-c C-l") #'nl-canvas-view-show-log)
    (define-key map (kbd "C-c C-r") #'nl-canvas-view-reload)
    (define-key map (kbd "C-c C-q") #'quit-window)
    map)
  "Keys of `nl-canvas-view-mode'.")

(define-derived-mode nl-canvas-view-mode special-mode "Canvas"
  "Major mode of a buffer running a canvas page."
  ;; nemacs' `define-derived-mode' does not install the map itself.
  (when (fboundp 'use-local-map)
    (use-local-map nl-canvas-view-mode-map))
  (setq-local cursor-type nil)
  (setq-local truncate-lines t)
  (setq-local track-mouse t)
  (add-hook 'kill-buffer-hook #'nl-canvas-view--stop-timer nil t)
  (add-hook 'change-major-mode-hook #'nl-canvas-view--stop-timer nil t))

(defun nl-canvas-view--start (source options)
  "Open the page SOURCE with OPTIONS in the current view buffer."
  (let* ((log (get-buffer-create
               (format "*nl-canvas-view log: %s*" (buffer-name))))
         (state (nl-canvas-view--state-make :buffer (current-buffer) :log log)))
    (setq nl-canvas-view--state state
          nl-canvas-view--source (cons source options))
    (with-current-buffer log
      (let ((inhibit-read-only t)) (erase-buffer)))
    (setf (nl-canvas-view--state-host state)
          ;; Translating a library makes much garbage: collecting it at the usual
          ;; threshold took four fifths of the time to open a three.js page.
          (let ((gc-cons-threshold (max gc-cons-threshold (or nl-canvas-view-gc-threshold 0))))
            (apply #'nl-canvas-host-open source
                   :console (lambda (level text)
                              (nl-canvas-view--log log (format "[%s] %s" level text)))
                   :error (lambda (text)
                            (setf (nl-canvas-view--state-errored state) text)
                            (nl-canvas-view--log log (concat "Error: " text)))
                   :time-limit nl-canvas-view-load-time-limit
                   :compile nl-canvas-view-compile
                   options)))
    (setf (nl-js-realm-time-limit
           (nl-canvas-host-realm (nl-canvas-view--state-host state)))
          nl-canvas-view-frame-time-limit)
    (when (nl-canvas-view--state-errored state)
      (message "nl-canvas-view: the page reported errors (C-c C-l)")
      (setf (nl-canvas-view--state-errored state) nil))
    (nl-canvas-view--render state)
    (unless (nl-canvas-view--state-image state)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "The page has no canvas.\n")))
    (nl-canvas-view--schedule state (/ 1.0 nl-canvas-view-fps))
    (push state nl-canvas-view--states)
    (nl-canvas-view--gc-update)
    state))

(defun nl-canvas-view--open (source name options)
  "Show the page SOURCE in a new view buffer for NAME with OPTIONS."
  (let ((buffer (generate-new-buffer (format "*canvas: %s*" name))))
    (switch-to-buffer buffer)
    (nl-canvas-view-mode)
    (condition-case err
        (nl-canvas-view--start source options)
      (error (kill-buffer buffer)
             (signal (car err) (cdr err))))
    buffer))

;;;###autoload
(defun nl-canvas-view-file (file &rest options)
  "Run the HTML page or script FILE in a buffer and return the buffer.
OPTIONS are passed to `nl-canvas-host-open'."
  (interactive "fCanvas page: ")
  (let ((file (expand-file-name file)))
    (unless (file-readable-p file)
      (user-error "Cannot read %s" file))
    (nl-canvas-view--open file (file-name-nondirectory file) options)))

;;;###autoload
(defun nl-canvas-view-source (source &optional name &rest options)
  "Run the page or script text SOURCE in a buffer and return the buffer.
NAME labels the buffer; OPTIONS are passed to `nl-canvas-host-open'."
  (nl-canvas-view--open source (or name "source") options))

(provide 'nl-canvas-view)
;;; nl-canvas-view.el ends here
