;;; nl-canvas-window.el --- Show and animate a canvas in a window -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `nl-canvas-window-animate' shows an `nl-canvas' picture in a buffer and
;; calls a function for every frame; `nl-canvas-window-show' shows a still one.
;; Other content comes in through a `nl-canvas-window-client'
;; (`nl-canvas-window-open'): one timer drives it, keys and mouse go to it.

;;; Code:

(require 'cl-lib)
(require 'nl-canvas)
(require 'nl-canvas-cache)
(require 'nl-canvas-image)

(defgroup nl-canvas-window nil
  "Canvas pictures in a buffer."
  :group 'multimedia)

(defcustom nl-canvas-window-fps 60
  "Wanted frames per second."
  :type 'number)

(defcustom nl-canvas-window-scale 1
  "Image pixels per canvas pixel."
  :type 'number)

(defcustom nl-canvas-window-data-type 'vector
  "Pixel data of canvas images, see `nl-canvas-image-data-type'.
In nemacs a vector is converted natively, about 70 times faster than a string."
  :type '(choice (const vector) (const string)))

(defcustom nl-canvas-window-ready-data-type
  (if (boundp 'nelisp-version) 'opaque 'string)
  "Image data used for pictures whose bytes are ready, see `nl-canvas-image'.
With `string' the frames of the GPU go to the image without a loop over the
pixels.  `opaque' does so only for frames known to be opaque and takes a vector
for others: putting a translucent frame over its background is slower with
strings in nemacs, where this is the default."
  :type '(choice (const vector) (const string) (const opaque)))

(defun nl-canvas-window--data-type (picture)
  "The image data type for PICTURE, `vector' or `string'."
  (cond ((not (nl-canvas--ready-p picture)) nl-canvas-window-data-type)
        ((and (not (eq nl-canvas-window-ready-data-type 'vector))
              (nl-canvas--over-p picture))
         'string)
        ((not (eq nl-canvas-window-ready-data-type 'opaque)) nl-canvas-window-ready-data-type)
        ((eq t (nth 2 (nl-canvas--canvas-frame picture))) 'string)
        (t 'vector)))

(defcustom nl-canvas-window-gc-threshold (* 64 1024 1024)
  "`gc-cons-threshold' while a canvas plays in a window, or nil.
Every frame is a new string (2 MB at 800x600, 8 MB at 1920x1080), so the usual
threshold collects garbage at each frame.  The value in force before comes back
when none plays: paused, stopped, not shown or killed.  A larger value of the
user is never lowered.  Emacs may use about this much more memory meanwhile."
  :type '(choice (const :tag "Leave it alone" nil) integer))

(defcustom nl-canvas-window-key-release '(0.6 . 0.15)
  "Seconds without repeat after which keyup is sent: (FIRST . REPEATING)."
  :type '(cons number number))

(defvar nl-canvas-window-visible-function #'nl-canvas-window--window-p
  "Function (BUFFER) telling whether the canvas in BUFFER is on screen.")

(defconst nl-canvas-window--max-step 100.0
  "Most milliseconds of its time that one tick advances the content.")

(cl-defstruct nl-canvas-window-client
  "What a window shows.  A nil slot is ignored.
ADVANCE (TIME-MS) runs one frame.  PICTURE () returns nil or a plist
:picture :width :height :changed :rect, as `nl-canvas-host-canvas' does.
KEY (TYPE KEY CODE MODIFIERS) takes the key values of the DOM, TYPE down or
up.  MOUSE (TYPE X Y BUTTON MODIFIERS COUNT) takes move, down, up or wheel;
for wheel BUTTON is the vertical delta.  CLOSE () is called once at the end."
  advance picture key mouse close)

(cl-defstruct (nl-canvas-window--state (:constructor nl-canvas-window--state-make)
                                       (:copier nil))
  client buffer label log timer image picture
  (time 0.0)                            ; content time, milliseconds
  last                                  ; clock of the previous running tick
  paused stopped
  (frames 0)
  drawn                                 ; seconds of work, nil when not counted
  releases                              ; (KEY CODE MODIFIERS DEADLINE)
  click)                                ; (CLOCK X Y) of the last left click

(defvar-local nl-canvas-window--state nil)

;;;; The log

(defun nl-canvas-window--log (log text)
  "Append TEXT to the buffer LOG, keeping its size bounded."
  (when (buffer-live-p log)
    (with-current-buffer log
      (let ((inhibit-read-only t))
        (goto-char (point-max))
        (insert text "\n")
        (when (> (buffer-size) 200000)
          (delete-region (point-min) (- (point-max) 100000)))))))

(defun nl-canvas-window--log-buffer (state)
  "The log buffer of STATE, made when first needed."
  (let ((log (nl-canvas-window--state-log state)))
    (if (buffer-live-p log)
        log
      (setf (nl-canvas-window--state-log state)
            (get-buffer-create
             (format "*nl-canvas-window log: %s*"
                     (buffer-name (nl-canvas-window--state-buffer state))))))))

;;;; Scheduling

(defun nl-canvas-window--delay (period elapsed)
  "Seconds to wait after a tick that took ELAPSED, for ticks every PERIOD.
The wait is never zero, so late frames are dropped and input gets its turn:
events are read before the next timer runs."
  (max (- period elapsed) 0.001))

(defun nl-canvas-window--window-p (buffer)
  "Return non-nil when some window shows BUFFER."
  (condition-case nil
      (get-buffer-window buffer t)
    (error t)))

(defun nl-canvas-window--advance (state now)
  "Advance the content of STATE to the clock value NOW (seconds).
At most one animation frame runs; a long gap is not made up."
  (let* ((advance (nl-canvas-window-client-advance
                   (nl-canvas-window--state-client state)))
         (last (nl-canvas-window--state-last state))
         (step (if last
                   (max 0.0 (min nl-canvas-window--max-step (* 1000.0 (- now last))))
                 (/ 1000.0 nl-canvas-window-fps)))
         (time (+ (nl-canvas-window--state-time state) step)))
    (setf (nl-canvas-window--state-last state) now
          (nl-canvas-window--state-time state) time)
    (when advance (funcall advance time))))

(defun nl-canvas-window--fail (state message)
  "Stop the animation of STATE and say MESSAGE once."
  (unless (nl-canvas-window--state-stopped state)
    (setf (nl-canvas-window--state-stopped state) t)
    (nl-canvas-window--log (nl-canvas-window--log-buffer state)
                           (format "Animation stopped: %s" message))
    (message "%s: animation stopped (C-c C-l for the log): %s"
             (nl-canvas-window--state-label state) message)))

(defun nl-canvas-window--send-key (state type key)
  "Give the client of STATE the TYPE event of KEY, a list (KEY CODE MODIFIERS)."
  (let ((f (nl-canvas-window-client-key (nl-canvas-window--state-client state))))
    (when f (funcall f type (nth 0 key) (nth 1 key) (nth 2 key)))))

(defun nl-canvas-window--release-keys (state now)
  "Send keyup for the keys of STATE whose deadline is before NOW."
  (let (keep due)
    (dolist (r (nl-canvas-window--state-releases state))
      (if (> (nth 3 r) now) (push r keep) (push r due)))
    (setf (nl-canvas-window--state-releases state) (nreverse keep))
    (dolist (r due)
      (nl-canvas-window--send-key state 'up r))))

(defvar nl-canvas-window--states nil
  "The states of the canvases which have a buffer.")

(defvar nl-canvas-window--gc nil
  "(BEFORE . SET) while `gc-cons-threshold' is raised, else nil.")

(defun nl-canvas-window--playing-p (state)
  (let ((buffer (nl-canvas-window--state-buffer state)))
    (and (buffer-live-p buffer)
         (nl-canvas-window-client-advance (nl-canvas-window--state-client state))
         (nl-canvas-window--state-timer state)
         (not (nl-canvas-window--state-paused state))
         (not (nl-canvas-window--state-stopped state))
         (funcall nl-canvas-window-visible-function buffer))))

(defun nl-canvas-window--gc-update ()
  "Raise `gc-cons-threshold' while a canvas plays, else put it back."
  (if (and nl-canvas-window-gc-threshold
           (cl-some #'nl-canvas-window--playing-p nl-canvas-window--states))
      (unless nl-canvas-window--gc
        (when (< gc-cons-threshold nl-canvas-window-gc-threshold)
          (setq nl-canvas-window--gc
                (cons gc-cons-threshold nl-canvas-window-gc-threshold)
                gc-cons-threshold nl-canvas-window-gc-threshold)))
    (when nl-canvas-window--gc
      ;; A value which somebody else set meanwhile stays.
      (when (= gc-cons-threshold (cdr nl-canvas-window--gc))
        (setq gc-cons-threshold (car nl-canvas-window--gc)))
      (setq nl-canvas-window--gc nil))))

(defun nl-canvas-window--step (state now)
  "Do the work of one tick of STATE at the clock value NOW."
  (condition-case err
      (progn
        (nl-canvas-window--release-keys state now)
        (if (or (nl-canvas-window--state-paused state)
                (nl-canvas-window--state-stopped state))
            (setf (nl-canvas-window--state-last state) nil)
          ;; What the frame drew before it failed is still shown.
          (condition-case failure
              (nl-canvas-window--advance state now)
            ((error quit)
             (nl-canvas-window--fail state (error-message-string failure)))))
        (nl-canvas-window--render state))
    ((error quit)
     (nl-canvas-window--fail state (error-message-string err))))
  (nl-canvas-window--gc-update))

(defun nl-canvas-window--schedule (state delay)
  "Run the next tick of STATE after DELAY seconds."
  (let ((timer (nl-canvas-window--state-timer state)))
    (when timer (cancel-timer timer)))
  (setf (nl-canvas-window--state-timer state)
        (run-with-timer delay nil #'nl-canvas-window--tick state)))

(defun nl-canvas-window--tick (state)
  "Timer function of STATE."
  (let ((buffer (nl-canvas-window--state-buffer state)))
    (if (not (buffer-live-p buffer))
        ;; Where killing a buffer runs no hook.
        (nl-canvas-window--end state)
      (if (not (funcall nl-canvas-window-visible-function buffer))
          (progn (setf (nl-canvas-window--state-last state) nil)
                 (nl-canvas-window--gc-update)
                 (nl-canvas-window--schedule state 0.25))
        (let ((start (float-time)))
          (nl-canvas-window--step state start)
          (nl-canvas-window--count state (- (float-time) start))
          (nl-canvas-window--schedule
           state (nl-canvas-window--delay (/ 1.0 nl-canvas-window-fps)
                                        (- (float-time) start))))))))

(defun nl-canvas-window--count (state seconds)
  "Add SECONDS of work to STATE and compile the loops when it is enough."
  (let ((sum (nl-canvas-window--state-drawn state)))
    (when sum
      (setq sum (+ sum seconds))
      (setf (nl-canvas-window--state-drawn state)
            (and (< sum nl-canvas-cache-after) sum))
      (when (and (>= sum nl-canvas-cache-after) (nl-canvas-cache--functions))
        (unless (nl-canvas-cache-load) (nl-canvas-cache-now))))))

(defun nl-canvas-window--end (state)
  "Forget STATE and tell its client, once."
  (when (memq state nl-canvas-window--states)
    (setq nl-canvas-window--states (delq state nl-canvas-window--states))
    (nl-canvas-window--gc-update)
    (let ((close (nl-canvas-window-client-close
                  (nl-canvas-window--state-client state))))
      (when close (funcall close)))))

(defun nl-canvas-window--stop-timer ()
  "End the timer of the current buffer."
  (let ((state nl-canvas-window--state))
    (when state
      (when (nl-canvas-window--state-timer state)
        (cancel-timer (nl-canvas-window--state-timer state)))
      (setf (nl-canvas-window--state-timer state) nil
            (nl-canvas-window--state-buffer state) nil)
      (nl-canvas-window--end state))))

;;;; Display

(defun nl-canvas-window--render (state &optional all)
  "Bring the image in the buffer of STATE up to date.
With ALL the whole picture is converted again, changed or not."
  (let* ((get (nl-canvas-window-client-picture
               (nl-canvas-window--state-client state)))
         (shown (and get (funcall get)))
         (buffer (nl-canvas-window--state-buffer state)))
    (when (and shown (or all (plist-get shown :changed)) (buffer-live-p buffer))
      (let* ((picture (plist-get shown :picture))
             (image (nl-canvas-window--state-image state))
             (data-type (nl-canvas-window--data-type picture))
             (same (and image (eq picture (nl-canvas-window--state-picture state))
                        ;; A string takes either kind of picture.
                        (or (and (eq data-type 'vector)
                                 (not (and (eq nl-canvas-window-ready-data-type 'opaque)
                                           (stringp (plist-get (cdr image) :data)))))
                            (stringp (plist-get (cdr image) :data))
                            (not (eq (plist-get (cdr image) :type) 'canvas)))
                        (eql (plist-get (cdr image) :data-width)
                             (plist-get shown :width))
                        (eql (plist-get (cdr image) :data-height)
                             (plist-get shown :height)))))
        (cl-incf (nl-canvas-window--state-frames state))
        (if same
            (apply #'nl-canvas-image-refresh image picture
                   (and (not all) (plist-get shown :rect)))
          (let ((nl-canvas-image-data-type data-type))
            (setq image (nl-canvas-image picture :scale nl-canvas-window-scale
                                         :pointer 'arrow)))
          (setf (nl-canvas-window--state-image state) image
                (nl-canvas-window--state-picture state) picture)
          (with-current-buffer buffer
            (let ((inhibit-read-only t))
              (erase-buffer)
              (insert (propertize "#" 'display image 'rear-nonsticky '(display)))
              (goto-char (point-min)))))
        (when (fboundp 'force-window-update)
          (force-window-update buffer))))))

;;;; Events

;; Parsed from the names, so that this also works without the event functions.
(defun nl-canvas-window--split (head)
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

(defconst nl-canvas-window--named-keys
  '((left . "ArrowLeft") (right . "ArrowRight") (up . "ArrowUp")
    (down . "ArrowDown") (return . "Enter") (tab . "Tab")
    (backspace . "Backspace") (delete . "Delete") (deletechar . "Delete")
    (escape . "Escape") (home . "Home") (end . "End") (prior . "PageUp")
    (next . "PageDown") (insert . "Insert"))
  "DOM key values of Emacs function keys.")

(defun nl-canvas-window--key (event)
  "Return (KEY CODE MODIFIERS) of the DOM for the keyboard EVENT, or nil."
  (let (key mods)
    (cond ((memq event '(13 return kp-enter)) (setq key "Enter"))
          ((memq event '(9 tab)) (setq key "Tab"))
          ((memq event '(127 backspace)) (setq key "Backspace"))
          ((memq event '(27 escape)) (setq key "Escape"))
          ((symbolp event)
           (let ((split (nl-canvas-window--split event)))
             (setq key (cdr (assq (car split) nl-canvas-window--named-keys))
                   mods (cdr split))))
          ((and (integerp event) (>= event 32) (< event #x110000))
           (setq key (char-to-string event))
           (unless (equal key (downcase key)) (setq mods '(shift)))))
    (and key (list key nil mods))))

(defun nl-canvas-window--press (state key now)
  "Send keydown of KEY, a list (KEY CODE MODIFIERS), to STATE at NOW."
  (let* ((name (car key))
         (old (assoc name (nl-canvas-window--state-releases state)))
         (wait (if old (cdr nl-canvas-window-key-release)
                 (car nl-canvas-window-key-release))))
    (setf (nl-canvas-window--state-releases state)
          (cons (list name (nth 1 key) (nth 2 key) (+ now wait))
                (delq old (nl-canvas-window--state-releases state))))
    (nl-canvas-window--send-key state 'down key)))

(defun nl-canvas-window-send-key ()
  "Send the key just typed to the content of the window."
  (interactive)
  (let ((state nl-canvas-window--state)
        (key (nl-canvas-window--key last-command-event)))
    (when (and state key (not (nl-canvas-window--state-paused state)))
      (nl-canvas-window--press state key (float-time)))))

;;;; Mouse

(defun nl-canvas-window--position (posn scale &optional size)
  "Return (X . Y) canvas coordinates of POSN at image SCALE, or nil off the image.
SIZE is (WIDTH . HEIGHT) of the image on screen.  nemacs reports the size of
the object under the pointer but not the image, so SIZE identifies it there."
  (let ((xy (and (or (and (fboundp 'posn-image) (posn-image posn))
                     (and size (equal (nth 9 posn) size)))
                 (posn-object-x-y posn))))
    (and xy (cons (/ (car xy) scale) (/ (cdr xy) scale)))))

(defun nl-canvas-window--size (state)
  "Return (WIDTH . HEIGHT) of the image of STATE on screen, or nil."
  (let ((image (nl-canvas-window--state-image state)))
    (and image
         (cons (round (* nl-canvas-window-scale
                         (plist-get (cdr image) :data-width)))
               (round (* nl-canvas-window-scale
                         (plist-get (cdr image) :data-height)))))))

(defun nl-canvas-window--mouse (state type x y &optional button modifiers count)
  "Send the mouse TYPE (move down up wheel) at X, Y to STATE.
BUTTON is the button, or for `wheel' the vertical delta.  COUNT is the click
count of a release."
  (let ((f (nl-canvas-window-client-mouse (nl-canvas-window--state-client state))))
    (when f (funcall f type x y button modifiers count))))

(defun nl-canvas-window--click (state x y now)
  "Note a left click at X, Y of STATE at NOW and return its click count.
nemacs makes no double click events, so they are timed here."
  (let ((old (nl-canvas-window--state-click state)))
    (if (and old (< (- now (nth 0 old)) 0.4)
             (< (abs (- x (nth 1 old))) 5) (< (abs (- y (nth 2 old))) 5))
        (progn (setf (nl-canvas-window--state-click state) nil)
               2)
      (setf (nl-canvas-window--state-click state) (list now x y))
      1)))

(defun nl-canvas-window-mouse (event)
  "Send the mouse EVENT to the content under it."
  (interactive "e")
  (let* ((head (if (consp event) (car event) event))
         (split (nl-canvas-window--split head))
         (basic (car split))
         (mods (cdr split))
         (posn (if (eq head 'mouse-movement) (event-start event) (event-end event)))
         (window (posn-window posn))
         (buffer (if (windowp window) (window-buffer window) (current-buffer)))
         (state (buffer-local-value 'nl-canvas-window--state buffer)))
    (when (and (windowp window) (memq 'down mods)
               (not (eq window (selected-window))))
      (select-window window))
    (when (and state (not (nl-canvas-window--state-paused state)))
      (let ((xy (nl-canvas-window--position posn nl-canvas-window-scale
                                          (nl-canvas-window--size state)))
            (keys (cl-remove-if-not (lambda (m) (memq m '(shift ctrl meta))) mods))
            (button (pcase basic ('mouse-2 1) ('mouse-3 2) (_ 0))))
        (when xy
          (let ((x (car xy)) (y (cdr xy)))
            (cond ((eq head 'mouse-movement)
                   (nl-canvas-window--mouse state 'move x y nil keys))
                  ((memq basic '(wheel-up mouse-4))
                   (nl-canvas-window--mouse state 'wheel x y -100))
                  ((memq basic '(wheel-down mouse-5))
                   (nl-canvas-window--mouse state 'wheel x y 100))
                  ((memq 'down mods)
                   (nl-canvas-window--mouse state 'down x y button keys))
                  (t (nl-canvas-window--mouse state 'move x y nil keys)
                     (nl-canvas-window--mouse
                      state 'up x y button keys
                      (and (= button 0)
                           (nl-canvas-window--click state x y (float-time))))))))))))

;;;; The mode

(defun nl-canvas-window-toggle-pause ()
  "Pause or continue the animation."
  (interactive)
  (let ((state nl-canvas-window--state))
    (when state
      (setf (nl-canvas-window--state-paused state)
            (not (nl-canvas-window--state-paused state)))
      (nl-canvas-window--gc-update)
      (message "%s: %s" (nl-canvas-window--state-label state)
               (if (nl-canvas-window--state-paused state) "paused" "running")))))

(defun nl-canvas-window-show-log ()
  "Show the log of the canvas in this buffer."
  (interactive)
  (when nl-canvas-window--state
    (display-buffer (nl-canvas-window--log-buffer nl-canvas-window--state))))

(defun nl-canvas-window--define-keys (map send mouse pause log)
  "Bind in MAP the keys to SEND, the events to MOUSE, and PAUSE and LOG."
  (let ((i 32))
    (while (< i 127)
      (define-key map (vector i) send)
      (setq i (1+ i))))
  (define-key map [remap self-insert-command] send)
  (dolist (k (append (mapcar #'car nl-canvas-window--named-keys) '(kp-enter)))
    (dolist (prefix '("" "S-" "C-"))
      (define-key map (vector (intern (concat prefix (symbol-name k)))) send)))
  (dolist (c '(9 13 127))
    (define-key map (vector c) send))
  (dolist (button '("mouse-1" "mouse-2" "mouse-3"))
    (dolist (prefix '("" "down-" "drag-" "double-" "double-down-"
                      "double-drag-" "triple-" "triple-down-" "S-" "S-down-"
                      "C-" "C-down-"))
      (define-key map (vector (intern (concat prefix button))) mouse)))
  (dolist (e '(mouse-movement wheel-up wheel-down mouse-4 mouse-5
                              double-wheel-up double-wheel-down
                              triple-wheel-up triple-wheel-down))
    (define-key map (vector e) mouse))
  (define-key map (kbd "C-c C-p") pause)
  (define-key map (kbd "C-c C-l") log)
  (define-key map (kbd "C-c C-q") #'quit-window)
  map)

(defvar nl-canvas-window-mode-map
  (nl-canvas-window--define-keys (make-sparse-keymap)
                                 #'nl-canvas-window-send-key
                                 #'nl-canvas-window-mouse
                                 #'nl-canvas-window-toggle-pause
                                 #'nl-canvas-window-show-log)
  "Keys of `nl-canvas-window-mode'.")

(define-derived-mode nl-canvas-window-mode special-mode "Canvas"
  "Major mode of a buffer showing a canvas."
  ;; nemacs' `define-derived-mode' does not install the map itself.
  (when (fboundp 'use-local-map)
    (use-local-map nl-canvas-window-mode-map))
  (setq-local cursor-type nil)
  (setq-local truncate-lines t)
  (setq-local track-mouse t)
  (add-hook 'kill-buffer-hook #'nl-canvas-window--stop-timer nil t)
  (add-hook 'change-major-mode-hook #'nl-canvas-window--stop-timer nil t))

(defun nl-canvas-window--attach (client label &optional log)
  "Show CLIENT in the current buffer and return its state.
LABEL starts the messages; LOG is the log buffer, else one is made on demand."
  (let ((state (nl-canvas-window--state-make :client client :label label
                                             :buffer (current-buffer) :log log)))
    (setq nl-canvas-window--state state)
    (nl-canvas-cache-start)
    (when nl-canvas-cache-directory
      (setf (nl-canvas-window--state-drawn state) 0.0))
    (nl-canvas-window--render state)
    (push state nl-canvas-window--states)
    ;; A still picture needs no timer; keys need one for their release.
    (when (or (nl-canvas-window-client-advance client)
              (nl-canvas-window-client-key client))
      (nl-canvas-window--schedule state (/ 1.0 nl-canvas-window-fps)))
    (nl-canvas-window--gc-update)
    state))

;;;###autoload
(defun nl-canvas-window-open (name client)
  "Show CLIENT, a `nl-canvas-window-client', in a new buffer for NAME.
Return the buffer."
  (let ((buffer (generate-new-buffer (format "*canvas: %s*" name))))
    (switch-to-buffer buffer)
    (nl-canvas-window-mode)
    (condition-case err
        (nl-canvas-window--attach client "nl-canvas-window")
      (error (kill-buffer buffer)
             (signal (car err) (cdr err))))
    buffer))

(defun nl-canvas-window--union (a b)
  "The rectangle holding A and B: each nil (empty), t (all) or (X Y W H)."
  (cond ((not a) b)
        ((not b) a)
        ((or (eq a t) (eq b t)) t)
        (t (let ((x (min (nth 0 a) (nth 0 b)))
                 (y (min (nth 1 a) (nth 1 b))))
             (list x y
                   (- (max (+ (nth 0 a) (nth 2 a)) (+ (nth 0 b) (nth 2 b))) x)
                   (- (max (+ (nth 1 a) (nth 3 a)) (+ (nth 1 b) (nth 3 b))) y))))))

(defun nl-canvas-window--canvas-client (canvas draw options)
  "The client showing CANVAS, drawn by DRAW, with the OPTIONS of `animate'."
  (let ((dirty t))
    (make-nl-canvas-window-client
     :advance (and draw
                   (lambda (time)
                     (let ((drawn (funcall draw canvas time)))
                       (setq dirty (nl-canvas-window--union dirty drawn)))))
     :picture (lambda ()
                (let ((drawn dirty))
                  (setq dirty nil)
                  (list :picture canvas
                        :width (nl-canvas-width canvas)
                        :height (nl-canvas-height canvas)
                        :changed (and drawn t)
                        :rect (and (consp drawn) drawn))))
     :key (plist-get options :key)
     :mouse (plist-get options :mouse)
     :close (plist-get options :close))))

;;;###autoload
(defun nl-canvas-window-animate (name canvas draw &rest options)
  "Animate CANVAS in a new buffer for NAME and return the buffer.
DRAW is called with CANVAS and the time in milliseconds for every frame and
returns nil when nothing changed, t when all did, else (X Y WIDTH HEIGHT).
OPTIONS are :key, :mouse and :close, functions as the slots of
`nl-canvas-window-client'."
  (nl-canvas-window-open
   name (nl-canvas-window--canvas-client canvas draw options)))

;;;###autoload
(defun nl-canvas-window-show (name canvas)
  "Show the still picture CANVAS in a new buffer for NAME and return it."
  (nl-canvas-window-open
   name (nl-canvas-window--canvas-client canvas nil nil)))

(defun nl-canvas-window-refresh (buffer)
  "Show the canvas in BUFFER again, after drawing outside a frame."
  (let ((state (buffer-local-value 'nl-canvas-window--state buffer)))
    (when state
      (nl-canvas-window--render state t))))

(provide 'nl-canvas-window)
;;; nl-canvas-window.el ends here
