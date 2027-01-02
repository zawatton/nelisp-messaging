;;; nl-canvas-host.el --- Run JavaScript canvas programs in Lisp  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Runs an HTML page or a JavaScript file that draws on a canvas, with nl-js,
;; nl-canvas and nl-image, on NeLisp and GNU Emacs.  The caller drives the
;; clock and sends input; frames are nl-canvas pictures.
;;
;;   (setq host (nl-canvas-host-open "game.html"))
;;   (nl-canvas-host-frame host 100)
;;   (nl-canvas-write-png (plist-get (nl-canvas-host-canvas host) :picture) "f.png")

;;; Code:

(require 'cl-lib)
(require 'nl-js)
(require 'nl-canvas)
(require 'nl-canvas-host-js)
(require 'nl-canvas-host-objects)
(require 'nl-canvas-host-2d)
(require 'nl-canvas-host-dom)
(require 'nl-canvas-host-html)
(require 'nl-canvas-host-compile)

(defvar nl-canvas-host--drawn-for (make-hash-table :test 'eq :weakness 'key)
  "Seconds the frames of a host took, while its loops may still be compiled.")

(defconst nl-canvas-host--frame-ms (/ 1000.0 60)
  "Milliseconds between animation frames.")

(defconst nl-canvas-host--max-frames 200000
  "Most animation frames of one call of `nl-canvas-host-frame'.")

(defmacro nl-canvas-host--public (&rest body)
  "Run BODY and let only `nl-canvas-host-error' out."
  (declare (indent 0) (debug t))
  `(condition-case err
       (progn ,@body)
     (nl-canvas-host-error (signal (car err) (cdr err)))
     (error (nl-canvas-host--error "%s" (error-message-string err)))))

(defun nl-canvas-host--with (host function)
  "Call FUNCTION with HOST and its realm current."
  (nl-js--call-in
   (nl-canvas-host-realm host)
   (lambda ()
     (let ((nl-canvas-host--current host))
       (funcall function)))))

(defvar nl-js-byte-compile)

(defmacro nl-canvas-host--compiling (&rest body)
  "Run BODY; nl-js byte compiles in it only when a compiler can be loaded."
  (declare (indent 0) (debug t))
  `(let ((nl-js-byte-compile (and nl-js-byte-compile
                                 (fboundp 'locate-library)
                                 (locate-library "bytecomp")
                                 t)))
     ,@body))

(defmacro nl-canvas-host--running (host &rest body)
  "Run BODY, JavaScript of HOST, and report what it throws or overruns."
  (declare (indent 1) (debug t))
  `(let ((nl-canvas-host--current ,host))
     (condition-case err
         (progn ,@body)
       (nl-js-uncaught
        (nl-canvas-host--report ,host (format "Uncaught %s" (nth 1 err))))
       (nl-js-limit
        (nl-canvas-host--report ,host "Script stopped: step or time limit reached"))
       (nl-canvas-error
        (nl-canvas-host--report ,host (format "Canvas error: %s" (nth 2 err))))
       (nl-canvas-host-error
        (nl-canvas-host--report ,host (nth 1 err))))))

;;;; Scripts

(defconst nl-canvas-host--random
  "(function(){var s=SEED>>>0;Math.random=function(){s=(s+0x6D2B79F5)>>>0;var t=s;
t=Math.imul(t^(t>>>15),t|1);t^=t+Math.imul(t^(t>>>7),t|61);return((t^(t>>>14))>>>0)/4294967296;};})();"
  "Mulberry32 as Math.random.")

(defconst nl-canvas-host--promises
  "function createImageBitmap(...a){return new Promise((ok,no)=>{try{ok(__nlBitmap(...a))}catch(e){no(e)}})}
OffscreenCanvas.prototype.convertToBlob=function(){return new Promise(ok=>ok(__nlBlob(this)))};
HTMLImageElement.prototype.decode=function(){return new Promise((ok,no)=>{
if(this.complete&&this.naturalWidth)ok();else{this.addEventListener('load',()=>ok());this.addEventListener('error',no)}})};"
  "The parts of the DOM that return promises.")

(defconst nl-canvas-host--audio
  "(function(){
function param(){return{value:0,setValueAtTime(){return this},linearRampToValueAtTime(){return this},
exponentialRampToValueAtTime(){return this},setTargetAtTime(){return this},cancelScheduledValues(){return this}}}
function node(){return{connect(x){return x},disconnect(){},start(){},stop(){},frequency:param(),gain:param(),
detune:param(),pan:param(),Q:param(),playbackRate:param(),type:'sine',buffer:null,loop:false,
addEventListener(){},setPeriodicWave(){}}}
globalThis.Audio=function(src){__nlWarn('Audio');return{src:src||'',volume:1,currentTime:0,loop:false,muted:false,
paused:true,play(){return Promise.resolve()},pause(){},load(){},cloneNode(){return new Audio(this.src)},
addEventListener(){},removeEventListener(){},canPlayType(){return ''}}};
globalThis.AudioContext=function(){__nlWarn('AudioContext');return{currentTime:0,state:'running',sampleRate:44100,
destination:node(),createOscillator:node,createGain:node,createBiquadFilter:node,createStereoPanner:node,
createBufferSource:node,createDynamicsCompressor:node,createAnalyser:node,
createBuffer(c,n){var d=new Float32Array(Math.min(n|0,1048576));return{getChannelData(){return d},duration:0}},
decodeAudioData(){return new Promise(function(){})},resume(){return Promise.resolve()},
suspend(){return Promise.resolve()},close(){return Promise.resolve()}}};
globalThis.webkitAudioContext=globalThis.AudioContext;})();"
  "Silent stand-ins for sound.")

(defconst nl-canvas-host--fetch "
(function () {
  const read = globalThis.__nlRead; delete globalThis.__nlRead;
  const utf8 = s => decodeURIComponent(s.replace(/[\\s\\S]/g, c => '%' + (256 + c.charCodeAt(0)).toString(16).slice(1)));
  class Headers {
    constructor(type) { this.type = type; }
    get(name) { return String(name).toLowerCase() === 'content-type' ? this.type : null; }
    has(name) { return this.get(name) !== null; }
  }
  class Request {
    constructor(url, options) {
      this.url = String(url && url.url !== undefined ? url.url : url);
      this.method = (options && options.method) || 'GET';
    }
  }
  class Response {
    constructor(url, type, body) {
      this.url = url; this.body = body; this.ok = body !== null;
      this.status = this.ok ? 200 : 404; this.statusText = this.ok ? 'OK' : 'Not Found';
      this.headers = new Headers(type);
    }
    bytes_() { const b = this.body || '', a = new Uint8Array(b.length); for (let i = 0; i < b.length; i++) a[i] = b.charCodeAt(i); return a; }
    arrayBuffer() { return Promise.resolve(this.bytes_().buffer); }
    text() { return Promise.resolve(utf8(this.body || '')); }
    json() { return this.text().then(t => JSON.parse(t)); }
    blob() { return Promise.resolve({ size: (this.body || '').length, type: this.headers.type }); }
    clone() { return new Response(this.url, this.headers.type, this.body); }
  }
  globalThis.Headers = Headers; globalThis.Request = Request; globalThis.Response = Response;
  globalThis.fetch = function (input) {
    const url = new Request(input).url, found = read(url);
    if (found === null) return Promise.reject(new TypeError('Failed to fetch'));
    return Promise.resolve(new Response(url, found[0], found[1]));
  };
})();"
  "fetch for what a page can read: data: addresses and the files beside it.")

(defun nl-canvas-host--read-for-page (url)
  "The global __nlRead: [TYPE BYTES-AS-TEXT] of URL, or null."
  (let* ((address (nl-canvas-host--str url))
         (bytes (nl-canvas-host-res-read
                 (nl-canvas-host-root nl-canvas-host--current) address)))
    (if (not bytes)
        :null
      (nl-canvas-host--array
       (list (nl-canvas-host--js-string
              (cond ((string-prefix-p "data:" address)
                     (car (nl-canvas-host-res-data-url address)))
                    ((string-suffix-p ".json" address) "application/json")
                    ((string-suffix-p ".png" address) "image/png")
                    ((string-suffix-p ".gif" address) "image/gif")
                    (t "text/plain")))
             (nl-canvas-host--js-string (concat (append bytes nil))))))))

(defconst nl-canvas-host--finalization
  "(function () {
  if (typeof WeakRef === 'undefined') {
    const targets = new WeakMap();
    globalThis.WeakRef = class WeakRef {
      constructor(target) {
        if (Object(target) !== target) throw new TypeError('WeakRef target must be an object');
        targets.set(this, target);
      }
      deref() { return targets.get(this); }
    };
  }
  if (typeof FinalizationRegistry !== 'undefined') return;
  globalThis.FinalizationRegistry = class FinalizationRegistry {
    constructor(cleanup) { if (typeof cleanup !== 'function') throw new TypeError('cleanup must be a function'); }
    register() {}
    unregister() { return false; }
  };
})();"
  "A WeakRef that keeps its target and a FinalizationRegistry that never calls
back, both of which a browser that collects nothing also shows.")

(defun nl-canvas-host--prelude (host source seed)
  "Run in HOST the helper scripts that SOURCE needs, and seed it with SEED."
  (let ((realm (nl-canvas-host-realm host))
        (case-fold-search nil))
    (nl-canvas-host--running host
      (when seed
        (nl-js-run realm (replace-regexp-in-string
                          "SEED" (number-to-string (logand seed #xffffffff))
                          nl-canvas-host--random t t)))
      ;; Libraries take a global object of another class for a server.
      (nl-js-run realm "Object.defineProperty(globalThis, Symbol.toStringTag,
  { value: 'Window', configurable: true });")
      (when (string-match-p "createImageBitmap\\|convertToBlob\\|\\.decode *(" source)
        (nl-js-run realm nl-canvas-host--promises))
      (when (string-match-p "\\_<fetch\\_>" source)
        (nl-canvas-host--with
         host (lambda ()
                (nl-canvas-host--function "__nlRead" #'nl-canvas-host--read-for-page)))
        (nl-js-run realm nl-canvas-host--fetch))
      (when (string-match-p "FinalizationRegistry\\|WeakRef" source)
        (nl-js-run realm nl-canvas-host--finalization))
      (when (string-match-p "Audio" source)
        (nl-js-run realm nl-canvas-host--audio)))))

(defun nl-canvas-host--script-type (attrs)
  "`classic', `module' or nil for the script element with ATTRS."
  (let ((type (downcase (or (cdr (assoc "type" attrs)) ""))))
    (cond ((member type '("" "text/javascript" "application/javascript" "text/ecmascript")) 'classic)
          ((equal type "module") 'module))))

(defun nl-canvas-host--script-source (host attrs text)
  "The script element with ATTRS and content TEXT as (TEXT . URL), or nil.
URL names the file of the src attribute and is nil for an inline script."
  (let ((src (cdr (assoc "src" attrs))))
    (if (not src)
        (list text)
      (let* ((url (nl-canvas-host-res-resolve src nil))
             (bytes (and url (nl-canvas-host-res-read (nl-canvas-host-root host) url))))
        (if bytes
            (cons (decode-coding-string bytes 'utf-8-unix) url)
          (nl-canvas-host--report host (format "Script not loaded: %.80s" src))
          nil)))))

(defun nl-canvas-host--run-script (host source kind &optional url)
  "Run SOURCE, a script of KIND from the file named URL, in HOST."
  (nl-canvas-host--running host
    (if (eq kind 'module)
        (nl-js-run-module (nl-canvas-host-realm host) source url)
      (nl-js-run (nl-canvas-host-realm host) source))))

(defun nl-canvas-host--run-scripts (host scripts seed)
  "Run SCRIPTS, a list of (ATTRS . TEXT) in document order, in HOST with SEED.
Classic scripts run first; module scripts and classic scripts of a file with
`defer' run after them, when `readyState' is interactive."
  (let (now later modules)
    (dolist (s scripts)
      (let* ((attrs (car s))
             (kind (nl-canvas-host--script-type attrs))
             (source (and kind (nl-canvas-host--script-source host attrs (cdr s)))))
        (when source
          (let ((entry (list kind (car source) (cdr source))))
            (cond ((eq kind 'module) (setq modules t) (push entry later))
                  ((and (cdr source) (assoc "defer" attrs)) (push entry later))
                  (t (push entry now)))))))
    (setq now (nreverse now) later (nreverse later))
    ;; The helpers are chosen by what the scripts name; what modules import is
    ;; not known yet.
    (nl-canvas-host--prelude
     host (concat (mapconcat #'cadr (append now later) "\n")
                  (if modules " createImageBitmap Audio FinalizationRegistry" ""))
     seed)
    (dolist (s now)
      (nl-canvas-host--run-script host (cadr s) (car s) (nth 2 s)))
    (setf (nl-canvas-host-ready-state host) "interactive")
    (dolist (s later)
      (nl-canvas-host--run-script host (cadr s) (car s) (nth 2 s)))))

;;;; Opening

(defun nl-canvas-host--build (host items)
  "Make the elements of the page ITEMS in HOST; return the scripts."
  (let (scripts elements)
    (dolist (item items)
      (pcase item
        (`(script ,attrs ,text) (push (cons attrs text) scripts))
        (`(body ,attrs)
         (setf (nl-canvas-host-node-attrs (nl-canvas-host-body host)) attrs))
        (`(element ,tag ,attrs ,text ,parent)
         (let ((node (nl-canvas-host-dom-create host tag attrs)))
           (setf (nl-canvas-host-node-text node) text)
           (nl-canvas-host-dom-append
            host (if parent (nth (- (length elements) parent 1) elements)
                   (nl-canvas-host-body host))
            node)
           (push node elements)
           (let ((src (cdr (assoc "src" attrs))))
             (when (and src (equal tag "img"))
               (nl-canvas-host-dom--load host node src)))))))
    (nreverse scripts)))

(defun nl-canvas-host--page (source)
  "Non-nil when SOURCE is HTML rather than a script."
  (let ((case-fold-search t))
    (string-match-p "\\`\\(?:[ \t\n\r]\\|\ufeff\\)*<" source)))

(defun nl-canvas-host--init (host)
  "Define the browser objects of HOST."
  (nl-canvas-host--with
   host
   (lambda ()
     (nl-canvas-host--class
      host "DOMException" nil (cdr (assoc "Error" nl-js--error-protos)))
     (nl-canvas-host-objects-init host)
     (nl-canvas-host-2d-init host)
     (nl-canvas-host-dom-install host)
     (nl-canvas-host--function
      "__nlWarn" (lambda (name &rest _)
                   (nl-canvas-host--warn-once host (nl-canvas-host--str name))
                   :undefined)))))

(defun nl-canvas-host-open (file-or-source &rest options)
  "Run the HTML page or script FILE-OR-SOURCE and return its host.
FILE-OR-SOURCE is a file name, or the text of a page or script (a text holds a
newline or starts with <).  OPTIONS is a plist:
  :console FN    called (LEVEL STRING) for console output
  :error FN      called (STRING) for errors of the page
  :width :height size of the window, and of the canvas of a script (800, 600)
  :root DIR      directory the page may read below (that of the file)
  :type TYPE     `html' or `js' when the text does not show which
  :fonts ALIST   (FAMILY . FONT-FILE); the family \"default\" for all others
  :seed N        make Math.random repeatable
  :epoch MS      the time of `Date' at the start (the real time)
  :step-limit N  loop iterations and calls per entry (100000000)
  :time-limit S  seconds per entry (60)
  :compile       nil: do not byte compile the drawing loops (else they come
                 from the cache of nl-js, or are compiled after the frames
                 have taken `nl-canvas-host-compile-after' seconds)
Signal `nl-canvas-host-error' when it cannot be read."
  (nl-canvas-host--public
    (unless (and (stringp file-or-source) (< (length file-or-source) nl-canvas-host-html--max-size))
      (nl-canvas-host--error "Not a file name or a source of reasonable size"))
    (let* ((file (and (not (string-match-p "\\`[ \t\n\r]*<\\|\n" file-or-source))
                      (< (length file-or-source) 1000)
                      (file-regular-p file-or-source)
                      (expand-file-name file-or-source)))
           (source
            (if file
                (progn
                  (when (> (nth 7 (file-attributes file)) nl-canvas-host-html--max-size)
                    (nl-canvas-host--error "%s is too large" file))
                  (with-temp-buffer
                    (let ((coding-system-for-read 'utf-8))
                      (insert-file-contents file))
                    (buffer-string)))
              (when (and (string-match-p "\\.\\(html?\\|js\\)\\'" file-or-source)
                         (not (string-match-p "[\n<(=;]" file-or-source)))
                (nl-canvas-host--error "No such file: %s" file-or-source))
              file-or-source))
           (type (or (plist-get options :type)
                     (cond ((and file (string-match-p "\\.html?\\'" file)) 'html)
                           ((and file (string-match-p "\\.m?js\\'" file)) 'js)
                           ((nl-canvas-host--page source) 'html)
                           (t 'js))))
           (root (or (plist-get options :root) (and file (file-name-directory file))))
           (width (or (plist-get options :width) 800))
           (height (or (plist-get options :height) 600))
           (epoch (or (plist-get options :epoch) (floor (* 1000 (float-time)))))
           (host (nl-canvas-host--make
                  :root root
                  :console (plist-get options :console)
                  :errors (plist-get options :error)
                  :window-width width
                  :window-height height
                  :webgl nl-canvas-host-webgl-function
                  :fonts (mapcar (lambda (f) (cons (downcase (car f)) (cdr f)))
                                 (plist-get options :fonts)))))
      (unless (and (integerp width) (integerp height) (< 0 width 8193) (< 0 height 8193))
        (nl-canvas-host--error "Bad window size"))
      (when (or (not (plist-member options :compile)) (plist-get options :compile))
        ;; Before compiling, which takes the loaded libraries.
        (when nl-canvas-host-gpu (nl-canvas-host-gpu2d-load))
        (when nl-canvas-host-native (nl-canvas-host-gpu2d-load-native))
        (nl-canvas-host-compile-start)
        (puthash host 0.0 nl-canvas-host--drawn-for))
      (nl-canvas-host--report-start host)
      (nl-canvas-host--compiling
      (setf (nl-canvas-host-realm host)
            (nl-js-make-realm
             :console (lambda (level text)
                        (let ((fn (nl-canvas-host-console host)))
                          (when fn (funcall fn level text))))
             ;; The realm time is set for each timer, so Date agrees with it.
             :clock (lambda () (+ epoch (floor (nl-js-realm-time (nl-canvas-host-realm host)))))
             :step-limit (or (plist-get options :step-limit) 100000000)
             :time-limit (or (plist-get options :time-limit) 60)
             :module-resolver
             (lambda (specifier base)
               (let ((spec (nl-js-from-utf16 specifier)))
                 (or (nl-canvas-host-res-resolve spec base t)
                     (nl-canvas-host--type-error "Module not found: %.80s" spec))))
             :module-loader
             (lambda (url)
               (let ((bytes (nl-canvas-host-res-read (nl-canvas-host-root host) url)))
                 (unless bytes
                   (nl-canvas-host--type-error "Module not found: %.80s" url))
                 (decode-coding-string bytes 'utf-8-unix)))))
      (nl-canvas-host--init host)
      (if (eq type 'js)
          (progn
            (nl-canvas-host--with
             host
             (lambda ()
               (let ((node (nl-canvas-host-dom-create
                            host "canvas" (list (cons "id" "canvas")
                                                (cons "width" (number-to-string width))
                                                (cons "height" (number-to-string height))))))
                 (nl-canvas-host-dom-append host (nl-canvas-host-body host) node)
                 (set (nl-js--global-cell "canvas") (nl-canvas-host-node-object node)))))
            (nl-canvas-host--prelude host source (plist-get options :seed))
            (nl-canvas-host--run-script host source
                                        (if (and file (string-suffix-p ".mjs" file)) 'module 'classic)))
        (let ((scripts (nl-canvas-host--with
                        host (lambda () (nl-canvas-host--build
                                         host (nl-canvas-host-html-parse source)))))
              (onload (nl-canvas-host-dom-attribute (nl-canvas-host-body host) "onload")))
          (nl-canvas-host--run-scripts host scripts (plist-get options :seed))
          (when onload
            (nl-canvas-host--run-script host onload 'classic))))
      (nl-canvas-host--running host
        (setf (nl-canvas-host-ready-state host) "interactive")
        (nl-canvas-host-dom-dispatch host (nl-canvas-host-document host) "DOMContentLoaded" nil nil t)
        (setf (nl-canvas-host-ready-state host) "complete")
        (nl-canvas-host-dom-dispatch host nil "load")))
      host)))

;;;; Time

(defun nl-canvas-host--tasks (host)
  "Run the tasks queued in HOST."
  (let ((tasks (nreverse (nl-canvas-host-tasks host))))
    (setf (nl-canvas-host-tasks host) nil)
    (dolist (task tasks)
      (nl-canvas-host--running host
        (nl-canvas-host--with host task)))))

(defun nl-canvas-host--timers (host now)
  "Run the timers of HOST that are due at NOW."
  (let ((realm (nl-canvas-host-realm host))
        (go t) (n 0))
    (while (and go (< n 100))
      (setq go nil n (1+ n))
      (nl-canvas-host--running host
        (condition-case err
            (nl-js-run-timers realm now)
          (nl-js-uncaught
           (setq go t)
           (signal (car err) (cdr err))))))))

(defun nl-canvas-host--animate (host now)
  "Run the animation frame callbacks of HOST with the time stamp NOW."
  (let* ((realm (nl-canvas-host-realm host))
         (frames (nl-js-realm-frames realm)))
    (setf (nl-js-realm-frames realm) nil)
    (setf (nl-js-realm-time realm) (max (nl-js-realm-time realm) now))
    (dolist (f frames)
      (nl-canvas-host--running host
        (nl-js--enter realm (lambda () (funcall (cdr f) :undefined now)))))))

(defun nl-canvas-host--timed (host start)
  "Add the time since START to HOST; compile when it has drawn long enough."
  (let ((sum (gethash host nl-canvas-host--drawn-for)))
    (when sum
      (setq sum (+ sum (- (float-time) start)))
      (if (< sum nl-canvas-host-compile-after)
          (puthash host sum nl-canvas-host--drawn-for)
        (remhash host nl-canvas-host--drawn-for)
        (unless (nl-canvas-host-compile-load)
          (nl-canvas-host-compile-now))))))

(defun nl-canvas-host-frame (host time)
  "Run the timers and animation frames of HOST up to TIME milliseconds.
Animation frames come 60 times a second.  Return HOST."
  (nl-canvas-host--public
    (unless (and (numberp time) (nl-canvas-host--finite time) (< time 1e10))
      (nl-canvas-host--error "Bad time"))
    (let ((realm (nl-canvas-host-realm host))
          (start (float-time))
          (frames 0))
      (nl-canvas-host--tasks host)
      (let ((next (* (1+ (nl-canvas-host-vsync host)) nl-canvas-host--frame-ms)))
        (while (<= next (+ time 1e-6))
          (if (not (or (nl-js-pending-p realm) (nl-canvas-host-tasks host)))
              ;; Nothing is waiting: jump to the end.
              (progn (setf (nl-canvas-host-vsync host)
                           (floor (/ (+ time 1e-6) nl-canvas-host--frame-ms)))
                     (setq next (1+ time)))
            (when (>= (setq frames (1+ frames)) nl-canvas-host--max-frames)
              (nl-canvas-host--error "Too many frames in one call"))
            (nl-canvas-host--timers host next)
            (setf (nl-canvas-host-time host) next)
            (nl-canvas-host--tasks host)
            (nl-canvas-host--animate host next)
            (nl-canvas-host-webgl-composite host)
            (setf (nl-canvas-host-vsync host) (1+ (nl-canvas-host-vsync host)))
            (setq next (* (1+ (nl-canvas-host-vsync host)) nl-canvas-host--frame-ms)))))
      (when (> time (nl-canvas-host-time host))
        (nl-canvas-host--timers host time)
        (setf (nl-canvas-host-time host) (float time)))
      (nl-canvas-host--tasks host)
      (nl-canvas-host-webgl-composite host)
      ;; A canvas which the CPU had to read again and again goes back to it.
      (dolist (node (nl-canvas-host-nodes host))
        (when (and (eq (nl-canvas-host-node-gpu node) 'gpu)
                   (nl-canvas-host-gpu2d-read (nl-canvas-host-node-pic node)))
          (setf (nl-canvas-host-node-gpu node) 'reads-often))
        ;; One drawn by machine code goes by itself.
        (when (and (eq (nl-canvas-host-node-gpu node) 'native)
                   (not (nl-canvas-host-gpu2d--native-p
                         (nl-canvas-host-node-pic node))))
          (setf (nl-canvas-host-node-gpu node) 'reads-often)))
      (nl-canvas-host--timed host start))
    host))

;;;; Closing

(defun nl-canvas-host-close (host)
  "Free the GPU memory of the canvases of HOST.
Their pictures stay, on the CPU without being read back: they are blank or
old, so draw nothing more with HOST."
  (dolist (node (nl-canvas-host-nodes host))
    (nl-canvas-host-gpu2d-discard (nl-canvas-host-node-pic node)))
  (when (fboundp 'nl-canvas-gpu-flush)
    (nl-canvas-gpu-flush))
  (remhash host nl-canvas-host--drawn-for)
  nil)

;;;; Report

(declare-function nl-canvas-gpu-compile "nl-canvas-gpu")
(declare-function nl-canvas-gpu-stats "nl-canvas-gpu")

(defvar nl-canvas-host--report-base (make-hash-table :test 'eq :weakness 'key)
  "The GPU counters when each host was opened.")

(defun nl-canvas-host--report-stats ()
  (and (featurep 'nl-canvas-gpu) (nl-canvas-gpu-stats)))

(defun nl-canvas-host--report-start (host)
  (puthash host (nl-canvas-host--report-stats) nl-canvas-host--report-base))

(defun nl-canvas-host-report (host)
  "Where the 2d canvases of HOST were drawn, since it was opened.
Return a plist: :canvases, a list of (WIDTH HEIGHT WHERE), WHERE being `gpu' or
why the canvas is on the CPU; :draws, the dispatches sent to the GPU;
:fallbacks, an alist (KIND . COUNT) of what the CPU did for a GPU canvas.
The counts are those of the process, so they include other hosts drawing
meanwhile."
  (let ((now (nl-canvas-host--report-stats))
        (base (gethash host nl-canvas-host--report-base))
        canvases fallbacks)
    (dolist (node (nl-canvas-host-nodes host))
      (when (equal (nl-canvas-host-node-context-type node) "2d")
        (push (list (nl-canvas-host-node-width node) (nl-canvas-host-node-height node)
                    (nl-canvas-host-node-gpu node))
              canvases)))
    (dolist (f (plist-get now :fallbacks))
      (let ((n (- (cdr f) (or (cdr (assq (car f) (plist-get base :fallbacks))) 0))))
        (when (> n 0) (push (cons (car f) n) fallbacks))))
    (list :canvases canvases
          :draws (- (or (plist-get now :draws) 0) (or (plist-get base :draws) 0))
          :fallbacks fallbacks)))

;;;; Pictures

(defun nl-canvas-host--canvas-node (host id)
  "The canvas of HOST with ID, else the first one of the document."
  (if id
      (let ((n (gethash id (nl-canvas-host-by-id host))))
        (and n (member (nl-canvas-host-node-tag n) '("canvas")) n))
    (or (car (nl-canvas-host-dom-find
              host (lambda (n) (equal (nl-canvas-host-node-tag n) "canvas"))))
        (cl-find-if (lambda (n) (equal (nl-canvas-host-node-tag n) "canvas"))
                    (reverse (nl-canvas-host-nodes host))))))

(defun nl-canvas-host-canvas (host &optional id)
  "The picture of the canvas of HOST with the id ID, or of the first canvas.
Return nil when there is none, else a plist: :picture, the nl-canvas picture
itself; :width and :height; :changed, non-nil when pixels may have changed
since the last call for this canvas; :rect, (X Y WIDTH HEIGHT) that holds all
such pixels, or nil."
  (nl-canvas-host--public
    (nl-canvas-host-webgl-composite host)
    (let ((node (nl-canvas-host--canvas-node host id)))
      (when node
        (let* ((w (nl-canvas-host-node-width node))
               (h (nl-canvas-host-node-height node))
               (dirty (nl-canvas-host-node-dirty node))
               (rect (cond ((not (eq node (nl-canvas-host-shown host))) (list 0 0 w h))
                           ((eq dirty t) (list 0 0 w h))
                           (dirty
                            (let ((x0 (max 0 (floor (aref dirty 0))))
                                  (y0 (max 0 (floor (aref dirty 1))))
                                  (x1 (min w (ceiling (aref dirty 2))))
                                  (y1 (min h (ceiling (aref dirty 3)))))
                              (and (> x1 x0) (> y1 y0) (list x0 y0 (- x1 x0) (- y1 y0))))))))
          (setf (nl-canvas-host-node-dirty node) nil
                (nl-canvas-host-shown host) node)
          (list :picture (nl-canvas-host-node-pic node) :width w :height h
                :changed (and rect t) :rect rect))))))

;;;; Input

(defconst nl-canvas-host--key-codes
  '(("Backspace" . 8) ("Tab" . 9) ("Enter" . 13) ("Shift" . 16) ("Control" . 17) ("Alt" . 18)
    ("Pause" . 19) ("CapsLock" . 20) ("Escape" . 27) (" " . 32) ("PageUp" . 33) ("PageDown" . 34)
    ("End" . 35) ("Home" . 36) ("ArrowLeft" . 37) ("ArrowUp" . 38) ("ArrowRight" . 39)
    ("ArrowDown" . 40) ("Insert" . 45) ("Delete" . 46) ("Meta" . 91))
  "keyCode of the named keys.")

(defun nl-canvas-host--key-code (key)
  "The keyCode of the key value KEY."
  (cond ((cdr (assoc key nl-canvas-host--key-codes)))
        ((= (length key) 1)
         (let ((c (upcase (aref key 0))))
           (cond ((or (and (>= c ?A) (<= c ?Z)) (and (>= c ?0) (<= c ?9))) c)
                 ((cdr (assq c '((?\; . 186) (?= . 187) (?, . 188) (?- . 189) (?. . 190)
                                 (?/ . 191) (?` . 192) (?\[ . 219) (?\\ . 220) (?\] . 221) (?' . 222)))))
                 (t 0))))
        ((string-match "\\`F\\([1-9]\\|1[0-2]\\)\\'" key)
         (+ 111 (string-to-number (match-string 1 key))))
        (t 0)))

(defun nl-canvas-host--modifiers (modifiers)
  "Event properties for the list MODIFIERS of shift, ctrl, alt and meta."
  (list "shiftKey" (and (memq 'shift modifiers) t)
        "ctrlKey" (and (memq 'ctrl modifiers) t)
        "altKey" (and (memq 'alt modifiers) t)
        "metaKey" (and (memq 'meta modifiers) t)))

(defun nl-canvas-host-key (host type key &optional code modifiers)
  "Send a key event to HOST.
TYPE is `down' or `up'.  KEY is the key value of the DOM (\"a\", \" \",
\"ArrowLeft\"), CODE the physical key (\"KeyA\"; derived when nil) and
MODIFIERS a list of `shift', `ctrl', `alt' and `meta'.  Return nil when a
listener prevented the default action."
  (nl-canvas-host--public
    (unless (and (stringp key) (< 0 (length key) 32) (memq type '(down up)))
      (nl-canvas-host--error "Bad key event"))
    (unless code
      (setq code (cond ((equal key " ") "Space")
                       ((string-match-p "\\`[a-zA-Z]\\'" key) (concat "Key" (upcase key)))
                       ((string-match-p "\\`[0-9]\\'" key) (concat "Digit" key))
                       ((member key '("Shift" "Control" "Alt" "Meta")) (concat key "Left"))
                       (t key))))
    (let* ((repeat (and (eq type 'down) (member key (nl-canvas-host-keys host)) t))
           (number (nl-canvas-host--key-code key))
           (properties (append (list "key" (nl-js-to-utf16 key) "code" (nl-js-to-utf16 code)
                                     "keyCode" number "which" number "repeat" repeat)
                               (nl-canvas-host--modifiers modifiers)))
           (target (or (nl-canvas-host-focus host) (nl-canvas-host-body host)))
           ok)
      (if (eq type 'down)
          (unless repeat (push key (nl-canvas-host-keys host)))
        (setf (nl-canvas-host-keys host) (delete key (nl-canvas-host-keys host))))
      (setq ok (nl-canvas-host-dom-dispatch host target (if (eq type 'down) "keydown" "keyup")
                                            'KeyboardEvent (copy-sequence properties) t))
      (when (and ok (eq type 'down) (or (= (length key) 1) (equal key "Enter")))
        (let ((c (if (equal key "Enter") 13 (aref key 0))))
          (nl-canvas-host-dom-dispatch
           host target "keypress" 'KeyboardEvent
           (append (list "keyCode" c "charCode" c "which" c) (nthcdr 6 properties)
                   (list "key" (nl-js-to-utf16 key) "code" (nl-js-to-utf16 code)))
           t)))
      (nl-canvas-host--tasks host)
      ok)))

(defun nl-canvas-host--target (host x y)
  "The node of HOST under the point X, Y."
  (let ((found (nl-canvas-host-body host)))
    (dolist (n (nl-canvas-host-dom-find
                host (lambda (n) (equal (nl-canvas-host-node-tag n) "canvas"))))
      (when (and (>= x 0) (>= y 0)
                 (< x (nl-canvas-host-node-width n)) (< y (nl-canvas-host-node-height n)))
        (setq found n)))
    found))

(defun nl-canvas-host-wheel (host x y delta-y &optional delta-x modifiers)
  "Send a wheel event to HOST at X, Y in the page.
DELTA-Y and DELTA-X are distances in pixels, positive downwards and to the
right; MODIFIERS as for `nl-canvas-host-key'.  Return nil when a listener
prevented the default action."
  (nl-canvas-host--public
    (let ((dx (or delta-x 0)))
      (unless (cl-every (lambda (n) (and (numberp n) (nl-canvas-host--finite n)))
                        (list x y delta-y dx))
        (nl-canvas-host--error "Bad wheel event"))
      (let ((ok (nl-canvas-host-dom-dispatch
                 host (nl-canvas-host--target host x y) "wheel" 'WheelEvent
                 (append (list "clientX" x "clientY" y "pageX" x "pageY" y "x" x "y" y
                               "offsetX" x "offsetY" y "screenX" x "screenY" y
                               "button" 0 "buttons" (nl-canvas-host-buttons host)
                               "deltaX" dx "deltaY" delta-y "deltaZ" 0 "deltaMode" 0
                               "detail" 0)
                         (nl-canvas-host--modifiers modifiers))
                 t)))
        (nl-canvas-host--tasks host)
        ok))))

(defun nl-canvas-host-mouse (host type x y &optional button modifiers count)
  "Send a mouse event to HOST at X, Y in the page.
TYPE is `move', `down' or `up'; BUTTON is 0 (left), 1 (middle) or 2 (right).
A press and release on the same element also click it.  COUNT says which click
of a series this is (1 when nil); the release of a second left click also sends
dblclick.  Return nil when a listener prevented the default action."
  (nl-canvas-host--public
    (unless (and (numberp x) (numberp y) (nl-canvas-host--finite x) (nl-canvas-host--finite y)
                 (memq type '(move down up)) (memq (or button 0) '(0 1 2))
                 (or (null count) (and (integerp count) (< 0 count 1000))))
      (nl-canvas-host--error "Bad mouse event"))
    (let* ((button (or button 0))
           (count (or count 1))
           (bit (pcase button (0 1) (1 4) (_ 2)))
           (mx (- x (nl-canvas-host-mouse-x host)))
           (my (- y (nl-canvas-host-mouse-y host)))
           (target (nl-canvas-host--target host x y))
           (send
            (lambda (node name class bubbles)
              (nl-canvas-host-dom-dispatch
               host node name class
               (append (list "clientX" x "clientY" y "pageX" x "pageY" y "x" x "y" y
                             "offsetX" x "offsetY" y "screenX" x "screenY" y
                             "button" (if (eq type 'move) 0 button)
                             "buttons" (nl-canvas-host-buttons host)
                             "movementX" mx "movementY" my
                             "detail" (if (and (eq class 'MouseEvent)
                                               (member name '("mousedown" "mouseup"
                                                              "click" "dblclick")))
                                          count
                                        0)
                             "pointerId" 1 "pointerType" "mouse" "isPrimary" t)
                       (nl-canvas-host--modifiers modifiers))
               bubbles)))
           (ok t))
      (setf (nl-canvas-host-mouse-x host) x
            (nl-canvas-host-mouse-y host) y)
      (pcase type
        ('down (setf (nl-canvas-host-buttons host) (logior (nl-canvas-host-buttons host) bit)))
        ('up (setf (nl-canvas-host-buttons host)
                   (logand (nl-canvas-host-buttons host) (lognot bit)))))
      (unless (eq target (nl-canvas-host-hover host))
        (when (nl-canvas-host-hover host)
          (funcall send (nl-canvas-host-hover host) "mouseout" 'MouseEvent t)
          (funcall send (nl-canvas-host-hover host) "mouseleave" 'MouseEvent nil))
        (setf (nl-canvas-host-hover host) target)
        (funcall send target "mouseover" 'MouseEvent t)
        (funcall send target "mouseenter" 'MouseEvent nil))
      (pcase type
        ('move
         (funcall send target "pointermove" 'PointerEvent t)
         (setq ok (funcall send target "mousemove" 'MouseEvent t)))
        ('down
         (funcall send target "pointerdown" 'PointerEvent t)
         (setq ok (funcall send target "mousedown" 'MouseEvent t))
         (setf (nl-canvas-host-node-data target)
               (cons (cons 'pressed button)
                     (assq-delete-all 'pressed (nl-canvas-host-node-data target))))
         (when (= button 2)
           (setq ok (funcall send target "contextmenu" 'MouseEvent t))))
        ('up
         (funcall send target "pointerup" 'PointerEvent t)
         (setq ok (funcall send target "mouseup" 'MouseEvent t))
         (when (eql (cdr (assq 'pressed (nl-canvas-host-node-data target))) button)
           (setf (nl-canvas-host-node-data target)
                 (assq-delete-all 'pressed (nl-canvas-host-node-data target)))
           (when (= button 0)
             (funcall send target "click" 'MouseEvent t)
             (when (= count 2)
               (funcall send target "dblclick" 'MouseEvent t))))))
      (nl-canvas-host--tasks host)
      ok)))

(defun nl-canvas-host-resize (host width height)
  "Make the window of HOST WIDTH by HEIGHT and fire the resize event."
  (nl-canvas-host--public
    (unless (and (integerp width) (integerp height) (< 0 width 8193) (< 0 height 8193))
      (nl-canvas-host--error "Bad window size"))
    (nl-canvas-host--running host
      (nl-canvas-host-dom-resize host width height))
    (nl-canvas-host--tasks host)
    host))

(provide 'nl-canvas-host)
;;; nl-canvas-host.el ends here
