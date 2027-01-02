;;; nl-canvas-host-test.el --- Tests of nl-canvas-host  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Expected values are those of the HTML, CSS Color, Geometry Interfaces,
;; UI Events and PNG standards.  The scripts avoid try/catch: errors are
;; seen as the report of an uncaught exception.

;;; Code:

(require 'ert)
(require 'nl-canvas-host)

(defvar nl-canvas-host-test--log nil)
(defvar nl-canvas-host-test--errors nil)

(defun nl-canvas-host-test--open (source &rest options)
  "Open SOURCE with OPTIONS, collecting console output and errors."
  (setq nl-canvas-host-test--log nil
        nl-canvas-host-test--errors nil)
  (apply #'nl-canvas-host-open source
         :console (lambda (_level text) (push text nl-canvas-host-test--log))
         :error (lambda (text) (push text nl-canvas-host-test--errors))
         :width 40 :height 30
         options))

(defun nl-canvas-host-test--lines ()
  "The console lines so far, oldest first."
  (reverse nl-canvas-host-test--log))

(defun nl-canvas-host-test--run (source &rest options)
  "The console lines of the script SOURCE run with OPTIONS; fail on errors."
  (apply #'nl-canvas-host-test--open source :type 'js options)
  (should-not nl-canvas-host-test--errors)
  (nl-canvas-host-test--lines))

(defun nl-canvas-host-test--throws (source name)
  "Check that SOURCE ends with an uncaught exception called NAME."
  (nl-canvas-host-test--open source :type 'js)
  (should (= (length nl-canvas-host-test--errors) 1))
  (should (string-prefix-p (concat "Uncaught " name)
                           (car nl-canvas-host-test--errors))))

(defun nl-canvas-host-test--pixel (host x y)
  "The pixel X, Y of the canvas of HOST as #xRRGGBBAA."
  (let ((p (nl-canvas-get-pixel (plist-get (nl-canvas-host-canvas host) :picture) x y)))
    (logior (ash (nth 0 p) 24) (ash (nth 1 p) 16) (ash (nth 2 p) 8) (nth 3 p))))

(defconst nl-canvas-host-test--2d "var c=canvas.getContext('2d');")

(ert-deftest nl-canvas-host-styles ()
  (should (equal (nl-canvas-host-test--run
                  (concat nl-canvas-host-test--2d
                          "console.log(c.fillStyle, c.lineWidth, c.font, c.textAlign);
c.fillStyle='red'; console.log(c.fillStyle);
c.fillStyle='nonsense'; console.log(c.fillStyle);
c.fillStyle='rgba(0,0,0,0.5)'; console.log(c.fillStyle);
c.strokeStyle='#0F0'; console.log(c.strokeStyle);
c.lineWidth=5; c.lineWidth=0; c.lineWidth=-1; c.lineWidth=NaN; c.lineWidth=Infinity;
console.log(c.lineWidth);
c.globalAlpha=0.5; c.globalAlpha=2; console.log(c.globalAlpha);
c.lineCap='round'; c.lineCap='x'; console.log(c.lineCap);
c.save(); c.lineCap='square'; c.restore(); console.log(c.lineCap);"))
                 '("#000000 1 10px sans-serif start" "#ff0000" "#ff0000"
                   "rgba(0, 0, 0, 0.5)" "#00ff00" "5" "0.5" "round" "round"))))

(ert-deftest nl-canvas-host-exceptions ()
  (let ((c nl-canvas-host-test--2d))
    (nl-canvas-host-test--throws (concat c "c.arc(0,0,-1,0,1)") "IndexSizeError")
    (nl-canvas-host-test--throws (concat c "c.createImageData(0,1)") "IndexSizeError")
    (nl-canvas-host-test--throws (concat c "c.getImageData(0,0,1,0)") "IndexSizeError")
    (nl-canvas-host-test--throws
     (concat c "c.createLinearGradient(0,0,1,1).addColorStop(2,'red')") "IndexSizeError")
    (nl-canvas-host-test--throws
     (concat c "c.createLinearGradient(0,0,1,1).addColorStop(0,'no')") "SyntaxError")
    (nl-canvas-host-test--throws
     (concat c "c.createPattern(new OffscreenCanvas(0,0),'repeat')") "InvalidStateError")
    (nl-canvas-host-test--throws (concat c "c.fillRect(1,2)") "TypeError")))

(ert-deftest nl-canvas-host-non-finite-is-ignored ()
  (should (equal (nl-canvas-host-test--run
                  (concat nl-canvas-host-test--2d
                          "c.arc(0,0,NaN,0,1); c.fillRect(NaN,0,1,1); c.translate(Infinity,0);
console.log(c.getTransform().e, c.getImageData(0,0,1,1).data[3]);"))
                 '("0 0"))))

(ert-deftest nl-canvas-host-pixels ()
  (let ((host (nl-canvas-host-test--open
               (concat nl-canvas-host-test--2d
                       "c.fillStyle='#ff0000'; c.fillRect(0,0,10,10);
var d=c.getImageData(0,0,2,1); console.log(Array.from(d.data.slice(0,4)).join());
d.data[0]=300; d.data[1]=1.5; d.data[2]=-5;
console.log(d.data[0], d.data[1], d.data[2], d.width, d.data.length);
c.putImageData(d,20,0);")
               :type 'js)))
    (should-not nl-canvas-host-test--errors)
    (should (equal (nl-canvas-host-test--lines) '("255,0,0,255" "255 2 0 2 8")))
    (should (= (nl-canvas-host-test--pixel host 5 5) #xff0000ff))
    (should (= (nl-canvas-host-test--pixel host 15 5) 0))
    (should (= (nl-canvas-host-test--pixel host 20 0) #xff0200ff))))

(ert-deftest nl-canvas-host-full-circle-both-ways ()
  (let ((host (nl-canvas-host-test--open
               (concat nl-canvas-host-test--2d
                       "c.beginPath(); c.arc(10,10,8,0,2*Math.PI,true); c.fill();
c.beginPath(); c.arc(30,10,8,0,-2*Math.PI); c.fill();")
               :type 'js)))
    (should (= (nl-canvas-host-test--pixel host 10 10) #x000000ff))
    (should (= (nl-canvas-host-test--pixel host 30 10) #x000000ff))))

(ert-deftest nl-canvas-host-matrix ()
  (should (equal (nl-canvas-host-test--run
                  "var m=new DOMMatrix().translate(10,20).scale(2);
console.log(m.a, m.d, m.e, m.f, m.is2D, m.isIdentity);
console.log(m.toString());
var p=m.transformPoint({x:1,y:1}); console.log(p.x, p.y);
console.log(m.inverse().e, new DOMMatrix([1,0,0,1,3,4]).f);")
                 '("2 2 10 20 true false" "matrix(2, 0, 0, 2, 10, 20)" "12 22" "-5 4"))))

(ert-deftest nl-canvas-host-data-url-is-png ()
  ;; The PNG signature and the start of its IHDR chunk, in base64.
  (should (equal (nl-canvas-host-test--run
                  "console.log(canvas.toDataURL().slice(0,38))")
                 '("data:image/png;base64,iVBORw0KGgoAAAAN"))))

(ert-deftest nl-canvas-host-timers-and-frames ()
  (let ((host (nl-canvas-host-test--open
               "var n=0; function f(t){n++; if(n<=2)console.log('frame', Math.round(t));
requestAnimationFrame(f)} requestAnimationFrame(f);
setTimeout(function(){console.log('late', Date.now())}, 25);
setTimeout(function(){console.log('soon', performance.now()>=10)}, 10);"
               :type 'js :epoch 1000000)))
    (should-not (nl-canvas-host-test--lines))
    (nl-canvas-host-frame host 100)
    (should-not nl-canvas-host-test--errors)
    (should (equal (nl-canvas-host-test--lines)
                   '("soon true" "frame 17" "late 1000025" "frame 33")))
    (nl-canvas-host-test--open "0" :type 'js)))

(ert-deftest nl-canvas-host-keys ()
  (let ((host (nl-canvas-host-test--open
               "addEventListener('keydown', function(e){
console.log(e.type, e.key, e.code, e.keyCode, e.repeat, e.shiftKey); if(e.key=='x')e.preventDefault()});
document.addEventListener('keyup', function(e){console.log(e.type, e.key)});"
               :type 'js)))
    (should (nl-canvas-host-key host 'down "ArrowLeft"))
    (should (nl-canvas-host-key host 'down "ArrowLeft"))
    (nl-canvas-host-key host 'up "ArrowLeft")
    (should (nl-canvas-host-key host 'down "a" nil '(shift)))
    (should-not (nl-canvas-host-key host 'down "x"))
    (should-not nl-canvas-host-test--errors)
    (should (equal (nl-canvas-host-test--lines)
                   '("keydown ArrowLeft ArrowLeft 37 false false"
                     "keydown ArrowLeft ArrowLeft 37 true false"
                     "keyup ArrowLeft"
                     "keydown a KeyA 65 false true"
                     "keydown x KeyX 88 false false")))))

(ert-deftest nl-canvas-host-clicks ()
  (let ((host (nl-canvas-host-test--open
               "['mousedown','mouseup','click','mousemove'].forEach(function(n){
canvas.addEventListener(n, function(e){console.log(n, e.offsetX, e.offsetY, e.buttons)})});"
               :type 'js)))
    (nl-canvas-host-mouse host 'move 3 4)
    (nl-canvas-host-mouse host 'down 3 4)
    (nl-canvas-host-mouse host 'up 3 4)
    (should-not nl-canvas-host-test--errors)
    (should (equal (nl-canvas-host-test--lines)
                   '("mousemove 3 4 0" "mousedown 3 4 1" "mouseup 3 4 0" "click 3 4 0")))))

(ert-deftest nl-canvas-host-resize-event ()
  (let ((host (nl-canvas-host-test--open
               "onresize=function(){console.log(innerWidth, innerHeight)};" :type 'js)))
    (nl-canvas-host-resize host 64 48)
    (should (equal (nl-canvas-host-test--lines) '("64 48")))))

(ert-deftest nl-canvas-host-changed-rectangle ()
  (let ((host (nl-canvas-host-test--open
               (concat nl-canvas-host-test--2d
                       "setTimeout(function(){c.fillRect(2,3,4,5)}, 20);")
               :type 'js)))
    (should (equal (plist-get (nl-canvas-host-canvas host) :rect) '(0 0 40 30)))
    (should-not (plist-get (nl-canvas-host-canvas host) :changed))
    (nl-canvas-host-frame host 30)
    (let ((r (plist-get (nl-canvas-host-canvas host) :rect)))
      ;; It holds the drawn square and is not the whole canvas.
      (should (and r (<= (nth 0 r) 2) (<= (nth 1 r) 3)
                   (>= (+ (nth 0 r) (nth 2 r)) 6) (>= (+ (nth 1 r) (nth 3 r)) 8)
                   (< (nth 2 r) 40))))))

(ert-deftest nl-canvas-host-page ()
  (let ((host (nl-canvas-host-test--open
               "<!DOCTYPE html><!-- <script>console.log('no')</script> -->
<body onload=\"console.log('load')\"><CANVAS id=a width=12 height='8'></CANVAS>
<script type=\"text/plain\">console.log('no')</script>
<script>var a=document.getElementById('a'); console.log(a.width, a.height, '</' + 'x>');</script>")))
    (should-not nl-canvas-host-test--errors)
    (should (equal (nl-canvas-host-test--lines) '("12 8 </x>" "load")))
    (should (= (plist-get (nl-canvas-host-canvas host "a") :width) 12))
    (should-not (nl-canvas-host-canvas host "b"))))

(ert-deftest nl-canvas-host-files-stay-below-the-page ()
  (let* ((top (make-temp-file "nlch" t))
         (dir (expand-file-name "page" top))
         (page (expand-file-name "index.html" dir)))
    (unwind-protect
        (progn
          (make-directory dir)
          (dolist (f (list (cons (expand-file-name "in.js" dir) "console.log('in')")
                           (cons (expand-file-name "out.js" top) "console.log('out')")))
            (with-temp-file (car f) (insert (cdr f))))
          (with-temp-file page
            (insert "<script src=in.js></script><script src=../out.js></script>"
                    "<script src=\"" (expand-file-name "out.js" top) "\"></script>"
                    "<script src=http://example.com/a.js></script>"
                    "<script src=%2e%2e/out.js></script>"))
          (nl-canvas-host-test--open page)
          (should (equal (nl-canvas-host-test--lines) '("in")))
          (should (= (length nl-canvas-host-test--errors) 4)))
      (delete-directory top t))))

(ert-deftest nl-canvas-host-image-from-data-url ()
  (let ((host (nl-canvas-host-test--open
               (concat nl-canvas-host-test--2d
                       "var i=new Image(); i.onload=function(){console.log(i.width,i.height,i.complete);
c.drawImage(i,0,0)};
i.src=\"data:image/svg+xml,<svg xmlns='http://www.w3.org/2000/svg' width='4' height='3'>\"
+\"<rect width='4' height='3' fill='%2300ff00'/></svg>\";
var bad=new Image(); bad.onerror=function(){console.log('error')}; bad.src='data:image/png;base64,AAAA';")
               :type 'js)))
    (nl-canvas-host-frame host 20)
    (should (member "4 3 true" (nl-canvas-host-test--lines)))
    (should (member "error" (nl-canvas-host-test--lines)))
    (should (= (nl-canvas-host-test--pixel host 1 1) #x00ff00ff))))

(ert-deftest nl-canvas-host-seeded-random ()
  (let* ((source "console.log(Math.random(), Math.random())")
         (a (nl-canvas-host-test--run source :seed 7))
         (b (nl-canvas-host-test--run source :seed 7))
         (c (nl-canvas-host-test--run source :seed 8)))
    (should (equal a b))
    (should-not (equal a c))))

(ert-deftest nl-canvas-host-stand-ins-and-webgl ()
  (should (equal (let ((nl-canvas-host-webgl-function nil))
                   (nl-canvas-host-test--run
                    "console.log(canvas.getContext('webgl'), canvas.getContext('nothing'));
new Audio('a.mp3').play(); new Audio('b.mp3').play(); console.log('ok')"))
                 ;; One warning for WebGL and one for each missing object.
                 '("WebGL is not available; it does nothing" "null null"
                   "Audio is not available; it does nothing" "ok")))
  (should (equal (let ((nl-canvas-host-webgl-function
                        (lambda (&rest _) (nl-js-to-utf16 "gl"))))
                   (nl-canvas-host-test--run "console.log(canvas.getContext('webgl'))"))
                 '("gl"))))

(ert-deftest nl-canvas-host-webgl ()
  "The context of nl-webgl: the element, its size and its drawing buffer."
  ;; Without a GPU: no WebGL 2 by default.
  (let ((nl-canvas-host-gpu nil))
  (let ((host (nl-canvas-host-test--open
               "<canvas id=\"c\" width=\"4\" height=\"4\"></canvas><script>
var gl = c.getContext('webgl');
console.log(gl.canvas === c, c.getContext('webgl') === gl, c.getContext('2d'),
  c.getContext('webgl2'), gl instanceof WebGLRenderingContext, String(gl));
function red() { gl.clearColor(1, 0, 0, 1); gl.clear(gl.COLOR_BUFFER_BIT); }
var o = document.createElement('canvas'), g = o.getContext('2d');
function at() { g.clearRect(0, 0, 1, 1); g.drawImage(c, 0, 0); return g.getImageData(0, 0, 1, 1).data.join(); }
red(); console.log(at(), c.toDataURL().slice(0, 22));
requestAnimationFrame(function () { requestAnimationFrame(function () {
  console.log(at());
  c.width = 6; c.height = 2;
  console.log(gl.drawingBufferWidth, gl.drawingBufferHeight, at());
  red(); console.log(at());
}); });
var big = document.createElement('canvas'); big.width = 4096; big.height = 4096;
console.log(big.getContext('webgl'));
</script>")))
    (nl-canvas-host-frame host 40)
    (should-not nl-canvas-host-test--errors)
    (should (equal (nl-canvas-host-test--lines)
                   '("webgl2 is not available; it does nothing"
                     "true true null null true [object WebGLRenderingContext]"
                     "255,0,0,255 data:image/png;base64," "null"
                     ;; Shown, so cleared; a new size clears too.
                     "0,0,0,0" "6 2 0,0,0,0" "255,0,0,255")))
    (let ((picture (nl-canvas-host-canvas host)))
      (should (= (plist-get picture :width) 6))
      (should (= (nl-canvas-host-test--pixel host 5 1) #xff0000ff))))))


(defvar nl-webgl-enable-webgl2)
(defvar nl-canvas-host-gpu)
(defvar nl-webgl-webgl2-gpu-functions)

(ert-deftest nl-canvas-host-webgl2-by-default ()
  "A page gets WebGL 2 by default exactly where the GPU draws."
  (let ((nl-canvas-host-gpu nil)
        (nl-webgl-webgl2-gpu-functions nil))
    (should-not (nl-canvas-host-webgl2-p))
    (add-hook 'nl-webgl-webgl2-gpu-functions (lambda () t))
    (should (nl-canvas-host-webgl2-p))
    (let ((nl-webgl-enable-webgl2 nil))
      (should-not (nl-canvas-host-webgl2-p)))))

(ert-deftest nl-canvas-host-webgl2 ()
  "With `nl-webgl-enable-webgl2' a page gets a WebGL 2 context."
  (let* ((nl-webgl-enable-webgl2 t)
         (host (nl-canvas-host-test--open
                "<canvas id=\"c\" width=\"4\" height=\"4\"></canvas><script>
var gl = c.getContext('webgl2');
console.log(gl instanceof WebGL2RenderingContext, c.getContext('webgl2') === gl,
  c.getContext('webgl'), typeof gl.texStorage2D);
gl.clearColor(0, 1, 0, 1); gl.clear(gl.COLOR_BUFFER_BIT);
</script>")))
    (nl-canvas-host-frame host 40)
    (should-not nl-canvas-host-test--errors)
    (should (equal (nl-canvas-host-test--lines) '("true true null function")))
    (should (= (nl-canvas-host-test--pixel host 1 1) #x00ff00ff))))

(ert-deftest nl-canvas-host-weak-ref ()
  "A page that names them gets a WeakRef and a FinalizationRegistry."
  (let ((host (nl-canvas-host-test--open
               "var o = {}; var r = new WeakRef(o); var f = new FinalizationRegistry(function () {});
f.register(o, 1); console.log(r.deref() === o, f.unregister(o));" :type 'js)))
    (should-not nl-canvas-host-test--errors)
    (should (equal (nl-canvas-host-test--lines) '("true false")))
    host))

(ert-deftest nl-canvas-host-hostile-input ()
  (dolist (call (list (lambda () (nl-canvas-host-open 5))
                      (lambda () (nl-canvas-host-open "no-such-file.html"))
                      (lambda () (nl-canvas-host-open "0" :width 100000))
                      (lambda () (nl-canvas-host-frame (nl-canvas-host-test--open "0" :type 'js) 1e300))
                      (lambda () (nl-canvas-host-key (nl-canvas-host-test--open "0" :type 'js) 'hold "a"))
                      (lambda () (nl-canvas-host-mouse (nl-canvas-host-test--open "0" :type 'js)
                                                       'move "1" 2))))
    (should-error (funcall call) :type 'nl-canvas-host-error))
  ;; A script that never ends is stopped.
  (nl-canvas-host-test--open "while(true){}" :type 'js :step-limit 1000)
  (should (= (length nl-canvas-host-test--errors) 1))
  ;; A canvas of an absurd size allocates nothing.
  (let ((host (nl-canvas-host-test--open
               "canvas.width=1e9; canvas.height=1e9; console.log('on')" :type 'js)))
    (let ((picture (plist-get (nl-canvas-host-canvas host) :picture)))
      (should (< (* (nl-canvas-width picture) (nl-canvas-height picture)) 20000000)))))

(ert-deftest nl-canvas-host-test-files-stay-below-the-page ()
  "A page reads plain files below its directory, never through a link."
  (when (memq system-type '(windows-nt ms-dos)) (ert-skip "No links"))
  (let* ((top (file-name-as-directory (make-temp-file "nl-host" t)))
         (page (concat top "page/")))
    (unwind-protect
        (progn
          (make-directory (concat page "sub") t)
          (write-region "ok" nil (concat page "sub/a.txt") nil 'silent)
          (write-region "SECRET" nil (concat top "secret.txt") nil 'silent)
          (call-process "ln" nil nil nil "-s" "../secret.txt" (concat page "link.txt"))
          (call-process "ln" nil nil nil "-s" ".." (concat page "up"))
          (call-process "ln" nil nil nil "-s" "a.txt" (concat page "sub/inner"))
          (call-process "mkfifo" nil nil nil (concat page "pipe"))
          (dolist (url '("sub/a.txt" "./sub//a.txt" "sub/a.txt?v=1" "sub/%61.txt"))
            (should (equal (nl-canvas-host-res-read page url) "ok")))
          (dolist (name '("link.txt" "up/secret.txt" "sub/inner" "pipe"))
            (should (file-attributes (concat page name)))
            (should-not (nl-canvas-host-res-read page name)))
          (dolist (url (list "../secret.txt" "sub/../../secret.txt" "%2e%2e/secret.txt"
                             "..%2fsecret.txt" (concat top "secret.txt")
                             (concat "file://" top "secret.txt") "~/x" "/ssh:h:/x"
                             "http://127.0.0.1/x" "sub" "sub/" "." "" "none.txt"
                             "sub/a.txt\0x" "sub/a.txt/x"))
            (should-not (nl-canvas-host-res-read page url)))
          (let ((nl-canvas-host-res--max-bytes 1))
            (should-not (nl-canvas-host-res-read page "sub/a.txt"))))
      (delete-directory top t))))

(ert-deftest nl-canvas-host-named-access ()
  "Elements with an id are globals below declared ones (HTML, named access)."
  (nl-canvas-host-test--open
   "<canvas id=\"c\"></canvas><canvas id=\"d\"></canvas><div id=\"e\"></div><p id=\"f\"></p>
<script>var d; let e = 1;
console.log(typeof c, c.tagName, window.c === c, 'c' in window, c === document.getElementById('c'));
console.log(d, e, typeof nothing);
function g() { var c = 2; return c; }
console.log(g(), c.tagName);
f = 7; console.log(f);
var x = document.createElement('div'); x.id = 'late';
console.log(typeof late); document.body.appendChild(x); console.log(late === x);
x.remove(); console.log(typeof late);</script>")
  (should-not nl-canvas-host-test--errors)
  (should (equal (nl-canvas-host-test--lines)
                 '("object CANVAS true true true" "undefined 1 undefined" "2 CANVAS"
                   "7" "undefined" "true" "undefined"))))

(ert-deftest nl-canvas-host-wheel-and-double-click ()
  "The order and `detail' of the events are those of Chromium (UI Events)."
  (let ((host (nl-canvas-host-test--open
               "<canvas id=\"c\" width=\"20\" height=\"20\"></canvas><script>
for (const t of ['mousedown','mouseup','click','dblclick','wheel'])
  c.addEventListener(t, e => { console.log(t, e.detail, e.deltaY, e.deltaX); if (e.deltaY < 0) e.preventDefault(); });
</script>")))
    (nl-canvas-host-mouse host 'down 5 5)
    (nl-canvas-host-mouse host 'up 5 5)
    (nl-canvas-host-mouse host 'down 5 5 0 nil 2)
    (nl-canvas-host-mouse host 'up 5 5 0 nil 2)
    (should (nl-canvas-host-wheel host 5 5 100 30))
    (should-not (nl-canvas-host-wheel host 5 5 -100))
    (should-error (nl-canvas-host-wheel host 5 5 0.0e+NaN) :type 'nl-canvas-host-error)
    (should-error (nl-canvas-host-mouse host 'up 5 5 0 nil 0) :type 'nl-canvas-host-error)
    (should (equal (nl-canvas-host-test--lines)
                   '("mousedown 1 undefined undefined" "mouseup 1 undefined undefined"
                     "click 1 undefined undefined" "mousedown 2 undefined undefined"
                     "mouseup 2 undefined undefined" "click 2 undefined undefined"
                     "dblclick 2 undefined undefined" "wheel 0 100 30" "wheel 0 -100 0")))))

(ert-deftest nl-canvas-host-library-needs ()
  "What public canvas libraries asked of nl-js and the host."
  (nl-canvas-host-test--open
   "<canvas id=\"c\" data-x=\"1\"></canvas><script>
var p = new Proxy({}, { ownKeys: () => ['x', 'y'],
  getOwnPropertyDescriptor: () => ({ value: 1, enumerable: true, configurable: true }) });
console.log(Object.keys(p).join(), JSON.stringify(Object.keys(p)), p.propertyIsEnumerable('x'));
console.log(new Intl.NumberFormat('en-US').format(1234567.891));
console.log(document.readyState, c.hasAttribute('data-x'), c.ownerDocument === document);
c.removeAttribute('data-x'); console.log(c.hasAttribute('data-x'), document.hasFocus());
console.log(document.createElementNS('http://www.w3.org/1999/xhtml', 'canvas').tagName, screen.width);
document.addEventListener('DOMContentLoaded', () => console.log(document.readyState));
window.onload = () => console.log(document.readyState);
console.log(/\\p{Emoji_Presentation}/u.test('\\u{1F600}'), /\\p{Extended_Pictographic}/u.test('a'));
</script>")
  (should-not nl-canvas-host-test--errors)
  (should (equal (nl-canvas-host-test--lines)
                 '("x,y [\"x\",\"y\"] true" "1,234,567.891" "loading true true"
                   "false true" "CANVAS 40" "true false" "interactive" "complete"))))

(defun nl-canvas-host-test--tree (files function)
  "Call FUNCTION with a page directory holding FILES, a list of (NAME . TEXT).
A secret module lies beside the directory."
  (let* ((top (file-name-as-directory (make-temp-file "nl-host" t)))
         (page (concat top "page/")))
    (unwind-protect
        (progn
          (make-directory (concat page "js/lib") t)
          (write-region "export default 'SECRET';" nil (concat top "secret.js") nil 'silent)
          (dolist (f files)
            (write-region (cdr f) nil (concat page (car f)) nil 'silent))
          (funcall function page top))
      (delete-directory top t))))

(ert-deftest nl-canvas-host-scripts ()
  "Order and `readyState' of scripts, and relative imports, as in Chromium."
  (nl-canvas-host-test--tree
   '(("index.html" . "<html><head><script src=\"js/defer.js\" defer></script>
<script type=\"module\" src=\"js/main.js\"></script><script src=\"js/first.js\"></script>
</head><body><script type=\"module\">import { n } from './js/lib/count.js';
console.log('inline', n, document.readyState);</script><script>console.log('classic', document.readyState);
document.addEventListener('DOMContentLoaded', () => console.log('loaded'));</script></body></html>")
     ("js/first.js" . "console.log('first', typeof after);")
     ("js/defer.js" . "console.log('defer', document.readyState);")
     ("js/main.js" . "import { n, bump } from './lib/count.js';
import twice from './lib/twice.js';
bump();
console.log('main', n, twice(4), document.readyState);")
     ("js/lib/count.js" . "import twice from '../lib/twice.js';
export let n = twice(1);
export function bump() { n++; }
console.log('count loaded');")
     ("js/lib/twice.js" . "export default function twice(x) { return 2 * x; }
console.log('twice loaded');"))
   (lambda (page _top)
     (nl-canvas-host-test--open (concat page "index.html"))
     (should-not nl-canvas-host-test--errors)
     (should (equal (nl-canvas-host-test--lines)
                    '("first undefined" "classic loading" "defer interactive"
                      "twice loaded" "count loaded" "main 3 8 interactive"
                      "inline 3 interactive" "loaded"))))))

(ert-deftest nl-canvas-host-modules-stay-below-the-page ()
  "No import, static or of a script element, reaches outside the directory."
  (when (memq system-type '(windows-nt ms-dos)) (ert-skip "No links"))
  (nl-canvas-host-test--tree
   '(("js/a.js" . "export default 1;"))
   (lambda (page top)
     (call-process "ln" nil nil nil "-s" "../secret.js" (concat page "link.js"))
     (call-process "ln" nil nil nil "-s" ".." (concat page "up"))
     (dolist (spec (list "../secret.js" "./../secret.js" "./js/../../secret.js"
                         "./%2e%2e/secret.js" "./link.js" "./up/secret.js"
                         (concat top "secret.js") (concat "file://" top "secret.js")
                         "secret.js" "/js/a.js" "http://127.0.0.1/a.js" "./js" "./none.js"))
       (write-region (format "<script type=\"module\">import x from '%s';
console.log(x);</script>" spec)
                     nil (concat page "i.html") nil 'silent)
       (nl-canvas-host-test--open (concat page "i.html"))
       (should-not nl-canvas-host-test--log)
       (should (= (length nl-canvas-host-test--errors) 1))
       (let ((case-fold-search nil))
         (should-not (string-match-p "SECRET" (car nl-canvas-host-test--errors)))))
     ;; From below, `..' may climb to the page's directory and no further.
     (write-region "export default 2;" nil (concat page "top.js") nil 'silent)
     (write-region "import x from '../top.js'; console.log(x);" nil (concat page "js/b.js") nil 'silent)
     (write-region "import y from '../../secret.js'; console.log(y);" nil (concat page "js/c.js") nil 'silent)
     (write-region "<script type=\"module\" src=\"js/b.js\"></script><script type=\"module\" src=\"js/c.js\"></script>
<script src=\"../secret.js\"></script><script type=\"module\" src=\"up/secret.js\"></script>"
                   nil (concat page "i.html") nil 'silent)
     (nl-canvas-host-test--open (concat page "i.html"))
     (should (equal (nl-canvas-host-test--lines) '("2")))
     (should (= (length nl-canvas-host-test--errors) 3)))))

;;;; WebGL on the GPU.

(declare-function nl-webgl-gpu-attach "nl-webgl-gpu")
(defvar nl-webgl-gpu-total-draws)
(defvar nelisp-gpu-server-bin)

(defconst nl-canvas-host-test--webgl-page
  "<canvas id=c width=64 height=48></canvas><script>
var gl = document.getElementById('c').getContext('webgl');
function shader(type, text) { var s = gl.createShader(type); gl.shaderSource(s, text);
  gl.compileShader(s); gl.attachShader(p, s); }
var p = gl.createProgram();
shader(gl.VERTEX_SHADER, 'attribute vec2 a; void main(){gl_Position=vec4(a,0.,1.);}');
shader(gl.FRAGMENT_SHADER, 'precision mediump float; void main(){gl_FragColor=vec4(0.4,0.2,0.,0.6);}');
gl.linkProgram(p); gl.useProgram(p);
gl.bindBuffer(gl.ARRAY_BUFFER, gl.createBuffer());
gl.bufferData(gl.ARRAY_BUFFER, new Float32Array([-1,-1, 1,-1, -0.3,1]), gl.STATIC_DRAW);
gl.enableVertexAttribArray(0); gl.vertexAttribPointer(0, 2, gl.FLOAT, false, 0, 0);
gl.enable(gl.DEPTH_TEST);
gl.clearColor(0, 0, 1, 1); gl.clear(gl.COLOR_BUFFER_BIT | gl.DEPTH_BUFFER_BIT);
gl.drawArrays(gl.TRIANGLES, 0, 3);
</script>"
  "A page with a context of default attributes and a translucent triangle.")

(defun nl-canvas-host-test--gpu ()
  "Skip the test unless a GPU can draw."
  (let ((dir (getenv "NELISP_GPU_LISP")))
    (when dir (add-to-list 'load-path dir)))
  (unless (condition-case nil (require 'nl-webgl-gpu nil t) (error nil))
    (ert-skip "no nl-webgl-gpu"))
  (when (getenv "NELISP_GPU_SERVER")
    (setq nelisp-gpu-server-bin (getenv "NELISP_GPU_SERVER")))
  (require 'nl-webgl)
  (unless (nl-webgl-gpu-attach (nl-webgl-create-context 4 4 nil))
    (ert-skip "no GPU")))

(defun nl-canvas-host-test--webgl-picture (gpu)
  "The pixels of the WebGL test page, drawn with `nl-canvas-host-gpu' GPU."
  (let* ((nl-canvas-host-gpu gpu)
         (host (nl-canvas-host-open nl-canvas-host-test--webgl-page)))
    (copy-sequence (nl-canvas--canvas-pixels
                    (plist-get (nl-canvas-host-canvas host) :picture)))))

(defun nl-canvas-host-test--close (a b)
  "Return non-nil when the packed pixels A and B differ by at most 2.
The average of the four samples of an edge pixel may be rounded either way,
and unpremultiplying at this alpha doubles that step."
  (cl-every (lambda (p q)
              (cl-every (lambda (at) (<= (abs (- (logand (ash p at) 255)
                                                 (logand (ash q at) 255)))
                                         2))
                        '(0 -8 -16 -24)))
            a b))

(ert-deftest nl-canvas-host-webgl-uses-the-gpu ()
  (nl-canvas-host-test--gpu)
  (let* ((before nl-webgl-gpu-total-draws)
         (cpu (nl-canvas-host-test--webgl-picture nil)))
    (should (= nl-webgl-gpu-total-draws before))
    (let ((gpu (nl-canvas-host-test--webgl-picture t)))
      (should (> nl-webgl-gpu-total-draws before))
      (should (nl-canvas-host-test--close cpu gpu)))))

;; The lines are what Chromium prints for this page.
(ert-deftest nl-canvas-host-document-tree ()
  (nl-canvas-host-test--open "<html><body><div id=\"box\"><div id=\"p\"><canvas id=\"f\"></canvas></div></div><img id=\"i\"><script>
const box = document.getElementById('box'), f = document.getElementById('f');
const names = e => Array.from(e.children, c => c.id || c.tagName).join();
console.log(names(box), f.parentNode.parentNode.id, box.getElementsByTagName('canvas').length, document.getElementById('i').parentNode.tagName);
const w = document.createElement('div'), a = document.createElement('span'), b = document.createElement('b');
w.id = 'w'; box.appendChild(a); box.insertBefore(b, a); console.log(names(box));
console.log(box.replaceChild(w, a) === a, names(box), a.parentNode);
w.style.setProperty('left', '3px'); console.log(w.style.getPropertyValue('left'), w.style.getPropertyValue('top') === '');
console.log(document.defaultView === window, {}.toString.call(window));
fetch('data:text/plain,h%C3%A9').then(r => r.text()).then(t => console.log(t, t.length));
</script></body></html>")
  (should-not nl-canvas-host-test--errors)
  (should (equal (nl-canvas-host-test--lines)
                 '("p box 1 BODY" "p,B,SPAN" "true p,B,w null" "3px true"
                   "true [object Window]" "hé 2"))))

;; PixiJS asks for the global before it asks a canvas for a context, and
;; else draws in two dimensions without a word.
(ert-deftest nl-canvas-host-webgl-global-before-any-context ()
  
  ;; Without a GPU: no WebGL 2 by default.
  (let ((nl-canvas-host-gpu nil))(should (equal (nl-canvas-host-test--run
                  "console.log(typeof WebGLRenderingContext, typeof window.WebGLRenderingContext);
var gl = document.createElement('canvas').getContext('webgl', {stencil: true});
console.log(gl instanceof WebGLRenderingContext, gl.getContextAttributes().stencil,
  typeof gl.getExtension('WEBGL_lose_context'), typeof WebGL2RenderingContext)")
                 '("function function" "true true object undefined")))))

(defvar nl-canvas-host-gpu)
(defvar nl-canvas-host-gpu-min-pixels)
(defvar nl-canvas-host-native)
(defvar nelisp-gpu-server-bin)

(defconst nl-canvas-host-test--gpu-page
  "<canvas id=\"a\" width=\"200\" height=\"100\"></canvas>
<canvas id=\"b\" width=\"20\" height=\"20\"></canvas><script>
var a = document.getElementById('a').getContext('2d');
var b = document.getElementById('b').getContext('2d');
a.fillStyle = 'red'; a.beginPath(); a.arc(50, 50, 40, 0, 7); a.fill();
b.fillRect(0, 0, 4, 4);
for (var i = 0; i < 6; i++) console.log(a.getImageData(50, 50, 1, 1).data[0]);
</script>")

(ert-deftest nl-canvas-host-gpu-2d-choice ()
  "Small and often read canvases are on the CPU, and the report says so."
  (dolist (dir (list (getenv "NL_GPU_LISP")))
    (when dir (add-to-list 'load-path dir)))
  (unless (condition-case nil (require 'nl-canvas-gpu nil t) (file-missing nil))
    (ert-skip "no nelisp-gpu"))
  (when (getenv "NL_GPU_SERVER")
    (setq nelisp-gpu-server-bin (getenv "NL_GPU_SERVER")))
  (unless (nl-canvas-gpu-available-p) (ert-skip "no usable GPU"))
  (let* ((nl-canvas-host-gpu t)
         (nl-canvas-host-native nil)
         (nl-canvas-host-gpu-min-pixels (* 128 128))
         (logged nil)
         (host (nl-canvas-host-open
                nl-canvas-host-test--gpu-page
                :console (lambda (_ text) (push text logged))))
         (report (nl-canvas-host-report host)))
    (should (equal logged '("255" "255" "255" "255" "255" "255")))
    (should (equal (sort (mapcar (lambda (c) (nth 2 c)) (plist-get report :canvases))
                         (lambda (x y) (string< (symbol-name x) (symbol-name y))))
                   '(reads-often small)))
    (should (> (plist-get report :draws) 0))
    (nl-canvas-host-close host)
    (should-not (cl-some (lambda (n)
                           (let ((p (nl-canvas-host-node-pic n)))
                             (and p (nl-canvas-gpu-p p))))
                         (nl-canvas-host-nodes host)))))

(ert-deftest nl-canvas-host-native-2d ()
  "Machine code draws a page without a GPU, and the pixels are those of Lisp."
  (unless (and (require 'nl-canvas-native nil t) (nl-canvas-native-available-p))
    (ert-skip "no machine code"))
  (let ((page "<canvas id=a width=90 height=60></canvas>
<canvas id=b width=90 height=60></canvas><script>
var a = document.getElementById('a').getContext('2d');
var b = document.getElementById('b').getContext('2d');
var g = b.createConicGradient(20000, 45, 30), n = 0;
g.addColorStop(0, 'red'); g.addColorStop(1, 'blue');
function frame() {
  n++;
  if (n == 3) a.canvas.width = 90; else a.clearRect(0, 0, 90, 60);
  a.fillStyle = 'rgba(20,160,40,0.6)';
  a.beginPath(); a.arc(30 + n, 30, 20.5, 0, 7); a.fill();
  b.fillStyle = 'green'; b.fillRect(n, 2, 30, 30);
  b.fillStyle = g; b.fillRect(0, 5 * n, 90, 4);
  requestAnimationFrame(frame);
}
requestAnimationFrame(frame);
</script>")
        results)
    (dolist (native '(nil t))
      (let* ((nl-canvas-host-gpu nil) (nl-canvas-host-native native)
             (host (nl-canvas-host-open page)) pictures)
        (dotimes (i 8)
          (nl-canvas-host-frame host (* 20 (1+ i))))
        (push (sort (mapcar (lambda (c) (nth 2 c))
                            (plist-get (nl-canvas-host-report host) :canvases))
                    (lambda (x y) (string< (symbol-name x) (symbol-name y))))
              results)
        (dolist (n (nl-canvas-host-nodes host))
          (when (nl-canvas-host-node-pic n)
            (push (nl-canvas-image-data-data
                   (nl-canvas-get-image-data (nl-canvas-host-node-pic n) 0 0 90 60))
                  pictures)))
        (push pictures results)
        (nl-canvas-host-close host)
        (should-not (cl-some (lambda (n)
                               (let ((p (nl-canvas-host-node-pic n)))
                                 (and p (nl-canvas-native-p p))))
                             (nl-canvas-host-nodes host)))))
    (should (equal (nth 1 results) '(native reads-often)))
    (should (equal (nth 3 results) '(off off)))
    (should (equal (nth 0 results) (nth 2 results)))))

(defconst nl-canvas-host-test--leave-page
  "<canvas id=a width=150 height=120></canvas><script>
var a = document.getElementById('a').getContext('2d'), n = 0;
var g = a.createConicGradient(20000, 70, 60), v = a.createConicGradient(1, 70, 60), l = a.createLinearGradient(0, 0, 150, 0);
g.addColorStop(0, 'red'); g.addColorStop(1, 'blue');
l.addColorStop(0, 'red'); l.addColorStop(1, 'blue');
var s = document.createElement('canvas'); s.width = s.height = 9;
s.getContext('2d').fillRect(2, 3, 4, 5);
function frame() {
  n++; if (n == 9) a.canvas.width = 160;
  a.fillStyle = 'rgba(9,120,40,0.7)'; a.fillRect(n, 2.5, 90, 70);
  DRAW
  requestAnimationFrame(frame);
}
requestAnimationFrame(frame);
</script>")

(defun nl-canvas-host-test--leave (draw native gpu)
  "Where a page which does DRAW ends up after 7 and 12 frames, and its pixels."
  (let* ((nl-canvas-host-gpu gpu) (nl-canvas-host-native native)
         (host (nl-canvas-host-open
                (string-replace "DRAW" draw nl-canvas-host-test--leave-page)))
         (where (lambda ()
                  (nth 2 (car (plist-get (nl-canvas-host-report host) :canvases)))))
         early late)
    (dotimes (i 12)
      (nl-canvas-host-frame host (* 20 (1+ i)))
      (when (= i 6) (setq early (funcall where))))
    (setq late (funcall where))
    (prog1 (list early late
                 (nl-canvas-image-data-data
                  (nl-canvas-get-image-data
                   (plist-get (nl-canvas-host-canvas host) :picture) 0 0 160 120)))
      (nl-canvas-host-close host))))

(ert-deftest nl-canvas-host-leaving-machine-code ()
  "What machine code can't draw, here a start angle of 20000, moves a page to Lisp."
  (unless (and (require 'nl-canvas-native nil t) (nl-canvas-native-available-p))
    (ert-skip "no machine code"))
  (when (getenv "NL_GPU_LISP") (add-to-list 'load-path (getenv "NL_GPU_LISP")))
  (when (getenv "NL_GPU_SERVER")
    (setq nelisp-gpu-server-bin (getenv "NL_GPU_SERVER")))
  (let ((gpu (and (condition-case nil (require 'nl-canvas-gpu nil t) (error nil))
                  (nl-canvas-gpu-available-p))))
    (pcase-dolist (`(,draw ,to)
                   `(("a.fillStyle = g; a.fillRect(0, 5 * n, 150, 4);"
                      reads-often)
                     ("a.globalCompositeOperation = 'multiply'; a.fillRect(9, 9, 20, 20); a.globalCompositeOperation = 'source-over';"
                      native)
                     ("v.addColorStop(0.5, 'green'); a.fillStyle = v; a.fillRect(0, 5 * n, 150, 4);"
                      native)
                     ("a.putImageData(a.getImageData(0, 0, 50, 40), n, 60);" native)
                     ("a.shadowBlur = 3; a.shadowColor = 'black'; a.fillRect(9, 9, 20, 20); a.shadowColor = 'transparent';"
                      native)
                     ("a.globalCompositeOperation = 'lighter'; a.fillRect(9, 9, 20, 20); a.globalCompositeOperation = 'source-over';"
                      native)
                     ("a.fillStyle = l; a.fillRect(0, 5 * n, 150, 4); a.drawImage(s, n, 9, 33.5, 20);"
                      native)
                     ("" native)))
      (let ((got (nl-canvas-host-test--leave draw t gpu)))
        (should (equal (list (nth 0 got) (nth 1 got)) (list to to)))
        (should (equal (nth 2 got)
                       (nth 2 (nl-canvas-host-test--leave draw nil nil))))))))

(provide 'nl-canvas-host-test)

;;; nl-canvas-host-test.el ends here

(defvar nl-canvas-image-direct)
(defvar nl-canvas-image-composed)
(defvar nl-canvas-image-use-bytes)

(defun nl-canvas-host-test--frames (attributes short)
  "What a turning WebGL page with context ATTRIBUTES shows and reads.
SHORT non-nil uses the ready bytes of the GPU."
  (let* ((nl-canvas-host-gpu t)
         (present (symbol-function 'nl-webgl-present-bytes))
         (nl-canvas-image-use-bytes short)
         (nl-canvas-image-data-type 'string)
         results)
    (cl-letf (((symbol-function 'nl-webgl-present-bytes)
               (lambda (gl) (and short (funcall present gl)))))
      (setq nl-canvas-host-test--log nil)
      (let ((host (nl-canvas-host-open
                   (concat "<canvas id=c width=17 height=9></canvas>
<canvas id=d width=17 height=9></canvas><script>
var c = document.getElementById('c'), d = document.getElementById('d');
var gl = c.getContext('webgl', " attributes ");
var two = d.getContext('2d'), n = 0;
function frame() {
  n++;
  if (n == 3) { c.width = 23; c.height = 7; }
  gl.disable(gl.SCISSOR_TEST);
  gl.clearColor(0.2, 0.4, 0.1, 0.5); gl.clear(gl.COLOR_BUFFER_BIT);
  gl.enable(gl.SCISSOR_TEST); gl.scissor(n, 2, 5, 3);
  gl.clearColor(0.9, 0.1, 0.3, 1); gl.clear(gl.COLOR_BUFFER_BIT);
  // The readers: a 2D canvas and a data URL, of this buffer and, in the
  // timer, of what is left of it after it was shown.
  if (n >= 3) { read(); setTimeout(read, 0); }
  requestAnimationFrame(frame);
}
function read() {
  two.drawImage(c, 0, 0);
  console.log(c.toDataURL(), String(two.getImageData(0, 0, 17, 9).data));
}
requestAnimationFrame(frame);
</script>"
                   )
                   :console (lambda (_level text)
                              (push text nl-canvas-host-test--log))))
            (image nil))
        (dotimes (n 5)
          (nl-canvas-host-frame host (* (1+ n) 17))
          (let ((picture (plist-get (nl-canvas-host-canvas host "c") :picture)))
            (if (and image (= n 1))
                (nl-canvas-image-refresh image picture)
              (setq image (nl-canvas-image picture)))
            (push (copy-sequence (plist-get (cdr image) :data)) results)
            (when (>= n 3)
              (push (copy-sequence (nl-canvas--canvas-pixels picture))
                    results))))
        (push (nl-canvas-host-test--lines) results)
        (should (car results))))
    results))

(ert-deftest nl-canvas-host-webgl-ready-bytes-change-nothing ()
  (nl-canvas-host-test--gpu)
  (require 'nl-canvas-image)
  ;; Canvas images, also where Emacs itself has none.
  (cl-letf (((symbol-function 'nl-canvas-image--canvas-p) (lambda () t))
            ((symbol-function 'create-image)
             (lambda (data type _data-p &rest props)
               (append (list 'image :type type :data data) props)))
            ;; A runtime which has canvas images refuses the made-up ones.
            ((symbol-function 'canvas-refresh) #'ignore))
    (dolist (attributes '("{}" "{alpha: false}" "{premultipliedAlpha: false}"
                          "{preserveDrawingBuffer: true}"))
      (let* ((direct (+ nl-canvas-image-direct nl-canvas-image-composed))
             (short (nl-canvas-host-test--frames attributes t)))
        (should (> (+ nl-canvas-image-direct nl-canvas-image-composed) direct))
        (setq direct (+ nl-canvas-image-direct nl-canvas-image-composed))
        (should (equal short (nl-canvas-host-test--frames attributes nil)))
        (should (= (+ nl-canvas-image-direct nl-canvas-image-composed) direct))))))
