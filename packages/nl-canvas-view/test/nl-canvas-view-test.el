;;; nl-canvas-view-test.el --- tests without a display -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'nl-canvas-view)

(defconst nl-canvas-view-test--page
  "<canvas id=c width=40 height=30></canvas><script>
var g = document.getElementById('c').getContext('2d'), n = 0;
var log = [];
function f() { n++; g.fillRect(n % 40, 0, 1, 1); requestAnimationFrame(f); }
requestAnimationFrame(f);
['keydown', 'keyup'].forEach(function (t) {
  window.addEventListener(t, function (e) { console.log(t, e.key, e.shiftKey); });
});
['mousedown', 'mouseup', 'mousemove', 'click', 'dblclick', 'wheel'].forEach(function (t) {
  document.getElementById('c').addEventListener(t, function (e) {
    console.log(t, e.offsetX, e.offsetY, e.deltaY);
  });
});
</script>")

(defun nl-canvas-view-test--open (page)
  "Return (BUFFER . STATE) running PAGE without a window or a real timer."
  (let ((buffer (generate-new-buffer " *canvas test*")))
    (with-current-buffer buffer
      (nl-canvas-view-mode)
      (let ((nl-canvas-view-compile nil))
        (nl-canvas-view--start page nil))
      (cons buffer nl-canvas-window--state))))

(defmacro nl-canvas-view-test--with (var page &rest body)
  "Run BODY with VAR bound to the state of PAGE."
  (declare (indent 2))
  `(let* ((pair (nl-canvas-view-test--open ,page))
          (,var (cdr pair)))
     (unwind-protect (progn ,@body)
       (kill-buffer (car pair)))))

(defun nl-canvas-view-test--log (state)
  (with-current-buffer (nl-canvas-window--state-log state)
    (buffer-string)))

(defun nl-canvas-view-test--count (regexp text)
  (let ((start 0) (n 0))
    (while (string-match regexp text start)
      (setq n (1+ n) start (match-end 0)))
    n))

(ert-deftest nl-canvas-view-delay ()
  (should (< (abs (- (nl-canvas-window--delay 0.1 0.04) 0.06)) 1e-9))
  (should (= (nl-canvas-window--delay 0.1 0.5) 0.001))
  (should (= (nl-canvas-window--delay 0.0325 0.032) 0.001)))

(ert-deftest nl-canvas-view-one-frame-a-tick ()
  (nl-canvas-view-test--with state nl-canvas-view-test--page
    (let ((host (buffer-local-value 'nl-canvas-view--host
                                    (nl-canvas-window--state-buffer state))))
      (nl-canvas-window--step state 100.0)
      (let ((frames (nl-canvas-window--state-frames state))
            (time (nl-canvas-window--state-time state)))
        ;; A long gap gives one frame and a bounded advance of page time.
        (nl-canvas-window--step state 160.0)
        (should (= (nl-canvas-window--state-frames state) (1+ frames)))
        (should (< (- (nl-canvas-window--state-time state) time) 101))
        (should-not (nl-canvas-window--state-stopped state)))
      (should host))))

(ert-deftest nl-canvas-view-pause ()
  (nl-canvas-view-test--with state nl-canvas-view-test--page
    (nl-canvas-window--step state 10.0)
    (setf (nl-canvas-window--state-paused state) t)
    (let ((time (nl-canvas-window--state-time state)))
      (nl-canvas-window--step state 11.0)
      (should (= (nl-canvas-window--state-time state) time)))))

(ert-deftest nl-canvas-view-key-translation ()
  (should (equal (nl-canvas-window--key ?a) '("a" nil nil)))
  (should (equal (nl-canvas-window--key ?A) '("A" nil (shift))))
  (should (equal (nl-canvas-window--key ?\s) '(" " nil nil)))
  (should (equal (nl-canvas-window--key 13) '("Enter" nil nil)))
  (should (equal (nl-canvas-window--key 'left) '("ArrowLeft" nil nil)))
  (should (equal (nl-canvas-window--key 'S-up) '("ArrowUp" nil (shift))))
  (should-not (nl-canvas-window--key 'f35)))

(ert-deftest nl-canvas-view-emacs-keys-stay ()
  (dolist (key (list "\C-g" "\C-x" "\C-c"))
    (should-not (eq (lookup-key nl-canvas-view-mode-map key)
                    'nl-canvas-view-send-key))))

(ert-deftest nl-canvas-view-keyup-follows ()
  (nl-canvas-view-test--with state nl-canvas-view-test--page
    (nl-canvas-window--press state '("a" nil nil) 5.0)
    (nl-canvas-window--release-keys state 5.1)
    (should-not (string-match-p "keyup" (nl-canvas-view-test--log state)))
    (nl-canvas-window--release-keys state 6.0)
    (should (string-match-p "keyup a" (nl-canvas-view-test--log state)))))

(ert-deftest nl-canvas-view-mouse-events ()
  (nl-canvas-view-test--with state nl-canvas-view-test--page
    (nl-canvas-window--mouse state 'move 3 4)
    (nl-canvas-window--mouse state 'down 3 4 0)
    (nl-canvas-window--mouse state 'up 3 4 0)
    (nl-canvas-window--mouse state 'down 3 4 0)
    (nl-canvas-window--mouse state 'up 3 4 0 nil 2)
    (nl-canvas-window--mouse state 'wheel 3 4 100)
    (let ((log (nl-canvas-view-test--log state)))
      (dolist (re '("mousemove 3 4" "mousedown 3 4" "mouseup 3 4" "click 3 4"
                    "dblclick 3 4" "wheel 3 4 100"))
        (should (string-match-p re log))))))

(ert-deftest nl-canvas-view-double-click ()
  (nl-canvas-view-test--with state nl-canvas-view-test--page
    (should (= (nl-canvas-window--click state 3 4 1.0) 1))
    (should (= (nl-canvas-window--click state 3 4 2.0) 1))
    (should (= (nl-canvas-window--click state 3 4 2.1) 2))
    (should (= (nl-canvas-window--click state 3 4 2.2) 1))))

(ert-deftest nl-canvas-view-off-image ()
  (let ((posn (list t 1 '(5 . 6) 0 nil 1 '(0 . 0) nil '(10 . 12) '(40 . 30))))
    (when (fboundp 'posn-object-x-y)
      (should (equal (nl-canvas-window--position posn 2 '(40 . 30)) '(5 . 6)))
      (should-not (nl-canvas-window--position posn 2 '(80 . 60))))))

(ert-deftest nl-canvas-view-error-stops-once ()
  (nl-canvas-view-test--with state
      "<canvas></canvas><script>
function f() { requestAnimationFrame(f); nothing(); }
requestAnimationFrame(f);</script>"
    (nl-canvas-window--step state 1.0)
    (nl-canvas-window--step state 2.0)
    (nl-canvas-window--step state 3.0)
    (should (nl-canvas-window--state-stopped state))
    (should (= (nl-canvas-view-test--count
                "Animation stopped" (nl-canvas-view-test--log state))
               1))))

(ert-deftest nl-canvas-view-timer-ends ()
  (let* ((pair (nl-canvas-view-test--open nl-canvas-view-test--page))
         (state (cdr pair)))
    (should (nl-canvas-window--state-timer state))
    (kill-buffer (car pair))
    (should-not (nl-canvas-window--state-timer state))
    ;; A tick already under way does nothing for a dead buffer.
    (nl-canvas-window--tick state)
    (should-not (nl-canvas-window--state-timer state))))

(declare-function nl-webgl-gpu-attach "nl-webgl-gpu")
(defvar nl-webgl-gpu-total-draws)
(defvar nelisp-gpu-server-bin)

(ert-deftest nl-canvas-view-webgl-uses-the-gpu ()
  (let ((dir (getenv "NELISP_GPU_LISP")))
    (when dir (add-to-list 'load-path dir)))
  (unless (condition-case nil (require 'nl-webgl-gpu nil t) (error nil))
    (ert-skip "no nl-webgl-gpu"))
  (when (getenv "NELISP_GPU_SERVER")
    (setq nelisp-gpu-server-bin (getenv "NELISP_GPU_SERVER")))
  (require 'nl-webgl)
  (unless (nl-webgl-gpu-attach (nl-webgl-create-context 4 4 nil))
    (ert-skip "no GPU"))
  (let ((page "<canvas width=32 height=32></canvas><script>
var gl = document.querySelector('canvas').getContext('webgl');
var p = gl.createProgram();
[[gl.VERTEX_SHADER, 'attribute vec2 a; void main(){gl_Position=vec4(a,0.,1.);}'],
 [gl.FRAGMENT_SHADER, 'void main(){gl_FragColor=vec4(1.,0.,0.,1.);}']].forEach(function (x) {
  var s = gl.createShader(x[0]); gl.shaderSource(s, x[1]); gl.compileShader(s); gl.attachShader(p, s); });
gl.linkProgram(p); gl.useProgram(p);
gl.bindBuffer(gl.ARRAY_BUFFER, gl.createBuffer());
gl.bufferData(gl.ARRAY_BUFFER, new Float32Array([-1,-1, 1,-1, -1,1]), gl.STATIC_DRAW);
gl.enableVertexAttribArray(0); gl.vertexAttribPointer(0, 2, gl.FLOAT, false, 0, 0);
gl.drawArrays(gl.TRIANGLES, 0, 3);
</script>")
        (pictures nil))
    (dolist (gpu '(nil t))
      (let ((nl-canvas-host-gpu gpu)
            (before nl-webgl-gpu-total-draws))
        (nl-canvas-view-test--with state page
          (nl-canvas-window--render state)
          (push (copy-sequence
                 (nl-canvas--canvas-pixels
                  (nl-canvas-window--state-picture state)))
                pictures))
        (should (eq (> nl-webgl-gpu-total-draws before) gpu))))
    ;; The average of the samples of an edge pixel may be rounded either way.
    (should (cl-every (lambda (p q)
                        (cl-every (lambda (at)
                                    (<= (abs (- (logand (ash p at) 255)
                                                (logand (ash q at) 255)))
                                        1))
                                  '(0 -8 -16 -24)))
                      (car pictures) (cadr pictures)))))

;;; nl-canvas-view-test.el ends here
(defvar nl-canvas-window--gc)
(defvar nl-canvas-window--states)

(ert-deftest nl-canvas-view-gc-threshold-while-playing ()
  (let* ((nl-canvas-window--states nil)
         (nl-canvas-window--gc nil)
         (nl-canvas-window-gc-threshold (* 64 1024 1024))
         (shown t)
         (nl-canvas-window-visible-function (lambda (_) shown))
         (gc-cons-threshold 1000000)
         (page "<canvas width=4 height=4></canvas>")
         a b)
    (unwind-protect
        (progn
          (setq a (car (nl-canvas-view-test--open page)))
          (should (= gc-cons-threshold (* 64 1024 1024)))
          (with-current-buffer a (nl-canvas-view-toggle-pause))
          (should (= gc-cons-threshold 1000000))
          (with-current-buffer a (nl-canvas-view-toggle-pause))
          (should (= gc-cons-threshold (* 64 1024 1024)))
          (setq b (car (nl-canvas-view-test--open page)))
          (kill-buffer a)
          (should (= gc-cons-threshold (* 64 1024 1024)))
          (setq shown nil)
          (nl-canvas-window--gc-update)
          (should (= gc-cons-threshold 1000000))
          (setq shown t)
          (nl-canvas-window--gc-update)
          (with-current-buffer b
            (nl-canvas-window--fail nl-canvas-window--state "broken")
            (nl-canvas-window--step nl-canvas-window--state 0.0))
          (should (= gc-cons-threshold 1000000))
          (kill-buffer b)
          (should (= gc-cons-threshold 1000000))
          ;; A larger value of the user stays.
          (setq gc-cons-threshold (* 128 1024 1024))
          (setq a (car (nl-canvas-view-test--open page)))
          (should (= gc-cons-threshold (* 128 1024 1024)))
          (kill-buffer a)
          (should (= gc-cons-threshold (* 128 1024 1024))))
      (dolist (x (list a b))
        (when (buffer-live-p x) (kill-buffer x))))))


(ert-deftest nl-canvas-view-test-data-type ()
  "Opaque ready frames go as strings, translucent ones by the setting."
  (let* ((picture (nl-canvas-create 2 1))
         (bytes (make-string 8 255 nil))
         (types (lambda ()
                  (mapcar (lambda (setting)
                            (let ((nl-canvas-window-ready-data-type setting)
                                  (nl-canvas-window-data-type 'vector))
                              (nl-canvas-window--data-type picture)))
                          '(vector string opaque)))))
    (should (equal (funcall types) '(vector vector vector)))
    (setf (nl-canvas--canvas-frame picture) (list bytes nil t))
    (should (equal (funcall types) '(vector string string)))
    (setf (nl-canvas--canvas-frame picture) (list bytes nil nil))
    (should (equal (funcall types) '(vector string vector)))))
