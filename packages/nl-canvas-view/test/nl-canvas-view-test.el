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
      (cons buffer nl-canvas-view--state))))

(defmacro nl-canvas-view-test--with (var page &rest body)
  "Run BODY with VAR bound to the state of PAGE."
  (declare (indent 2))
  `(let* ((pair (nl-canvas-view-test--open ,page))
          (,var (cdr pair)))
     (unwind-protect (progn ,@body)
       (kill-buffer (car pair)))))

(defun nl-canvas-view-test--log (state)
  (with-current-buffer (nl-canvas-view--state-log state)
    (buffer-string)))

(defun nl-canvas-view-test--count (regexp text)
  (let ((start 0) (n 0))
    (while (string-match regexp text start)
      (setq n (1+ n) start (match-end 0)))
    n))

(ert-deftest nl-canvas-view-delay ()
  (should (< (abs (- (nl-canvas-view--delay 0.1 0.04) 0.06)) 1e-9))
  (should (= (nl-canvas-view--delay 0.1 0.5) 0.125))
  (should (= (nl-canvas-view--delay 0.033 0.031) 0.008)))

(ert-deftest nl-canvas-view-one-frame-a-tick ()
  (nl-canvas-view-test--with state nl-canvas-view-test--page
    (let ((host (nl-canvas-view--state-host state)))
      (nl-canvas-view--step state 100.0)
      (let ((frames (nl-canvas-view--state-frames state))
            (time (nl-canvas-view--state-time state)))
        ;; A long gap gives one frame and a bounded advance of page time.
        (nl-canvas-view--step state 160.0)
        (should (= (nl-canvas-view--state-frames state) (1+ frames)))
        (should (< (- (nl-canvas-view--state-time state) time) 101))
        (should-not (nl-canvas-view--state-stopped state)))
      (should host))))

(ert-deftest nl-canvas-view-pause ()
  (nl-canvas-view-test--with state nl-canvas-view-test--page
    (nl-canvas-view--step state 10.0)
    (setf (nl-canvas-view--state-paused state) t)
    (let ((time (nl-canvas-view--state-time state)))
      (nl-canvas-view--step state 11.0)
      (should (= (nl-canvas-view--state-time state) time)))))

(ert-deftest nl-canvas-view-key-translation ()
  (should (equal (nl-canvas-view--key ?a) '("a" nil nil)))
  (should (equal (nl-canvas-view--key ?A) '("A" nil (shift))))
  (should (equal (nl-canvas-view--key ?\s) '(" " nil nil)))
  (should (equal (nl-canvas-view--key 13) '("Enter" nil nil)))
  (should (equal (nl-canvas-view--key 'left) '("ArrowLeft" nil nil)))
  (should (equal (nl-canvas-view--key 'S-up) '("ArrowUp" nil (shift))))
  (should-not (nl-canvas-view--key 'f35)))

(ert-deftest nl-canvas-view-emacs-keys-stay ()
  (dolist (key (list "\C-g" "\C-x" "\C-c"))
    (should-not (eq (lookup-key nl-canvas-view-mode-map key)
                    'nl-canvas-view-send-key))))

(ert-deftest nl-canvas-view-keyup-follows ()
  (nl-canvas-view-test--with state nl-canvas-view-test--page
    (nl-canvas-view--press state '("a" nil nil) 5.0)
    (nl-canvas-view--release-keys state 5.1)
    (should-not (string-match-p "keyup" (nl-canvas-view-test--log state)))
    (nl-canvas-view--release-keys state 6.0)
    (should (string-match-p "keyup a" (nl-canvas-view-test--log state)))))

(ert-deftest nl-canvas-view-mouse-events ()
  (nl-canvas-view-test--with state nl-canvas-view-test--page
    (nl-canvas-view--mouse state 'move 3 4)
    (nl-canvas-view--mouse state 'down 3 4 0)
    (nl-canvas-view--mouse state 'up 3 4 0)
    (nl-canvas-view--mouse state 'dblclick 3 4)
    (nl-canvas-view--mouse state 'wheel 3 4 100)
    (let ((log (nl-canvas-view-test--log state)))
      (dolist (re '("mousemove 3 4" "mousedown 3 4" "mouseup 3 4" "click 3 4"
                    "dblclick 3 4" "wheel 3 4 100"))
        (should (string-match-p re log))))))

(ert-deftest nl-canvas-view-double-click ()
  (nl-canvas-view-test--with state nl-canvas-view-test--page
    (nl-canvas-view--click state 3 4 1.0)
    (nl-canvas-view--click state 3 4 2.0)
    (should-not (string-match-p "dblclick" (nl-canvas-view-test--log state)))
    (nl-canvas-view--click state 3 4 2.1)
    (should (string-match-p "dblclick 3 4" (nl-canvas-view-test--log state)))))

(ert-deftest nl-canvas-view-off-image ()
  (let ((posn (list t 1 '(5 . 6) 0 nil 1 '(0 . 0) nil '(10 . 12) '(40 . 30))))
    (when (fboundp 'posn-object-x-y)
      (should (equal (nl-canvas-view--position posn 2 '(40 . 30)) '(5 . 6)))
      (should-not (nl-canvas-view--position posn 2 '(80 . 60))))))

(ert-deftest nl-canvas-view-error-stops-once ()
  (nl-canvas-view-test--with state
      "<canvas></canvas><script>
function f() { requestAnimationFrame(f); nothing(); }
requestAnimationFrame(f);</script>"
    (nl-canvas-view--step state 1.0)
    (nl-canvas-view--step state 2.0)
    (nl-canvas-view--step state 3.0)
    (should (nl-canvas-view--state-stopped state))
    (should (= (nl-canvas-view-test--count
                "Animation stopped" (nl-canvas-view-test--log state))
               1))))

(ert-deftest nl-canvas-view-timer-ends ()
  (let* ((pair (nl-canvas-view-test--open nl-canvas-view-test--page))
         (state (cdr pair)))
    (should (nl-canvas-view--state-timer state))
    (kill-buffer (car pair))
    (should-not (nl-canvas-view--state-timer state))
    ;; A tick already under way does nothing for a dead buffer.
    (nl-canvas-view--tick state)
    (should-not (nl-canvas-view--state-timer state))))

;;; nl-canvas-view-test.el ends here
