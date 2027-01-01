;;; nl-canvas-3d-test.el --- 3D scenes -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'nl-canvas-3d)

(defun nl3t-near (a b &optional tolerance)
  (should (= (length a) (length b)))
  (dotimes (i (length a))
    (should (< (abs (- (elt a i) (elt b i))) (or tolerance 1e-9)))))

(defun nl3t-rgb (canvas x y)
  (butlast (append (nl-canvas-get-pixel canvas x y) nil)))

;; Light from the viewer: a face towards the camera has its own colour.
(defun nl3t-scene (&optional width height)
  (nl-canvas-3d-create (or width 40) (or height 40) :background "#000000"
                       :ambient 0.2 :light '(0 0 1)))

(ert-deftest nl-canvas-3d-matrices ()
  ;; fov 90, aspect 2, near 1, far 3: f = 1.
  (nl3t-near (nl-canvas-3d--perspective 90 2.0 1.0 3.0)
             [0.5 0 0 0  0 1 0 0  0 0 -2 -1  0 0 -3 0])
  (nl3t-near (nl-canvas-3d--look-at [0.0 0.0 5.0] [0.0 0.0 0.0] [0.0 1.0 0.0])
             [1 0 0 0  0 1 0 0  0 0 1 0  0 0 -5 1])
  ;; From +X: the world's -Z is to the right.
  (nl3t-near (nl-canvas-3d--look-at [2.0 0.0 0.0] [0.0 0.0 0.0] [0.0 1.0 0.0])
             [0 0 1 0  0 1 0 0  -1 0 0 0  0 0 -2 1])
  ;; Scale 2 3 4, a quarter turn about Z, then move.
  (let ((m (nl-canvas-3d--model [1.0 2.0 3.0] [0.0 0.0 90.0] [2.0 3.0 4.0])))
    (nl3t-near (car m) [0 2 0 0  -3 0 0 0  0 0 4 0  1 2 3 1])
    (nl3t-near (cdr m) (vector 0 0.5 0 0  (/ -1.0 3) 0 0 0  0 0 0.25 0  0 0 0 1)))
  ;; X first, then Y.
  (let ((r (nl-canvas-3d--rotation [90.0 90.0 0.0])))
    ;; The Y axis goes to Z by X, then to X by Y.
    (nl3t-near (cl-subseq r 4 8) [1 0 0 0])))

(ert-deftest nl-canvas-3d-box-from-the-front ()
  (let ((scene (nl3t-scene)))
    (nl-canvas-3d-add scene (nl-canvas-3d-box 2 2 2 :color "#ff8000"))
    (let ((canvas (nl-canvas-3d-draw scene)))
      (should (equal (nl3t-rgb canvas 20 20) '(255 128 0)))
      (should (equal (nl3t-rgb canvas 12 28) '(255 128 0)))
      (should (equal (nl3t-rgb canvas 1 1) '(0 0 0)))
      (should (equal (nl3t-rgb canvas 38 20) '(0 0 0))))))

(ert-deftest nl-canvas-3d-nearer-covers ()
  (dolist (order '((near far) (far near)))
    (let ((scene (nl3t-scene)))
      (dolist (which order)
        (nl-canvas-3d-add scene (nl-canvas-3d-box 2 2 0.2 :color (if (eq which 'near) "#ff0000" "#0000ff"))
                          :position (list 0 0 (if (eq which 'near) 1 -1))))
      (should (equal (nl3t-rgb (nl-canvas-3d-draw scene) 20 20) '(255 0 0))))))

(defun nl3t-normals (mesh)
  (let ((data (nl-canvas-3d-mesh-data-data mesh)))
    (cl-loop for i below (nl-canvas-3d-mesh-data-count mesh)
             collect (cl-subseq data (+ (* 9 i) 6) (+ (* 9 i) 9)))))

(ert-deftest nl-canvas-3d-normals ()
  ;; Two faces of a roof which share the ridge along Y.
  (let* ((points '((-1 0 0) (0 0 1) (0 1 1) (1 0 0)))
         (faces '((0 1 2) (1 3 2)))
         (s (/ 1.0 (sqrt 2)))
         (flat (nl3t-normals (nl-canvas-3d-mesh points faces)))
         (smooth (nl3t-normals (nl-canvas-3d-mesh points faces :smooth t))))
    (dotimes (i 3) (nl3t-near (nth i flat) (vector (- s) 0 s)))
    (dotimes (i 3) (nl3t-near (nth (+ 3 i) flat) (vector s 0 s)))
    ;; Vertex 1 is in both: the faces weigh by their areas, which are equal
    ;; here (each the triangle with the ridge).
    (nl3t-near (nth 0 smooth) (vector (- s) 0 s))
    (nl3t-near (nth 1 smooth) [0 0 1])
    (nl3t-near (nth 3 smooth) [0 0 1]))
  ;; The ready shapes point outward.
  (dolist (mesh (list (nl-canvas-3d-box 1 2 3) (nl-canvas-3d-sphere 1 8)
                      (nl-canvas-3d-cylinder 1 2 8)))
    (let ((data (nl-canvas-3d-mesh-data-data mesh)))
      (dotimes (face (/ (nl-canvas-3d-mesh-data-count mesh) 3))
        (let* ((p (lambda (k) (cl-subseq data (* 9 (+ (* 3 face) k)) (+ 3 (* 9 (+ (* 3 face) k))))))
               (a (funcall p 0))
               (n (nl-canvas-3d--cross (nl-canvas-3d--sub (funcall p 1) a)
                                       (nl-canvas-3d--sub (funcall p 2) a)))
               (centre (cl-map 'vector (lambda (x y z) (/ (+ x y z) 3.0))
                               a (funcall p 1) (funcall p 2))))
          ;; Zero at the poles.
          (should (>= (nl-canvas-3d--dot n centre) -1e-9))
          (dotimes (k 3)
            (should (> (+ 1e-9 (nl-canvas-3d--dot
                                (cl-subseq data (+ 6 (* 9 (+ (* 3 face) k)))
                                           (+ 9 (* 9 (+ (* 3 face) k))))
                                centre))
                       0))))))))

(ert-deftest nl-canvas-3d-redraws-when-changed ()
  (let* ((scene (nl3t-scene))
         (box (nl-canvas-3d-add scene (nl-canvas-3d-box 1 1 1 :color "#ffffff")))
         (canvas (nl-canvas-3d-draw scene)))
    (should canvas)
    (should-not (nl-canvas-3d-draw scene))
    (nl-canvas-3d-move box :position '(1.2 0 0))
    (should (eq (nl-canvas-3d-draw scene) canvas))
    (should (equal (nl3t-rgb canvas 20 20) '(0 0 0)))
    (should-not (nl-canvas-3d-draw scene))
    (nl-canvas-3d-set-camera scene :eye '(1.2 0 5) :target '(1.2 0 0))
    (should (nl-canvas-3d-draw scene))
    (should (equal (nl3t-rgb canvas 20 20) '(255 255 255)))
    (nl-canvas-3d-remove scene box)
    (should (nl-canvas-3d-draw scene))
    (should (equal (nl3t-rgb canvas 20 20) '(0 0 0)))
    (nl-canvas-3d-remove scene box)
    (should-not (nl-canvas-3d-draw scene))
    (should-error (nl-canvas-3d-move box :position '(0 0 0)) :type 'nl-canvas-3d-error)))

(ert-deftest nl-canvas-3d-write-keeps-the-change ()
  (let ((scene (nl3t-scene 8 8))
        (file (make-temp-file "nl3t" nil ".png")))
    (unwind-protect
        (progn
          (nl-canvas-3d-write-png scene file)
          (should (> (nth 7 (file-attributes file)) 20))
          (should (nl-canvas-3d-draw scene)))
      (delete-file file))))

(ert-deftest nl-canvas-3d-buffers-once ()
  (let* ((scene (nl3t-scene 16 16))
         (box (nl-canvas-3d-box 1 1 1))
         (a (nl-canvas-3d-add scene box))
         (made 0) (filled 0)
         (create (symbol-function 'nl-webgl-create-buffer))
         (data (symbol-function 'nl-webgl-buffer-data)))
    (nl-canvas-3d-add scene box :position '(1 0 0))
    (nl-canvas-3d-add scene (nl-canvas-3d-lines '((0 0 0) (1 1 1))))
    (cl-letf (((symbol-function 'nl-webgl-create-buffer)
               (lambda (&rest args) (cl-incf made) (apply create args)))
              ((symbol-function 'nl-webgl-buffer-data)
               (lambda (&rest args) (cl-incf filled) (apply data args))))
      (dotimes (i 10)
        (nl-canvas-3d-move a :rotation (list 0 (* 10 i) 0))
        (should (nl-canvas-3d-draw scene))))
    (should (= made 2))
    (should (= filled 2))
    ;; The mesh stays while an object uses it.
    (nl-canvas-3d-remove scene a)
    (should (= (hash-table-count (nl-canvas-3d-scene-buffers scene)) 2))
    (nl-canvas-3d-release scene)
    (should (= (hash-table-count (nl-canvas-3d-scene-buffers scene)) 0))
    (should (nl-canvas-3d-draw scene))))

(ert-deftest nl-canvas-3d-orbit ()
  (let* ((scene (nl3t-scene))
         (mouse (plist-get (list :f (nl-canvas-3d--mouse scene)) :f)))
    (nl-canvas-3d-draw scene)
    ;; Movement without a button does nothing.
    (funcall mouse 'move 3 3)
    (should-not (nl-canvas-3d-draw scene))
    (funcall mouse 'down 10 10 0 nil)
    ;; A quarter turn to the left: the eye goes to -X.
    (funcall mouse 'move (+ 10 (/ float-pi 0.02)) 10)
    (nl3t-near (nl-canvas-3d-scene-eye scene) [-5 0 0] 1e-6)
    (funcall mouse 'up 0 0 0 nil 1)
    (funcall mouse 'move 30 30)
    (nl3t-near (nl-canvas-3d-scene-eye scene) [-5 0 0] 1e-6)
    ;; Dragging down raises the eye, not beyond the pole.
    (funcall mouse 'down 0 0 0 nil)
    (funcall mouse 'move 0 1000)
    (should (< 4.9 (aref (nl-canvas-3d-scene-eye scene) 1) 5.0))
    (funcall mouse 'up 0 0 0 nil 1)
    (funcall mouse 'wheel 0 0 100)
    (let ((e (nl-canvas-3d-scene-eye scene)))
      (should (< (abs (- (sqrt (nl-canvas-3d--dot e e)) 5.5)) 1e-6)))
    (funcall mouse 'wheel 0 0 -100)
    (let ((e (nl-canvas-3d-scene-eye scene)))
      (should (< (abs (- (sqrt (nl-canvas-3d--dot e e)) 5.0)) 1e-6)))
    (should (nl-canvas-3d-draw scene))))

(ert-deftest nl-canvas-3d-window ()
  (let* ((nl-canvas-window-visible-function (lambda (_) t))
         (scene (nl3t-scene 16 16))
         (box (nl-canvas-3d-add scene (nl-canvas-3d-box 1 1 1)))
         (times nil))
    (save-window-excursion
      (let* ((buffer (nl-canvas-3d-show "3d" scene :update (lambda (s time)
                                                             (should (eq s scene))
                                                             (push time times))))
             (state (buffer-local-value 'nl-canvas-window--state buffer)))
        (unwind-protect
            (progn
              (should (= (nl-canvas-window--state-frames state) 1))
              (nl-canvas-window--step state 1.0)
              (should times)
              (should (= (nl-canvas-window--state-frames state) 1))
              (nl-canvas-3d-move box :rotation '(0 30 0))
              (nl-canvas-window--step state 1.1)
              (should (= (nl-canvas-window--state-frames state) 2)))
          (kill-buffer buffer))))
    ;; Closing freed the GL objects.
    (should-not (nl-canvas-3d-scene-gl scene))))

(ert-deftest nl-canvas-3d-option-errors ()
  (let ((says (lambda (name f)
                (let ((err (should-error (funcall f) :type 'nl-canvas-3d-error)))
                  (should (string-match-p (regexp-quote name) (error-message-string err)))))))
    (funcall says ":backgroud" (lambda () (nl-canvas-3d-create 4 4 :backgroud "red")))
    (funcall says ":background" (lambda () (nl-canvas-3d-create 4 4 :background "no such")))
    (funcall says ":ambient" (lambda () (nl-canvas-3d-create 4 4 :ambient 2)))
    (funcall says ":light" (lambda () (nl-canvas-3d-create 4 4 :light '(1 2))))
    (funcall says ":fov" (lambda () (nl-canvas-3d-create 4 4 :camera '(:fov 200))))
    (funcall says ":far" (lambda () (nl-canvas-3d-create 4 4 :camera '(:near 2 :far 1))))
    (funcall says ":colors" (lambda () (nl-canvas-3d-box 1 1 1 :colors '("red"))))
    (funcall says ":smoth" (lambda () (nl-canvas-3d-box 1 1 1 :smoth t)))
    (funcall says ":color" (lambda () (nl-canvas-3d-lines '((0 0 0) (1 0 0)) :color)))
    (funcall says "segments" (lambda () (nl-canvas-3d-sphere 1 2)))
    (funcall says "triangles" (lambda () (nl-canvas-3d-mesh '((0 0 0)) '((0 1 2)))))
    (funcall says ":scale" (lambda () (nl-canvas-3d-add (nl3t-scene) (nl-canvas-3d-plane 1 1) :scale 0)))
    (funcall says ":fps" (lambda () (nl-canvas-3d-show "x" (nl3t-scene) :fps 1))))
  ;; A number before the keywords is the segment count.
  (should (= (nl-canvas-3d-mesh-data-count (nl-canvas-3d-sphere 1 6 :color "red"))
             (* 6 3 6)))
  (should (= (nl-canvas-3d-mesh-data-count (nl-canvas-3d-surface #'+ 0 1 0 1 2 3)) 36)))

;;;; GPU

(defun nl3t-plot ()
  (let ((scene (nl-canvas-3d-create 96 72 :camera '(:eye (3 -4 3) :up (0 0 1)))))
    (nl-canvas-3d-add scene (nl-canvas-3d-surface
                             (lambda (x y) (* 0.5 (sin (* 2 x)) (cos (* 2 y))))
                             -1.5 1.5 -1.5 1.5 12 12))
    (nl-canvas-3d-add scene (nl-canvas-3d-box 0.5 0.5 0.5 :color "#cc4444")
                      :position '(0 0 1) :rotation '(20 30 40))
    scene))

(ert-deftest nl-canvas-3d-gpu-equals-cpu ()
  (let ((dir (getenv "NELISP_GPU_LISP")))
    (when dir (add-to-list 'load-path dir)))
  (skip-unless (require 'nl-webgl-gpu nil t))
  (when (getenv "NELISP_GPU_SERVER")
    (defvar nelisp-gpu-server-bin)
    (setq nelisp-gpu-server-bin (getenv "NELISP_GPU_SERVER")))
  (skip-unless (nl-webgl-gpu-available-p))
  (let* ((gpu-scene (nl3t-plot))
         (gpu (nl-canvas-3d-draw gpu-scene))
         (cpu (cl-letf (((symbol-function 'nl-webgl-gpu-attach) #'ignore))
                (nl-canvas-3d-draw (nl3t-plot))))
         (far 0) (compared 0))
    (should (nl-webgl-gpu-attached-p (nl-canvas-3d-scene-gl gpu-scene)))
    (should (> (plist-get (nl-webgl-gpu-statistics (nl-canvas-3d-scene-gl gpu-scene)) :draws) 0))
    (cl-flet ((at (c x y) (nl-canvas-get-pixel c x y))
              (off (a b) (cl-loop for p across (vconcat a) for q across (vconcat b)
                                  maximize (abs (- p q)))))
      (cl-loop for y from 1 below 71 do
               (cl-loop for x from 1 below 95 do
                        ;; Away from edges: the CPU picture is even around it.
                        (let ((p (at cpu x y)))
                          (when (cl-every (lambda (d) (<= (off p (at cpu (+ x (car d)) (+ y (cdr d)))) 6))
                                          '((1 . 0) (-1 . 0) (0 . 1) (0 . -1)))
                            (cl-incf compared)
                            (when (> (off p (at gpu x y)) 2) (cl-incf far)))))))
    (should (> compared 3000))
    (should (= far 0))))

(provide 'nl-canvas-3d-test)
;;; nl-canvas-3d-test.el ends here
