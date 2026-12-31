;;; nl-glsl-test.el --- tests of nl-glsl -*- lexical-binding: t; -*-

;; This file is part of nl-glsl.

;; nl-glsl is free software: you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by the
;; Free Software Foundation, either version 3 of the License, or (at your
;; option) any later version.
;;
;; nl-glsl is distributed in the hope that it will be useful, but WITHOUT
;; ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
;; FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License
;; for more details.
;;
;; You should have received a copy of the GNU General Public License along
;; with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Expected values come from reference.js (pure mathematics in node, single
;; precision), from the GLSL ES 1.00 specification, or by hand from it.
;; Which shaders are accepted is compared with glslangValidator by
;; tools/glsl-compare.sh.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'nl-glsl)

(defconst nl-glsl-test--dir
  (file-name-directory (or load-file-name buffer-file-name default-directory)))

(defun nl-glsl-test--reference ()
  "Read the cases made by reference.js."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "expected.eld" nl-glsl-test--dir))
    (goto-char (point-min))
    (read (current-buffer))))

(defvar nl-glsl-test--cases nil)

(defun nl-glsl-test--cases ()
  "Return the reference cases, read once."
  (or nl-glsl-test--cases
      (setq nl-glsl-test--cases (nl-glsl-test--reference))))

(defun nl-glsl-test--program (vertex fragment &optional bindings)
  "Compile and link VERTEX and FRAGMENT with BINDINGS."
  (nl-glsl-link (nl-glsl-compile vertex 'vertex)
                (nl-glsl-compile fragment 'fragment) bindings))

(defun nl-glsl-test--sampler (unit s tt lod out)
  "The 2D sampler of reference.js: UNIT S TT LOD into OUT."
  (aset out 0 s) (aset out 1 tt) (aset out 2 (+ unit (* lod 0.25))) (aset out 3 (* s tt)))

(defun nl-glsl-test--cube (_unit x y z lod out)
  "The cube sampler of reference.js: X Y Z LOD into OUT."
  (aset out 0 x) (aset out 1 y) (aset out 2 z) (aset out 3 lod))

(defun nl-glsl-test--derivative (_site axis value)
  "The derivative of reference.js for AXIS and VALUE."
  (* value (if (= axis 0) 2.0 -3.0)))

(defun nl-glsl-test--uniform (program name)
  "Return the offset of the uniform NAME of PROGRAM, or nil."
  (let ((e (cl-find name (nl-glsl-program-uniforms program)
                    :key (lambda (u) (aref u 0)) :test #'equal)))
    (and e (aref e 3))))

(defun nl-glsl-test--run-case (case &optional skew)
  "Run CASE of the reference; return the list of mismatches.
SKEW is added to every expected value."
  (pcase-let* ((`(,name ,tol ,decls ,body . ,inputs) case)
               (es3 (string-prefix-p "es3-" name))
               (source (concat (if es3 "#version 300 es\nprecision mediump float;\nout vec4 color;\n" "")
                               (if (string-match-p "dFd\\|fwidth" body)
                                   "#extension GL_OES_standard_derivatives : enable\n" "")
                               "precision mediump float;\n"
                               "uniform vec4 a; uniform vec4 b; uniform vec4 c;\n"
                               decls "\nvoid main(){ "
                               (if es3 (replace-regexp-in-string "gl_FragColor" "color" body) body)
                               " }\n"))
               (program (nl-glsl-test--program
                         (if es3 "#version 300 es\nvoid main(){}" "void main(){}") source))
               (function (nl-glsl-function program 'fragment
                                           :sampler #'nl-glsl-test--sampler
                                           :cube-sampler #'nl-glsl-test--cube
                                           :derivative #'nl-glsl-test--derivative))
               (uniforms (make-vector (nl-glsl-program-uniform-size program) 0.0))
               (in (make-vector 7 0.0))
               (out (make-vector 4 0.0))
               (bad nil))
    (when (nl-glsl-test--uniform program "s")
      (aset uniforms (nl-glsl-test--uniform program "s") 3.0))
    (when (nl-glsl-test--uniform program "k")
      (aset uniforms (nl-glsl-test--uniform program "k") 5.0))
    (dolist (input inputs)
      (let ((values (car input))
            (want (cadr input)))
        (cl-loop for u in '("a" "b" "c")
                 for base from 0 by 4
                 for offset = (nl-glsl-test--uniform program u)
                 when offset do (dotimes (i 4) (aset uniforms (+ offset i) (aref values (+ base i)))))
        (fillarray out 0.0)
        (funcall function in uniforms (vector) out)
        (dotimes (i 4)
          (let ((w (+ (aref want i) (or skew 0.0)))
                (g (aref out i)))
            (unless (<= (abs (- g w)) (* tol (max 1.0 (abs w))))
              (push (list name i g w) bad))))))
    (nreverse bad)))

(defun nl-glsl-test--group (from to)
  "Check the reference cases with index in [FROM, TO)."
  (let* ((cases (nl-glsl-test--cases))
         (bad nil))
    (cl-loop for case in (nthcdr from cases)
             repeat (- (min to (length cases)) from)
             do (setq bad (append bad (nl-glsl-test--run-case case))))
    (should (equal (cl-subseq bad 0 (min 5 (length bad))) nil))))

(ert-deftest nl-glsl-values-builtins-1 () (nl-glsl-test--group 0 20))
(ert-deftest nl-glsl-values-builtins-2 () (nl-glsl-test--group 20 40))
(ert-deftest nl-glsl-values-builtins-3 () (nl-glsl-test--group 40 59))
(ert-deftest nl-glsl-values-programs-1 () (nl-glsl-test--group 59 74))
(ert-deftest nl-glsl-values-programs-2 () (nl-glsl-test--group 74 89))

(ert-deftest nl-glsl-values-es3 () (nl-glsl-test--group 89 99))

(ert-deftest nl-glsl-values-count ()
  "All cases of reference.js are covered by the groups above."
  (should (= (length (nl-glsl-test--cases)) 99))
  (should (= (cl-count-if (lambda (c) (string-match-p "\\`p[0-9]" (car c)))
                          (nl-glsl-test--cases))
             30)))

(ert-deftest nl-glsl-values-negative-control ()
  "A wrong expected value is noticed."
  (should (nl-glsl-test--run-case (car (nl-glsl-test--cases)) 0.01)))

;;; Semantics, expected by hand from the specification

(defconst nl-glsl-test--semantics
  '(("" "int i = 0; float s = 0.0; do { i++; if (i == 2) continue; s += float(i); } while (i < 4); gl_FragColor = vec4(s, float(i), 0, 0);"
             [8.0 4.0 0.0 0.0] nil)
    ("" "int i = 3; float s = 0.0; while (bool go = i > 0) { i--; s += go ? 1.0 : 100.0; } for (int k = 0; bool c = k < 2; k++) s += 10.0; gl_FragColor = vec4(s);"
             [23.0 23.0 23.0 23.0] nil)
    ("uniform sampler2D t[2];" "vec4 c = vec4(0); for (int i = 0; i < 2; i++) c += texture2D(t[i], vec2(float(i))); gl_FragColor = c;"
             [8.0 1.0 0.0 2.0] [3.0 5.0])
    ("struct S { float a[3]; int n; }; void fill(out S s, float v[3]) { for (int i = 0; i < 3; i++) s.a[i] = v[i] * 2.0; s.n = 3; } float sum(S s) { float t = 0.0; for (int i = 0; i < 3; i++) t += s.a[i]; return t; }" "float v[3]; v[0] = 1.0; v[1] = 2.0; v[2] = 3.0; S s; fill(s, v); gl_FragData[0] = vec4(sum(s), float(s.n), 0, 1);"
             [12.0 3.0 0.0 1.0] nil)
    ("float g = 1.0; float bump() { g += 10.0; return 1.0; }" "float a = g + bump(); float b = g * bump() + g; vec2 v = vec2(g, bump()); gl_FragColor = vec4(a, b, v);"
             [2.0 32.0 21.0 1.0] nil)
    ("" "mat2 m = mat2(1.0, 2.0, 3.0, 4.0); m *= m; vec2 v = vec2(1.0, 2.0); v = v.yx; v *= m; gl_FragColor = vec4(m[0], v);"
             [7.0 10.0 24.0 52.0] nil)
    ("void sw(inout vec2 a, inout vec2 b) { vec2 t = a; a = b; b = t; }" "vec4 v = vec4(1,2,3,4); sw(v.xy, v.zw); float x = 1.0; x += (x = 5.0); gl_FragColor = vec4(v.xy, v.z, v.w);"
             [3.0 4.0 1.0 2.0] nil)
    ("int f(int k) { if (k > 0) { for (int i = 0; i < 9; i++) { if (i == k) return i * 2; } } return -1; }" "gl_FragColor = vec4(f(0), f(3), f(20), f(f(1)));"
             [-1.0 6.0 -1.0 4.0] nil)
    ("" "float a[30]; for (int i = 0; i < 30; i++) a[i] = float(i); float s = 0.0; for (int i = 29; i >= 0; i--) s += a[i]; vec4 w[2]; w[1] = vec4(1); w[1][int(a[2])] = 7.0; gl_FragColor = vec4(s, w[1].zyx);"
             [435.0 7.0 1.0 1.0] nil)
    ("float twice(const in float x, const in highp float y) { return x * 2.0 + y; }" "gl_FragColor = vec4(twice(2.0, 1.0), twice(1.0, 0.0), 0, 1);"
             [5.0 2.0 0.0 1.0] nil))
  "Cases (DECLARATIONS BODY EXPECTED-COLOR UNIFORMS).")

(ert-deftest nl-glsl-semantics ()
  "Evaluation order, jumps, parameters, loop declarations."
  (dolist (case nl-glsl-test--semantics)
    (let* ((program (nl-glsl-test--program
                     "void main(){}"
                     (concat "precision mediump float;\n" (nth 0 case)
                             "\nvoid main(){ " (nth 1 case) " }")))
           (fs (nl-glsl-function program 'fragment
                                 :sampler (lambda (unit s _t _lod out)
                                            (aset out 0 unit) (aset out 1 s)
                                            (aset out 2 0.0) (aset out 3 1.0))))
           (out (make-vector 4 -9.0)))
      (funcall fs (make-vector 7 0.0)
               (or (nth 3 case) (make-vector (nl-glsl-program-uniform-size program) 0.0))
               [] out)
      (should (equal (list (nth 1 case) out) (list (nth 1 case) (nth 2 case)))))))

(ert-deftest nl-glsl-special-values ()
  "Infinities, NaN and division by zero do not signal."
  (let* ((program (nl-glsl-test--program
                   "void main(){}"
                   "precision mediump float; uniform float x; uniform vec4 v;
                    void main(){ int i = int(x); int z = i / (i - i); float a[3];
                      a[0] = 0.0; a[1] = 1.0; a[2] = 2.0;
                      vec4 r = floor(v) + ceil(v) + fract(v) + mod(v, x) + sin(v) + cos(v) + tan(v) + asin(v)
                        + acos(v) + atan(v, v) + pow(v, v) + exp(v) + log(v) + exp2(v) + log2(v) + sqrt(v)
                        + inversesqrt(v) + sign(v) + abs(v) + normalize(v) + smoothstep(x, x, v) + clamp(v, x, x);
                      gl_FragColor = r + vec4(a[i], float(z), length(v), 1.0 / x); }"))
         (fs (nl-glsl-function program 'fragment))
         (u (make-vector (nl-glsl-program-uniform-size program) 0.0))
         (out (make-vector 4 0.0)))
    (dolist (x (list 0.0 1.0e+INF -1.0e+INF 0.0e+NaN 1.0e30 -1.0))
      (fillarray u x)
      (should (funcall fs (make-vector 7 0.0) u [] out)))))

;;; Errors

(defun nl-glsl-test--log (source &optional stage)
  "Return the log of compiling SOURCE for STAGE, or nil if accepted."
  (condition-case err
      (progn (nl-glsl-compile source (or stage 'fragment)) nil)
    (nl-glsl-error (cadr err))))

(ert-deftest nl-glsl-log-form ()
  "Logs have WebGL's form with the right line."
  (dolist (case '(("precision mediump float;\nvoid main(){\n  float a = 1;\n}\n" 3)
                  ("precision mediump float;\n\n\nvoid main(){ b = 1.0; }\n" 4)
                  ("#version 100\n#error x\n" 2)
                  ("precision mediump float;\n#line 40\nfloat f = q;\n" 41)
                  ("/* a\nb */ void main(){ ` }" 2)))
    (should (string-match (format "\\`ERROR: 0:%d: " (cadr case))
                          (nl-glsl-test--log (car case))))))

(ert-deftest nl-glsl-stage-checked ()
  (should-error (nl-glsl-compile "void main(){}" 'geometry) :type 'nl-glsl-error)
  (should-error (nl-glsl-compile 42 'vertex) :type 'nl-glsl-error))

(ert-deftest nl-glsl-link-errors ()
  "Link errors of the specification, sections 4.3, 4.5 and appendix A."
  (let ((frag "precision mediump float; void main(){}"))
    (dolist (pair
             (list
              ;; Varying used but not declared, and of another type.
              (list "void main(){}" "precision mediump float; varying vec2 v; void main(){ gl_FragColor = v.xyxy; }")
              (list "varying vec3 v; void main(){}" "precision mediump float; varying vec2 v; void main(){ gl_FragColor = v.xyxy; }")
              ;; Invariance must match.
              (list "varying vec2 v; void main(){}" "precision mediump float; invariant varying vec2 v; void main(){ gl_FragColor = v.xyxy; }")
              ;; Uniform type and precision.
              (list "uniform float u; void main(){ gl_Position = vec4(u); }" "precision mediump float; uniform float u; void main(){ gl_FragColor = vec4(u); }")
              (list "uniform mediump float u; void main(){ gl_Position = vec4(u); }" "precision mediump float; uniform int u; void main(){ gl_FragColor = vec4(u); }")
              ;; Too many attributes and varyings.
              (list "attribute mat4 a; attribute mat4 b; attribute mat4 c; attribute mat4 d; attribute float e; void main(){ gl_Position = a[0]+b[0]+c[0]+d[0]+vec4(e); }" frag)
              (list "varying vec4 v[31]; void main(){}" "precision mediump float; varying vec4 v[31]; void main(){ gl_FragColor = v[0]; }")))
      (should-error (nl-glsl-test--program (car pair) (cadr pair)) :type 'nl-glsl-error))
    ;; Aliasing through bindings.
    (should-error (nl-glsl-test--program
                   "attribute vec4 a; attribute vec4 b; void main(){ gl_Position = a+b; }"
                   frag '(("a" . 1) ("b" . 1)))
                  :type 'nl-glsl-error)
    (should-error (nl-glsl-link (nl-glsl-compile "void main(){}" 'vertex)
                                (nl-glsl-compile "void main(){}" 'vertex))
                  :type 'nl-glsl-error)
    ;; A declared but unused varying need not be written.
    (should (nl-glsl-test--program "void main(){}" "precision mediump float; varying vec2 v; void main(){}"))))

;;; Layout

(ert-deftest nl-glsl-active-names ()
  "Names and sizes as WebGL reports them."
  (let* ((program
          (nl-glsl-test--program
           "attribute vec2 uv; attribute mat3 m; attribute vec4 unused; uniform mat4 mvp; varying vec2 v; varying float w[2];
            void main(){ v = uv; w[0] = m[0].x; w[1] = 1.0; gl_Position = mvp * vec4(1); }"
           "precision mediump float; struct L { vec3 b; float k[2]; }; uniform L a[2]; uniform float f[3]; uniform sampler2D s; uniform vec3 gone;
            varying vec2 v; varying float w[2];
            void main(){ gl_FragColor = vec4(a[1].b, a[0].k[1]) + vec4(f[2]) + texture2D(s, v) + vec4(w[1]); }"
           '(("m" . 4))))
         (uniforms (mapcar (lambda (u) (list (aref u 0) (aref u 1) (aref u 2) (aref u 3)))
                           (nl-glsl-program-uniforms program))))
    (should (equal uniforms
                   '(("mvp" mat4 1 0)
                     ("a[0].b" vec3 1 16) ("a[0].k[0]" float 2 19)
                     ("a[1].b" vec3 1 21) ("a[1].k[0]" float 2 24)
                     ("f[0]" float 3 26) ("s" sampler2D 1 29))))
    (should (= (nl-glsl-program-uniform-size program) 30))
    (should (equal (mapcar (lambda (a) (list (aref a 0) (aref a 1) (aref a 3)))
                           (nl-glsl-program-attributes program))
                   '(("uv" vec2 0) ("m" mat3 4))))
    (should (= (nl-glsl-program-attribute-size program) 28))
    (should (equal (mapcar (lambda (a) (list (aref a 0) (aref a 1) (aref a 2) (aref a 3)))
                           (nl-glsl-program-varyings program))
                   '(("v" vec2 1 0) ("w" float 2 2))))
    (should (= (nl-glsl-program-varying-size program) 4))))

(ert-deftest nl-glsl-stage-vectors ()
  "Vertex and fragment functions read and write the documented places."
  (let* ((program (nl-glsl-test--program
                   "attribute vec4 p; attribute mat2 m; uniform vec2 o; varying vec3 v;
                    void main(){ gl_Position = p; gl_PointSize = m[1][0] + o.y; v = vec3(m[0], m[1][1]); }"
                   "precision mediump float; varying vec3 v;
                    void main(){ gl_FragColor = vec4(gl_FragCoord.xy + gl_PointCoord, gl_FrontFacing ? v.z : -v.z, gl_FragCoord.w); }"))
         (vs (nl-glsl-function program 'vertex))
         (fs (nl-glsl-function program 'fragment))
         (in [1.0 2.0 3.0 4.0 5.0 6.0 0.0 1.0 7.0 8.0 0.0 1.0])
         (varyings (make-vector 3 0.0))
         (out (make-vector 5 0.0)))
    (should (funcall vs in [0.0 0.5] varyings out))
    (should (equal out [1.0 2.0 3.0 4.0 7.5]))
    (should (equal varyings [5.0 6.0 8.0]))
    (should (funcall fs [10.0 20.0 0.5 0.25 1.0 0.5 0.25] [0.0 0.0] varyings out))
    (should (equal (cl-subseq out 0 4) [10.5 20.25 8.0 0.25]))
    (should (funcall fs [10.0 20.0 0.5 0.25 0.0 0.5 0.25] [0.0 0.0] varyings out))
    (should (equal (aref out 2) -8.0))))

(ert-deftest nl-glsl-discard ()
  "Discard, also from inside functions and loops, returns nil."
  (let* ((program (nl-glsl-test--program
                   "void main(){}"
                   "precision mediump float; uniform float u; uniform float n;
                    void kill(float x){ for (int i = 0; i < 3; i++) { if (x > float(i) && i == 2) discard; } }
                    void main(){ gl_FragColor = vec4(0.5); kill(u); gl_FragColor = vec4(1.0); }"))
         (fs (nl-glsl-function program 'fragment))
         (out (make-vector 4 0.0)))
    (should (funcall fs (make-vector 7 0.0) [1.0] [] out))
    (should (equal out [1.0 1.0 1.0 1.0]))
    (should-not (funcall fs (make-vector 7 0.0) [3.0] [] out))
    (should (equal out [0.5 0.5 0.5 0.5]))))

(ert-deftest nl-glsl-loop-limit ()
  (let* ((program (nl-glsl-test--program
                   "void main(){}"
                   "precision mediump float; void main(){ float x = 0.0; while (true) { x += 1.0; } }"))
         (fs (nl-glsl-function program 'fragment :loop-limit 100)))
    (should-error (funcall fs (make-vector 7 0.0) [] [] (make-vector 4 0.0))
                  :type 'nl-glsl-error)
    (should-error (nl-glsl-function program 'fragment :loop-limit -1)
                  :type 'nl-glsl-error)))

(ert-deftest nl-glsl-out-of-range-index ()
  "A variable index is clamped to the array."
  (let* ((program (nl-glsl-test--program
                   "void main(){}"
                   "precision mediump float; uniform float i; uniform float u[3];
                    void main(){ float a[2]; a[0] = 1.0; a[1] = 2.0; a[int(i)] += 0.5;
                      gl_FragColor = vec4(a[0], a[1], u[int(i)], vec2(3, 4)[int(i)]); }"))
         (fs (nl-glsl-function program 'fragment))
         (u (make-vector 4 0.0))
         (out (make-vector 4 0.0)))
    (dolist (case '((99.0 [1.0 2.5 9.0 4.0]) (-5.0 [1.5 2.0 7.0 3.0])))
      (aset u (nl-glsl-test--uniform program "i") (car case))
      (cl-loop for v in '(7.0 8.0 9.0) for k from (nl-glsl-test--uniform program "u[0]")
               do (aset u k v))
      (funcall fs (make-vector 7 0.0) u [] out)
      (should (equal out (cadr case))))))

(ert-deftest nl-glsl-no-allocation ()
  "Running a shader makes no conses, vectors or strings (floats apart)."
  (unless (boundp 'nelisp-version)
   (let* ((program (nl-glsl-test--program
                   "void main(){}"
                   "precision mediump float; struct S { vec3 a[2]; }; uniform sampler2D s; uniform float u;
                    float f(vec3 v, int i){ if (i > 0) return v.x; return dot(v, v); }
                    void main(){ S t; for (int i = 0; i < 4; i++) { t.a[1] = vec3(u); t.a[0] = normalize(t.a[1] + 1.0); }
                      gl_FragColor = texture2D(s, t.a[0].xy) * f(t.a[int(u)], int(u)); }"))
         (sampler (byte-compile (lambda (_unit s tt _lod out) (aset out 0 s) (aset out 1 tt))))
         (fs (nl-glsl-function program 'fragment :sampler sampler))
         (in (make-vector 7 0.0))
         (u (vector 0.0 1.0))
         (out (make-vector 4 0.0))
         ;; Compiled, so that the loop itself allocates nothing.
         (loop (byte-compile (lambda (f i u o) (dotimes (_ 1000) (funcall f i u [] o))))))
    (funcall fs in u [] out)
    (let ((before (memory-use-counts)))
      (funcall loop fs in u out)
      (let ((after (memory-use-counts)))
        ;; conses, vector cells, string characters
        (should (< (- (nth 0 after) (nth 0 before)) 50))
        (should (< (- (nth 2 after) (nth 2 before)) 50))
        (should (< (- (nth 4 after) (nth 4 before)) 50)))))))

;;; Hostile input

(defun nl-glsl-test--refused (source)
  "Non-nil if SOURCE is refused with a log that is not an internal error."
  (let ((log (nl-glsl-test--log source)))
    (and log (not (string-match-p "internal error" log)))))

(defun nl-glsl-test--repeat (string n)
  "Return STRING N times."
  (apply #'concat (make-list n string)))

(ert-deftest nl-glsl-hostile-sources ()
  (let ((p "precision mediump float;\n"))
    (dolist (source
             (list
              (make-string 300000 ?x)
              (concat p "void main(){ float a = " (nl-glsl-test--repeat "(" 5000) "1.0"
                      (nl-glsl-test--repeat ")" 5000) "; }")
              (concat p "void main(){ float a = 1.0" (nl-glsl-test--repeat "+1.0" 5000) "; }")
              (concat p "void main(){" (nl-glsl-test--repeat "{" 5000))
              (concat p "void main(){ float a = " (nl-glsl-test--repeat "-" 5000) "1.0; }")
              ;; Macro expansion that grows without end.
              (concat "#define A0 x x x x x x x x\n"
                      (mapconcat (lambda (i) (format "#define A%d A%d A%d A%d A%d A%d A%d A%d A%d\n"
                                                     i (1- i) (1- i) (1- i) (1- i)
                                                     (1- i) (1- i) (1- i) (1- i)))
                                 (number-sequence 1 12) "")
                      "A12\n")
              (concat "#define F(x) x x\n" (nl-glsl-test--repeat "F(" 60) "1"
                      (nl-glsl-test--repeat ")" 60))
              (concat p "void main(){ float a[100000000]; }")
              (concat p "struct S { float a[60000]; }; struct T { S s[60000]; }; void main(){ T t; }")
              (concat "#if " (nl-glsl-test--repeat "(" 2000) "1\n#endif\n")))
      (should (nl-glsl-test--refused source)))))

(ert-deftest nl-glsl-hostile-programs ()
  "Exponential inlining and too much memory are refused."
  (let ((source (concat "precision mediump float;\nfloat f0(float x){ return x; }\n"
                        (mapconcat (lambda (i) (format "float f%d(float x){ return f%d(x) + f%d(x); }\n"
                                                       i (1- i) (1- i)))
                                   (number-sequence 1 40) "")
                        "void main(){ gl_FragColor = vec4(f40(1.0)); }")))
    (should-error (nl-glsl-test--program "void main(){}" source) :type 'nl-glsl-error))
  (let ((program (nl-glsl-test--program
                  "void main(){}"
                  "precision mediump float; void main(){ float a[60000]; float b[60000]; float c[60000]; float d[60000]; float e[60000]; a[0]=b[0]+c[0]+d[0]+e[0]; }")))
    (should-error (nl-glsl-function program 'fragment) :type 'nl-glsl-error)))

(ert-deftest nl-glsl-damaged-sources ()
  "Cut and altered sources give only `nl-glsl-error', never an internal one."
  (let ((source "precision mediump float;\n#define N 3\nstruct S { vec2 a[N]; int b; };\nuniform S u; varying vec3 v;\nfloat f(inout S s, const float k){ for (int i = 0; i < N; i++) { s.a[i] *= k; if (i > 1) break; } return s.a[1].x > 0.0 ? 1.0 : -k; }\nvoid main(){ S s; s.b = u.b; gl_FragColor = vec4(v.zyx, f(s, 2.0)) + mat4(1.0)[s.b]; }\n")
        (bytes "(){}[];,.+-*/=!<>&|?:#\"'`\\ 01x")
        (seed 7)
        (failures nil))
    (should (not (nl-glsl-test--log source)))
    (dotimes (n 400)
      (setq seed (% (* seed 48271) 2147483647))
      (let* ((at (% seed (length source)))
             (c (string (aref bytes (% (/ seed 997) (length bytes)))))
             (damaged (pcase (% n 4)
                        (0 (substring source 0 at))
                        (1 (concat (substring source 0 at) c (substring source (1+ at))))
                        (2 (concat (substring source 0 at) (substring source (min (length source) (+ at 1 (% n 9))))))
                        (_ (concat (substring source 0 at) c (substring source at)))))
             (log (nl-glsl-test--log damaged)))
        (when (and log (string-match-p "internal error" log))
          (push (list n log) failures))))
    (should (equal (car failures) nil))))

;;; GLSL ES 3.00

(ert-deftest nl-glsl-es3 ()
  "in, out, layout, integers and texture() of 3.00."
  (let* ((program
          (nl-glsl-test--program
           "#version 300 es
layout(location = 3) in vec2 p; flat out int k; flat out uint n; out vec2 v;
void main(){ k = int(p.x); n = uint(p.y); v = p; gl_Position = vec4(p, 0.0, 1.0); }"
           "#version 300 es
precision highp float; flat in int k; flat in uint n; in vec2 v;
uniform sampler2D s;
layout(location = 0) out vec4 color;
void main(){
  uint big = 0xFFFFFFFFu; big += n;
  int m = 2147483647; m += k;
  int bits = ((k << 4) | 3) ^ (k & 6);
  color = vec4(float(big), float(m), float(bits % 7), texture(s, v).y + textureLod(s, v, 2.0).z);
}"))
         (vs (nl-glsl-function program 'vertex))
         (fs (nl-glsl-function program 'fragment :sampler #'nl-glsl-test--sampler))
         (in (make-vector 16 0.0))
         (varyings (make-vector (nl-glsl-program-varying-size program) 0.0))
         (out (make-vector 5 0.0)))
    (aset in 12 5.0) (aset in 13 9.0)
    (funcall vs in [1.0] varyings out)
    (funcall fs (make-vector 7 0.0) [1.0] varyings out)
    ;; 0xFFFFFFFF + 9 wraps to 8; MAXINT + 5 wraps; ((5<<4)|3)^(5&6) = 87.
    (should (equal (cl-subseq out 0 4) [8.0 -2147483644.0 3.0 10.5]))))

(defun nl-glsl-test--es3-hook (function _sampler unit x y z w lod out)
  (cond ((eq function 'size) (aset out 0 8) (aset out 1 4) (aset out 2 2))
        ((eq function 'grad) (aset out 1 (aref out 3)))
        (t (aset out 0 x) (aset out 1 y) (aset out 2 z) (aset out 3 (+ unit lod w)))))

(defun nl-glsl-test--es3 (decls body want &rest setup)
  "Run a 3.00 fragment with DECLS and BODY; compare its output with WANT.
SETUP is a list of uniform names, each followed by its floats."
  (let* ((program (nl-glsl-test--program
                   "#version 300 es\nvoid main(){}"
                   (concat "#version 300 es\nprecision highp float; precision highp int;\n"
                           "out vec4 c;\n" decls "\nvoid main(){ " body " }\n")))
         (run (nl-glsl-function program 'fragment :texture #'nl-glsl-test--es3-hook))
         (uniforms (make-vector (max 1 (nl-glsl-program-uniform-size program)) 0.0))
         (out (make-vector 17 0.0)))
    (cl-loop for (name values) on setup by #'cddr
             do (cl-loop with entry = (cl-find name (nl-glsl-program-uniforms program)
                                               :key (lambda (e) (aref e 0)) :test #'equal)
                         for v in values for i from (aref entry 3)
                         do (aset uniforms i (float v))))
    (funcall run (make-vector 8 0.0) uniforms (vector) out)
    (cl-loop for w in want for i from 0
             do (should (< (abs (- w (aref out i))) 1e-6)))))

(ert-deftest nl-glsl-es3-switch ()
  (let ((body (concat "int r = 0; switch (m) { case 0: r = 1; break; case 1: r = 2; "
                      "case 2: r += 10; break; default: r = 100; } c = vec4(r);")))
    (nl-glsl-test--es3 "uniform int m;" body '(12 12) "m" '(1))
    (nl-glsl-test--es3 "uniform int m;" body '(100) "m" '(7)))
  (nl-glsl-test--es3 "uniform int m;"
                     (concat "int r = 0; switch (m) { case 0: r += 1; break; "
                             "default: r += 100; case 1: r += 2; } c = vec4(r);")
                     '(102) "m" '(9))
  (nl-glsl-test--es3 ""
                     (concat "int s = 0; for (int i = 0; i < 6; i++) { switch (i) { "
                             "case 1: continue; case 3: break; "
                             "default: int k = i * 2; s += k; break; } s += 100; } c = vec4(s);")
                     '(522))
  (nl-glsl-test--es3 (concat "int f(int i) { switch (i) { case 0: return 5; "
                             "default: return 7; } return 0; }")
                     "c = vec4(f(0), f(1), 0, 0);" '(5 7)))

(ert-deftest nl-glsl-es3-arrays ()
  (nl-glsl-test--es3 "" (concat "float a[3] = float[](1.0, 2.0, 3.0); float[3] b = a; a[1] = 9.0; "
                                "int i = 2; c = vec4(a[1], b[1], b[i], a == b ? 1.0 : 0.0);")
                     '(9 2 3 0))
  (nl-glsl-test--es3 "const vec2 k[2] = vec2[2](vec2(1,2), vec2(3,4)); uniform int i;"
                     "c = vec4(k[i], k[1]);" '(3 4 3 4) "i" '(1))
  (nl-glsl-test--es3 "float[2] f(float x) { return float[2](x, x + 1.0); }"
                     "float v[] = f(3.0); c = vec4(v[0], v[1], v.length(), 0);" '(3 4 2 0))
  (nl-glsl-test--es3 "struct S { float a; vec2 b; }; S l[2] = S[2](S(1.0, vec2(2,3)), S(4.0, vec2(5,6)));"
                     "c = vec4(l[1].b, l[0].a, l[1].a);" '(5 6 1 4)))

(ert-deftest nl-glsl-es3-matrices ()
  (nl-glsl-test--es3 "uniform mat2x3 m; uniform vec2 v; uniform vec3 w;"
                     "vec3 a = m * v; vec2 b = w * m; c = vec4(a.x, a.z, b);"
                     '(9 15 14 32) "m" '(1 2 3 4 5 6) "v" '(1 2) "w" '(1 2 3))
  (nl-glsl-test--es3 "" (concat "mat2x3 a = mat2x3(1,2,3,4,5,6); mat3x2 b = mat3x2(1,0,0,1,1,1); "
                                "mat3 p = a * b; mat2 q = b * a; "
                                "c = vec4(p[2][0], p[2][2], q[0][0], q[1][1]);")
                     '(5 9 4 11))
  (nl-glsl-test--es3 "" (concat "mat2x3 a = mat2x3(1,2,3,4,5,6); mat3x2 t = transpose(a); "
                                "mat4x3 g = mat4x3(a); c = vec4(t[0][1], t[2][0], g[1][1], g[2][2]);")
                     '(4 3 5 1))
  (nl-glsl-test--es3 "" (concat "mat3x2 m = outerProduct(vec2(1,2), vec3(3,4,5)); "
                                "mat3 d = mat3(2,0,0, 0,3,0, 1,0,4); "
                                "c = vec4(m[2][1], determinant(d), determinant(mat2(1,2,3,4)), m[0][0]);")
                     '(10 24 -2 3))
  (nl-glsl-test--es3 "" (concat "mat3 d = mat3(2,0,0, 0,4,0, 1,0,1); mat3 i = d * inverse(d); "
                                "mat4 e = mat4(1,0,0,0, 2,1,0,0, 0,0,1,0, 3,0,0,1); "
                                "mat4 j = e * inverse(e); c = vec4(i[2][0], i[1][1], j[3][0], j[3][3]);")
                     '(0 1 0 1)))

(ert-deftest nl-glsl-es3-bits ()
  (nl-glsl-test--es3 "" (concat "int a = floatBitsToInt(1.0); uint b = floatBitsToUint(-2.0); "
                                "float d = intBitsToFloat(1056964608); "
                                "c = vec4(a == 1065353216, b == 3221225472u, d, uintBitsToFloat(1073741824u));")
                     '(1 1 0.5 2))
  (nl-glsl-test--es3 "uniform float z;"
                     "c = vec4(isnan(z / z), isinf(1.0 / z), isnan(1.0), isinf(z));"
                     '(1 1 0 0) "z" '(0))
  (nl-glsl-test--es3 "uniform uint u;"
                     "uint v = u * 3u + (u << 30u) + (~0u >> 31u); c = vec4(v & 65535u, v >> 16u, 0, 0);"
                     '(16 16384) "u" '(5)))

(ert-deftest nl-glsl-es3-blocks-and-textures ()
  (nl-glsl-test--es3 (concat "layout(std140) uniform B { float a; vec3 b; mat2x3 m; float arr[2]; }; "
                             "layout(std140) uniform C { vec4 v; } inst;")
                     "c = vec4(a + b.z, m[1][2], arr[1], inst.v.w);" '(5 10 12 16)
                     "a" '(1) "b" '(2 3 4) "m" '(5 6 7 8 9 10) "arr[0]" '(11 12)
                     "C.v" '(13 14 15 16))
  (nl-glsl-test--es3 "uniform highp sampler2DArray s;"
                     "ivec3 z = textureSize(s, 0); c = vec4(z, 1);" '(8 4 2 1))
  (nl-glsl-test--es3 "uniform highp sampler3D s; uniform highp usampler2D u;"
                     "c = texelFetch(s, ivec3(1,2,3), 0) + vec4(texelFetch(u, ivec2(4,5), 1));"
                     '(5 7 3 1))
  (nl-glsl-test--es3 "uniform sampler2D s;"
                     "c = textureGrad(s, vec2(0), vec2(7,0), vec2(8,0));" '(7 8))
  (nl-glsl-test--es3 "uniform highp sampler2DShadow s; uniform highp samplerCubeShadow q;"
                     (concat "c = vec4(texture(s, vec3(0.25, 0.5, 0.75)), "
                             "textureProj(s, vec4(1, 2, 3, 4)), texture(q, vec4(1,2,3,4)), 0);")
                     '(0.25 0.25 1 0)))

(ert-deftest nl-glsl-es3-refused ()
  (dolist (case '(("int i = 0; switch (i) { case 0u: break; }" "")
                  ("int i = 0; switch (i) { case 0: case 0: break; }" "")
                  ("int i = 0; switch (i) { default: continue; }" "")
                  ("float a[2] = float[](1.0);" "")
                  ("mat2x3 a; vec3 v = a * vec3(1.0);" "")
                  ("a = 1.0;" "uniform B { float a; };")
                  ("" "uniform B { sampler2D s; };")
                  ("" "layout(std430) uniform B { float a; };")))
    (should-error (nl-glsl-compile (concat "#version 300 es\nprecision highp float;\n"
                                           (nth 1 case) "\nvoid main(){ " (car case) " }")
                                   'fragment)
                  :type 'nl-glsl-error))
  (should-error (nl-glsl-compile "void main(){ float a[2] = float[2](1.0, 2.0); }" 'fragment)
                :type 'nl-glsl-error))

(ert-deftest nl-glsl-es3-interface ()
  "Outputs with locations, built-in ids, gl_FragDepth and std140 offsets."
  (let* ((program
          (nl-glsl-test--program
           "#version 300 es
flat out int id;
uniform B { float a; vec3 b; mat3 m; float arr[3]; vec2 c; } blk;
struct S { float x; vec2 y; };
layout(std140, row_major) uniform R { mat2x3 r; S s[2]; uint u; };
void main(){ id = gl_VertexID + gl_InstanceID * 10;
  gl_Position = vec4(blk.b, blk.a + float(u) + r[0].x + s[1].y.x + blk.c.x); }"
           "#version 300 es
precision mediump float; flat in int id;
layout(location=1) out vec4 b; layout(location=0) out vec4 a;
layout(location=2) out uvec4 d[2];
void main(){ a = vec4(float(id)); b = a * 2.0; d[0] = uvec4(7u); d[1] = uvec4(id);
  gl_FragDepth = 0.25; }"))
         (vs (nl-glsl-function program 'vertex))
         (fs (nl-glsl-function program 'fragment))
         (uniforms (make-vector (nl-glsl-program-uniform-size program) 0.0))
         (in (make-vector (nl-glsl-program-attribute-size program) 0.0))
         (varyings (make-vector (nl-glsl-program-varying-size program) 0.0))
         (out (make-vector 17 0.0)))
    (should (equal (mapcar (lambda (block)
                             (list (car block) (nth 1 block)
                                   (mapcar (lambda (m) (aref m 4)) (nth 2 block))))
                           (nl-glsl-program-blocks program))
                   '(("B" 144 (0 16 32 80 128)) ("R" 96 (0 48 56 64 72 80)))))
    (should (= (length in) 2))
    (aset in 0 3.0) (aset in 1 2.0)
    (funcall vs in uniforms varyings (make-vector 8 0.0))
    (funcall fs (vector 0.0 0.0 0.0 1.0 1.0) uniforms varyings out)
    (should (equal (mapcar (lambda (i) (aref out i)) '(0 4 8 12 16))
                   '(23.0 46.0 7.0 23.0 0.25)))))

(provide 'nl-glsl-test)
;;; nl-glsl-test.el ends here
