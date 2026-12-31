;;; nl-glsl-spirv-test.el --- tests of nl-glsl-spirv -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'nl-glsl)
(require 'nl-glsl-spirv)

(defconst nl-glsl-spirv-test--dir
  (file-name-directory (or load-file-name buffer-file-name default-directory)))

(defun nl-glsl-spirv-test--cases ()
  "Read the value cases made by reference.js."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "expected.eld" nl-glsl-spirv-test--dir))
    (goto-char (point-min))
    (read (current-buffer))))

(defun nl-glsl-spirv-test--link (vertex fragment)
  "Compile and link VERTEX and FRAGMENT."
  (nl-glsl-link (nl-glsl-compile vertex 'vertex)
                (nl-glsl-compile fragment 'fragment)))

(defconst nl-glsl-spirv-test--vertex
  "attribute vec4 position; attribute mat3 frame; attribute vec2 uv; attribute float size;
uniform mat4 model; uniform mat3 normal; uniform vec2 offsets[3]; uniform mat2 turns[2];
uniform mediump float scale; uniform int count; uniform bool enabled; uniform bvec3 flags;
struct Light { vec3 direction; float power; bool on; };
uniform Light lights[2]; uniform sampler2D heights;
varying vec3 vNormal; varying vec2 vUv[2]; varying mat2 vTurn; varying float vLight;
void main(){
  vec3 n = normal * (frame * vec3(0.0, 0.0, 1.0));
  vNormal = n; vUv[0] = uv; vUv[1] = uv.yx + offsets[1];
  vTurn = turns[1];
  float sum = 0.0;
  for (int i = 0; i < 2; i++) {
    if (!lights[i].on) continue;
    sum += max(dot(n, lights[i].direction), 0.0) * lights[i].power;
  }
  for (int i = 0; i < 3; i++) { if (i >= count) break; sum += offsets[i].x; }
  if (enabled && flags.y) sum *= 2.0;
  vLight = sum + texture2D(heights, uv).r + texture2DLod(heights, uv, 1.0).g;
  gl_Position = model * vec4(position.xyz * scale, position.w);
  gl_PointSize = size;
}")

(defconst nl-glsl-spirv-test--fragment
  "#extension GL_OES_standard_derivatives : enable
precision mediump float;
uniform sampler2D maps[2]; uniform samplerCube sky; uniform sampler2D detail;
uniform vec4 tint; uniform float weights[4]; uniform float scale; uniform int mode;
varying vec3 vNormal; varying vec2 vUv[2]; varying mat2 vTurn; varying float vLight;
struct Pair { float a; vec2 b; };
float list[3];
const vec3 up = vec3(0.0, 1.0, 0.0);
float total = 0.5;
vec4 fetch(sampler2D s, vec2 at) { return texture2D(s, at, 0.5); }
void split(in vec4 v, out vec3 rgb, inout float alpha) { rgb = v.rgb; alpha *= v.a; return; }
float pick(int i) { if (i == 0) return weights[0]; return weights[i]; }
bool bump() { total += 1.0; return true; }
void main(){
  if (vNormal.z < -2.0) discard;
  list[0] = vLight; list[mode] += 1.0; Pair p; p.a = list[1]; p.b = vTurn * vUv[0];
  Pair q = p;
  vec4 color = fetch(maps[0], vUv[0]) + texture2D(maps[1], vUv[1]) * tint;
  color += textureCube(sky, reflect(-up, normalize(vNormal))) + texture2DProj(detail, vec4(vUv[0], 0.0, 2.0));
  vec3 rgb; float alpha = 1.0; split(color, rgb, alpha);
  int k = 0;
  do { rgb.zx += vec2(pick(k), pick(mode)); ++k; } while (k < 4);
  mat3 m = mat3(vNormal, up, rgb); m *= 2.0; m += 1.0; mat3 r = -m * m; r[1][2] = 3.0; r[2] *= 0.5;
  vec3 v = r * rgb; v *= r; v[mode] += 1.0; v.yz *= vTurn;
  bool same = p == q && (mode > 1 || bump()) ^^ (vec2(mode) != vUv[0]);
  float w = same ? dFdx(vLight) + dFdy(vLight) + fwidth(v.x) : atan(v.y, v.x) + mod(v.z, 2.0);
  ivec3 iv = ivec3(v); iv /= 2; iv = -iv; bvec3 bv = bvec3(iv);
  if (gl_FrontFacing && any(bv)) w += gl_FragCoord.x * gl_FragCoord.y + gl_PointCoord.y + total;
  gl_FragColor = vec4(mix(v, rgb, clamp(w, 0.0, 1.0)) * smoothstep(0.0, 1.0, w), alpha);
}")

(defun nl-glsl-spirv-test--program ()
  "Link the two shaders above."
  (nl-glsl-spirv-test--link nl-glsl-spirv-test--vertex nl-glsl-spirv-test--fragment))

(defun nl-glsl-spirv-test--word (module i)
  "Return word I of MODULE."
  (logior (aref module (* 4 i)) (ash (aref module (+ 1 (* 4 i))) 8)
          (ash (aref module (+ 2 (* 4 i))) 16) (ash (aref module (+ 3 (* 4 i))) 24)))

(ert-deftest nl-glsl-spirv-interface ()
  (let* ((r (nl-glsl-spirv (nl-glsl-spirv-test--program)))
         (uniforms (plist-get r :uniforms)))
    (dolist (key '(:vertex :fragment))
      (let ((m (plist-get r key)))
        (should-not (multibyte-string-p m))
        (should (= (% (length m) 4) 0))
        (should (= (nl-glsl-spirv-test--word m 0) #x07230203))
        (should (= (nl-glsl-spirv-test--word m 1) #x00010000))))
    (should (= (plist-get r :push-constant-size) 16))
    (should (equal (mapcar (lambda (s) (nth 2 s)) (plist-get r :samplers))
                   (number-sequence 1 (length (plist-get r :samplers)))))
    (should (= (length (plist-get r :samplers)) 5))
    ;; Members do not overlap and lie inside the block.
    (let ((end 0))
      (dolist (u uniforms)
        (should (>= (plist-get u :offset) end))
        (when (plist-get u :matrix-stride) (should (= (% (plist-get u :offset) 16) 0)))
        (setq end (+ (plist-get u :offset)
                     (cond ((plist-get u :array-stride)
                            (* (plist-get u :count) (plist-get u :array-stride)))
                           (t 4)))))
      (should (<= end (plist-get r :uniform-block-size))))
    (should (equal (mapcar (lambda (a) (nth 3 a)) (plist-get r :attributes))
                   (mapcar (lambda (a) (nl-glsl--cols (nth 1 a))) (plist-get r :attributes))))))

(ert-deftest nl-glsl-spirv-refuses ()
  (should-error (nl-glsl-spirv 'no-program) :type 'nl-glsl-error)
  (should-error (nl-glsl-spirv
                 (nl-glsl-spirv-test--link
                  "void main(){}"
                  "precision mediump float; uniform sampler2D s[2]; uniform int i;
                   void main(){ gl_FragColor = texture2D(s[i], vec2(0.0)); }"))
                :type 'nl-glsl-error))

(defun nl-glsl-spirv-test--programs ()
  "Return (NAME . PROGRAM) for the shaders of the tests."
  (let ((out (list (cons "interface" (nl-glsl-spirv-test--program)))))
    (dolist (case (nl-glsl-spirv-test--cases))
      (pcase-let ((`(,name ,_ ,decls ,body . ,_) case))
        (unless (string-prefix-p "es3-" name)
          (push (cons name
                      (nl-glsl-spirv-test--link
                       "void main(){}"
                       (concat (if (string-match-p "dFd\\|fwidth" body)
                                   "#extension GL_OES_standard_derivatives : enable\n" "")
                               "precision mediump float;\n"
                               "uniform vec4 a; uniform vec4 b; uniform vec4 c;\n"
                               decls "\nvoid main(){ " body " }\n")))
                out))))
    (nreverse out)))

(ert-deftest nl-glsl-spirv-builds ()
  "Every test shader gives two modules."
  (let ((programs (nl-glsl-spirv-test--programs)))
    (should (> (length programs) 80))
    (pcase-dolist (`(,_ . ,program) programs)
      (should (> (length (plist-get (nl-glsl-spirv program) :fragment)) 20)))))

(ert-deftest nl-glsl-spirv-validates ()
  "Every module of the test shaders passes spirv-val."
  ;; NeLisp has no skip-unless and no subprocess: nothing is checked there.
  (when (and (fboundp 'executable-find) (fboundp 'call-process)
             (executable-find "spirv-val"))
    (let ((file (make-temp-file "nlg" nil ".spv"))
          (bad nil))
      (unwind-protect
          (pcase-dolist (`(,name . ,program) (nl-glsl-spirv-test--programs))
            (let ((r (nl-glsl-spirv program)))
              (dolist (key '(:vertex :fragment))
                (let ((coding-system-for-write 'binary))
                  (write-region (plist-get r key) nil file nil 'silent))
                (unless (eq 0 (call-process "spirv-val" nil nil nil
                                            "--target-env" "vulkan1.0" file))
                  (push (list name key) bad)))))
        (delete-file file))
      (should (equal bad nil)))))

(provide 'nl-glsl-spirv-test)
;;; nl-glsl-spirv-test.el ends here
