;;; nl-js-test.el --- tests of nl-js -*- lexical-binding: t; -*-

(require 'ert)
(require 'nl-js)

(defun nl-js-test--output (source &rest options)
  "Console text produced by SOURCE."
  (let* (lines
         (realm (apply #'nl-js-make-realm :console (lambda (_ text) (push text lines)) options)))
    (nl-js-run realm source)
    (mapconcat #'identity (nreverse lines) "\n")))

(defmacro nl-js-test--deftest (name source expected)
  `(ert-deftest ,name () (should (equal (nl-js-test--output ,source) ,expected))))

(nl-js-test--deftest nl-js-numbers
  "console.log(0.1+0.2, 7/2, -0, 1e21, 2**-1, (-1)>>>0, -7%3, 1/0)"
  "0.30000000000000004 3.5 -0 1e+21 0.5 4294967295 -1 Infinity")

(nl-js-test--deftest nl-js-control-and-closures
  "let s=0; o: for(let i=0;i<9;i++){switch(i){case 1: continue; case 5: break o; default: s+=i}}
   const fs=[]; for(let i=0;i<3;i++) fs.push(()=>i); console.log(s, fs.map(f=>f()))"
  "9 [ 0, 1, 2 ]")

(nl-js-test--deftest nl-js-classes
  "class A{#x=1; get y(){return this.#x} hi(){return 'A'}} class B extends A{z=5; hi(){return super.hi()+'B'}}
   const b=new B; console.log(b.y, b.z, b.hi(), b instanceof A, b)"
  "1 5 AB true B { z: 5 }")

(nl-js-test--deftest nl-js-destructuring
  "const [p,,q=9,...r]=[1,2,undefined,4]; const {m,...n}={m:1,o:2}; console.log(p,q,r,m,n)"
  "1 9 [ 4 ] 1 { o: 2 }")

(nl-js-test--deftest nl-js-generators
  "function* g(){const x=yield 1; try{yield x+1}finally{console.log('fin')} return 3}
   const it=g(); console.log(it.next().value, it.next(10).value, it.next().value)"
  "fin\n1 11 3")

(nl-js-test--deftest nl-js-async-order
  "async function f(a){return (await a)*2} f(Promise.resolve(21)).then(v=>console.log(v)); console.log('sync')"
  "sync\n42")

(nl-js-test--deftest nl-js-typed-and-json
  "const f=new Float32Array(2); f.fill(1.5); console.log(f, new Uint8Array(f.buffer)[3], JSON.stringify({a:[1],b:'x'}))"
  "Float32Array(2) [ 1.5, 1.5 ] 63 {\"a\":[1],\"b\":\"x\"}")

(nl-js-test--deftest nl-js-exceptions
  "try{null.x}catch(e){console.log(e instanceof TypeError)} function r(){r()} try{r()}catch(e){console.log(e.name)}"
  "true\nRangeError")

(ert-deftest nl-js-step-limit ()
  (should (eq 'limit (condition-case nil
                         (nl-js-test--output "try{while(true){}}catch(e){}" :step-limit 100000)
                       (nl-js-limit 'limit)))))

(ert-deftest nl-js-uncaught ()
  (should-error (nl-js-test--output "throw new Error('x')") :type 'nl-js-uncaught))

(ert-deftest nl-js-regexp ()
  (if (locate-library "nl-jsregexp")
      (should (equal (nl-js-test--output "console.log('a1b22'.match(/\\d+/g))") "[ '1', '22' ]"))
    (should-error (nl-js-test--output "/a/.test('a')") :type 'nl-js-uncaught)))

(ert-deftest nl-js-host-api ()
  (let* ((drawn nil)
         (realm (nl-js-make-realm)))
    (nl-js-define-object realm "ctx"
                         :methods `(("fillRect" . ,(lambda (_this &rest a) (push a drawn) :undefined)))
                         :accessors `(("width" ,(lambda (_this) 640) nil)))
    (nl-js-run realm "let n=0; function frame(t){ctx.fillRect(n++, t, ctx.width); if(n<3) requestAnimationFrame(frame)}
                      requestAnimationFrame(frame); setTimeout(()=>{n+=100}, 50)")
    (dotimes (i 3) (nl-js-run-frame realm (* 16 (1+ i))))
    (should (equal (nreverse drawn) '((0 16 640) (1 32 640) (2 48 640))))
    (should (= (nl-js-run-timers realm 100) 1))
    (should-not (nl-js-pending-p realm))
    (should (= (nl-js-to-lisp realm (nl-js-run realm "n")) 103))
    (should (= (nl-js-call realm (nl-js-run realm "(a, b) => a + b.length") 1 [2 3]) 3))))

(nl-js-test--deftest nl-js-string-limit
  "let r=[]; for(const f of [()=>'a'.repeat(2**30), ()=>'x'.padEnd(2**29), ()=>{let s='abcdefgh'; for(;;) s+=s}, ()=>{let a=new Array(100).fill('y'.repeat(2**23)); return a.join('')}]) { try { f() } catch (e) { r.push(e.constructor.name + ':' + e.message) } } console.log(r.join())"
  "RangeError:Invalid string length,RangeError:Invalid string length,RangeError:Invalid string length,RangeError:Invalid string length")

(ert-deftest nl-js-time-limit ()
  (should (eq 'limit
              (condition-case nil
                  (nl-js-run (nl-js-make-realm :time-limit 0.5) "while(true){}")
                (nl-js-limit 'limit)))))

(nl-js-test--deftest nl-js-typed-arrays
  "const u=new Uint8Array([250,0]); u[0]+=10; u[1]=-1; const c=new Uint8ClampedArray([300,-5,1.5]); const i=new Int16Array(u.buffer); console.log(u[0],u[1],c.join(),i[0],u[9],u.length)"
  "4 255 255,0,2 -252 undefined 2")

(ert-deftest nl-js-early-errors-refused ()
  (dolist (source '("console.log(1); let a; let a;" "console.log(1); break;" "'use strict'; console.log(1); with ({}) ;"
                    "console.log(1); ({a:1} = 1); return" "console.log(1); class A { #x; #x }" "console.log(1); 'use strict'; 010; function f(a, a) { 'use strict' }"))
    (let (printed)
      (should-error (nl-js-run (nl-js-make-realm :console (lambda (&rest _) (setq printed t))) source)
                    :type 'nl-js-uncaught)
      (should-not printed))))

(nl-js-test--deftest nl-js-yield-delegation
  "function* i(){const a=yield 1; return a+'!'} function* o(){console.log(yield* i())} const g=o(); g.next(); g.next('A')"
  "A!")

(nl-js-test--deftest nl-js-array-named-properties
  "const a=[1]; a.q=2; a.q+=3; Array.prototype.z=7; console.log(a.q, a.length, [].z)"
  "5 1 7")

(nl-js-test--deftest nl-js-proxy-reflect
  "const p=new Proxy({a:1},{get:(t,k)=>k in t?Reflect.get(t,k):'no '+String(k)}); console.log(p.a, p.b, Reflect.ownKeys({x:1,y:2}).join(), Reflect.has(p,'a'))"
  "1 no b x,y true")

(nl-js-test--deftest nl-js-to-locale-string
  "console.log((1234567.891).toLocaleString('en-US'), new Date(Date.UTC(2026,0,5,15,4,5)).toLocaleDateString('en-US',{timeZone:'UTC'}))"
  "1,234,567.891 1/5/2026")

(ert-deftest nl-js-modules ()
  (let* (lines
         (realm (nl-js-make-realm
                 :console (lambda (_ text) (push text lines))
                 :module-loader (lambda (name)
                                  (and (equal name "m")
                                       "export let n = 1; export function inc() { n++ } export default 'd'")))))
    (nl-js-run-module realm "import d, {n, inc} from 'm'; inc(); console.log(d, n)")
    (should (equal lines '("d 2")))))

(ert-deftest nl-js-dom-events-and-frames ()
  (require 'nl-js-dom)
  (let* (lines
         (realm (nl-js-make-realm :console (lambda (_ text) (push text lines)))))
    (nl-js-dom-install realm :width 320 :height 200)
    (nl-js-run realm "const c=document.createElement('canvas'); c.id='c'; document.body.appendChild(c);
window.addEventListener('keydown', e => console.log('window', e.key));
document.addEventListener('keydown', e => console.log('document', e.code));
console.log(innerWidth, document.getElementById('c') === c, c.getContext('2d'))")
    (nl-js-dom-dispatch realm 'document "keydown" :key "a" :code "KeyA")
    (should (equal (nreverse lines) '("320 true null" "document KeyA" "window a")))))

(defvar nl-js-test--loaded nil)

(ert-deftest nl-js-cache-trust ()
  "Only a private file made for these sources and this runtime is loaded."
  (let* ((dir (make-temp-file "nl-js-cache" t))
         (nl-js-cache-directory dir)
         (file (concat dir "/engine-" (nl-js-cache-key) ".elc"))
         (other (concat dir "/engine-" (nl-js-cache-key "another-runtime") ".elc"))
         (try (lambda () (setq nl-js-test--loaded nil)
                (nl-js-cache-load)
                nl-js-test--loaded)))
    (unwind-protect
        (progn
          (set-file-modes dir #o700)
          ;; GNU Emacs refuses a .elc it did not write.
          (let ((source (concat dir "/probe.el")))
            (with-temp-file source (insert "(setq nl-js-test--loaded t)\n"))
            (if (not (boundp 'nelisp-version))
                (progn (byte-compile-file source)
                       (rename-file (concat source "c") other)
                       (delete-file source))
              ;; NeLisp wants the head of such a file, too.
              (with-temp-file source
                (insert ";ELC\^_\0\0\0\n;;; Compiled\n"
                        ";;; in Emacs version 31.1\n\n(setq nl-js-test--loaded t)\n"))
              (rename-file source other)))
          (should-not (funcall try))
          (rename-file other file)
          (set-file-modes file #o600)
          (should (funcall try))
          (set-file-modes dir #o755)
          (should-not (funcall try))
          (set-file-modes dir #o700)
          (set-file-modes file #o666)
          (should-not (funcall try))
          (set-file-modes file #o600)
          (rename-file file other)
          (make-symbolic-link other file)
          (should-not (funcall try)))
      (dolist (f (list file other))
        (when (or (file-exists-p f) (file-symlink-p f)) (delete-file f)))
      (delete-directory dir))))

(ert-deftest nl-js-function-constructor-forbidden ()
  "A realm or the package can refuse to make functions from strings."
  (let ((probe "var r = []; for (const C of [Function, (function* () {}).constructor, (async () => {}).constructor, (async function* () {}).constructor]) { try { C('return 1'); r.push('made') } catch (e) { r.push(e.name) } } r.join()")
        (refused "EvalError,EvalError,EvalError,EvalError"))
    (should (equal (nl-js-run (nl-js-make-realm) probe) "made,made,made,made"))
    (should (equal (nl-js-run (nl-js-make-realm :function-constructor nil) probe) refused))
    (let ((nl-js-function-constructor nil))
      (should (equal (nl-js-run (nl-js-make-realm) probe) refused)))
    ;; The same limits hold inside: a made function cannot run for ever.
    (should (eq (condition-case nil
                    (nl-js-run (nl-js-make-realm :step-limit 1000) "Function('for (;;) {}')()")
                  (nl-js-limit 'stopped))
                'stopped))))

;; Run as a NeLisp runs a program, where bindings of one name share a symbol:
;; scopes must resolve as before.  The expected line is what node prints.
(ert-deftest nl-js-shared-binding-names ()
  (let ((source "let o=1, x='outer'; const out=[];
function f(o){ let r=[x,o]; { let x='block', o=2; r.push(x,o, ()=>x+o) } r.push(x,o); return r }
const r=f(3); out.push(r[0],r[1],r[2],r[3],r[4](),r[5],r[6]);
for(let i=0;i<3;i++){ const g=()=>i*10+o; { let i=7; out.push(g(), i) } }
try{ throw 'a' }catch(x){ out.push(x, ((x)=>x+o)('b')) } out.push(x);
const p={v:1}, q={v:2}; p.v += q.v += ((o)=>o.v)({v:5}); out.push(p.v,q.v,x,o);
function g(a){ var a2=a; return function(a){ return function(){ return [a,a2] } } }
out.push(g(1)(2)()); const [o2,{x:x2}=q]=[o,undefined]; out.push(o2,x2,(function x(n){return n?x(n-1):typeof x})(2));
console.log(JSON.stringify(out))")
        (expected "[\"outer\",3,\"block\",2,\"block2\",\"outer\",3,1,7,11,7,21,7,\"a\",\"b1\",\"outer\",8,7,\"outer\",1,[2,1],1,null,\"function\"]"))
    (should (equal (nl-js-test--output source) expected))
    (let ((nl-js--max-compiled-conses 0))
      (should (equal (nl-js-test--output source) expected)))))

;; The expected line is what node prints.
(nl-js-test--deftest nl-js-symbol-keys-of-the-global-object
  "const s=Symbol('k'); Object.defineProperty(globalThis,Symbol.toStringTag,{value:'Window',configurable:true});
   globalThis[s]=5; console.log({}.toString.call(globalThis), globalThis[s], Object.getOwnPropertySymbols(globalThis).includes(s), delete globalThis[s], globalThis[s])"
  "[object Window] 5 true true undefined")

(ert-deftest nl-js-number-strings ()
  "Numbers are written with the shortest digits, as browsers do."
  (pcase-dolist (`(,n ,s)
                 '((0.5 "0.5") (-2.25 "-2.25") (0.016666666666666666 "0.016666666666666666")
                   (1e-6 "0.000001") (1.5e-7 "1.5e-7") (1e-7 "1e-7") (1e21 "1e+21")
                   (1.5e22 "1.5e+22") (123456789012345680000.0 "123456789012345680000")
                   (9007199254740992.0 "9007199254740992") (1e20 "100000000000000000000")
                   (5e-324 "5e-324") (1.7976931348623157e308 "1.7976931348623157e+308")
                   (100.0 "100") (12345.678 "12345.678") (-0.0 "0")))
    (should (equal (nl-js--number-to-string n) s))))

(provide 'nl-js-test)

;;; nl-js-test.el ends here

;;;; Tiers and the cache of programs

(defconst nl-js-test--tier-programs
  '(("const fs=[]; for(let i=0;i<3;i++){fs.push(()=>i++)} console.log(fs.map(f=>f()+f()))"
     "[ 1, 3, 5 ]")
    ("function f(a){a=2; arguments[1]=9; return [arguments[0], a, arguments.length]} console.log(f(1,3))"
     "[ 1, 2, 2 ]")          ; the engine does not alias `arguments'
    ("function* g(){let x=yield 1; try{yield x+1} finally{console.log('done')}}
      const i=g(); console.log(i.next().value, i.next(5).value); i.return(0)"
     "1 6\ndone")
    ("async function a(n){let s=0; for(let i=0;i<n;i++) s+=await i; return s} a(4).then(v=>console.log(v))"
     "6")
    ("const o={n:1, m(){return this.n}, k(){return [1].map(()=>this.n)[0]}}; console.log(o.m(), o.k())"
     "1 1")
    ("const t=(s,...a)=>s.raw.join('|')+a; for(let i=0;i<2;i++) console.log(t`x${i}y`)" "x|y0\nx|y1")
    ("function fib(n){return n<2?n:fib(n-1)+fib(n-2)} console.log(fib(12))" "144")
    ("console.log(new Function('a','return a*2')(4))" "8")
    ("var total=0; function add(k){total+=k} for(var i=0;i<5;i++) add(i); console.log(total, Math.max(total,1))"
     "10 10")
    ("let s=''; for(let i=0;i<3;i++){ try { if(i) throw new RangeError('r'+i); s+='a' } catch(e){ s+=e.message } } console.log(s + 'a\\ud800b'.length)"
     "ar1r23")))

(defmacro nl-js-test--in-tier (threshold &rest body)
  `(let ((nl-js-byte-compile nil)
         (nl-js-tier-threshold ,threshold))
     ,@body))

(ert-deftest nl-js-tiers-agree ()
  (dolist (threshold '(nil 1 100000))
    (nl-js-test--in-tier threshold
      (let ((nl-js-program-cache nil))
        (dolist (p nl-js-test--tier-programs)
          (should (equal (list threshold (nl-js-test--output (car p)))
                         (list threshold (cadr p)))))))))

(ert-deftest nl-js-tiers-limits ()
  "An endless loop is stopped, compiled or not."
  (dolist (threshold '(nil 1))
    (nl-js-test--in-tier threshold
      (let ((nl-js-program-cache nil))
        (dolist (limit '((:step-limit 30000) (:time-limit 0.2)))
          (should (eq (condition-case nil
                          (apply #'nl-js-test--output "for(;;){}" limit)
                        (nl-js-limit 'stopped))
                      'stopped)))))))

(ert-deftest nl-js-tier-compiles-what-is-busy ()
  (should (< (nl-js--expected-turns (cdr (nl-js--parse "var a=1; f(a)"))) 100))
  (should (>= (nl-js--expected-turns
               (cdr (nl-js--parse "for(var i=0;i<1000;i++){for(var j=0;j<1000;j++){}}")))
              1000000))
  (should (>= (nl-js--expected-turns (cdr (nl-js--parse "function r(n){r(n-1)}")))
              100000))
  (nl-js-test--in-tier 1
    (let ((nl-js-program-cache nil))
      (nl-js--call-in
       (nl-js-make-realm)
       (lambda ()
         (should (byte-code-function-p (car (nl-js--prepare "1+1" nil)))))))))

(defmacro nl-js-test--with-program-cache (dir &rest body)
  `(let* ((,dir (make-temp-file "nl-js-programs" t))
          (nl-js-cache-directory ,dir)
          (nl-js-program-cache t)
          (nl-js-program-cache-min-seconds 0)
          (nl-js-background-compile t)
          (nl-js-background-engine nil)
          (nl-js--spawn nil))
     (unwind-protect (progn (set-file-modes ,dir #o700) ,@body)
       (delete-directory ,dir t))))

(defun nl-js-test--programs (dir &optional kind)
  (directory-files dir t (concat "\\`program-.*\\." (or kind "nljs") "\\'")))

(defun nl-js-test--build (source)
  "Run SOURCE, then what the child would do, in this process."
  (let ((out (nl-js-test--output source)))
    (nl-js-background-main nl-js-cache-directory (nl-js-cache-runtime))
    out))

(ert-deftest nl-js-program-cache-keeps-meaning ()
  (nl-js-test--in-tier nil
    (nl-js-test--with-program-cache dir
      (dolist (p nl-js-test--tier-programs)
        (should (equal (nl-js-test--output (car p)) (cadr p))))
      ;; The loading process wrote sources only.
      (should-not (nl-js-test--programs dir))
      (should (nl-js-test--programs dir "job"))
      (nl-js-background-main dir (nl-js-cache-runtime))
      (should-not (nl-js-test--programs dir "job"))
      (should (= (length (nl-js-test--programs dir))
                 (length nl-js-test--tier-programs)))
      (dolist (p nl-js-test--tier-programs)
        (should (equal (nl-js-test--output (car p)) (cadr p)))))))

(ert-deftest nl-js-program-cache-large-script ()
  "Where scripts are compiled when loaded, a large one is taken from the child."
  (nl-js-test--with-program-cache dir
    (let ((nl-js-byte-compile t)
          (nl-js-program-cache-min-size 10)
          (source "var s = 0; for (var i = 0; i < 9; i++) s += i; s * 2"))
      (cl-letf (((symbol-function 'nl-js--compile)
                 ;; As when a script is too large for one piece of byte code.
                 (lambda (tree &optional module)
                   (eval (nl-js--evaluable (nl-js--compile-program (nl-js--early tree) module))
                         t))))
        (should (equal (nl-js-run (nl-js-make-realm) source) 72)))
      (should (nl-js-test--programs dir "job"))
      (nl-js-background-main dir (nl-js-cache-runtime))
      (should (nl-js-test--programs dir))
      (cl-letf (((symbol-function 'nl-js--compile)
                 (lambda (&rest _) (error "not from the cache"))))
        (should (equal (nl-js-run (nl-js-make-realm) source) 72))))))

(ert-deftest nl-js-program-cache-trust ()
  "A changed, truncated, open or linked file is not used."
  (nl-js-test--in-tier nil
    (nl-js-test--with-program-cache dir
      (let ((source "var v=6; console.log(v*7)"))
        (nl-js-test--build source)
        (let* ((file (car (nl-js-test--programs dir)))
               (key (nth 1 (split-string (file-name-base file) "-")))
               (good (with-temp-buffer (insert-file-contents-literally file) (buffer-string)))
               (put (lambda (text)
                      (with-temp-file file (set-buffer-multibyte nil) (insert text))
                      (set-file-modes file #o600))))
          (should (nl-js--program-read file key))
          (funcall put (concat good " "))
          (should-not (nl-js--program-read file key))
          (funcall put (substring good 0 (/ (length good) 2)))
          (should-not (nl-js--program-read file key))
          (should (equal (nl-js-test--output source) "42"))
          (set-file-modes file #o666)
          (should-not (nl-js--program-read file key))
          (set-file-modes file #o600)
          (let ((real (concat dir "/real")))
            (rename-file file real)
            (make-symbolic-link real file)
            (should-not (nl-js--program-read file key))
            (should (equal (nl-js-test--output source) "42"))))))))

(ert-deftest nl-js-program-cache-job-trust ()
  "A job others could write is not compiled."
  (nl-js-test--in-tier nil
    (nl-js-test--with-program-cache dir
      (nl-js-test--output "console.log(1)")
      (set-file-modes (car (nl-js-test--programs dir "job")) #o666)
      (nl-js-background-main dir (nl-js-cache-runtime))
      (should-not (nl-js-test--programs dir "job"))
      (should-not (nl-js-test--programs dir)))))

(ert-deftest nl-js-program-cache-limit-and-switch ()
  (nl-js-test--in-tier nil
    (nl-js-test--with-program-cache dir
      (let ((other (concat dir "/engine-mine.elc"))
            (nl-js-program-cache-limit 3000))
        (with-temp-file other (insert (make-string 5000 ?x)))
        (dotimes (i 6)
          (nl-js-test--build (format "console.log(%d)" i)))
        (should (file-exists-p other))
        (should (< (apply #'+ (mapcar (lambda (f) (nth 7 (file-attributes f)))
                                      (nl-js-test--programs dir)))
                   3001)))))
  (nl-js-test--in-tier nil
    (nl-js-test--with-program-cache dir
      (dolist (off '((nil t) (t nil)))
        (let ((nl-js-program-cache (car off))
              (nl-js-background-compile (cadr off)))
          (nl-js-test--output "console.log(1)")
          (should-not (nl-js-test--programs dir "\\(nljs\\|job\\)")))))))

(ert-deftest nl-js-tier-failure-counts ()
  "A compiler that fails leaves the program evaluated, and is counted."
  (nl-js-test--in-tier 1
    (let ((nl-js-program-cache nil)
          (nl-js--tier-logged t)
          (nl-js-tier-failures 0))
      (cl-letf (((symbol-function 'byte-compile) (lambda (_) (error "broken"))))
        (should (equal (nl-js-test--output "console.log(1+1)") "2")))
      (should (> nl-js-tier-failures 0)))))

(ert-deftest nl-js-tier-budget ()
  "A program too large for the budget stays evaluated."
  (nl-js-test--in-tier 1
    (let ((nl-js-program-cache nil)
          (nl-js-tier-budget 0.001))
      (nl-js--call-in
       (nl-js-make-realm)
       (lambda ()
         (should-not (byte-code-function-p
                      (car (nl-js--prepare "var a=[1,2,3]; a.push(4)" nil)))))))))

(ert-deftest nl-js-tiers-report-errors-alike ()
  "Uncaught errors and syntax errors read the same in every tier.
The engine gives runtime errors no line number."
  (dolist (source '("var a=1;\nnull.x" "function f(){\n throw new TypeError('bad')}\nf()"
                    "var a=1;\nvar b=(;"))
    (let (seen)
      (dolist (threshold '(nil 1))
        (nl-js-test--in-tier threshold
          (let ((nl-js-program-cache nil))
            (push (condition-case err (nl-js-test--output source)
                    (error (cadr err)))
                  seen))))
      (should (stringp (car seen)))
      (should (equal (car seen) (cadr seen))))))

(ert-deftest nl-js-chunked-forms-keep-meaning ()
  (let ((form '(lambda (n) (let ((a 0) (b nil)) (setq a (1+ a)) (push a b) (setq a (+ a n))
                             (push a b) (catch 'x (setq a (* a 2)) (throw 'x (cons a b)))))))
    (should (equal (funcall (byte-compile (nl-js--chunk (copy-tree form) 2)) 5)
                   (funcall (eval form t) 5)))))

(ert-deftest nl-js-tier-refuses-wide-stacks ()
  "Byte code with an instruction NeLisp lacks is not used."
  (let* ((names (cl-loop for i below 300 collect (intern (format "v%d" i))))
         (form `(lambda (x)
                  (let ,(mapcar (lambda (n) `(,n (funcall x))) names)
                    (setq ,(car names) (funcall x))
                    (funcall x ,@names))))
         (nl-js--tier-logged t)
         (nl-js-tier-failures 0))
    (should-not (nl-js--tier-compile form))
    (should (= nl-js-tier-failures 1))
    (should (nl-js--tier-compile '(lambda (a) (+ a 1))))))

(ert-deftest nl-js-scope-records-keep-meaning ()
  "A compiled program with its variables in records means the same."
  (dolist (source (append (mapcar #'car nl-js-test--tier-programs)
                          '("const fs=[]; for(let i=0;i<3;i++){let a=i, b=a*2; fs.push(()=>a+b++)} console.log(fs.map(f=>f()+f()))"
                            "function f(){ try{x}catch(e){console.log(e.name, typeof nope)} let x=1; var y; function g(){return [x,y,arguments.length]} y=2; try{throw 3}catch(c){return g(c).concat(c)} } console.log(f())")))
    (let (seen)
      (dolist (record '(nil t))
        (let ((lines nil))
          (let ((nl-js-byte-compile nil)
                (nl-js-tier-threshold nil)
                (nl-js--record-over 0))
            (let ((realm (nl-js-make-realm :console (lambda (_ text) (push text lines)))))
              (nl-js--call-in
               realm
               (lambda ()
                 (let* ((form (car (nl-js--translate (nl-js--parse source) nil)))
                        (f (if record (nl-js--compile-parts form) (eval form t))))
                   (should f)
                   (funcall f nil)
                   (nl-js--run-microtasks))))))
          (push (nreverse lines) seen)))
      (should (equal (car seen) (cadr seen))))))
