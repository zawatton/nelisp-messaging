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

(provide 'nl-js-test)

;;; nl-js-test.el ends here
