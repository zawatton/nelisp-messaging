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

(provide 'nl-js-test)
;;; nl-js-test.el ends here
