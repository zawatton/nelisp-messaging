// Functions made from strings, the way libraries generate draw commands
const add = Function('a', 'b', 'return a + b');
console.log(add(1, 2), add.name, add.length, new Function('a,b', 'c=10', 'return a+b+c')(1, 2), Function()(), Function('return this')() === globalThis);
globalThis.seen = 'global'; globalThis.lexical = 'property';
(function () { const seen = 'local'; console.log(Function('return seen + lexical')()) })();
console.log(typeof Function('return typeof anonymous')(), Function('return typeof anonymous')());
// a generated command: values bound through the parameter list, a loop in the body
const names = ['gl', 'count', 'offset'], code = ['var out = [];', 'for (var i = offset; i < count; ++i) out.push(gl.scale * i);', 'return function () { return out.join() };'].join('\n');
console.log(Function.apply(null, names.concat(code)).apply(null, [{ scale: 3 }, 5, 1])());
console.log(Function('a //', 'return a // done')(4), Function('"use strict"; return this')());
for (const bad of [['}); (function () {'], ['a', '} , function () {'], ['a){}, (function(b', 'return 1'], ['/*', '*/){'], ['return ('], ['1a', 'return 1'], ['a', 'a', '"use strict"']])
  try { Function(...bad); console.log('made') } catch (e) { console.log(e.constructor.name) }
const Gen = Object.getPrototypeOf(function* () {}).constructor, Async = Object.getPrototypeOf(async () => {}).constructor, AGen = Object.getPrototypeOf(async function* () {}).constructor;
console.log(Gen.name, Async.name, AGen.name, [...Gen('n', 'for (let i = 0; i < n; i++) yield i')(3)]);
console.log(Object.getPrototypeOf(Gen) === Function, Gen.prototype.prototype === Object.getPrototypeOf(function* () {}).prototype.constructor, Object.prototype.toString.call(async () => {}));
console.log((function () {}).constructor === Function, add instanceof Function, Gen('yield 1') instanceof Gen, Function.prototype.constructor === Function);
class F extends Function { hi() { return 'hi' } }
const f = new F('return 5'); console.log(f(), f.hi(), f instanceof F);
(async () => {
  console.log(await Async('x', 'return await x')(Promise.resolve(8)));
  for await (const v of AGen('yield 1; yield 2')()) console.log(v);
})();
