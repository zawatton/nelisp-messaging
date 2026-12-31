console.log(1 + 2, "a" + 1, 7 / 2, -0, 0.1 + 0.2, 1e21, 1e-7, 123456789012, 2 ** -1, -7 % 3, 1 / 0, (-1) >>> 0, 1 << 31);
let s = 0;
outer: for (let i = 0; i < 9; i++) { switch (i) { case 1: continue; case 5: break outer; default: s += i; } }
const fs = [];
for (let i = 0; i < 3; i++) fs.push(() => i);
console.log(s, fs.map((f) => f()));
const [p, , q = 9, ...rs] = [1, 2, undefined, 4, 5];
const { m, ...n } = { m: 1, o: 2 };
console.log(p, q, rs, m, n);
class A { #x = 1; static z = 3; get y() { return this.#x; } hi() { return "A"; } }
class B extends A { w = 5; hi() { return super.hi() + "B"; } }
const b = new B();
console.log(b.y, b.w, b.hi(), b instanceof A, b, A.z, B.z);
function* g() { let x = yield 1; for (const i of [2, 3]) yield i + x; try { yield 4; } finally { console.log("fin"); } return 5; }
const it = g();
console.log(it.next(), it.next(10), it.next());
console.log(it.next(), it.next(), it.next());
try { null.x; } catch (e) { console.log(e instanceof TypeError, e.name); }
console.log(a => a, typeof x, void 0, null ?? "d", null?.a.b, `t${[1, 2]}`);
function f() { return this === undefined; }
console.log(f(), (function () { "use strict"; return this; })());
let v = 0; v ||= 4; v &&= v + 1; v ??= 100; console.log(v);
const tag = (s, ...a) => s.raw.join("|") + a; console.log(tag`x${1}y${2}`);
if (true) { try { z; let z = 1; } catch (e) { console.log(e.constructor.name); } }
