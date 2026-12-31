// updates of properties and loop tests, as the interpreter rewrites them
const log = [];
const o = { _x: 1, get x() { log.push('get x'); return this._x; }, set x(v) { log.push('set x ' + v); this._x = v; } };
const q = { get v() { log.push('get v'); return 2.5; } };
o.x += q.v; o.x *= 2; o.x -= o._x; o.x += 'a'; o.x /= 4;
console.log(log.join(';'), o._x);
const p = { x: 1, vx: 1.5, s: 'n', z: 0, u: undefined };
let k = 3;
p.x += p.vx; p.x *= k; p.s += p.x; p.z -= p.z; p.z *= -1; p.u += 1; p.x += p.x;
console.log(p.x, p.s, Object.is(p.z, -0), p.u);
const arr = [1, 2, 3]; let n = 0;
for (let i = 0; i < arr.length; i++) { if (arr.length < 6) arr.push(i); n += arr[i]; }
for (let i = 'a'; i < 'aaaa'; i += 'a') n += 100;
for (let i = 0; i < NaN; i++) n = -1;
console.log(n, arr.join());
