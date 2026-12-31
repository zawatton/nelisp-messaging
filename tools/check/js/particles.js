// particles
let seed = 42; const rand = (n) => { seed = (seed * 16807) % 2147483647; return seed % n; };
class Vec { constructor(x = 0, y = 0) { this.x = x; this.y = y; } add(v) { this.x += v.x; this.y += v.y; return this; } scale(k) { return new Vec(this.x * k, this.y * k); } get length() { return Math.hypot(this.x, this.y); } }
let ps = [];
const gravity = new Vec(0, 9.8);
for (let f = 0; f < 90; f++) {
  if (f % 3 === 0) for (let i = 0; i < 4; i++) ps.push({pos: new Vec(100, 100), vel: new Vec(rand(100) - 50, -rand(80)), life: 20 + rand(20)});
  for (const p of ps) { p.vel.add(gravity.scale(1 / 30)); p.pos.add(p.vel.scale(1 / 30)); p.life--; }
  ps = ps.filter(p => p.life > 0 && p.pos.y < 200);
}
const cx = ps.reduce((s, p) => s + p.pos.x, 0) / ps.length;
console.log(ps.length, cx.toFixed(4), Math.max(...ps.map(p => p.vel.length)).toFixed(4), ps[0].pos.x.toFixed(6));
