// quadtree
let seed = 42; const rand = (n) => { seed = (seed * 16807) % 2147483647; return seed % n; };
class Quad { constructor(x, y, s, depth = 0) { Object.assign(this, {x, y, s, depth, pts: [], kids: null}); }
  insert(p) { if (this.kids) return this.kid(p).insert(p); this.pts.push(p); if (this.pts.length > 4 && this.depth < 5) { const h = this.s / 2; this.kids = [0,1,2,3].map(i => new Quad(this.x + (i & 1) * h, this.y + (i >> 1) * h, h, this.depth + 1)); for (const q of this.pts.splice(0)) this.kid(q).insert(q); } }
  kid({x, y}) { return this.kids[(x >= this.x + this.s / 2 ? 1 : 0) + (y >= this.y + this.s / 2 ? 2 : 0)]; }
  query(x, y, r, out = []) { if (x + r < this.x || x - r > this.x + this.s || y + r < this.y || y - r > this.y + this.s) return out; for (const p of this.pts) if (Math.hypot(p.x - x, p.y - y) <= r) out.push(p.id); this.kids?.forEach(k => k.query(x, y, r, out)); return out; } }
const root = new Quad(0, 0, 256), all = [];
for (let id = 0; id < 200; id++) { const p = {id, x: rand(256), y: rand(256)}; all.push(p); root.insert(p); }
const found = root.query(128, 128, 40).sort((a, b) => a - b);
const brute = all.filter(p => Math.hypot(p.x - 128, p.y - 128) <= 40).map(p => p.id);
console.log(found.join(), found.join() === brute.join());
