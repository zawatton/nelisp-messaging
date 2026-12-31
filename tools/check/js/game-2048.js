// game 2048
let seed = 42; const rand = (n) => { seed = (seed * 16807) % 2147483647; return seed % n; };
let grid = [[0,0,0,0],[0,2,0,0],[0,0,2,0],[4,0,0,0]], score = 0;
const slide = row => { const v = row.filter(x => x); const out = []; for (let i = 0; i < v.length; i++) { if (v[i] === v[i+1]) { out.push(v[i] * 2); score += v[i] * 2; i++; } else out.push(v[i]); } while (out.length < 4) out.push(0); return out; };
const turn = g => g[0].map((_, i) => g.map(r => r[i]));
const flip = g => g.map(r => [...r].reverse());
const moves = { left: g => g.map(slide), right: g => flip(flip(g).map(slide)), up: g => turn(turn(g).map(slide)), down: g => turn(flip(flip(turn(g)).map(slide))) };
const order = ['left', 'up', 'right', 'down'];
for (let t = 0; t < 80; t++) {
  const next = moves[order[t % 4]](grid);
  if (JSON.stringify(next) !== JSON.stringify(grid)) {
    const free = [];
    next.forEach((r, y) => r.forEach((v, x) => v || free.push([y, x])));
    if (free.length) { const [y, x] = free[rand(free.length)]; next[y][x] = rand(10) ? 2 : 4; }
    grid = next;
  }
}
grid.forEach(r => console.log(r.map(v => String(v).padStart(5)).join('')));
console.log('score', score, 'max', Math.max(...grid.flat()));
