// minesweeper
let seed = 42; const rand = (n) => { seed = (seed * 16807) % 2147483647; return seed % n; };
const W = 9, H = 7, mines = new Set();
while (mines.size < 10) mines.add(rand(W * H));
const count = i => { const x = i % W, y = (i / W) | 0; let n = 0;
  for (let dy = -1; dy <= 1; dy++) for (let dx = -1; dx <= 1; dx++) { const a = x + dx, b = y + dy; if (a >= 0 && b >= 0 && a < W && b < H && mines.has(b * W + a)) n++; } return n; };
const open = new Set();
function reveal(i) {
  const stack = [i];
  while (stack.length) { const c = stack.pop(); if (open.has(c) || mines.has(c)) continue; open.add(c);
    if (count(c) === 0) { const x = c % W, y = Math.floor(c / W);
      for (const [dx, dy] of [[1,0],[-1,0],[0,1],[0,-1],[1,1],[-1,-1],[1,-1],[-1,1]]) if (x+dx >= 0 && x+dx < W && y+dy >= 0 && y+dy < H) stack.push((y+dy)*W + x+dx); } }
}
for (let i = 0; i < 6; i++) reveal(rand(W * H));
for (let y = 0; y < H; y++) console.log([...Array(W).keys()].map(x => { const i = y * W + x; return open.has(i) ? String(count(i) || ' ') : '#'; }).join(''));
console.log([...mines].sort((a, b) => a - b).join());
