// maze
let seed = 42; const rand = (n) => { seed = (seed * 16807) % 2147483647; return seed % n; };
const W = 10, H = 6, cells = Array.from({length: W * H}, () => ({seen: false, walls: 0b1111}));
const dirs = [[0,-1,1,4],[1,0,2,8],[0,1,4,1],[-1,0,8,2]];
const stack = [0]; cells[0].seen = true;
while (stack.length) {
  const c = stack[stack.length - 1], x = c % W, y = ~~(c / W);
  const next = dirs.filter(([dx, dy]) => x+dx >= 0 && x+dx < W && y+dy >= 0 && y+dy < H && !cells[c + dx + dy*W].seen);
  if (!next.length) { stack.pop(); continue; }
  const [dx, dy, a, b] = next[rand(next.length)], n = c + dx + dy * W;
  cells[c].walls &= ~a; cells[n].walls &= ~b; cells[n].seen = true; stack.push(n);
}
for (let y = 0; y < H; y++) {
  let top = '', mid = '';
  for (let x = 0; x < W; x++) { const w = cells[y * W + x].walls; top += '+' + (w & 1 ? '--' : '  '); mid += (w & 8 ? '|' : ' ') + '  '; }
  console.log(top + '+'); console.log(mid + '|');
}
console.log('+--'.repeat(W) + '+', cells.reduce((s, c) => s + c.walls, 0));
