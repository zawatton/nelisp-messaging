// astar
const map = ['S..#......', '.#.#.####.', '.#...#....', '.####..##.', '......#...', '.####.#.#.', '......#.#G'];
const H = map.length, W = map[0].length;
class Heap { #a = []; get size() { return this.#a.length; }
  push(v, k) { const a = this.#a; a.push({v, k}); let i = a.length - 1; while (i > 0) { const p = (i - 1) >> 1; if (a[p].k <= a[i].k) break; [a[p], a[i]] = [a[i], a[p]]; i = p; } }
  pop() { const a = this.#a, top = a[0], last = a.pop(); if (a.length) { a[0] = last; let i = 0; for (;;) { let l = 2*i+1, r = l+1, m = i; if (l < a.length && a[l].k < a[m].k) m = l; if (r < a.length && a[r].k < a[m].k) m = r; if (m === i) break; [a[m], a[i]] = [a[i], a[m]]; i = m; } } return top.v; } }
const open = new Heap(), cost = new Map([[0, 0]]), from = new Map(); open.push(0, 0);
const goal = W * H - 1; let visited = 0;
while (open.size) {
  const c = open.pop(); visited++;
  if (c === goal) break;
  const x = c % W, y = (c - x) / W;
  for (const [dx, dy] of [[1,0],[0,1],[-1,0],[0,-1]]) {
    const nx = x + dx, ny = y + dy;
    if (nx < 0 || ny < 0 || nx >= W || ny >= H || map[ny][nx] === '#') continue;
    const n = ny * W + nx, g = cost.get(c) + 1;
    if (!cost.has(n) || g < cost.get(n)) { cost.set(n, g); from.set(n, c); open.push(n, g + Math.abs(nx - W + 1) + Math.abs(ny - H + 1)); }
  }
}
const path = new Set(); for (let c = goal; c !== undefined; c = from.get(c)) path.add(c);
map.forEach((row, y) => console.log([...row].map((ch, x) => path.has(y * W + x) && ch === '.' ? '*' : ch).join('')));
console.log(cost.get(goal), path.size, visited);
