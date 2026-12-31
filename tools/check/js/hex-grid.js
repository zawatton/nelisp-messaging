// hex grid
const key = (q, r) => `${q},${r}`;
const hexes = new Map();
for (let q = -3; q <= 3; q++) for (let r = Math.max(-3, -q - 3); r <= Math.min(3, -q + 3); r++) hexes.set(key(q, r), {q, r, wall: (q * 7 + r * 13 + 100) % 5 === 0});
const nb = [[1,0],[1,-1],[0,-1],[-1,0],[-1,1],[0,1]];
let frontier = [key(0, 0)]; const dist = {[key(0, 0)]: 0};
while (frontier.length) { const next = []; for (const k of frontier) { const h = hexes.get(k); for (const [dq, dr] of nb) { const n = key(h.q + dq, h.r + dr); if (hexes.has(n) && !hexes.get(n).wall && !(n in dist)) { dist[n] = dist[k] + 1; next.push(n); } } } frontier = next; }
console.log(hexes.size, Object.keys(dist).length, Math.max(...Object.values(dist)));
for (let r = -3; r <= 3; r++) console.log(' '.repeat(Math.abs(r)) + [...hexes.values()].filter(h => h.r === r).sort((a, b) => a.q - b.q).map(h => h.wall ? '#' : dist[key(h.q, h.r)] ?? '?').join(' '));
