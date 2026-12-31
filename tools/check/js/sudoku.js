// sudoku
const puzzle = '53..7....6..195....98....6.8...6...34..8.3..17...2...6.6....28....419..5....8..79';
const g = [...puzzle].map(c => c === '.' ? 0 : +c);
const ok = (i, v) => { const r = (i / 9) | 0, c = i % 9;
  for (let k = 0; k < 9; k++) if (g[r*9+k] === v || g[k*9+c] === v || g[(r - r%3 + ((k/3)|0))*9 + c - c%3 + k%3] === v) return false; return true; };
let steps = 0;
const solve = i => { if (i === 81) return true; if (g[i]) return solve(i + 1);
  for (let v = 1; v <= 9; v++) if (ok(i, v)) { g[i] = v; steps++; if (solve(i + 1)) return true; g[i] = 0; } return false; };
console.log(solve(0), steps);
for (let r = 0; r < 9; r++) console.log(g.slice(r * 9, r * 9 + 9).join(' '));
