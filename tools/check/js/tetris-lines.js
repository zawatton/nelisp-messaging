// tetris lines
let seed = 42; const rand = (n) => { seed = (seed * 16807) % 2147483647; return seed % n; };
const rows = 10, cols = 8;
const board = Array.from({length: rows}, () => new Array(cols).fill(0));
const pieces = [[[1,1,1,1]], [[2,2],[2,2]], [[0,3,0],[3,3,3]], [[4,0],[4,0],[4,4]]];
const rotate = m => m[0].map((_, i) => m.map(r => r[i]).reverse());
const fits = (m, x, y) => m.every((r, dy) => r.every((v, dx) => !v || (y + dy < rows && x + dx >= 0 && x + dx < cols && !board[y + dy][x + dx])));
let cleared = 0, placed = 0;
for (let n = 0; n < 60; n++) {
  let m = pieces[rand(pieces.length)];
  for (let r = rand(4); r > 0; r--) m = rotate(m);
  const x = rand(cols - m[0].length + 1);
  if (!fits(m, x, 0)) break;
  let y = 0; while (fits(m, x, y + 1)) y++;
  m.forEach((r, dy) => r.forEach((v, dx) => { if (v) board[y + dy][x + dx] = v; }));
  placed++;
  for (let i = rows - 1; i >= 0; i--) if (board[i].every(Boolean)) { board.splice(i, 1); board.unshift(new Array(cols).fill(0)); cleared++; i++; }
}
console.log(board.map(r => r.join('')).join('\n'));
console.log({placed, cleared}.placed, cleared);
