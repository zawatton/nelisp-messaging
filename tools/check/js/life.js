// life
const N = 16; let g = new Uint8Array(N * N), h = new Uint8Array(N * N);
for (const [x, y] of [[1,0],[2,1],[0,2],[1,2],[2,2],[8,8],[9,8],[10,8],[8,9],[7,9]]) g[y * N + x] = 1;
for (let gen = 0; gen < 20; gen++) {
  for (let y = 0; y < N; y++) for (let x = 0; x < N; x++) {
    let n = 0;
    for (let dy = -1; dy <= 1; dy++) for (let dx = -1; dx <= 1; dx++) if (dx || dy) n += g[((y + dy + N) % N) * N + (x + dx + N) % N];
    h[y * N + x] = n === 3 || (n === 2 && g[y * N + x]) ? 1 : 0;
  }
  [g, h] = [h, g];
}
let out = '';
for (let y = 0; y < N; y++) out += Array.from(g.subarray(y * N, y * N + N), v => v ? 'O' : '.').join('') + '\n';
console.log(out + g.reduce((a, b) => a + b, 0));
