// mandelbrot
const shades = ' .:-=+*#%@';
for (let j = 0; j < 14; j++) {
  let line = '';
  for (let i = 0; i < 48; i++) {
    const cr = -2 + i * 2.6 / 48, ci = -1.2 + j * 2.4 / 14;
    let x = 0, y = 0, n = 0;
    while (n < 60 && x * x + y * y <= 4) { const t = x * x - y * y + cr; y = 2 * x * y + ci; x = t; n++; }
    line += shades[n === 60 ? 9 : n % 9];
  }
  console.log(line);
}
