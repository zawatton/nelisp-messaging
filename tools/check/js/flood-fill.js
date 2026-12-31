// flood fill
const w = 24, h = 10, img = new Uint32Array(w * h).fill(0xff000000);
for (let x = 0; x < w; x++) { img[3 * w + x] = 0xffffffff; if (x !== 7) img[6 * w + x] = 0xffffffff; }
function fill(x, y, color) { const target = img[y * w + x]; if (target === color) return 0; let n = 0; const q = [[x, y]];
  while (q.length) { const [a, b] = q.shift(); if (a < 0 || b < 0 || a >= w || b >= h || img[b*w+a] !== target) continue; img[b*w+a] = color; n++; q.push([a+1,b],[a-1,b],[a,b+1],[a,b-1]); } return n; }
console.log(fill(0, 0, 0xffff0000), fill(0, 9, 0xff00ff00), fill(0, 4, 0xff00ff00));
const ch = {0xff000000: '.', 0xffffffff: '#', 0xffff0000: 'r', 0xff00ff00: 'g'};
for (let y = 0; y < h; y++) console.log(Array.from(img.slice(y*w, y*w+w), v => ch[v]).join(''));
console.log(img[0].toString(16), new Uint8Array(img.buffer).slice(0, 4).join());
