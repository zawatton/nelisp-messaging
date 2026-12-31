// blur
const w = 16, h = 8; let src = new Uint8ClampedArray(w * h * 4);
for (let y = 0; y < h; y++) for (let x = 0; x < w; x++) { const i = (y * w + x) * 4; src[i] = (x ^ y) * 16; src[i+1] = x * 17; src[i+2] = y * 36; src[i+3] = 255; }
for (let pass = 0; pass < 2; pass++) {
  const dst = new Uint8ClampedArray(src.length);
  for (let y = 0; y < h; y++) for (let x = 0; x < w; x++) for (let c = 0; c < 4; c++) {
    let s = 0, n = 0;
    for (let dy = -1; dy <= 1; dy++) for (let dx = -1; dx <= 1; dx++) { const a = x + dx, b = y + dy; if (a < 0 || b < 0 || a >= w || b >= h) continue; s += src[(b * w + a) * 4 + c]; n++; }
    dst[(y * w + x) * 4 + c] = s / n;
  }
  src = dst;
}
let sum = 0; for (let i = 0; i < src.length; i++) sum = (sum * 31 + src[i]) | 0;
console.log(sum, src.slice(0, 8).join(), new Uint32Array(src.buffer)[17].toString(16));
