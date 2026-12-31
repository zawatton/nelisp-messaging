// springs
const n = 12, pos = new Float64Array(n), vel = new Float64Array(n);
pos[0] = 50;
const k = 0.3, damp = 0.98;
for (let t = 0; t < 200; t++) {
  for (let i = 1; i < n; i++) { const left = pos[i - 1], right = i + 1 < n ? pos[i + 1] : pos[i]; vel[i] = (vel[i] + k * (left + right - 2 * pos[i])) * damp; }
  for (let i = 1; i < n; i++) pos[i] += vel[i] * 0.5;
  if (t % 40 === 0) console.log(t, Array.from(pos, v => v.toFixed(2)).join(' '));
}
const f = new Float32Array(pos); console.log(f[5], f[11]);
