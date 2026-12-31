// histogram
let seed = 42; const rand = (n) => { seed = (seed * 16807) % 2147483647; return seed % n; };
const samples = Array.from({length: 500}, () => (rand(1000) + rand(1000) + rand(1000)) / 3);
const bins = new Int32Array(10);
for (const s of samples) bins[Math.min(9, Math.floor(s / 100))]++;
bins.forEach((n, i) => console.log(`${String(i * 100).padStart(3)}-${i * 100 + 99} ${'*'.repeat(n >> 2)} ${n}`));
const sorted = [...samples].sort((a, b) => a - b);
const q = f => sorted[Math.floor(f * (sorted.length - 1))].toFixed(2);
console.log(q(0), q(0.25), q(0.5), q(0.75), q(1));
const mean = samples.reduce((a, b) => a + b, 0) / samples.length;
console.log(mean.toFixed(3), Math.sqrt(samples.reduce((a, s) => a + (s - mean) ** 2, 0) / samples.length).toFixed(3));
