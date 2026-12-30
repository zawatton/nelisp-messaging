// Benchmarks run unchanged by node and nl-js.  Each line: name ms checksum.
function bench(name, f) { const t = Date.now(); const r = f(); console.log(name, Date.now() - t, r); }
function fib(n) { return n < 2 ? n : fib(n - 1) + fib(n - 2); }
bench("fib24", () => fib(24));
bench("float-loops", () => {
  let s = 0.5;
  for (let i = 0; i < 600; i++) for (let j = 0; j < 600; j++) s += (i * 0.5 - j * 0.25) * 1.000001;
  return Math.round(s);
});
bench("particles-1000x100", () => {
  const ps = [];
  for (let i = 0; i < 1000; i++) ps.push({ x: i, y: i * 2, vx: 1.5, vy: -0.5 });
  for (let f = 0; f < 100; f++)
    for (let i = 0; i < ps.length; i++) { const p = ps[i]; p.x += p.vx; p.y += p.vy; if (p.x > 640) p.vx = -p.vx; }
  return Math.round(ps[999].x + ps[999].y);
});
bench("typed-fill-1M", () => {
  const a = new Float64Array(100000);
  for (let k = 0; k < 10; k++) for (let i = 0; i < a.length; i++) a[i] = i * 0.5 + k;
  return a[99999];
});
bench("strings", () => {
  const parts = [];
  for (let i = 0; i < 20000; i++) parts.push(`p${i};`);
  let s = parts.join("");
  for (let i = 0; i < 3000; i++) s += "x";
  return s.length;
});
