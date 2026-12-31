// boids
let seed = 42; const rand = (n) => { seed = (seed * 16807) % 2147483647; return seed % n; };
const boids = Array.from({length: 25}, () => ({x: rand(200), y: rand(200), vx: rand(5) - 2, vy: rand(5) - 2}));
for (let step = 0; step < 30; step++) {
  for (const b of boids) {
    const near = boids.filter(o => o !== b && (o.x - b.x) ** 2 + (o.y - b.y) ** 2 < 2500);
    if (near.length) {
      const avg = k => near.reduce((s, o) => s + o[k], 0) / near.length;
      b.vx += (avg('x') - b.x) * 0.005 + (avg('vx') - b.vx) * 0.05;
      b.vy += (avg('y') - b.y) * 0.005 + (avg('vy') - b.vy) * 0.05;
    }
    const sp = Math.sqrt(b.vx * b.vx + b.vy * b.vy);
    if (sp > 4) { b.vx *= 4 / sp; b.vy *= 4 / sp; }
  }
  for (const b of boids) { b.x = (b.x + b.vx + 200) % 200; b.y = (b.y + b.vy + 200) % 200; }
}
console.log(boids.slice(0, 5).map(b => `${b.x.toFixed(3)},${b.y.toFixed(3)}`).join(' '));
console.log(boids.reduce((s, b) => s + b.vx, 0).toFixed(6));
