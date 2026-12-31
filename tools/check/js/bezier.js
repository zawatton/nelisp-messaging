// bezier
const lerp = (a, b, t) => ({x: a.x + (b.x - a.x) * t, y: a.y + (b.y - a.y) * t});
const bezier = (pts, t) => pts.length === 1 ? pts[0] : bezier(pts.slice(1).map((p, i) => lerp(pts[i], p, t)), t);
const ctrl = [{x: 0, y: 0}, {x: 30, y: 100}, {x: 70, y: -50}, {x: 100, y: 60}];
let len = 0, prev = ctrl[0];
for (let i = 1; i <= 50; i++) { const p = bezier(ctrl, i / 50); len += Math.hypot(p.x - prev.x, p.y - prev.y); prev = p; if (i % 10 === 0) console.log(i, p.x.toFixed(3), p.y.toFixed(3)); }
console.log(len.toFixed(5));
