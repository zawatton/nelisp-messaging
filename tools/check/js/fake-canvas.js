// fake canvas
const ops = [];
const ctx = new Proxy({fillStyle: '#000'}, { get(t, k) { return k in t ? t[k] : (...args) => ops.push(`${k}(${args.map(a => typeof a === 'number' ? +a.toFixed(2) : a).join()})`); }, set(t, k, v) { ops.push(`${k}=${v}`); t[k] = v; return true; } });
function drawStar(x, y, r) { ctx.save(); ctx.translate(x, y); ctx.beginPath(); for (let i = 0; i < 5; i++) { const a = i * 4 * Math.PI / 5; ctx[i ? 'lineTo' : 'moveTo'](r * Math.sin(a), -r * Math.cos(a)); } ctx.closePath(); ctx.fill(); ctx.restore(); }
ctx.fillStyle = 'gold'; drawStar(10, 20, 5); ctx.fillRect(0, 0, 4, 4);
console.log(ops.join('\n'), ctx.fillStyle);
