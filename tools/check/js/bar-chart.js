// bar chart
const data = [{label: 'Jan', v: 1250}, {label: 'Feb', v: 980}, {label: 'Mar', v: 1610}, {label: 'Apr', v: 305}, {label: 'May', v: 2045}];
function niceTicks(max, n) { const raw = max / n, mag = 10 ** Math.floor(Math.log10(raw)); const step = [1, 2, 5, 10].map(m => m * mag).find(s => s >= raw); const out = []; for (let v = 0; v <= max + step - 1; v += step) out.push(v); return out; }
const ticks = niceTicks(Math.max(...data.map(d => d.v)), 5);
const top = ticks[ticks.length - 1], height = 150, bw = Math.floor(300 / data.length) - 8;
data.forEach((d, i) => { const h = Math.round(d.v / top * height); console.log(`${d.label.padEnd(4)}x=${10 + i * (bw + 8)} y=${height - h} w=${bw} h=${h} ${'▇'.repeat(Math.round(d.v / 100))}`); });
console.log(ticks.map(t => t.toLocaleString('en-US')).join(' | '));
console.log(data.reduce((s, d) => s + d.v, 0).toLocaleString());
