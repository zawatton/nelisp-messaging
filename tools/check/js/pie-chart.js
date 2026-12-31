// pie chart
const slices = new Map([['rent', 1400], ['food', 620.5], ['travel', 210], ['fun', 180.25], ['save', 500]]);
const total = [...slices.values()].reduce((a, b) => a + b);
let angle = -Math.PI / 2;
for (const [name, v] of [...slices].sort(([, a], [, b]) => b - a)) {
  const sweep = v / total * Math.PI * 2, mid = angle + sweep / 2;
  console.log(name, angle.toFixed(4), (angle + sweep).toFixed(4), Math.round(100 + 80 * Math.cos(mid)), Math.round(100 + 80 * Math.sin(mid)), (v / total).toLocaleString('en-US', {style: 'percent', maximumFractionDigits: 1}));
  angle += sweep;
}
console.log(total.toLocaleString('en-US', {style: 'currency', currency: 'USD'}));
