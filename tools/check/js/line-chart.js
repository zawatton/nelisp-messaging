// line chart
const series = [...Array(24)].map((_, h) => ({h, temp: 15 + 8 * Math.sin((h - 9) / 24 * 2 * Math.PI) + (h % 3) * 0.25}));
const min = Math.min(...series.map(p => p.temp)), max = Math.max(...series.map(p => p.temp));
const sx = h => 40 + h * (560 / 23), sy = t => 280 - (t - min) / (max - min) * 260;
let d = '';
for (const [i, p] of series.entries()) d += `${i ? 'L' : 'M'}${sx(p.h).toFixed(1)},${sy(p.temp).toFixed(1)}`;
console.log(d);
console.log(min.toFixed(2), max.toFixed(2), (series.reduce((a, p) => a + p.temp, 0) / 24).toPrecision(6));
