// colors
const hsl = (h, s, l) => { const a = s * Math.min(l, 1 - l); const f = n => { const k = (n + h / 30) % 12; return Math.round(255 * (l - a * Math.max(-1, Math.min(k - 3, 9 - k, 1)))); }; return [f(0), f(8), f(4)]; };
const hex = c => '#' + c.map(v => v.toString(16).padStart(2, '0')).join('');
const parse = s => [1, 3, 5].map(i => parseInt(s.slice(i, i + 2), 16));
for (let h = 0; h < 360; h += 45) { const c = hsl(h, 0.7, 0.5); const s = hex(c); console.log(h, s, parse(s).join(), ((c[0] << 16 | c[1] << 8 | c[2]) >>> 0).toString(2).length); }
const ramp = new Uint8ClampedArray([300, -5, 127.5, 128.5, 0.6]); console.log(ramp.join(), `rgba(${ramp.slice(0, 3)},0.5)`);
