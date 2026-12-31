// score format
for (const v of [0, 7, 1234, 98765.4321, -1234567.5, 1e9]) console.log(v.toLocaleString(), v.toLocaleString('en-US', {maximumFractionDigits: 0}), v.toFixed(1), v.toExponential(2), String(v / 3), (v >>> 0).toString(36));
const short = n => n >= 1e6 ? (n / 1e6).toFixed(1) + 'M' : n >= 1e3 ? (n / 1e3).toFixed(1) + 'k' : `${n}`;
console.log([5, 1500, 2500000].map(short).join(' '), Number('12px') , parseFloat('3.5rem'), parseInt('0x1F'), Math.trunc(-7 / 2), -7 % 3, 2 ** -1, 0.1 + 0.2);
