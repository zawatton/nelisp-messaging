// moving average
let seed = 42; const rand = (n) => { seed = (seed * 16807) % 2147483647; return seed % n; };
const prices = []; let v = 100;
for (let i = 0; i < 60; i++) { v += (rand(21) - 10) / 4; prices.push(Math.round(v * 100) / 100); }
const sma = (xs, n) => xs.map((_, i) => i < n - 1 ? null : xs.slice(i - n + 1, i + 1).reduce((a, b) => a + b) / n);
const fast = sma(prices, 5), slow = sma(prices, 12);
const crosses = [];
for (let i = 12; i < prices.length; i++) if ((fast[i] - slow[i]) * (fast[i-1] - slow[i-1]) < 0) crosses.push({i, dir: fast[i] > slow[i] ? 'up' : 'down', price: prices[i]});
console.log(prices.slice(0, 10).join(' '));
console.log(crosses.map(c => `${c.i}:${c.dir}@${c.price}`).join(', '));
console.log(Math.min(...prices), Math.max(...prices), prices.at(-1), fast.at(-1).toFixed(4), slow[5]);
