// The work of test/bench.el in node.  Usage: node test/bench.mjs
const words = ['alpha', 'beta', 'gamma', 'delta', 'foo12', 'bar7', 'value', 'of', 'the', 'x'];
const two = n => String(n).padStart(2, '0');
let text = '';
for (let i = 0; i < 300; i++) {
  text += `${words[i % 10]} ${words[(i * 7) % 10]} 2024-${two(1 + i % 12)}-${two(1 + i % 28)} ` +
    `user${i}@host${i % 13}.com "say \\"${words[(i * 3) % 10]}\\" now" ` +
    `${words[(i + 4) % 10]} ${i === 299 ? 'needle' : 'hay'}\n`;
}
for (const [name, source, flags] of [
  ['literal', 'needle', 'g'],
  ['date', '(\\d{4})-(\\d\\d)-(\\d\\d)', 'g'],
  ['email', '\\b(\\w+)@(\\w+)\\.com\\b', 'g'],
  ['alternation', '(?:foo|bar|baz)\\d+', 'gi'],
  ['string', '"((?:[^"\\\\]|\\\\.)*)"', 'g'],
]) {
  const re = new RegExp(source, flags + 'd');
  const start = performance.now();
  let passes = 0, count = 0;
  while (passes === 0 || performance.now() - start < 1000) {
    re.lastIndex = 0;
    for (count = 0; re.exec(text); count++);
    passes++;
  }
  console.log(name.padEnd(12), String(count).padStart(4), 'matches',
    ((performance.now() - start) / passes).toFixed(3).padStart(10), 'ms');
}
