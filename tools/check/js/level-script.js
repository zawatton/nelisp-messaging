// level script
function* wave(n, type) { for (let i = 0; i < n; i++) yield {type, id: i}; return n; }
function* level() { let total = 0; total += yield* wave(3, 'bat'); yield 'pause'; total += yield* wave(2, 'orc'); try { yield 'boss'; } finally { console.log('cleanup'); } return total; }
const it = level(); let r;
while (!(r = it.next()).done) console.log(typeof r.value === 'string' ? r.value : r.value.type + r.value.id);
console.log('total', r.value);
for (const e of level()) if (e === 'boss') break;
const [a, b, ...rest] = wave(5, 'x'); console.log(a.id, b.id, rest.length);
