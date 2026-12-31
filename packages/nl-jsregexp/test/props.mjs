// Write node's answer for every General_Category value and every Script and
// Script_Extensions value over all code points, for test/props.el to match.
// Usage: node props.mjs OUTDIR
// Writes OUTDIR/expected-KIND.txt and OUTDIR/names-KIND.el for gc, sc, scx.
// Every name and alias that node accepts is asked for.
import { readFileSync, writeFileSync } from 'node:fs';

const [outdir] = process.argv.slice(2);
const gcNames = ('L Letter LC Lu Ll Lt Lm Lo M Mark Combining_Mark Mn Mc Me N Nd digit Nl No ' +
  'P punct Pc Pd Ps Pe Pi Pf Po S Sm Sc Sk So Z Zs Zl Zp C Cc cntrl Cf Cs Co Cn').split(' ');
const scriptNames = readFileSync(new URL('gen-tables.js', import.meta.url), 'utf8')
  .match(/const candidates = `([^`]*)`/)[1].trim().split(/\s+/).filter(n => {
    try { new RegExp(`\\p{sc=${n}}`, 'u'); return true; } catch { return false; }
  });

let all = '';
for (let c = 0; c <= 0x10ffff; c++)
  if (c < 0xd800 || c > 0xdfff) all += String.fromCodePoint(c);

function ranges(property) {
  const found = [];
  for (const m of all.matchAll(new RegExp(`\\p{${property}}+`, 'gu'))) {
    const first = m[0].codePointAt(0);
    let last = m[0].codePointAt(m[0].length - 1);
    if (last >= 0xdc00 && last <= 0xdfff) last = m[0].codePointAt(m[0].length - 2);
    if (first < 0xd800 && last > 0xdfff) found.push([first, 0xd7ff], [0xe000, last]);
    else found.push([first, last]);
  }
  const one = new RegExp(`^\\p{${property}}$`, 'u');
  for (let c = 0xd800; c <= 0xdfff; c++)
    if (one.test(String.fromCharCode(c))) found.push([c, c]);
  const out = [];
  for (const [a, b] of found.sort((x, y) => x[0] - y[0])) {
    if (out.length && out[out.length - 1][1] + 1 >= a) out[out.length - 1][1] = b;
    else out.push([a, b]);
  }
  return out;
}

for (const [kind, names] of [['gc', gcNames], ['sc', scriptNames], ['scx', scriptNames]]) {
  const lines = names.map(name => `${kind} ${name} ` +
    ranges(`${kind}=${name}`).map(r => r.join('-')).join(','));
  writeFileSync(`${outdir}/expected-${kind}.txt`, lines.join('\n') + '\n');
  writeFileSync(`${outdir}/names-${kind}.el`,
    `(nlp "${kind}"${names.map(n => ` "${n}"`).join('')})\n`);
}
console.log(`node ${process.version}, Unicode ${process.versions.unicode}: ` +
  `${gcNames.length} General_Category and ${scriptNames.length} Script names`);
