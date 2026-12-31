// Write src/nl-jsregexp-data.el: the case equivalence classes of ECMAScript
// ignoreCase matching, taken from the Unicode tables of node.
// Usage: node test/gen-data.js > src/nl-jsregexp-data.el
'use strict';
const cased = [];
for (let c = 0; c <= 0x10ffff; c++) {
  const s = String.fromCodePoint(c);
  if (s.toLowerCase() !== s || s.toUpperCase() !== s ||
      /\p{Changes_When_Casemapped}|\p{Changes_When_Casefolded}/u.test(s)) cased.push(c);
}

// Without u: Canonicalize is toUppercase on one code unit (ECMA-262 22.2.2.7.3).
function legacy(c) {
  const s = String.fromCharCode(c), u = s.toUpperCase();
  if (u.length !== 1) return c;
  const k = u.charCodeAt(0);
  return c >= 128 && k < 128 ? c : k;
}
const byKey = new Map();
for (let c = 0; c <= 0xffff; c++) {
  const k = legacy(c);
  if (!byKey.has(k)) byKey.set(k, []);
  byKey.get(k).push(c);
}
const plain = [...byKey.values()].filter(g => g.length > 1);

// With u or v: simple case folding, observed through node's own matcher.
const hay = String.fromCodePoint(...cased);
const seen = new Set();
const unicode = [];
for (const c of cased) {
  if (seen.has(c)) continue;
  const re = new RegExp('\\u{' + c.toString(16) + '}', 'giu');
  const cls = (hay.match(re) || []).map(x => x.codePointAt(0));
  cls.forEach(x => seen.add(x));
  if (cls.length > 1) unicode.push(cls);
}

// Each class is a cycle: every member maps to the next one.  Encoded as runs
// [first count stride delta] of members with the same distance to the next.
function runs(classes) {
  const next = new Map();
  for (const g of classes) g.forEach((c, i) => next.set(c, g[(i + 1) % g.length]));
  const keys = [...next.keys()].sort((a, b) => a - b);
  const out = [];
  let i = 0;
  while (i < keys.length) {
    const first = keys[i], delta = next.get(first) - first;
    let count = 1, stride = 1;
    if (i + 1 < keys.length) {
      stride = keys[i + 1] - first;
      if (stride <= 2 && next.get(keys[i + 1]) - keys[i + 1] === delta) {
        while (i + count < keys.length && keys[i + count] === first + count * stride &&
               next.get(keys[i + count]) - keys[i + count] === delta) count++;
      } else stride = 1;
    }
    out.push(first, count, stride, delta);
    i += count;
  }
  return out;
}

function table(name, doc, v) {
  let s = `(defconst ${name}\n  ;; First, count, stride, distance to the next member of the class.\n  '[`;
  for (let i = 0; i < v.length; i += 4) {
    s += (i % 16 ? '  ' : (i ? '\n    ' : '')) + v.slice(i, i + 4).join(' ');
  }
  return s + `]\n  ${JSON.stringify(doc)})\n`;
}

process.stdout.write(`;;; nl-jsregexp-data.el --- Case equivalence data  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Made by test/gen-data.js from Unicode ${process.versions.unicode}.  Do not edit.

;;; Code:

${table('nl-jsregexp-data-legacy-runs',
  'Case equivalence classes of ignoreCase matching without the u flag.', runs(plain))}
${table('nl-jsregexp-data-unicode-runs',
  'Case equivalence classes of ignoreCase matching with the u or v flag.', runs(unicode))}
(provide 'nl-jsregexp-data)
;;; nl-jsregexp-data.el ends here
`);
