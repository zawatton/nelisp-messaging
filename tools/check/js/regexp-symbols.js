// The symbol methods of RegExp, and String methods that delegate to them
const s = 'Aab-12,cd-34,😀-5';
console.log(/(\w+)-(\d+)/g[Symbol.match](s), /x*/g[Symbol.match]('ab'), /x*/gu[Symbol.match]('😀'), /q/g[Symbol.match](s));
console.log(/(\w+)-(\d+)/g[Symbol.replace](s, '$2=$1$&$$'), /(?<n>\d+)/[Symbol.replace](s, (m, g, i, str, groups) => `<${g}@${i}:${groups.n}>`), /(?<n>\d)/g[Symbol.replace]('a1b2', '$<n>$<n>'));
console.log(/,/[Symbol.split](s), /(,)/[Symbol.split](s, 4), new RegExp('')[Symbol.split]('ab'), /x/[Symbol.split](''), /\d/[Symbol.search](s), [.../\d+/g[Symbol.matchAll](s)].map(m => m[0] + '@' + m.index));
const mine = { [Symbol.replace]: (str, v) => 'R:' + str + v, [Symbol.split]: () => ['S'], [Symbol.match]: () => 'M', [Symbol.search]: () => 7, [Symbol.matchAll]: () => 'A' };
console.log('abc'.replace(mine, 'v'), 'abc'.replaceAll({ [Symbol.replace]: (x, v) => v }, 'w'), 'abc'.split(mine), 'abc'.match(mine), 'abc'.search(mine), 'abc'.matchAll({ [Symbol.matchAll]: () => 'A' }));
const r = /b/g; let calls = 0; r.exec = function (str) { return calls++ ? null : Object.assign(['ZZ'], { index: 1 }) };
console.log('abcabc'.replace(r, '[$&]'), calls);
class Loud extends RegExp { [Symbol.replace](str, v) { return super[Symbol.replace](str, v).toUpperCase() } }
console.log('aaa'.replace(new Loud('a', 'g'), 'b'), 'x-y'.split('-'), 'aXa'.replace('X', '$&$&'));
console.log(RegExp.prototype.global, RegExp.prototype.source, String(RegExp.prototype.flags), /a/dgimsuy.flags, RegExp.prototype.toString.call({ source: 'p', flags: 'q' }));
for (const f of [() => 'a'.replaceAll(/a/, 'b'), () => 'a'.replaceAll({ [Symbol.match]: true }, 'b'), () => 'a'.matchAll(/a/), () => RegExp.prototype.global.call, () => Object.getOwnPropertyDescriptor(RegExp.prototype, 'global').get.call({})])
  try { console.log(typeof f()) } catch (e) { console.log(e.constructor.name) }
console.log(RegExp.prototype[Symbol.replace].name, RegExp.prototype[Symbol.split].length, typeof Symbol.matchAll);
