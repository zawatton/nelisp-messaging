// Make pattern/flags/input cases, run them in node's RegExp and write them for
// test/compare.el.  Usage: node compare.mjs OUTDIR SEED RANDOM-COUNT JOBS
// Writes OUTDIR/cases-J.el and OUTDIR/expected-J.txt for J below JOBS.
import { writeFileSync } from 'node:fs';

const [outdir, seedText, countText, jobsText] = process.argv.slice(2);
let state = (Number(seedText) >>> 0) || 1;
function random() {            // xorshift32
  state ^= state << 13; state >>>= 0;
  state ^= state >>> 17;
  state ^= state << 5; state >>>= 0;
  return state / 4294967296;
}
const int = n => Math.floor(random() * n);
const pick = a => a[int(a.length)];
const chance = p => random() < p;

// ---- listed cases: [pattern, flags, inputs...] -------------------------
const listed = [];
const add = (p, f, ...inputs) => {
  for (const s of inputs.length ? inputs : ['']) listed.push([p, f, s, 0]);
};
add('abc', '', 'xxabcx', 'abd');
add('a(b+)c', '', 'xxabbbc');
add('(a|ab)(c|bcd)(d*)', '', 'abcd');
add('(z)((a+)?(b+)?(c))*', '', 'zaacbbbcac');
add('(a*)*', '', 'b', 'aaab');
add('(a*)+', '', 'b');
add('(a|)*?b', '', 'aab');
add('(?:(a)|b)*?c', '', 'abbc');
add('(a?b??)*', '', 'abab');
add('(?=(a+))a*b\\1', '', 'baaabac');
add('(?!(a)\\1)', '', 'aa');
add('(.*?)a(?!(a+)b\\2c)\\2(.*)', '', 'baaabaac');
add('(?<=\\$)\\d+', '', 'costs $15');
add('(?<!\\$)\\b\\d+', '', 'costs $15 or 20');
add('(?<=(\\d+)(\\d+))$', '', '1053');
add('(?<=([ab]+)([bc]+))$', '', 'abbbbbbc');
add('(?<=\\1(a))x', '', 'aax');
add('(?<=(?:\\d{3}|ab)x)y', '', '123xy', 'abxy', '12xy');
add('^.*?(?<=(^|x)y)z', '', 'xyz', 'ayz');
add('(?<year>\\d{4})-(?<month>\\d\\d)', 'd', 'on 2024-03-01');
add('(?<a>x)\\k<a>', 'u', 'xx');
add('\\k<a>(?<a>x)', '', 'x');
add('\\k', '', 'k');
add('\\k<a>', '', 'k<a>');
add('(?<\\u{41}>.)\\k<A>', '', 'zz');
add('(?<$_9\u{1d49c}>.)', '', 'z');
add('a{2,4}?b', '', 'aaaaab');
add('a{2,}', '', 'aaaaab');
add('a{,2}', '', 'a{,2}');
add('x{2', '', 'x{2');
add('a{1000000000000}', '', 'a');
add(']}', '', ']}');
add('\\c0[\\c0\\c_]', '', '\\c0\x10', '\\c0\x1f');
add('\\c', '', '\\c');
add('[\\d-z]+', '', '5-z');
add('\\1(a)\\2', '', 'a\x02', 'aa');
add('\\101\\8', '', 'A8');
add('[\\101\\8\\k]+', '', 'A8k');
add('(?=a)?b', '', 'b');
add('^\\p{Lu}\\p{Ll}+', 'u', 'Élan vital', 'élan');
add('\\p{General_Category=Letter}+', 'u', '123абв!');
add('\\P{L}+', 'u', 'ab12cd');
add('\\P{Ll}', 'iu', 'a', 'A', '1');
add('\\P{Ll}', 'iv', 'a', 'A', '1');
add('[^\\P{Ll}]', 'iu', 'a', 'A', '1');
add('[^\\p{Ll}]', 'iu', 'a', 'A', '1');
add('\\w+', 'iu', '\u017f\u212a!');
add('\\W', 'iu', '\u017f\u212as!');
add('\\W', 'i', '\u017f');
add('[^\\W]', 'iu', '\u017f', 's');
add('\\b.', 'iu', '\u017f');
add('ſ', 'i', 's', 'S', 'ſ');
add('ſ', 'iu', 's', 'S');
add('ß', 'i', 'ẞ', 'SS');
add('ß', 'iu', 'ẞ');
add('[α-ω]+', 'i', 'ΑΒΓς', 'Σσς');
add('\u0390', 'iu', '\u1fd3');
add('\u{10400}', 'iu', '\u{10428}');
add('\u{10400}', 'i', '\u{10428}', '\u{10400}');
add('[😀]', '', '😀');
add('[^a]', '', '😀');
add('[^a]', 'u', '😀');
add('.', 'u', '😀', '\ud83d', '\ude00');
add('^.$', '', '😀');
add('😀+', '', '😀😀');
add('😀+', 'u', '😀😀');
add('\\ud83d', 'u', '😀', '\ud83d');
add('\\ud83d\\ude00', '', '😀');
add('(?<=\\ude00)x', 'u', '😀x');
add('(?<=.)x', 'u', '😀x');
add('(\\ud800)\\1', 'u', '\ud800\ud800\udc00', '\ud800\ud800');
add('a.b', 's', 'a\nb');
add('a.b', '', 'a\nb', 'a\u2028b');
add('^b$', 'm', 'a\nb\nc');
add('^b$', '', 'a\nb\nc');
add('[\\q{abc|d|}]', 'v', 'abc', 'd', 'x');
add('[\\q{abc|ab}a]+', 'v', 'ababca');
add('[[a-z]--[aeiou]]+', 'v', 'aeixyzu');
add('[\\p{L}&&[^\\p{Lu}]]+', 'v', 'ABcdE');
add('[\\q{AB}]', 'iv', 'ab');
add('[\\q{ab|cd}--\\q{cd}]', 'v', 'cdab');
add('(?<=[\\q{ab}])c', 'v', 'abc');
add('\\p{Script=Greek}+', 'u', 'abαβγ\u0342x', 'ΑΒ');
add('\\p{sc=Latn}+', 'u', '12abé!');
add('\\p{scx=Grek}+', 'u', 'a\u0342\u1cd0α');
add('\\p{Script_Extensions=Devanagari}+', 'u', 'x\u0964\u0915y');
add('\\P{sc=Common}+', 'u', ' 1ab ');
add('[\\p{sc=Han}\\p{sc=Hira}]+', 'u', 'x漢ひ𠀋y');
add('[\\p{scx=Kana}--\\p{sc=Common}]', 'v', '\u30fcア');
add('\\p{sc=Grek}', 'iu', 'µ');
add('(?<π_ʰ>.)', '', 'z');
// Early errors.
for (const p of ['(', ')', '[', 'a**', '*', '?', '+', '{1}', 'a{2,1}', '(?', '(?<', '(?<>a)',
  '(?<a>.)(?<b>.)\\k<c>', '[b-a]', '\\', '(?<=a)+', '(?<!a){2}', '^*', '\\b+', '(?=a)*',
  '(?i:a)', '(?<1>a)', 'x{99999999999999999999,9999999999999999999}', '[z-a]', '(?<a>.)\\k'])
  for (const f of ['', 'u', 'v']) add(p, f);
for (const p of ['{', '}', ']', '\\z', '\\c1', '\\x1', '\\u12', '\\u{110000}', '[\\d-a]', '\\-',
  '\\k<a', '\\p{Lx}', '\\p{L', '\\p{}', '\\p{gc=}', '\\pL', '\\2(a)', '\\00', 'a{', '\\/',
  '[\\B]', '[\\c]', '[a-\\s]', '\\p{Script=Nope}', '\\p{Nope}', '\\P{RGI_Emoji}', '[\\-]'])
  for (const f of ['', 'u', 'v']) add(p, f, 'x');
for (const p of ['[(]', '[)]', '[{]', '[|]', '[-]', '[a-]', '[&&]', '[a&&]', '[a&&&b]', '[a--b-c]',
  '[a-c--b]', '[ab&&c]', '[[a]', '[a!!]', '[^\\q{ab}]', '[^\\q{a}]', '[\\q{a(}]', '[\\&\\-]',
  '[a&&b--c]', '[~~]', '[^[\\q{ab}]&&a]', '[\\q]']) add(p, 'v', 'a-b&');
add('a', 'gg'); add('a', 'uv'); add('a', 'x'); add('a', 'dgimsuy', 'A'); add('a', 'dgimsvy', 'A');

// ---- random cases -------------------------------------------------------
const letters = ['a', 'b', 'c', 'A', 'B', 'x', '1', '2', '_', ' ', '-', '\n', 'é', 'É', 's', 'S',
  'ſ', 'k', '\u212a', 'σ', 'Σ', 'ς', '😀', '\u{10400}', '\u{10428}', 'ß', '\ud83d', '\ude00'];
const common = ['a', 'a', 'a', 'b', 'b', 'c', 'A', '1', ' '];

function literal(flags) {
  const c = chance(0.75) ? pick(common) : pick(letters);
  return c === '\n' ? '\\n' : c;
}
const escapes = ['\\d', '\\D', '\\w', '\\W', '\\s', '\\S', '.', '\\n', '\\t', '\\x61', '\\u0062', '\\.'];
function classAtom(flags) {
  if (chance(0.15)) return pick(['\\d', '\\w', '\\s', '\\D', '\\W', '\\b', '\\-']);
  if (chance(0.1) && /[uv]/.test(flags)) return pick(['\\p{L}', '\\p{Lu}', '\\P{Ll}', '\\p{N}', '\\u{1F600}', '\\p{sc=Latin}', '\\p{scx=Greek}', '\\P{sc=Common}']);
  if (chance(0.3)) return pick(['a-c', 'A-Z', '0-9', 'b-x', 'à-þ', 'α-ω']);
  const c = literal(flags);
  return c === '-' ? '\\-' : c;
}
function cls(flags, depth) {
  const neg = chance(0.3) ? '^' : '';
  if (flags.includes('v') && depth < 2 && chance(0.3)) {
    const op = pick(['&&', '--', '']);
    const part = () => (chance(0.6) ? cls(flags, depth + 1) : pick(['\\d', '\\w', '\\p{L}', 'a', 'b', '\\q{ab|c}', '\\q{a1}']));
    return '[' + neg + part() + op + part() + ']';
  }
  let s = '';
  for (let i = int(3) + (chance(0.95) ? 1 : 0); i > 0; i--) s += classAtom(flags);
  return '[' + neg + s + ']';
}
function quantifier() {
  const q = pick(['*', '+', '?', '{2}', '{0,2}', '{1,3}', '{2,}', '{0}', '{1}', '*', '+', '?']);
  return chance(0.3) ? q + '?' : q;
}
function term(flags, depth, ctx) {
  const r = random();
  let atom;
  if (r < 0.36 || depth > 3) atom = literal(flags);
  else if (r < 0.46) atom = pick(escapes);
  else if (r < 0.55) atom = cls(flags, 0);
  else if (r < 0.66) { ctx.groups++; atom = '(' + disjunction(flags, depth + 1, ctx) + ')'; }
  else if (r < 0.72) atom = '(?:' + disjunction(flags, depth + 1, ctx) + ')';
  else if (r < 0.75) {
    ctx.groups++;
    const name = 'n' + ctx.names.length;
    ctx.names.push(name);
    atom = '(?<' + name + '>' + disjunction(flags, depth + 1, ctx) + ')';
  } else if (r < 0.83) {
    const kind = pick(['(?=', '(?!', '(?<=', '(?<!']);
    atom = kind + disjunction(flags, depth + 1, ctx) + ')';
    if (kind[2] === '<' || /[uv]/.test(flags)) return atom;
  } else if (r < 0.88) return pick(['^', '$', '\\b', '\\B']);
  else if (r < 0.95 && ctx.groups) atom = '\\' + (1 + int(ctx.groups));
  else if (ctx.names.length) atom = '\\k<' + pick(ctx.names) + '>';
  else atom = literal(flags);
  return chance(0.35) ? atom + quantifier() : atom;
}
function alternative(flags, depth, ctx) {
  let s = '';
  for (let i = int(depth ? 3 : 5) + (chance(0.9) ? 1 : 0); i > 0; i--) s += term(flags, depth, ctx);
  return s;
}
function disjunction(flags, depth, ctx) {
  let s = alternative(flags, depth, ctx);
  while (chance(0.2)) s += '|' + alternative(flags, depth, ctx);
  return s;
}
// Short strings of syntax, most of which are errors or Annex B corners.
const soup = ['(', ')', '[', ']', '{', '}', '?', '*', '+', '.', '\\', '1', '2', ',', 'k', '<', '>',
  '=', '!', '^', '$', '-', 'c', 'u', 'x', 'p{L}', 'q', '&', '|', ':', 'a', 'b', '0', '8', 'd', 'B'];
function flagsRandom() {
  let f = '';
  for (const c of 'dgimsy') if (chance(c === 'i' ? 0.25 : 0.12)) f += c;
  const r = random();
  return f + (r < 0.3 ? 'u' : r < 0.45 ? 'v' : '');
}
function input(flags) {
  let s = '';
  for (let i = int(11); i > 0; i--) s += chance(0.75) ? pick(common) : pick(letters);
  return s;
}

const cases = [...listed];
for (let i = 0; i < Number(countText); i++) {
  const flags = flagsRandom();
  let pattern;
  if (chance(0.17)) {
    pattern = '';
    for (let k = 1 + int(7); k > 0; k--) pattern += pick(soup);
  } else pattern = disjunction(flags, 0, { groups: 0, names: [] });
  const s = input(flags);
  cases.push([pattern, flags, s, chance(0.2) ? int(s.length + 2) : 0]);
}

// ---- node ---------------------------------------------------------------
let quirks = 0;
const insidePair = (s, i) => i > 0 && i < s.length &&
  (s.charCodeAt(i) & 0xfc00) === 0xdc00 && (s.charCodeAt(i - 1) & 0xfc00) === 0xd800;
const units = s => Array.from({ length: s.length }, (_, i) => s.charCodeAt(i));
const pairs = i => (i ? `${i[0]},${i[1]}` : '-');

function run([pattern, flags, s, start]) {
  let re;
  try {
    new RegExp('', flags);
    re = new RegExp(pattern, flags);
  } catch (e) {
    if (!(e instanceof SyntaxError)) throw e;
    return 'E';
  }
  let all = flags.includes('d') ? flags : flags + 'd';
  if (!/[gy]/.test(all)) all += 'g';
  re = new RegExp(pattern, all);
  re.lastIndex = start;
  let m = re.exec(s);
  if (m && /[uv]/.test(flags) && insidePair(s, m.index) && !(m.index === start)) {
    // V8 tries positions inside a surrogate pair for patterns such as \B;
    // ECMA-262 AdvanceStringIndex never does.  Search as the standard says,
    // with node's matcher held to one position at a time.
    quirks++;
    const sticky = new RegExp(pattern, all.replace(/[gy]/g, '') + 'y');
    let p = insidePair(s, start) ? start - 1 : start;
    for (m = null; !m && p <= s.length; p += s.codePointAt(p) > 0xffff ? 2 : 1) {
      sticky.lastIndex = p;
      m = sticky.exec(s);
    }
  }
  if (!m) return 'null';
  let out = 'M ' + m.indices.map(pairs).join(' ');
  for (const [name, v] of Object.entries(m.indices.groups || {}))
    out += ` ${units(name).join('.')}=${pairs(v)}`;
  return out;
}

const jobs = Number(jobsText);
const files = Array.from({ length: jobs }, () => ({ cases: [], expected: [] }));
cases.forEach((c, id) => {
  const [pattern, flags, s, start] = c;
  const file = files[id % jobs];
  const list = x => `'(${units(x).join(' ')})`;
  file.cases.push(`(nlc ${id} ${list(pattern)} ${list(flags)} ${list(s)} ${start})`);
  file.expected.push(`${id} ${run(c)}`);
});
files.forEach((f, j) => {
  writeFileSync(`${outdir}/cases-${j}.el`, f.cases.join('\n') + '\n');
  writeFileSync(`${outdir}/expected-${j}.txt`, f.expected.join('\n') + '\n');
});
writeFileSync(`${outdir}/index.json`, JSON.stringify(cases));
console.log(`node ${process.version}: ${cases.length} cases (${listed.length} listed), ` +
  `${files.reduce((n, f) => n + f.expected.filter(l => / E$/.test(l)).length, 0)} syntax errors, ` +
  `${files.reduce((n, f) => n + f.expected.filter(l => / M /.test(l)).length, 0)} matches, ` +
  `${quirks} searched as ECMA-262 instead of V8`);
