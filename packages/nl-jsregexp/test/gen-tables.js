// Write src/nl-jsregexp-tables.el: General_Category, Script and
// Script_Extensions as sorted runs, the emoji properties as ranges, taken from node's own \p{...} answers.
// Usage: node test/gen-tables.js > src/nl-jsregexp-tables.el
'use strict';
const categories = ('Lu Ll Lt Lm Lo Mn Mc Me Nd Nl No Pc Pd Ps Pe Pi Pf Po ' +
                    'Sm Sc Sk So Zs Zl Zp Cc Cf Cs Co Cn').split(' ');
// Every name and alias of a Script value that ECMAScript may accept.
const candidates = `
Adlam Ahom Anatolian_Hieroglyphs Arabic Armenian Avestan Balinese Bamum
Bassa_Vah Batak Bengali Beria_Erfe Bhaiksuki Bopomofo Brahmi Braille
Buginese Buhid Canadian_Aboriginal Carian Caucasian_Albanian Chakma Cham
Cherokee Chorasmian Common Coptic Cuneiform Cypriot Cypro_Minoan Cyrillic
Deseret Devanagari Dives_Akuru Dogra Duployan Egyptian_Hieroglyphs Elbasan
Elymaic Ethiopic Garay Georgian Glagolitic Gothic Grantha Greek Gujarati
Gunjala_Gondi Gurmukhi Gurung_Khema Han Hangul Hanifi_Rohingya Hanunoo
Hatran Hebrew Hiragana Imperial_Aramaic Inherited Inscriptional_Pahlavi
Inscriptional_Parthian Javanese Kaithi Kannada Katakana Katakana_Or_Hiragana
Kawi Kayah_Li Kharoshthi Khitan_Small_Script Khmer Khojki Khudawadi
Kirat_Rai Lao Latin Lepcha Limbu Linear_A Linear_B Lisu Lycian Lydian
Mahajani Makasar Malayalam Mandaic Manichaean Marchen Masaram_Gondi
Medefaidrin Meetei_Mayek Mende_Kikakui Meroitic_Cursive Meroitic_Hieroglyphs
Miao Modi Mongolian Mro Multani Myanmar Nabataean Nag_Mundari Nandinagari
New_Tai_Lue Newa Nko Nushu Nyiakeng_Puachue_Hmong Ogham Ol_Chiki Ol_Onal
Old_Hungarian Old_Italic Old_North_Arabian Old_Permic Old_Persian
Old_Sogdian Old_South_Arabian Old_Turkic Old_Uyghur Oriya Osage Osmanya
Pahawh_Hmong Palmyrene Pau_Cin_Hau Phags_Pa Phoenician Psalter_Pahlavi
Rejang Runic Samaritan Saurashtra Sharada Shavian Siddham Sidetic
SignWriting Sinhala Sogdian Sora_Sompeng Soyombo Sundanese Sunuwar
Syloti_Nagri Syriac Tagalog Tagbanwa Tai_Le Tai_Tham Tai_Viet Tai_Yo Takri
Tamil Tangsa Tangut Telugu Thaana Thai Tibetan Tifinagh Tirhuta Todhri
Tolong_Siki Toto Tulu_Tigalari Ugaritic Unknown Vai Vithkuqi Wancho
Warang_Citi Yezidi Yi Zanabazar_Square Adlm Aghb Ahom Arab Armi Armn Avst
Bali Bamu Bass Batk Beng Berf Bhks Bopo Brah Brai Bugi Buhd Cakm Cans Cari
Cham Cher Chrs Copt Qaac Cpmn Cprt Cyrl Deva Diak Dogr Dsrt Dupl Egyp Elba
Elym Ethi Gara Geor Glag Gong Gonm Goth Gran Grek Gujr Gukh Guru Hang Hani
Hano Hatr Hebr Hira Hluw Hmng Hmnp Hrkt Hung Ital Java Kali Kana Kawi Khar
Khmr Khoj Kits Knda Krai Kthi Lana Laoo Latn Lepc Limb Lina Linb Lisu Lyci
Lydi Mahj Maka Mand Mani Marc Medf Mend Merc Mero Mlym Modi Mong Mroo Mtei
Mult Mymr Nagm Nand Narb Nbat Newa Nkoo Nshu Ogam Olck Onao Orkh Orya Osge
Osma Ougr Palm Pauc Perm Phag Phli Phlp Phnx Plrd Prti Rjng Rohg Runr Samr
Sarb Saur Sgnw Shaw Shrd Sidd Sidt Sind Sinh Sogd Sogo Sora Soyo Sund Sunu
Sylo Syrc Tagb Takr Tale Talu Taml Tang Tavt Tayo Telu Tfng Tglg Thaa Thai
Tibt Tirh Tnsa Todr Tols Toto Tutg Ugar Vaii Vith Wara Wcho Xpeo Xsux Yezi
Yiii Zanb Zinh Qaai Zyyy Zzzz
`.trim().split(/\s+/);

// All code points but the surrogates, which would pair up in one string.
let all = '';
for (let c = 0; c <= 0x10ffff; c++)
  if (c < 0xd800 || c > 0xdfff) all += String.fromCodePoint(c);

// The ranges [first, last] of the code points the property matches.
function ranges(property) {
  const out = [];
  const push = (a, b) => {
    if (out.length && out[out.length - 1][1] + 1 >= a) out[out.length - 1][1] = b;
    else out.push([a, b]);
  };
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
  for (const [a, b] of found.sort((x, y) => x[0] - y[0])) push(a, b);
  return out;
}

const gc = new Uint8Array(0x110000).fill(255);
categories.forEach((name, i) => {
  for (const [a, b] of ranges('gc=' + name)) gc.fill(i, a, b + 1);
});
if (gc.includes(255)) throw new Error('a code point without category');

// Names with the same characters are aliases of one script.
const scripts = [], byRanges = new Map();
for (const name of candidates) {
  let r;
  try { r = ranges('sc=' + name); } catch (e) {
    if (e instanceof SyntaxError) continue;
    throw e;
  }
  const key = JSON.stringify(r);
  if (byRanges.has(key)) scripts[byRanges.get(key)].names.push(name);
  else { byRanges.set(key, scripts.length); scripts.push({ names: [name], ranges: r }); }
}
const sc = new Uint8Array(0x110000).fill(255);
const scx = Array.from({ length: 0x110000 }, () => []);
scripts.forEach((script, i) => {
  for (const [a, b] of script.ranges) sc.fill(i, a, b + 1);
  for (const [a, b] of ranges('scx=' + script.names[0]))
    for (let c = a; c <= b; c++) scx[c].push(i);
});
if (sc.includes(255)) throw new Error('a code point without script');
const sets = [], byKey = new Map();
const scxId = scx.map(list => {
  const key = list.join(' ');
  if (!byKey.has(key)) { byKey.set(key, sets.length); sets.push(list); }
  return byKey.get(key);
});

function runs(values, shift) {
  const out = [];
  for (let c = 0; c < 0x110000; c++) {
    if (values[c] >= (1 << shift)) throw new Error('value too large');
    if (c === 0 || values[c] !== values[c - 1]) out.push(c * (1 << shift) + values[c]);
  }
  return out;
}
function lines(items) {
  let out = '', line = '   ';
  for (const x of items) {
    if (line.length + String(x).length > 78) { out += line + '\n'; line = '   '; }
    line += ' ' + x;
  }
  return out + line;
}
const table = (name, items, doc) =>
  `(defconst ${name}\n  '[\n${lines(items)}]\n  ${JSON.stringify(doc)})\n`;

// The binary properties of emoji, as ranges; each with its aliases.
const emoji = [['Emoji'], ['Emoji_Component', 'EComp'], ['Emoji_Modifier', 'EMod'],
               ['Emoji_Modifier_Base', 'EBase'], ['Emoji_Presentation', 'EPres'],
               ['Extended_Pictographic', 'ExtPict']].flatMap(names => {
  const re = new RegExp(`\\p{${names[0]}}`, 'u'), out = [];
  for (let c = 0, from = -1; c <= 0x110000; c++) {
    const has = c <= 0x10ffff && re.test(String.fromCodePoint(c));
    if (has && from < 0) from = c;
    if (!has && from >= 0) { out.push(`(${from} . ${c - 1})`); from = -1; }
  }
  out[0] = `((${names.map(n => JSON.stringify(n)).join(' ')}) ${out[0]}`;
  out[out.length - 1] += ')';
  return out;
});
process.stdout.write(`;;; nl-jsregexp-tables.el --- Unicode property tables  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Made by test/gen-tables.js from Unicode ${process.versions.unicode}.  Do not edit.
;; Loaded only when a pattern needs it.  A run is its first character shifted
;; left, with its value in the low bits; it lasts until the next run.

;;; Code:

${table('nl-jsregexp-tables-categories', categories, 'General_Category names by number.')}
${table('nl-jsregexp-tables-category-runs', runs(gc, 5), 'Runs of General_Category, shifted by 5.')}
${table('nl-jsregexp-tables-scripts',
  scripts.map(s => `(${s.names.map(n => JSON.stringify(n)).join(' ')})`),
  'The names of each Script value by number.')}
${table('nl-jsregexp-tables-script-runs', runs(sc, 8), 'Runs of Script, shifted by 8.')}
${table('nl-jsregexp-tables-extension-sets', sets.map(s => `[${s.join(' ')}]`),
  'The sets of scripts that Script_Extensions values are.')}
${table('nl-jsregexp-tables-extension-runs', runs(scxId, 10),
  'Runs of Script_Extensions, as numbers of sets, shifted by 10.')}
(defconst nl-jsregexp-tables-emoji
  '(
${lines(emoji)})
  "The emoji properties: (NAMES . RANGES).")
(provide 'nl-jsregexp-tables)
;;; nl-jsregexp-tables.el ends here
`);
