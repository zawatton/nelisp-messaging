// rle save
const encode = s => { let out = []; for (let i = 0; i < s.length;) { let j = i; while (s[j] === s[i]) j++; out.push(j - i, s[i]); i = j; } return out; };
const decode = a => { let s = ''; for (let i = 0; i < a.length; i += 2) s += a[i + 1].repeat(a[i]); return s; };
const level = 'wwwwwwgggggggggwwggssssssggwwwwwwwwwwwwwwww';
const code = encode(level);
console.log(code.join(''), decode(code) === level);
const save = {name: 'slot "1"\n', level: code, at: {x: 1.5, y: -0}, flags: [true, false, null], skip: undefined, fn: () => 1, when: new Date(Date.UTC(2026, 2, 3, 4, 5, 6))};
const text = JSON.stringify(save);
console.log(text);
const back = JSON.parse(text, (k, v) => k === 'when' ? new Date(v).getTime() : v);
console.log(back.when, back.name, JSON.stringify(back.at, null, 2));
