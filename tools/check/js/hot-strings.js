// hot strings
let log = '';
for (let i = 0; i < 2000; i++) log += i % 100 === 99 ? '\n' : (i % 10 ? '-' : '|');
const lines = log.split('\n');
console.log(log.length, lines.length, lines[0].slice(0, 30), log.charCodeAt(1999), log.indexOf('|', 1), log.lastIndexOf('|'));
function hud(frame) { let s = `frame ${frame}`; s += ' hp ' + (100 - frame % 37); s += frame % 2 ? ' ▲' : ' ▼'; return s; }
let all = ''; for (let f = 0; f < 300; f++) { all += hud(f); if (all.length > 900) all = all.slice(-100); }
console.log(all.slice(-60), all.length);
