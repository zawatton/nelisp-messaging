// state machine
const anims = { idle: {frames: 4, next: {run: 'run', jump: 'jump'}}, run: {frames: 6, next: {stop: 'idle', jump: 'jump'}}, jump: {frames: 3, once: true, next: {land: 'idle'}} };
function* animate(name) { for (let i = 0; ; i++) { const cmd = yield `${name}${i % anims[name].frames}`; const to = anims[name].next[cmd]; if (to) return to; if (anims[name].once && i >= anims[name].frames - 1) return 'idle'; } }
const commands = [null, null, 'run', null, null, 'jump', null, null, null, null, 'stop', 'run', 'stop', 'fly', null];
let state = 'idle', it = animate(state); it.next(); const seen = [];
for (const c of commands) { let r = it.next(c); if (r.done) { state = r.value; it = animate(state); r = it.next(); } seen.push(r.value); }
console.log(seen.join(' '), state);
