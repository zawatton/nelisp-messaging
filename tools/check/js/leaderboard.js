// leaderboard
let seed = 42; const rand = (n) => { seed = (seed * 16807) % 2147483647; return seed % n; };
const names = ['ada', 'bob', 'cy', 'dee', 'eve', 'fin'];
const runs = Array.from({length: 30}, (_, i) => ({id: i, name: names[rand(6)], score: rand(5000), time: 30 + rand(90)}));
const best = new Map();
for (const r of runs) if (!best.has(r.name) || best.get(r.name).score < r.score) best.set(r.name, r);
const table = [...best.values()].sort((a, b) => b.score - a.score || a.time - b.time);
table.forEach(({name, score, time}, i) => console.log(`${i + 1}. ${name.toUpperCase().padEnd(5, '.')}${String(score).padStart(6)} ${Math.floor(time / 60)}:${String(time % 60).padStart(2, '0')}`));
console.log(runs.findIndex(r => r.score > 4000), runs.findLast(r => r.name === 'ada')?.id ?? 'none');
