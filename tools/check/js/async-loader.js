// async loader
const delay = (ms, v) => new Promise(res => setTimeout(() => res(v), ms));
const assets = {hero: 30, map: 10, music: 50, broken: 20};
async function load(name) { await delay(assets[name]); if (name === 'broken') throw new Error(`cannot load ${name}`); console.log('loaded', name); return {name, size: name.length * 100}; }
(async () => {
  const results = await Promise.allSettled(Object.keys(assets).map(load));
  for (const r of results) console.log(r.status, r.value?.name ?? r.reason.message);
  const first = await Promise.race([delay(30, 'slow'), delay(5, 'fast')]);
  console.log(first, await Promise.any([Promise.reject(1), delay(1, 'any')]));
  for await (const a of [load('map'), load('hero')]) console.log('got', a.size);
  try { await Promise.all([load('broken'), load('map')]); } catch (e) { console.log('caught', e.message); }
})();
console.log('loading...');
