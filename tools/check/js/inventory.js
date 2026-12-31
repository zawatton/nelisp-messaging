// inventory
const catalog = Object.freeze({sword: {w: 5, price: 120, tag: 'weapon'}, potion: {w: 0.5, price: 25, tag: 'use'}, shield: {w: 8, price: 90, tag: 'armor'}, arrow: {w: 0.1, price: 1, tag: 'weapon'}});
class Bag { constructor(max) { this.max = max; this.items = new Map(); }
  get weight() { let s = 0; for (const [k, n] of this.items) s += catalog[k].w * n; return s; }
  add(k, n = 1) { if (!(k in catalog)) throw new Error(`no item ${k}`); if (this.weight + catalog[k].w * n > this.max) return false; this.items.set(k, (this.items.get(k) || 0) + n); return true; } }
const bag = new Bag(20);
for (const [k, n] of [['sword'], ['potion', 4], ['shield'], ['shield'], ['arrow', 30], ['gem']]) {
  try { console.log(k, bag.add(k, n), bag.weight.toFixed(1)); } catch (e) { console.log(e.message); }
}
const byTag = [...bag.items.keys()].reduce((acc, k) => { (acc[catalog[k].tag] ||= []).push(k); return acc; }, {});
console.log(JSON.stringify(byTag), Object.entries(catalog).filter(([, v]) => v.price > 50).map(([k]) => k).join());
