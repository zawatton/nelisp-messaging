// Symbols that are not registered can be weak keys
const a = Symbol('a'), w = new WeakMap([[a, 1]]), s = new WeakSet([a, Symbol.iterator]);
console.log(w.get(a), w.has(a), s.has(a), s.has(Symbol.iterator), w.has(Symbol('a')), w.delete(a), w.has(a));
for (const k of [Symbol.for('r'), 'x', 1, null]) { try { new WeakSet([k]); console.log('held') } catch (e) { console.log(e.name) } }
