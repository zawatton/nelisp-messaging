// event emitter
class Emitter { #h = new Map();
  on(e, f) { (this.#h.get(e) ?? this.#h.set(e, []).get(e)).push(f); return () => this.off(e, f); }
  once(e, f) { const off = this.on(e, (...a) => { off(); f(...a); }); }
  off(e, f) { const l = this.#h.get(e); if (l) this.#h.set(e, l.filter(g => g !== f)); }
  emit(e, ...a) { for (const f of this.#h.get(e) || []) f.apply(this, a); return this; } }
class Game extends Emitter { constructor() { super(); this.hp = 10; this.log = [];
    this.on('hit', d => { this.hp -= d; this.log.push(`hit ${d} -> ${this.hp}`); if (this.hp <= 0) this.emit('dead'); });
    this.once('dead', () => this.log.push('dead')); } }
const g = new Game(); const off = g.on('hit', function () { this.log.push('flash ' + this.hp); });
g.emit('hit', 3); off(); g.emit('hit', 4).emit('hit', 5).emit('hit', 1);
console.log(g.log.join('; '), g instanceof Emitter, Object.getPrototypeOf(Game) === Emitter);
