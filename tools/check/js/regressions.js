// delegation, array properties, strict arguments and unicode names
(() => {
function* inner(){ try { const a = yield 1; console.log('got', a); const b = yield 2; return 'ret' + b; } finally { console.log('fin'); } }
function* outer(){ const r = yield* inner(); console.log(r); const s = yield* [7,8]; console.log(s); return 9 }
let g = outer(); console.log(g.next(), g.next('A'), g.next('B'), g.next(), g.next(), g.next());
g = outer(); g.next(); console.log(g.return(3), g.next());
g = outer(); g.next(); try { g.throw(new Error('boom')) } catch (e) { console.log('caught', e.message) }
function* h(){ try { yield* {[Symbol.iterator](){ return {next(){ return {value: 1, done: false} } } }} } catch (e) { console.log(e.constructor.name) } }
g = h(); g.next(); g.throw(1);
async function* ai(){ yield 1; yield Promise.resolve(2); return 3 }
async function* ao(){ const r = yield* ai(); yield r; const q = yield* [Promise.resolve(4), 5]; yield q }
(async()=>{ for await (const v of ao()) console.log('v', v) })();
})();
{
var a = [1]; a.q = 2; a.q += 3; a['name'] = 'n'; console.log(a.q, a.name, a.length, Object.keys(a));
Array.prototype.myproperty = 42; console.log([].myproperty, Array().myproperty);
var m = 'abc'.split(''); m.total = 3; console.log(m.total);
}
class C { m() { return arguments.length } *g() { return arguments[0] } static s() { const a = arguments; return a.length } }
console.log(new C().m(1,2), C.s(1));
{ const π = 3, café = 2, ñ_1 = 1, 変数 = 4, Δx = 5; console.log(π + café + ñ_1 + 変数 + Δx); }
