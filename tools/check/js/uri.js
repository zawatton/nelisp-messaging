// URI functions, Symbol.species and iterator methods that cannot be called
const samples = ['a b&c=d/e?f#g', 'é€😀', "-_.!~*'()", ';,/?:@&=+$', ''];
for (const s of samples) console.log(encodeURIComponent(s), encodeURI(s), decodeURIComponent(encodeURIComponent(s)) === s);
console.log(decodeURI('%41%23%2F%C3%A9'), decodeURIComponent('%41%23%2F%C3%A9'), encodeURIComponent(123), decodeURI(undefined));
for (const bad of ['%', '%G1', '%C3', '%C0%AF', '%ED%A0%80', '%80']) { try { decodeURIComponent(bad); console.log('no', bad) } catch (e) { console.log(e.name) } }
try { encodeURIComponent('\uD800') } catch (e) { console.log(e.name) }
const TA = Object.getPrototypeOf(Uint8Array);
for (const C of [Array, Map, Set, Promise, ArrayBuffer, RegExp, TA]) { const d = Object.getOwnPropertyDescriptor(C, Symbol.species); console.log(C[Symbol.species] === C, d.get.name, d.set, d.enumerable, d.configurable); }
(async () => {
  for (const v of [true, 1, 'x', {}]) {
    async function* g() { yield* {[Symbol.asyncIterator]: v, [Symbol.iterator]() { throw new Error('sync used') }} }
    try { await g().next() } catch (e) { console.log(e.constructor.name) }
    try { for await (const x of {[Symbol.asyncIterator]: v}) x } catch (e) { console.log(e.constructor.name) }
  }
  async function* h() { yield* {[Symbol.asyncIterator]: null, [Symbol.iterator]: Array.prototype[Symbol.iterator], length: 1, 0: 'sync'} }
  console.log((await h().next()).value);
})();
