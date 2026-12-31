// %TypedArray%, its methods, labels and regexp literals
const TA = Object.getPrototypeOf(Int8Array);
console.log(TA.name, TA.prototype === Object.getPrototypeOf(Int8Array.prototype), Int8Array.hasOwnProperty('from'), typeof TA.prototype.at);
const a = Int16Array.from([3, 1, 2], x => x * 10);
console.log(a.join(), a.toSorted().join(), a.toReversed().join(), a.with(-1, 7).join(), a.join(), a.at(-1));
console.log(Uint8Array.of(300, 2).join(), Float64Array.from({length: 3}, (_, i) => i / 2).join(), new Int32Array([1,2,3,4,5]).copyWithin(0, 3).join());
console.log(new Int8Array([1]).constructor.name, TA.from.call(Uint8Array, [9]).join());
for (const f of [() => new TA(), () => a.with(3, 1), () => a.toSorted(1)]) { try { f(); console.log('no') } catch (e) { console.log(e.constructor.name) } }
