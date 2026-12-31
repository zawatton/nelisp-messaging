// Date setters, their argument conversions, and the text forms (universal time)
const d = new Date(Date.UTC(2024, 1, 29, 13, 45, 30, 250));
console.log(d.setUTCMonth(12), d.toISOString(), d.setUTCFullYear(50), d.getUTCFullYear(), d.toISOString());
d.setUTCFullYear(2024, 0, 31); d.setUTCMonth(1, 1); d.setUTCDate(0); console.log(d.toISOString());
d.setUTCHours(25, 61, 61, 1001); console.log(d.toISOString(), d.setUTCSeconds(-1), d.toISOString());
const log = []; const v = n => ({ valueOf() { log.push(n); return n } });
d.setUTCHours(v(1), v(2), v(3), v(4)); console.log(log.join(), d.toISOString());
const bad = new Date(NaN); log.length = 0; console.log(bad.setUTCMonth(v(1)), log.join(), bad.getTime(), bad.setUTCFullYear(2000), bad.toISOString());
console.log(new Date(0).setUTCDate(), new Date(0).setTime(8.64e15 + 1), new Date(99, 0).getFullYear(), Date.UTC(70), new Date(0).getYear(), new Date(0).toUTCString());
const x = new Date(0); x.setYear(5); console.log(x.getFullYear(), new Date(NaN).toUTCString(), new Date(NaN).toDateString(), String(new Date(NaN)));
console.log(new Date(NaN).toJSON(), Date.prototype.toJSON.call({ valueOf: () => 1, toISOString: () => 'own' }), Date.prototype.toGMTString === Date.prototype.toUTCString);
console.log(['setFullYear', 'setMonth', 'setDate', 'setHours', 'setMinutes', 'setSeconds', 'setMilliseconds'].map(n => Date.prototype[n].length).join());
const p = Date.prototype[Symbol.toPrimitive]; console.log(p.name, p.length, p.call(new Date(5), 'number'), typeof p.call(new Date(5), 'default'));
try { p.call(new Date(5), 'x') } catch (e) { console.log(e.name) }
