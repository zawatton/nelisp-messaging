const log = (...a) => console.log(...a);
setTimeout(() => log("t2"), 20);
setTimeout(() => log("t1"), 5);
let n = 0;
const id = setInterval(() => { log("tick", ++n); if (n === 3) clearInterval(id); }, 30);
async function f(a) { const v = await a; return v * 2; }
f(Promise.resolve(21)).then((v) => log("async", v));
async function* ag() { yield 1; await 0; yield 2; }
(async () => { let s = 0; const it = ag(); let r; while (!(r = await it.next()).done) s += r.value; log("ag", s); })();
Promise.all([1, Promise.resolve(2)]).then((v) => log("all", v));
Promise.allSettled([Promise.reject(new Error("no"))]).then((v) => log(v[0].status, v[0].reason.message));
Promise.race([new Promise((r) => setTimeout(r, 50, "slow")), Promise.resolve("fast")]).then(log);
queueMicrotask(() => log("micro"));
(async () => { try { await Promise.reject(new TypeError("x")); } catch (e) { log("caught", e.message); } finally { log("done"); } })();
log("sync");
