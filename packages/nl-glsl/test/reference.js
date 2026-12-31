// Reference values for nl-glsl: pure mathematics in single precision.
// node reference.js > expected.eld
// Every case is a fragment shader over the uniforms a, b and c (vec4) whose
// gl_FragColor must be within TOL * max(1, |expected|) of the value here,
// on seeded inputs.  No code of nl-glsl is involved.
'use strict';
const F = Math.fround;
let seed = 12345;
function rnd() { // Park-Miller
  seed = (seed * 48271) % 2147483647;
  return seed / 2147483647;
}
function range(lo, hi) { return F(lo + (hi - lo) * rnd()); }

const add = (x, y) => F(x + y), sub = (x, y) => F(x - y);
const mul = (x, y) => F(x * y), div = (x, y) => F(x / y);
const fn = f => (...v) => F(f(...v));
const sin = fn(Math.sin), cos = fn(Math.cos), sqrt = fn(Math.sqrt), abs = Math.abs;
const exp = fn(Math.exp), log = fn(Math.log), pow = fn(Math.pow), floor = Math.floor;
const min = (x, y) => (y < x ? y : x), max = (x, y) => (x < y ? y : x);
const clamp = (x, lo, hi) => min(max(x, lo), hi);
const mix = (x, y, t) => add(mul(x, sub(1, t)), mul(y, t));
const step = (e, x) => (x < e ? 0 : 1);
const smooth = (e0, e1, x) => {
  const t = clamp(div(sub(x, e0), sub(e1, e0)), 0, 1);
  return mul(mul(t, t), sub(3, mul(2, t)));
};
const mod = (x, y) => sub(x, mul(y, floor(div(x, y))));
const dot = (u, v) => u.reduce((s, x, i) => add(s, mul(x, v[i])), 0);
const len = v => sqrt(dot(v, v));
const vadd = (u, v) => u.map((x, i) => add(x, v[i]));
const vsub = (u, v) => u.map((x, i) => sub(x, v[i]));
const vmul = (u, v) => u.map((x, i) => mul(x, v[i]));
const scale = (u, k) => u.map(x => mul(x, k));
const normalize = v => { const l = len(v); return v.map(x => div(x, l)); };
const reflect = (i, n) => vsub(i, scale(n, mul(2, dot(n, i))));
const refract = (i, n, eta) => {
  const d = dot(n, i);
  const k = sub(1, mul(mul(eta, eta), sub(1, mul(d, d))));
  if (k < 0) return i.map(() => 0);
  return vsub(scale(i, eta), scale(n, add(mul(eta, d), sqrt(k))));
};
const cross = (u, v) => [sub(mul(u[1], v[2]), mul(v[1], u[2])),
  sub(mul(u[2], v[0]), mul(v[2], u[0])), sub(mul(u[0], v[1]), mul(v[0], u[1]))];
const bools = v => v.map(x => (x ? 1 : 0));
const four = v => { const r = v.slice(0, 4); while (r.length < 4) r.push(0); return r; };

const cases = [];
// body: GLSL statements of main; ref: (a, b, c) -> 4 numbers;
// ranges: [[lo, hi] for a, for b, for c].
function test(name, body, ref, opt = {}) {
  const ranges = opt.ranges || [[-4, 4], [-4, 4], [-4, 4]];
  const inputs = [];
  for (let n = 0; n < (opt.n || 10); n++) {
    let abc = ranges.map(([lo, hi]) => [0, 1, 2, 3].map(() => range(lo, hi)));
    if (opt.fix) abc = opt.fix(abc, n);
    const out = four(ref(...abc));
    if (out.some(x => x !== null && !Number.isFinite(x))) throw new Error(name + ' not finite ' + out);
    inputs.push([abc.flat(), out]);
  }
  cases.push({ name, decls: opt.decls || '', body, inputs, tol: opt.tol || 1e-5 });
}
const expr = (name, e, ref, opt) => test(name, `gl_FragColor = ${e};`, ref, opt);
const map1 = f => a => a.map(x => f(x));
const map2 = f => (a, b) => a.map((x, i) => f(x, b[i]));
const pos = { ranges: [[0.1, 4], [-3, 3], [-3, 3]] };
const unit = { ranges: [[-0.95, 0.95], [-4, 4], [-4, 4]] };

// Built-in functions.
expr('radians', 'radians(a)', map1(x => mul(x, F(Math.PI / 180))));
expr('degrees', 'degrees(a)', map1(x => mul(x, F(180 / Math.PI))), { tol: 1e-4 });
expr('sin', 'sin(a)', map1(sin));
expr('cos', 'cos(a)', map1(cos));
expr('tan', 'tan(a)', map1(fn(Math.tan)), { ranges: [[-1.2, 1.2], [0, 1], [0, 1]] });
expr('asin', 'asin(a)', map1(fn(Math.asin)), unit);
expr('acos', 'acos(a)', map1(fn(Math.acos)), unit);
expr('atan1', 'atan(a)', map1(fn(Math.atan)));
expr('atan2', 'atan(a, b)', map2(fn(Math.atan2)));
expr('pow', 'pow(a, b)', map2(pow), pos);
expr('exp', 'exp(a)', map1(exp));
expr('log', 'log(a)', map1(log), pos);
expr('exp2', 'exp2(a)', map1(x => pow(2, x)));
expr('log2', 'log2(a)', map1(fn(Math.log2)), pos);
expr('sqrt', 'sqrt(a)', map1(sqrt), pos);
expr('inversesqrt', 'inversesqrt(a)', map1(x => div(1, sqrt(x))), pos);
expr('abs', 'abs(a)', map1(abs));
expr('sign', 'sign(a)', map1(Math.sign));
expr('floor', 'floor(a)', map1(floor));
expr('ceil', 'ceil(a)', map1(Math.ceil));
expr('fract', 'fract(a)', map1(x => sub(x, floor(x))));
expr('mod-float', 'mod(a, b.x)', (a, b) => a.map(x => mod(x, b[0])), { ranges: [[-9, 9], [0.7, 3], [0, 1]] });
expr('mod-vec', 'mod(a, b)', map2(mod), { ranges: [[-9, 9], [0.7, 3], [0, 1]] });
expr('min', 'min(a, b)', map2(min));
expr('min-scalar', 'min(a, b.x)', (a, b) => a.map(x => min(x, b[0])));
expr('max', 'max(a, b)', map2(max));
expr('max-scalar', 'max(a, b.y)', (a, b) => a.map(x => max(x, b[1])));
expr('clamp', 'clamp(a, -1.0, 1.5)', map1(x => clamp(x, -1, 1.5)));
expr('clamp-vec', 'clamp(a, b, c)', (a, b, c) => a.map((x, i) => clamp(x, b[i], c[i])), { ranges: [[-4, 4], [-3, -1], [1, 3]] });
expr('mix', 'mix(a, b, c)', (a, b, c) => a.map((x, i) => mix(x, b[i], c[i])), { ranges: [[-4, 4], [-4, 4], [0, 1]] });
expr('mix-scalar', 'mix(a, b, c.x)', (a, b, c) => a.map((x, i) => mix(x, b[i], c[0])), { ranges: [[-4, 4], [-4, 4], [0, 1]] });
expr('step', 'step(a, b)', map2(step));
expr('step-scalar', 'step(a.x, b)', (a, b) => b.map(x => step(a[0], x)));
expr('smoothstep', 'smoothstep(a, b, c)', (a, b, c) => a.map((x, i) => smooth(x, b[i], c[i])), { ranges: [[-3, -1], [1, 3], [-4, 4]] });
expr('smoothstep-scalar', 'smoothstep(a.x, b.x, c)', (a, b, c) => c.map(x => smooth(a[0], b[0], x)), { ranges: [[-3, -1], [1, 3], [-4, 4]] });
expr('length', 'vec4(length(a.x), length(a.xy), length(a.xyz), length(a))', a => [abs(a[0]), len(a.slice(0, 2)), len(a.slice(0, 3)), len(a)]);
expr('distance', 'vec4(distance(a.x, b.x), distance(a.xy, b.xy), distance(a.xyz, b.xyz), distance(a, b))', (a, b) => [1, 2, 3, 4].map(n => len(vsub(a.slice(0, n), b.slice(0, n)))));
expr('dot', 'vec4(dot(a.x, b.x), dot(a.xy, b.xy), dot(a.xyz, b.xyz), dot(a, b))', (a, b) => [1, 2, 3, 4].map(n => dot(a.slice(0, n), b.slice(0, n))));
expr('cross', 'vec4(cross(a.xyz, b.xyz), 1.0)', (a, b) => [...cross(a.slice(0, 3), b.slice(0, 3)), 1]);
expr('normalize', 'normalize(a)', a => normalize(a));
expr('faceforward', 'faceforward(a, b, c)', (a, b, c) => (dot(c, b) < 0 ? a : a.map(x => -x)));
expr('reflect', 'reflect(a, normalize(b))', (a, b) => reflect(a, normalize(b)), { tol: 5e-5 });
expr('refract', 'refract(normalize(a), normalize(b), c.x)', (a, b, c) => refract(normalize(a), normalize(b), c[0]), { ranges: [[-4, 4], [-4, 4], [0.3, 1.6]], tol: 5e-5 });
expr('matrixCompMult', 'vec4(matrixCompMult(mat2(a), mat2(b)))', map2(mul));
for (const [name, f] of [['lessThan', (x, y) => x < y], ['lessThanEqual', (x, y) => x <= y],
  ['greaterThan', (x, y) => x > y], ['greaterThanEqual', (x, y) => x >= y],
  ['equal', (x, y) => x === y], ['notEqual', (x, y) => x !== y]]) {
  expr(name, `vec4(${name}(floor(a), floor(b)))`, (a, b) => bools(a.map((x, i) => f(floor(x), floor(b[i])))), { ranges: [[-2, 2], [-2, 2], [0, 1]] });
}
expr('any-all-not', 'vec4(any(lessThan(a, b)), all(lessThan(a, b)), not(lessThan(a.xy, b.xy)))', (a, b) => {
  const l = a.map((x, i) => x < b[i]);
  return bools([l.some(x => x), l.every(x => x), !l[0], !l[1]]);
});
// Hooks: the test supplies samplers and derivatives with these definitions.
const smp = (u, s, t, lod) => [s, t, add(u, mul(lod, 0.25)), mul(s, t)];
const S = 'uniform sampler2D s; uniform samplerCube k;';
expr('texture2D', 'texture2D(s, a.xy)', a => smp(3, a[0], a[1], 0), { decls: S });
expr('texture2D-bias', 'texture2D(s, a.xy, b.x)', (a, b) => smp(3, a[0], a[1], b[0]), { decls: S });
expr('texture2DProj3', 'texture2DProj(s, a.xyz)', a => smp(3, div(a[0], a[2]), div(a[1], a[2]), 0), { decls: S, ...pos, ranges: [[1, 4], [1, 4], [1, 4]] });
expr('texture2DProj4', 'texture2DProj(s, a)', a => smp(3, div(a[0], a[3]), div(a[1], a[3]), 0), { decls: S, ranges: [[1, 4], [1, 4], [1, 4]] });
expr('textureCube', 'textureCube(k, a.xyz, b.x)', (a, b) => [a[0], a[1], a[2], b[0]], { decls: S });
const GD = '';
expr('dFdx', 'dFdx(a)', a => a.map(x => mul(x, 2)), { decls: GD });
expr('dFdy', 'dFdy(a)', a => a.map(x => mul(x, -3)));
expr('fwidth', 'fwidth(a)', a => a.map(x => add(abs(mul(x, 2)), abs(mul(x, -3)))));

// Operators and matrices.
const m2v = (m, v) => [add(mul(m[0], v[0]), mul(m[2], v[1])), add(mul(m[1], v[0]), mul(m[3], v[1]))];
const mm = (p, q, n) => { const r = [];
  for (let j = 0; j < n; j++) for (let i = 0; i < n; i++) {
    let s = 0; for (let k = 0; k < n; k++) s = add(s, mul(p[k * n + i], q[j * n + k])); r.push(s); }
  return r; };
const mv = (m, v) => v.map((_, i) => v.reduce((s, x, k) => add(s, mul(m[k * v.length + i], x)), 0));
const vm = (v, m) => v.map((_, j) => v.reduce((s, x, k) => add(s, mul(x, m[j * v.length + k])), 0));

// Thirty small programs.
test('p01-series', 'float s = 0.0; for (int i = 1; i <= 12; i++) s += pow(a.x, float(i)) / float(i); gl_FragColor = vec4(s);',
  a => { let s = 0; for (let i = 1; i <= 12; i++) s = add(s, div(pow(a[0], i), i)); return [s, s, s, s]; }, { ranges: [[0.1, 0.9], [0, 1], [0, 1]] });
test('p02-mandelbrot', 'vec2 z = vec2(0.0); int n = 0; for (int i = 0; i < 20; i++) { if (dot(z, z) > 4.0) break; z = vec2(z.x*z.x - z.y*z.y, 2.0*z.x*z.y) + a.xy; n++; } gl_FragColor = vec4(float(n));',
  a => { let x = 0, y = 0, n = 0; for (let i = 0; i < 20; i++) { if (add(mul(x, x), mul(y, y)) > 4) break; [x, y] = [add(sub(mul(x, x), mul(y, y)), a[0]), add(mul(mul(2, x), y), a[1])]; n++; } return [n, n, n, n]; }, { ranges: [[-2, 1], [0, 1], [0, 1]], n: 24 });
test('p03-mat4', 'mat4 m = mat4(a, b, c, a + b); vec4 v = m * c; vec4 w = c * m; gl_FragColor = v + w;',
  (a, b, c) => { const m = [...a, ...b, ...c, ...vadd(a, b)]; return vadd(mv(m, c), vm(c, m)); });
test('p04-matmul', 'mat3 m = mat3(a.xyz, b.xyz, c.xyz); mat3 n = m * m; n *= 0.5; gl_FragColor = vec4(n[0] + n[1] + n[2], n[2][1]);',
  (a, b, c) => { const m = [...a.slice(0, 3), ...b.slice(0, 3), ...c.slice(0, 3)]; const n = mm(m, m, 3).map(x => mul(x, 0.5));
    return [add(add(n[0], n[3]), n[6]), add(add(n[1], n[4]), n[7]), add(add(n[2], n[5]), n[8]), n[7]]; });
test('p05-sort', 'float v[4]; v[0] = a.x; v[1] = a.y; v[2] = a.z; v[3] = a.w; for (int i = 0; i < 4; i++) for (int j = 0; j < 3; j++) if (v[j] > v[j+1]) { float t = v[j]; v[j] = v[j+1]; v[j+1] = t; } gl_FragColor = vec4(v[0], v[1], v[2], v[3]);',
  a => a.slice().sort((x, y) => x - y), { n: 30 });
test('p06-struct', 'Ray r = Ray(a.xyz, normalize(b.xyz)); float t = hit(r, c.xyz, 3.0); gl_FragColor = vec4(at(r, t), t);',
  (a, b, c) => { const o = a.slice(0, 3), d = normalize(b.slice(0, 3)), oc = vsub(o, c.slice(0, 3)), bb = dot(oc, d), cc = sub(dot(oc, oc), 9), h = sub(mul(bb, bb), cc);
    const t = h < 0 ? -1 : sub(-bb, sqrt(h)); return [...vadd(o, scale(d, t)), t]; },
  { decls: 'struct Ray { vec3 o; vec3 d; }; float hit(Ray r, vec3 p, float rad) { vec3 oc = r.o - p; float b = dot(oc, r.d); float h = b*b - (dot(oc, oc) - rad*rad); if (h < 0.0) return -1.0; return -b - sqrt(h); } vec3 at(Ray r, float t) { return r.o + r.d*t; }', tol: 1e-4 });
test('p07-inout', 'float x = a.x, y = a.y; order(x, y); vec2 v = a.zw; order(v.x, v.y); float s; float d; sumdiff(x, v.y, s, d); gl_FragColor = vec4(x, y, s, d);',
  a => { const x = min(a[0], a[1]), y = max(a[0], a[1]), hi = max(a[2], a[3]); return [x, y, add(x, hi), sub(x, hi)]; },
  { decls: 'void order(inout float p, inout float q) { if (p > q) { float t = p; p = q; q = t; } } void sumdiff(float p, float q, out float s, out float d) { s = p + q; d = p - q; }' });
test('p08-early-return', 'gl_FragColor = vec4(band(a.x), band(a.y), band(a.z), band(a.w));',
  a => a.map(x => (x < -2 ? 1 : x < 0 ? mul(x, x) : x < 2 ? add(x, 10) : 4)),
  { decls: 'float band(float x) { if (x < -2.0) return 1.0; if (x < 0.0) { return x*x; } else if (x < 2.0) return x + 10.0; return 4.0; }', n: 20 });
test('p09-continue', 'float s = 0.0; int count = 0; for (int i = 0; i < 16; i++) { if (i > int(a.x)) break; if (i == int(a.y) || i == 3) continue; s += float(i) * b.x; count++; } gl_FragColor = vec4(s, float(count), 0.0, 1.0);',
  (a, b) => { let s = 0, n = 0; for (let i = 0; i < 16; i++) { if (i > Math.trunc(a[0])) break; if (i === Math.trunc(a[1]) || i === 3) continue; s = add(s, mul(i, b[0])); n++; } return [s, n, 0, 1]; }, { ranges: [[0, 18], [-3, 3], [0, 1]], n: 24 });
test('p10-ternary', 'float m = a.x > a.y ? (a.x > a.z ? a.x : a.z) : (a.y > a.z ? a.y : a.z); float n = a.x < a.y ? a.x : a.y; gl_FragColor = vec4(m, n, m > 0.0 && n > 0.0 ? 1.0 : 0.0, m < 0.0 || n > 1.0 ? 1.0 : 0.0);',
  a => { const m = max(max(a[0], a[1]), a[2]), n = min(a[0], a[1]); return [m, n, m > 0 && n > 0 ? 1 : 0, m < 0 || n > 1 ? 1 : 0]; }, { n: 24 });
test('p11-while', 'float x = a.x; int n = 0; while (x > 1.0) { x *= 0.5; n++; } float y = a.y; do { y += 1.0; } while (y < 5.0); gl_FragColor = vec4(x, float(n), y, 0.0);',
  a => { let x = a[0], n = 0; while (x > 1) { x = mul(x, 0.5); n++; } let y = a[1]; do { y = add(y, 1); } while (y < 5); return [x, n, y, 0]; }, { ranges: [[0, 300], [-3, 9], [0, 1]], n: 24 });
test('p12-int', 'int p = int(a.x); int q = int(b.x); int d = p / q; int r = p - d * q; gl_FragColor = vec4(float(d), float(r), float(p * q - 7), float(-p + q++ + ++q));',
  (a, b) => { const p = Math.trunc(a[0]), q = Math.trunc(b[0]), d = Math.trunc(p / q); return [d, p - d * q, p * q - 7, -p + q + (q + 2)]; }, { ranges: [[-50, 50], [1, 9], [0, 1]], n: 24 });
test('p13-bezier', 'float t = c.x; vec2 p = mix(mix(a.xy, a.zw, t), mix(a.zw, b.xy, t), t); vec2 q = a.xy*(1.0-t)*(1.0-t) + 2.0*a.zw*t*(1.0-t) + b.xy*t*t; gl_FragColor = vec4(p, q);',
  (a, b, c) => { const t = c[0], u = sub(1, t); const p0 = a.slice(0, 2), p1 = a.slice(2, 4), p2 = b.slice(0, 2);
    const p = [0, 1].map(i => mix(mix(p0[i], p1[i], t), mix(p1[i], p2[i], t), t));
    const q = [0, 1].map(i => add(add(mul(mul(p0[i], u), u), mul(mul(mul(2, p1[i]), t), u)), mul(mul(p2[i], t), t))); return [...p, ...q]; }, { ranges: [[-4, 4], [-4, 4], [0, 1]] });
test('p14-lambert', 'vec3 n = normalize(a.xyz); vec3 l = normalize(b.xyz); float d = max(dot(n, l), 0.0); vec3 h = normalize(l + vec3(0.0, 0.0, 1.0)); float s = d > 0.0 ? pow(max(dot(n, h), 0.0), 8.0) : 0.0; gl_FragColor = vec4(c.xyz * d + vec3(s), 1.0);',
  (a, b, c) => { const n = normalize(a.slice(0, 3)), l = normalize(b.slice(0, 3)), d = max(dot(n, l), 0), h = normalize(vadd(l, [0, 0, 1])); const s = d > 0 ? pow(max(dot(n, h), 0), 8) : 0; return [...c.slice(0, 3).map(x => add(mul(x, d), s)), 1]; }, { ranges: [[-1, 1], [-1, 1], [0, 1]], tol: 5e-5 });
test('p15-hsv', 'vec3 k = abs(fract(a.x + vec3(0.0, 2.0/3.0, 1.0/3.0)) * 6.0 - 3.0); vec3 rgb = a.z * mix(vec3(1.0), clamp(k - 1.0, 0.0, 1.0), a.y); gl_FragColor = vec4(rgb, 1.0);',
  a => { const k = [0, F(2 / 3), F(1 / 3)].map(o => { const t = add(a[0], o); return abs(sub(mul(sub(t, floor(t)), 6), 3)); }); return [...k.map(x => mul(a[2], mix(1, clamp(sub(x, 1), 0, 1), a[1]))), 1]; }, { ranges: [[0, 1], [0, 1], [0, 1]], tol: 3e-5 });
test('p16-horner', 'float c0[5]; c0[0] = a.x; c0[1] = a.y; c0[2] = a.z; c0[3] = a.w; c0[4] = b.x; float r = 0.0; for (int i = 4; i >= 0; --i) r = r * c.x + c0[i]; gl_FragColor = vec4(r);',
  (a, b, c) => { const k = [...a, b[0]]; let r = 0; for (let i = 4; i >= 0; --i) r = add(mul(r, c[0]), k[i]); return [r, r, r, r]; }, { ranges: [[-2, 2], [-2, 2], [-1.5, 1.5]] });
test('p17-dynamic-vector', 'vec4 v = a; int i = int(b.x); int j = int(b.y); float t = v[i]; v[i] = v[j]; v[j] = t; v[int(b.z)] *= 2.0; gl_FragColor = v;',
  (a, b) => { const v = a.slice(), i = Math.trunc(b[0]), j = Math.trunc(b[1]); const t = v[i]; v[i] = v[j]; v[j] = t; const k = Math.trunc(b[2]); v[k] = mul(v[k], 2); return v; }, { ranges: [[-4, 4], [0, 3.99], [0, 1]], n: 24 });
test('p18-matrix-index', 'mat3 m = mat3(1.0); int k = int(b.x); m[k] = a.xyz; m[1][k] += 5.0; vec3 v = m[k] + m[1]; gl_FragColor = vec4(v, m[k][k]);',
  (a, b) => { const k = Math.trunc(b[0]); const m = [1, 0, 0, 0, 1, 0, 0, 0, 1]; for (let i = 0; i < 3; i++) m[k * 3 + i] = a[i]; m[3 + k] = add(m[3 + k], 5); return [0, 1, 2].map(i => add(m[k * 3 + i], m[3 + i])).concat([m[k * 3 + k]]); }, { ranges: [[-4, 4], [0, 2.99], [0, 1]], n: 24 });
test('p19-swizzle-write', 'vec4 v = a; v.xy = v.yx; v.zw += b.xy; v.wzyx = v; v.rgb *= c.x; v.xyz = v.zxy; gl_FragColor = v;',
  (a, b, c) => { let v = [a[1], a[0], add(a[2], b[0]), add(a[3], b[1])]; v = [v[3], v[2], v[1], v[0]]; v = [mul(v[0], c[0]), mul(v[1], c[0]), mul(v[2], c[0]), v[3]]; return [v[2], v[0], v[1], v[3]]; });
test('p20-globals', 'push(a.x); push(a.y); push(a.z); gl_FragColor = vec4(total, float(calls), total / float(calls), limit);',
  a => { const t = add(add(add(0, a[0]), a[1]), a[2]); return [t, 3, div(t, 3), 2]; },
  { decls: 'const float limit = 2.0; float total = 0.0; int calls = 0; void push(float x) { total += x; calls++; }' });
test('p21-overload', 'gl_FragColor = vec4(sq(a.x), sq(a.yz), sq(sq(a.w)));',
  a => [mul(a[0], a[0]), mul(a[1], a[1]), mul(a[2], a[2]), mul(mul(a[3], a[3]), mul(a[3], a[3]))],
  { decls: 'float sq(float x) { return x*x; } vec2 sq(vec2 x) { return x*x; }' });
test('p22-compound', 'vec4 v = a; float x = b.x; v += x; v *= b; v -= c.x; v /= c.y; x += 1.0; x += x; gl_FragColor = v + x;',
  (a, b, c) => { const v = a.map((x, i) => div(sub(mul(add(x, b[0]), b[i]), c[0]), c[1])); const y = add(b[0], 1); return v.map(x => add(x, add(y, y))); }, { ranges: [[-4, 4], [-4, 4], [0.5, 3]] });
test('p23-struct-array', 'L l[3]; for (int i = 0; i < 3; i++) { l[i].color = a.xyz * float(i + 1); l[i].power = b.x + float(i); } vec3 acc = vec3(0.0); for (int i = 0; i < 3; i++) acc += shade(l[i]); L copy = l[2]; copy.power = 0.0; gl_FragColor = vec4(acc, l[2].power + copy.color.z);',
  (a, b) => { let acc = [0, 0, 0]; for (let i = 0; i < 3; i++) acc = vadd(acc, scale(scale(a.slice(0, 3), i + 1), add(b[0], i))); return [...acc, add(add(b[0], 2), mul(a[2], 3))]; },
  { decls: 'struct L { vec3 color; float power; }; vec3 shade(L l) { return l.color * l.power; }' });
test('p24-struct-equal', 'P p = P(floor(a.x), floor(a.y) > 0.0); P q = P(floor(b.x), floor(b.y) > 0.0); gl_FragColor = vec4(p == q, p != q, floor(a.xy) == floor(b.xy), mat2(floor(a)) == mat2(floor(a)));',
  (a, b) => { const e = floor(a[0]) === floor(b[0]) && (floor(a[1]) > 0) === (floor(b[1]) > 0); return bools([e, !e, floor(a[0]) === floor(b[0]) && floor(a[1]) === floor(b[1]), true]); },
  { decls: 'struct P { float x; bool up; };', ranges: [[-1, 1], [-1, 1], [0, 1]], n: 30 });
test('p25-nested-loops', 'float s = 0.0; for (int i = 0; i < 6; i++) { float row = 0.0; for (int j = 0; j < 6; j++) { if (j > i) break; if (j == 2) continue; row += a.x * float(j) + 1.0; } s = s * 0.5 + row; } gl_FragColor = vec4(s);',
  a => { let s = 0; for (let i = 0; i < 6; i++) { let r = 0; for (let j = 0; j < 6; j++) { if (j > i) break; if (j === 2) continue; r = add(r, add(mul(a[0], j), 1)); } s = add(mul(s, 0.5), r); } return [s, s, s, s]; });
test('p26-return-in-loop', 'gl_FragColor = vec4(find(a.x), find(a.y), find(a.z), find(a.w));',
  a => a.map(x => { for (let i = 0; i < 10; i++) if (mul(i, i) > x) return i; return -1; }),
  { decls: 'float find(float x) { for (int i = 0; i < 10; i++) { if (float(i*i) > x) return float(i); } return -1.0; }', ranges: [[-2, 99], [-2, 99], [0, 1]], n: 24 });
test('p27-constant-tables', 'const int N = 3; const vec3 w = vec3(0.25, 0.5, 0.25); float k[N]; k[0] = w.x; k[1] = w.y; k[2] = w.z; float s = 0.0; for (int i = 0; i < N; ++i) s += k[i] * a[i]; gl_FragColor = vec4(s, w[int(b.x)], float(N), dot(w, a.xyz));',
  (a, b) => { const w = [0.25, 0.5, 0.25]; const s = dot(w, a.slice(0, 3)); return [s, w[Math.trunc(b[0])], 3, s]; }, { ranges: [[-4, 4], [0, 2.99], [0, 1]] });
test('p28-rotation', 'float th = a.x; mat2 r = mat2(cos(th), sin(th), -sin(th), cos(th)); vec2 p = r * b.xy; vec2 q = p * r; gl_FragColor = vec4(p, q);',
  (a, b) => { const c = cos(a[0]), s = sin(a[0]), r = [c, s, -s, c]; const p = m2v(r, b); return [...p, ...vm(p, r)]; });
test('p29-comma-side-effects', 'float x = a.x; float y = (x += 1.0, x * 2.0); float z = x + (x = b.x); int i = 0; float v[3]; v[i++] = y; v[i++] = z; v[i] = float(i); gl_FragColor = vec4(v[0], v[1], v[2], x);',
  (a, b) => { const x = add(a[0], 1); return [mul(x, 2), add(x, b[0]), 2, b[0]]; });
test('p30-gamma', 'vec3 lin = pow(a.xyz, vec3(2.2)); float lum = dot(lin, vec3(0.2126, 0.7152, 0.0722)); vec3 m = mix(lin, vec3(lum), b.x); gl_FragColor = vec4(pow(m, vec3(1.0/2.2)), step(0.5, lum));',
  (a, b) => { const lin = a.slice(0, 3).map(x => pow(x, F(2.2))); const lum = dot(lin, [F(0.2126), F(0.7152), F(0.0722)]); const m = lin.map(x => mix(x, lum, b[0])); return [...m.map(x => pow(x, div(1, F(2.2)))), step(0.5, lum)]; }, { ranges: [[0.01, 1], [0, 1], [0, 1]], tol: 3e-5 });

// GLSL ES 3.00 functions (the harness compiles names starting es3- as 3.00).
expr('es3-sinh', 'sinh(a)', map1(fn(Math.sinh)), { tol: 3e-5 });
expr('es3-cosh', 'cosh(a)', map1(fn(Math.cosh)), { tol: 3e-5 });
expr('es3-tanh', 'tanh(a)', map1(fn(Math.tanh)));
expr('es3-asinh', 'asinh(a)', map1(fn(Math.asinh)));
expr('es3-acosh', 'acosh(a)', map1(fn(Math.acosh)), { ranges: [[1.1, 9], [0, 1], [0, 1]] });
expr('es3-atanh', 'atanh(a)', map1(fn(Math.atanh)), unit);
expr('es3-trunc', 'trunc(a)', map1(Math.trunc));
expr('es3-round', 'round(a)', map1(Math.round));
expr('es3-roundEven', 'roundEven(a)', map1(x => (x - floor(x) === 0.5 ? 2 * Math.round(x / 2) : Math.round(x))),
  { fix: (v, n) => (n < 4 ? [[n - 2.5, n - 0.5, n + 0.5, n + 1.5], v[1], v[2]] : v) });
expr('es3-transpose', 'vec4(transpose(mat2(a))) + vec4(transpose(mat3(b.x))[1], 0.0)',
  (a, b) => [a[0], add(a[2], b[0]), a[1], a[3]]);

const num = x =>(Number.isInteger(x) && abs(x) < 1e15 ? x.toFixed(1) : String(x));
const str = s => '"' + s.replace(/\\/g, '\\\\').replace(/"/g, '\\"') + '"';
const vec = v => '[' + v.map(num).join(' ') + ']';
console.log(';;; Made by reference.js; do not edit.  -*- lexical-binding: t; -*-\n(');
for (const c of cases) {
  console.log(`(${str(c.name)} ${c.tol} ${str(c.decls)} ${str(c.body)}`);
  for (const [i, o] of c.inputs) console.log(` (${vec(i)} ${vec(o)})`);
  console.log(' )');
}
console.log(')');
