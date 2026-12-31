// Draw webgl-scenes.sexp in Chromium with software rendering and compare the
// pixels with those nl-webgl wrote (webgl-compare.el).
//   node webgl-compare.js SCENES LISPDIR
// Exit status 0 when every scene is within its allowance.
'use strict';
const fs = require('fs');
const path = require('path');
const { chromium } = require('playwright');

function parse(text) {
  const tokens = text.replace(/;[^\n"]*\n/g, '\n').match(/"[^"]*"|\(|\)|[^\s()"]+/g);
  let i = 0;
  const read = () => {
    const t = tokens[i++];
    if (t === '(') {
      const list = [];
      while (tokens[i] !== ')') list.push(read());
      i++;
      return list;
    }
    if (t[0] === '"') return { str: t.slice(1, -1) };
    if (/^-?[0-9.]+$/.test(t)) return Number(t);
    return t;
  };
  return read();
}

// Runs in the page.
function draw(scene) {
  const canvas = document.createElement('canvas');
  canvas.width = canvas.height = 64;
  const gl = canvas.getContext('webgl',
    { antialias: false, stencil: true, preserveDrawingBuffer: true });
  const head = 'precision highp float;\n';
  const vs = (decl, body) => 'attribute vec4 a0;\n' + decl + 'void main(){gl_Position=a0;' + body + '}';
  const shaders = {
    flat: [vs('', ''), 'uniform vec4 color; void main(){gl_FragColor=color;}', []],
    holes: [vs('', ''), 'uniform vec4 color; void main(){if(mod(floor(gl_FragCoord.x),3.0)==0.0)discard; gl_FragColor=color;}', []],
    color: [vs('attribute vec4 a1; varying vec4 v;\n', 'v=a1;'), 'varying vec4 v; void main(){gl_FragColor=v;}', ['a1']],
    pattern: [vs('attribute vec2 a1; varying vec2 v;\n', 'v=a1;'),
      'varying vec2 v; void main(){float c=mod(floor(v.x*8.0)+floor(v.y*8.0),2.0); gl_FragColor=vec4(c,v.x,v.y,1.0);}', ['a1']],
    tex: [vs('attribute vec2 a1; varying vec2 v;\n', 'v=a1;'), 'uniform sampler2D s; varying vec2 v; void main(){gl_FragColor=texture2D(s,v);}', ['a1']],
    cube: [vs('attribute vec3 a1; varying vec3 v;\n', 'v=a1;'), 'uniform samplerCube s; varying vec3 v; void main(){gl_FragColor=textureCube(s,v);}', ['a1']],
    point: [vs('uniform float size;\n', 'gl_PointSize=size;'), 'void main(){gl_FragColor=vec4(gl_PointCoord,0.0,1.0);}', []],
  };
  const make = (name) => {
    const p = gl.createProgram();
    for (const [type, source] of [[gl.VERTEX_SHADER, shaders[name][0]], [gl.FRAGMENT_SHADER, head + shaders[name][1]]]) {
      const s = gl.createShader(type);
      gl.shaderSource(s, source);
      gl.compileShader(s);
      if (!gl.getShaderParameter(s, gl.COMPILE_STATUS)) throw new Error(gl.getShaderInfoLog(s));
      gl.attachShader(p, s);
    }
    ['a0', ...shaders[name][2]].forEach((a, i) => gl.bindAttribLocation(p, i, a));
    gl.linkProgram(p);
    if (!gl.getProgramParameter(p, gl.LINK_STATUS)) throw new Error(gl.getProgramInfoLog(p));
    return p;
  };
  const noise = (count, seed, limit, type) => {
    const v = new type(count);
    let x = BigInt(seed) * 2654435n + 12345n;
    for (let i = 0; i < count; i++) {
      x = (x * 1103515245n + 12345n) % 2147483648n;
      v[i] = Number((x / 65536n) % BigInt(limit));
    }
    return v;
  };
  const vars = {};
  let program = null;
  const value = (x) => {
    if (typeof x === 'number') return x;
    if (x === 't') return true;
    if (x === 'nil') return null;
    if (typeof x === 'string') return x[0] === '$' ? vars[x] : gl[x];
    if (x.str !== undefined) return x.str;
    const [op, ...a] = x;
    if (op === 'f32') return new Float32Array(a);
    if (op === 'u16') return new Uint16Array(a);
    if (op === 'u8') return new Uint8Array(a);
    if (op === 'i8') return new Int8Array(a);
    if (op === 'noise') return noise(a[0] * a[1] * a[2], a[3], 256, Uint8Array);
    if (op === 'noise16') return noise(a[0] * a[1], a[2], 65536, Uint16Array);
    if (op === 'or') return a.reduce((m, y) => m | value(y), 0);
    throw new Error('bad argument ' + op);
  };
  const attribute = (index, size, type, normalized, data) => {
    gl.bindBuffer(gl.ARRAY_BUFFER, gl.createBuffer());
    gl.bufferData(gl.ARRAY_BUFFER, data, gl.STATIC_DRAW);
    gl.enableVertexAttribArray(index);
    gl.vertexAttribPointer(index, size, type, normalized, 0, 0);
  };
  const run = ([op, ...a]) => {
    if (op === 'program') { program = make(a[0]); return gl.useProgram(program); }
    if (op === 'attribute') return attribute(a[0], a[1], gl.FLOAT, false, value(a[2]));
    if (op === 'attribute8') return attribute(a[0], a[1], value(a[2]), a[3] === 't', value(a[4]));
    if (op === 'elements') {
      gl.bindBuffer(gl.ELEMENT_ARRAY_BUFFER, gl.createBuffer());
      return gl.bufferData(gl.ELEMENT_ARRAY_BUFFER, value(a[0]), gl.STATIC_DRAW);
    }
    if (op === 'uniform') return gl[a[1]](gl.getUniformLocation(program, a[0].str), ...a.slice(2).map(value));
    if (op === 'set') { vars[a[0]] = run(a[1]); return null; }
    return gl[op](...a.map(value));
  };
  scene.slice(2).forEach(run);
  const error = gl.getError();
  if (error) throw new Error('GL error ' + error);
  const pixels = new Uint8Array(64 * 64 * 4);
  gl.readPixels(0, 0, 64, 64, gl.RGBA, gl.UNSIGNED_BYTE, pixels);
  return Array.from(pixels);
}

// The rule for NL_GPU=1 is in webgl-gpu-diff.js.
const { gpuPixels } = require('./webgl-gpu-diff.js');
// Unexplained pixels allowed, each with its cause.
const GPU_EXCEPTIONS = {
};

(async () => {
  const [sceneFile, dir] = process.argv.slice(2);
  const scenes = parse(fs.readFileSync(sceneFile, 'utf8'));
  const browser = await chromium.launch({
    args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'],
  });
  const page = await browser.newPage();
  let failed = 0;
  for (const scene of scenes) {
    const name = scene[0].str;
    let line;
    try {
      const want = await page.evaluate(draw, scene);
      const got = fs.readFileSync(path.join(dir, name + '.txt'), 'utf8').trim().split(/\s+/).map(Number);
      let bad = 0, max = 0, first = '', drawn = 0;
      for (let p = 0; p < 64 * 64; p++) {
        let d = 0;
        for (let c = 0; c < 4; c++) d = Math.max(d, Math.abs(want[4 * p + c] - got[4 * p + c]));
        if (want.slice(4 * p, 4 * p + 4).some((v) => v !== 0)) drawn++;
        if (d > (Array.isArray(scene[1]) ? scene[1][1] : 2)) {
          bad++;
          if (!first) first = ` first (${p % 64},${p >> 6}) browser ${want.slice(4 * p, 4 * p + 4)} nl ${got.slice(4 * p, 4 * p + 4)}`;
        }
        max = Math.max(max, d);
      }
      let allowed = Array.isArray(scene[1]) ? scene[1][0] : scene[1];
      let ok = bad <= allowed && got.length === want.length;
      let gpuNote = '';
      if (process.env.NL_GPU === '1') {
        const e = gpuPixels(want, got, 64, 64);
        allowed = (GPU_EXCEPTIONS[name] || [0])[0];
        ok = e.unexplained <= allowed && got.length === want.length;
        bad = e.unexplained;
        gpuNote = ` [unexplained ${e.unexplained}, on edges ${e.edge}]`;
      }
      if (!ok) failed++;
      line = `${ok ? 'ok  ' : 'FAIL'} ${name}: ${bad} differ (allowed ${allowed}), max ${max}, ${drawn} drawn${gpuNote}${ok ? '' : first}`;
    } catch (e) {
      failed++;
      line = `FAIL ${name}: ${String(e.message).split('\n')[0]}`;
    }
    console.log(line);
  }
  // The constants of the specification, as the browser has them.
  const lisp = fs.readFileSync(path.join(dir, 'constants.txt'), 'utf8').trim().split('\n').map((l) => l.split(' '));
  const wrong = await page.evaluate((list) => {
    const gl = document.createElement('canvas').getContext('webgl');
    const known = list.filter(([n]) => typeof gl[n] === 'number');
    return { checked: known.length, total: list.length,
      wrong: known.filter(([n, v]) => gl[n] !== Number(v)).map(([n]) => n),
      missing: list.filter(([n]) => typeof gl[n] !== 'number').map(([n]) => n) };
  }, lisp);
  if (wrong.wrong.length) failed++;
  console.log(`${wrong.wrong.length ? 'FAIL' : 'ok  '} constants: ${wrong.checked}/${wrong.total} known to the browser, wrong: ${wrong.wrong.join(' ') || 'none'}; not in WebGL 1: ${wrong.missing.join(' ')}`);
  console.log(`${scenes.length} scenes, ${failed} failures`);
  await browser.close();
  process.exit(failed ? 1 : 0);
})();
