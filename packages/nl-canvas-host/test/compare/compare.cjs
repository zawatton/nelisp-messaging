// Draw test/programs in Chromium and with nl-canvas-host and compare the frames.
// Called by tools/canvas-host-compare.sh: node compare.cjs ROOT [name...]
'use strict';
const fs = require('fs'), os = require('os'), path = require('path'), zlib = require('zlib');
const { execFileSync } = require('child_process');
const { chromium } = require('playwright');

const root = process.argv[2], wanted = process.argv.slice(3);
const pkg = path.join(root, 'packages', 'nl-canvas-host');
const programs = process.env.NL_PROGRAMS || path.join(pkg, 'test', 'programs');
const impl = process.env.NL_IMPL || 'emacs';
const font = process.env.NL_FONT || '/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf';
const bold = font.replace(/\.ttf$/, '-Bold.ttf');
const SEED = 1, EPOCH = 1700000000000, W = 320, H = 240;
// The limits of tools/check/chrome_scenes.py: the default, its text scenes, its smoothing scene.
const TOL = { default: { flat: 2, edge: 48, outliers: 0.004, mean: 0.8 },
              soft: { flat: 8, edge: 48, outliers: 0.004, mean: 0.8 },
              text: { flat: 2, edge: 96, outliers: 0.01, mean: 4.0 } };

// Installed in the page before its scripts: a clock that only __advance moves.
function fakeClock(seed, epoch) {
  let now = 0, ids = 0, frames = 0, rafs = [], timers = [];
  let s = seed >>> 0;
  Math.random = () => {
    s = (s + 0x6D2B79F5) >>> 0;
    let t = s;
    t = Math.imul(t ^ (t >>> 15), t | 1);
    t ^= t + Math.imul(t ^ (t >>> 7), t | 61);
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
  };
  const Real = Date;
  window.Date = class extends Real {
    constructor(...a) { if (a.length) super(...a); else super(epoch + Math.floor(now)); }
    static now() { return epoch + Math.floor(now); }
  };
  performance.now = () => now;
  window.requestAnimationFrame = fn => { rafs.push({ id: ++ids, fn }); return ids; };
  window.cancelAnimationFrame = id => { rafs = rafs.filter(r => r.id !== id); };
  const add = (repeat, fn, ms, args) => {
    ms = Math.max(repeat ? 1 : 0, +ms || 0);
    timers.push({ id: ++ids, at: now + ms, every: repeat ? ms : 0, fn, args });
    return ids;
  };
  window.setTimeout = (fn, ms, ...a) => add(false, fn, ms, a);
  window.setInterval = (fn, ms, ...a) => add(true, fn, ms, a);
  window.clearTimeout = window.clearInterval = id => { timers = timers.filter(t => t.id !== id); };
  const runTimers = t => {
    for (;;) {
      let next = null;
      for (const tm of timers) if (tm.at <= t && (!next || tm.at < next.at)) next = tm;
      if (!next) break;
      now = Math.max(now, next.at);
      if (next.every) next.at += next.every; else timers = timers.filter(x => x !== next);
      next.fn(...next.args);
    }
    now = Math.max(now, t);
  };
  window.__advance = async time => {
    for (;;) {
      const next = (frames + 1) * 1000 / 60;
      if (next > time + 1e-6) break;
      runTimers(next);
      await null;
      const run = rafs;
      rafs = [];
      for (const r of run) r.fn(next);
      frames++;
      await null;
    }
    if (time > now) runTimers(time);
    await null;
  };
}

function plan(file) {
  const m = /<!-- plan (.*?) -->/.exec(fs.readFileSync(file, 'utf8'));
  const p = JSON.parse(m[1]);
  p.events = p.events || [];
  p.tol = TOL[p.tol || 'default'];
  return p;
}

async function reference(browser, file, p, out) {
  const source = fs.readFileSync(file, 'utf8');
  const tag = /<script(?:\s+src="([^"]*)")?>([\s\S]*?)<\/script>/g;
  // A script of a file beside the page is put inline.
  const scripts = [...source.matchAll(tag)]
    .map(m => m[1] ? fs.readFileSync(path.resolve(path.dirname(file), m[1]), 'utf8') : m[2]);
  // ES modules of the page, which import the files beside it.
  const module = /<script type="module">([\s\S]*?)<\/script>/g;
  const modules = [...source.matchAll(module)].map(m => m[1]);
  const body = source.slice(source.indexOf('<body')).replace(tag, '').replace(module, '')
    .replace(/<\/?body[^>]*>/g, '');
  const faces = [[font, 'normal'], [bold, 'bold']].map(([f, w]) =>
    `@font-face{font-family:NL;font-weight:${w};src:url(data:font/ttf;base64,${fs.readFileSync(f).toString('base64')})}`).join('');
  const context = await browser.newContext({ viewport: { width: W, height: H }, timezoneId: 'UTC', deviceScaleFactor: 1 });
  const page = await context.newPage();
  // An error of either side fails the page: a page asserts by throwing.
  page.on('pageerror', e => {
    p.broken = true;
    console.log('  chromium:', String(e).slice(0, 150));
  });
  await page.addInitScript(`(${fakeClock})(${SEED}, ${EPOCH})`);
  await page.route('http://nl.test/', r => r.fulfill({ contentType: 'text/html',
    body: `<!DOCTYPE html><meta charset="utf-8"><style>${faces}</style><body style="margin:0"></body>` }));
  await page.route('http://nl.test/lib/**', r => {
    const name = path.join(path.dirname(file), new URL(r.request().url()).pathname);
    r.fulfill({ contentType: 'text/javascript', body: fs.readFileSync(name) });
  });
  await page.goto('http://nl.test/');
  await page.evaluate(async ([body, scripts]) => {
    await Promise.all([document.fonts.load('16px NL'), document.fonts.load('bold 16px NL')]);
    document.body.innerHTML = body;
    for (const text of scripts) {
      const s = document.createElement('script');
      s.textContent = text;
      document.body.appendChild(s);
    }
  }, [body, scripts]);
  for (const text of modules) {
    await page.evaluate(t => {
      window.__loaded = false;
      const s = document.createElement('script');
      s.type = 'module';
      s.textContent = t + '\n;window.__loaded = true;';
      document.body.appendChild(s);
    }, text);
    // The page's timers are the fake ones: wait from here.
    let loaded = false;
    for (let i = 0; i < 400 && !loaded && !p.broken; i++) {
      await page.waitForTimeout(50);
      loaded = await page.evaluate(() => window.__loaded);
    }
    if (!loaded) {
      p.broken = true;
      console.log('  chromium: the module of the page did not finish');
    }
  }
  await page.waitForTimeout(60);
  const points = [...p.events.map(e => ({ at: e[0], event: e.slice(1) })),
                  ...p.times.map((t, i) => ({ at: t, shot: i }))].sort((a, b) => a.at - b.at);
  for (const point of points) {
    await page.evaluate(t => window.__advance(t), point.at);
    if (point.event) {
      const [type, a, b] = point.event;
      if (type === 'keydown') await page.keyboard.down(a);
      else if (type === 'keyup') await page.keyboard.up(a);
      else if (type === 'mousemove') await page.mouse.move(a, b);
      else { await page.mouse.move(a, b); await page.mouse[type.slice(5)](); }
    } else {
      await page.waitForTimeout(30);
      const url = await page.evaluate(() => document.getElementById('c').toDataURL());
      fs.writeFileSync(out(point.shot), Buffer.from(url.split(',')[1], 'base64'));
    }
  }
  await context.close();
}

// The pixels of an 8-bit RGB or RGBA PNG, premultiplied.
function readPng(file) {
  const data = fs.readFileSync(file);
  let pos = 8, w, h, type;
  const idat = [];
  while (pos < data.length) {
    const n = data.readUInt32BE(pos), kind = data.toString('latin1', pos + 4, pos + 8);
    const body = data.subarray(pos + 8, pos + 8 + n);
    if (kind === 'IHDR') { w = body.readUInt32BE(0); h = body.readUInt32BE(4); type = body[9]; }
    else if (kind === 'IDAT') idat.push(body);
    pos += n + 12;
  }
  const bpp = type === 6 ? 4 : type === 2 ? 3 : null;
  if (!bpp) throw new Error('PNG colour type ' + type);
  const raw = zlib.inflateSync(Buffer.concat(idat)), stride = w * bpp;
  const px = Buffer.alloc(w * h * 4);
  let prev = Buffer.alloc(stride);
  for (let y = 0; y < h; y++) {
    const f = raw[y * (stride + 1)];
    const line = Buffer.from(raw.subarray(y * (stride + 1) + 1, (y + 1) * (stride + 1)));
    for (let i = 0; i < stride; i++) {
      const a = i >= bpp ? line[i - bpp] : 0, b = prev[i], c = i >= bpp ? prev[i - bpp] : 0;
      if (f === 1) line[i] += a;
      else if (f === 2) line[i] += b;
      else if (f === 3) line[i] += (a + b) >> 1;
      else if (f === 4) {
        const q = a + b - c, pa = Math.abs(q - a), pb = Math.abs(q - b), pc = Math.abs(q - c);
        line[i] += pa <= pb && pa <= pc ? a : pb <= pc ? b : c;
      }
    }
    for (let x = 0; x < w; x++) {
      const alpha = bpp === 4 ? line[x * 4 + 3] : 255, o = (y * w + x) * 4;
      for (let k = 0; k < 3; k++) px[o + k] = Math.floor((line[x * bpp + k] * alpha + 127) / 255);
      px[o + 3] = alpha;
    }
    prev = line;
  }
  return { w, h, px };
}

// As tools/check/chrome_canvas.py: flat is the largest difference where the 5x5
// neighbourhood of the reference is one colour.
function compare(a, b, edge) {
  const { w, h } = a;
  let flat = 0, top = 0, total = 0, over = 0;
  const same = (i, j) => a.px.readUInt32LE(4 * i) === a.px.readUInt32LE(4 * j);
  for (let i = 0; i < w * h; i++) {
    let d = 0;
    for (let k = 0; k < 4; k++) d = Math.max(d, Math.abs(a.px[4 * i + k] - b.px[4 * i + k]));
    if (!d) continue;
    total += d;
    top = Math.max(top, d);
    if (d > edge) over++;
    const x = i % w, y = (i - x) / w;
    if (d > flat) {
      let uniform = true;
      for (let v = Math.max(0, y - 2); uniform && v <= Math.min(h - 1, y + 2); v++)
        for (let u = Math.max(0, x - 2); uniform && u <= Math.min(w - 1, x + 2); u++)
          if (!same(v * w + u, i)) uniform = false;
      if (uniform) flat = d;
    }
  }
  return { flat, top, mean: total / (w * h), share: over / (w * h) };
}

(async () => {
  const tmp = fs.mkdtempSync(path.join(os.tmpdir(), 'nlch-'));
  const look = process.env.NL_LOOK ? path.resolve(process.env.NL_LOOK) : tmp;
  fs.mkdirSync(look, { recursive: true });
  const names = fs.readdirSync(programs).filter(f => f.endsWith('.html'))
    .map(f => f.slice(0, -5)).filter(n => !wanted.length || wanted.includes(n));
  if (!names.length) { console.log('no such program'); process.exit(1); }
  const browser = await chromium.launch({ args: ['--font-render-hinting=none', '--disable-gpu',
    '--disable-accelerated-2d-canvas', '--enable-unsafe-swiftshader', '--use-angle=swiftshader'] });
  const jobs = [];
  for (const name of names) {
    const file = path.join(programs, name + '.html'), p = plan(file);
    await reference(browser, file, p, i => path.join(look, `${name}-${i}-chrome.png`));
    jobs.push({ name, file, p });
  }
  await browser.close();
  const q = s => JSON.stringify(s);
  const lisp = '(' + jobs.map(({ name, file, p }) =>
    `(${q(name)} ${q(file)} (${p.times.join(' ')}) (${p.events.map(e =>
      `(${e[0]} ${e[1]} ${e.slice(2).map(x => typeof x === 'string' ? q(x) : x).join(' ')})`).join(' ')}))`).join('\n') + ')';
  fs.writeFileSync(path.join(tmp, 'plan.eld'), lisp);
  const src = ['nl-js', 'nl-jsregexp', 'nl-canvas', 'nl-image', 'nl-glsl', 'nl-webgl', 'nl-webgl-js', 'nl-canvas-host'].flatMap(n => ['-L', path.join(root, 'packages', n, 'src')]);
  const nelisp = impl === 'nelisp';
  const extra = nelisp && process.env.NELISP_COMPAT ? ['-L', process.env.NELISP_COMPAT] : [];
  if (process.env.NL_GPU === '1') {
    if (!process.env.NL_GPU_LISP) throw new Error('NL_GPU=1 needs NL_GPU_LISP');
    src.push('-L', path.join(root, 'packages', 'nl-canvas-gpu', 'src'), '-L', path.join(root, 'packages', 'nl-webgl-gpu', 'src'), '-L', process.env.NL_GPU_LISP);
  }
  // Machine code on NeLisp: NL_NDARRAY is the source directory of nl-ndarray.
  if (process.env.NL_NDARRAY) src.push('-L', path.join(root, 'packages', 'nl-canvas-native', 'src'), '-L', process.env.NL_NDARRAY);
  const env = Object.assign({}, process.env, { NL_SEED: String(SEED), NL_EPOCH: String(EPOCH), NL_FONT: font });
  if (nelisp) env.NELISP_NO_RUNTIME_DUMP = env.NELISP_NO_RUNTIME_DUMP || "1";  // the plain start
  const log = execFileSync(nelisp ? process.env.NELISP || 'nelisp' : process.env.EMACS || 'emacs',
    ['-Q', '--batch', ...src, ...extra, '-l', path.join(pkg, 'test', 'compare', 'render.el'),
     path.join(tmp, 'plan.eld'), look], { env, encoding: 'utf8', timeout: 3000000, maxBuffer: 1 << 26 });
  fs.writeFileSync(path.join(look, 'render.log'), log);
  let failed = 0, shots = 0;
  for (const { name, p } of jobs) {
    const thrown = p.broken || log.split('\n').some(l => l.startsWith(`ERR ${name}:`));
    let line = thrown ? ' error' : '', ok = !thrown;
    for (let i = 0; i < p.times.length; i++) {
      shots++;
      const ref = readPng(path.join(look, `${name}-${i}-chrome.png`));
      const file = path.join(look, `${name}-${i}-nl.png`);
      if (!fs.existsSync(file)) { ok = false; line += ' missing'; continue; }
      const got = readPng(file);
      if (got.w !== ref.w || got.h !== ref.h) { ok = false; line += ' size'; continue; }
      if (process.env.NL_TAMPER === '1')
        for (let y = 4; y < 12; y++) for (let x = 4; x < 12; x++) got.px[(y * got.w + x) * 4] ^= 255;
      const r = compare(ref, got, p.tol.edge);
      const pass = r.flat <= p.tol.flat && r.mean <= p.tol.mean && r.share <= p.tol.outliers;
      ok = ok && pass;
      line += ` [flat ${r.flat} mean ${r.mean.toFixed(2)} over ${(100 * r.share).toFixed(2)}%${pass ? '' : ' !'}]`;
    }
    if (!ok) failed++;
    console.log(`${name.padEnd(12)} ${ok ? 'ok  ' : 'FAIL'}${line}`);
  }
  if (process.env.NL_GPU === '1') for (const l of log.split('\n').filter(l => l.startsWith('2d ') || l.startsWith('webgl '))) console.log(l.slice(0, 600));
  for (const l of log.split('\n').filter(l => /^(ERR|warn)/.test(l)).slice(0, 8)) console.log(l.slice(0, 200));
  console.log(`canvas-host-compare.sh: ${impl} ${jobs.length} programs, ${shots} frames, ${failed} failed`);
  if (!process.env.NL_LOOK) fs.rmSync(tmp, { recursive: true, force: true });
  process.exit(failed ? 1 : 0);
})().catch(e => { console.log(String(e.stack || e).slice(0, 800)); process.exit(1); });
