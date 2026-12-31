// Run every program of apps/ in Chromium (SwiftShader) and write what it drew.
'use strict';
const fs = require('fs');
const path = require('path');
const { chromium } = require('playwright');
// With LIBS, the programs of DIR name a library file there on their first line.
const [dir, out, size, libs, shared] = process.argv.slice(2);
const read = 'var __px = new Uint8Array(canvas.width * canvas.height * 4);' +
  'gl.readPixels(0, 0, canvas.width, canvas.height, gl.RGBA, gl.UNSIGNED_BYTE, __px);' +
  'var __out = Array.prototype.join.call(__px, ",");';
(async () => {
  // Chrome draws the edges of a 2D canvas differently on the GPU: always use the CPU.
  const browser = await chromium.launch({ args: ['--use-angle=swiftshader', '--enable-unsafe-swiftshader',
    '--disable-accelerated-2d-canvas'] });
  const common = fs.readFileSync(path.join(shared || dir, 'common.js'), 'utf8');
  for (const name of fs.readdirSync(dir).sort()) {
    if (name === 'common.js' || !name.endsWith('.js')) continue;
    const plain = common + fs.readFileSync(path.join(dir, name), 'utf8');
    const lib = /^\/\/ lib: (\S+)/.exec(fs.readFileSync(path.join(dir, name), 'utf8'));
    // Each program also with the antialiasing that WebGL has by default.
    for (const [suffix, source] of [['', plain], ['.aa', plain.replace('antialias: false', 'antialias: true')]]) {
      const page = await browser.newPage();
      await page.setContent(`<canvas id="c" width="${size}" height="${size}"></canvas>`);
      if (lib) await page.addScriptTag({ content: fs.readFileSync(path.join(libs, lib[1]), 'utf8') });
      // Images load later, so the picture is read after a while.
      const pixels = await page.evaluate(async ([s, r]) => {
        const later = new Function(s + '\nreturn function () {' + r + 'return __out; };')();
        await new Promise((done) => setTimeout(done, 100));
        return later();
      }, [source, read]);
      fs.writeFileSync(path.join(out, name + suffix + '.pixels'), pixels);
      await page.close();
    }
  }
  await browser.close();
})().catch((e) => { console.error(e); process.exit(1); });
