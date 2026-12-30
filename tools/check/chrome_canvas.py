#!/usr/bin/env python3
"""Compare nl-canvas with Chrome, scene by scene.  See chrome-canvas-check.sh."""
import base64, html, json, os, re, struct, subprocess, sys, tempfile, zlib

root, chrome, wanted = sys.argv[1], sys.argv[2], sys.argv[3:]
sys.path.insert(0, os.path.join(root, "tools", "check"))
import chrome_scenes  # noqa: E402

impl = os.environ.get("NL_IMPL", "nelisp")
lisp = os.environ.get("NELISP", "nelisp") if impl == "nelisp" else os.environ.get("EMACS", "emacs")


def read_png(data):
    """Return (width, height, RGBA bytes) of an 8-bit non-interlaced PNG."""
    pos, idat, plte, trns = 8, b"", b"", b""
    while pos < len(data):
        n, kind = struct.unpack(">I4s", data[pos:pos + 8])
        body = data[pos + 8:pos + 8 + n]
        pos += n + 12
        if kind == b"IHDR":
            w, h, depth, ctype = struct.unpack(">IIBB", body[:10])
            assert depth == 8
        elif kind == b"IDAT":
            idat += body
        elif kind == b"PLTE":
            plte = body
        elif kind == b"tRNS":
            trns = body
    bpp = {0: 1, 2: 3, 3: 1, 4: 2, 6: 4}[ctype]
    raw, stride = zlib.decompress(idat), w * bpp
    prev, rows = bytearray(stride), []
    for y in range(h):
        f = raw[y * (stride + 1)]
        line = bytearray(raw[y * (stride + 1) + 1:(y + 1) * (stride + 1)])
        for i in range(stride):
            a = line[i - bpp] if i >= bpp else 0
            b, c = prev[i], prev[i - bpp] if i >= bpp else 0
            if f == 1:
                line[i] = (line[i] + a) & 255
            elif f == 2:
                line[i] = (line[i] + b) & 255
            elif f == 3:
                line[i] = (line[i] + (a + b) // 2) & 255
            elif f == 4:
                p = a + b - c
                pa, pb, pc = abs(p - a), abs(p - b), abs(p - c)
                line[i] = (line[i] + (a if pa <= pb and pa <= pc else b if pb <= pc else c)) & 255
        rows.append(line)
        prev = line
    out = bytearray()
    for line in rows:
        for x in range(w):
            p = line[x * bpp:(x + 1) * bpp]
            if ctype == 6:
                out += p
            elif ctype == 2:
                out += p + b"\xff"
            elif ctype == 0:
                out += bytes((p[0], p[0], p[0], 255))
            elif ctype == 4:
                out += bytes((p[0], p[0], p[0], p[1]))
            else:
                i = p[0]
                out += plte[3 * i:3 * i + 3] + bytes((trns[i] if i < len(trns) else 255,))
    return w, h, bytes(out)


def write_png(path, w, h, rgba):
    def chunk(kind, body):
        return struct.pack(">I", len(body)) + kind + body + struct.pack(">I", zlib.crc32(kind + body))
    raw = b"".join(b"\0" + rgba[y * w * 4:(y + 1) * w * 4] for y in range(h))
    with open(path, "wb") as f:
        f.write(b"\x89PNG\r\n\x1a\n" + chunk(b"IHDR", struct.pack(">IIBBBBB", w, h, 8, 6, 0, 0, 0))
                + chunk(b"IDAT", zlib.compress(raw)) + chunk(b"IEND", b""))


PAGE = r"""<!DOCTYPE html><meta charset="utf-8"><pre id="out"></pre><script>
const scenes = SCENES, files = FILES;
async function image(path) {
  const im = new Image(); im.src = files[path]; await im.decode(); return im;
}
const fonts = {};
async function font(path) {
  if (!(path in fonts)) {
    const name = "f" + Object.keys(fonts).length;
    fonts[path] = name;
    const face = new FontFace(name, "url(" + files[path] + ")");
    await face.load(); document.fonts.add(face);
  }
  return fonts[path];
}
function path2d(spec) {
  if (typeof spec.path === "string") return new Path2D(spec.path);
  const p = new Path2D();
  for (const [name, ...args] of spec.path) {
    if (name === "addPath") p.addPath(path2d(args[0]), args[1] ? new DOMMatrix(args[1]) : undefined);
    else p[name](...args);
  }
  return p;
}
async function style(ctx, v) {
  if (typeof v !== "object") return v;
  if (v.type === "pattern") {
    const p = ctx.createPattern(await image(v.image), v.repeat);
    if (v.transform) p.setTransform(new DOMMatrix(v.transform));
    return p;
  }
  const g = v.type === "linear" ? ctx.createLinearGradient(...v.coords)
    : v.type === "radial" ? ctx.createRadialGradient(...v.coords)
    : ctx.createConicGradient(...v.coords);
  for (const [o, c] of v.stops) g.addColorStop(o, c);
  return g;
}
async function run(scene) {
  const canvas = document.createElement("canvas");
  canvas.width = scene.width; canvas.height = scene.height;
  const ctx = canvas.getContext("2d", {willReadFrequently: true});
  if (scene.background) {
    ctx.fillStyle = scene.background; ctx.fillRect(0, 0, scene.width, scene.height);
    ctx.fillStyle = "#000";
  }
  ctx.textRendering = "geometricPrecision";
  const results = [];
  for (const [name, ...args] of scene.commands) {
    if (name === "font") {
      const families = [];
      for (const f of args[1]) families.push(await font(f));
      ctx.font = args[0] + " " + families.join(",");
      ctx.textRendering = "geometricPrecision";
    } else if (name === "fillStyle" || name === "strokeStyle") {
      ctx[name] = await style(ctx, args[0]);
    } else if (name === "drawImage") {
      ctx.drawImage(await image(args[0]), ...args.slice(1));
    } else if (name === "copyImageData") {
      const [sx, sy, sw, sh, dx, dy, ...dirty] = args;
      ctx.putImageData(ctx.getImageData(sx, sy, sw, sh), dx, dy, ...dirty);
    } else if (name === "putImageData") {
      const d = args[0];
      const data = new ImageData(new Uint8ClampedArray(d.data), d.width, d.height);
      ctx.putImageData(data, ...args.slice(1));
    } else if (name === "measureText") {
      const m = ctx.measureText(args[0]), r = {};
      for (const k in m) if (typeof m[k] === "number") r[k] = m[k];
      results.push(r);
    } else if (typeof ctx[name] === "function") {
      const a = args.map(v => v && typeof v === "object" && "path" in v ? path2d(v) : v);
      const r = name === "setLineDash" ? ctx.setLineDash(a[0]) : ctx[name](...a);
      if (name.startsWith("isPoint") || name === "getLineDash") results.push(r);
      if (name === "getTransform") results.push([r.a, r.b, r.c, r.d, r.e, r.f]);
    } else {
      ctx[name] = args[0];
    }
  }
  return {url: canvas.toDataURL(), results};
}
(async () => {
  const out = [];
  try { for (const s of scenes) out.push(await run(s)); }
  catch (e) { out.push({error: String(e)}); }
  document.getElementById("out").textContent = "BEGIN" + JSON.stringify(out) + "END";
})();
</script>"""


def files_of(value, found):
    if isinstance(value, str) and os.path.isabs(value) and os.path.isfile(value):
        kind = "image/png" if value.endswith(".png") else "font/sfnt"
        with open(value, "rb") as f:
            found[value] = "data:%s;base64,%s" % (kind, base64.b64encode(f.read()).decode())
    elif isinstance(value, list):
        for v in value:
            files_of(v, found)
    elif isinstance(value, dict):
        for v in value.values():
            files_of(v, found)


def in_chrome(scenes, tmp):
    files = {}
    files_of([s["commands"] for s in scenes], files)
    page = os.path.join(tmp, "page.html")
    with open(page, "w") as f:
        f.write(PAGE.replace("SCENES", json.dumps(scenes)).replace("FILES", json.dumps(files)))
    for attempt in (1, 2):
        dom = subprocess.run(
            [chrome, "--headless", "--disable-gpu", "--font-render-hinting=none",
             "--user-data-dir=" + os.path.join(tmp, "profile%d" % attempt),
             "--virtual-time-budget=20000", "--dump-dom", "file://" + page],
            capture_output=True, text=True, timeout=55)
        with open(os.path.join(tmp, "chrome.log"), "w") as f:
            f.write(dom.stderr[-600:] + "\nrc %d dom %d bytes" % (dom.returncode, len(dom.stdout)) + dom.stdout[-300:])
        dom = dom.stdout
        if "END</pre>" in dom:
            break
    found = re.search(r"BEGIN(.*)END</pre>", dom, re.S)
    if not found:
        sys.exit("Chrome printed no result (it does not start under a low `ulimit -v`)\n" + open(os.path.join(tmp, "chrome.log")).read())
    out = json.loads(html.unescape(found.group(1)))
    for o in out:
        if "error" in o:
            sys.exit("Chrome: " + o["error"])
    return out


def in_nl(scenes, tmp):
    src = os.path.join(root, "packages", "nl-canvas", "src")
    lines = []
    for i, s in enumerate(scenes):
        request = {k: s[k] for k in ("width", "height", "background", "commands") if k in s}
        request.update(id=i, output=os.path.join(tmp, "nl%d.png" % i))
        lines.append(json.dumps(request))
    env = dict(os.environ, NL_CANVAS_COMPILE="1")
    run = subprocess.run(
        ["sh", "-c", 'ulimit -v 8388608 || exit 1; exec "$@"', "sh", lisp, "-Q", "--batch", "-L", src,
         "-l", os.path.join(src, "nl-canvas-worker.el"), "-f", "nl-canvas-worker-main"],
        input="\n".join(lines) + "\n", capture_output=True, text=True, env=env, timeout=600)
    answers = [json.loads(x) for x in run.stdout.splitlines() if x.startswith("{")]
    if len(answers) != len(scenes):
        sys.exit("worker gave %d answers for %d scenes: %s" % (len(answers), len(scenes), run.stderr[-500:]))
    return answers


def premultiply(p):
    a = p[3]
    return ((p[0] * a + 127) // 255, (p[1] * a + 127) // 255, (p[2] * a + 127) // 255, a)


def compare(scene, a, b, w, h):
    """Return (largest flat difference, largest difference, mean, pixels over the edge limit)."""
    flat_max = top = total = over = 0
    pixels = [premultiply(a[i:i + 4]) for i in range(0, len(a), 4)]
    limit = scene["edge"]
    for i, p in enumerate(pixels):
        q = premultiply(b[4 * i:4 * i + 4])
        d = max(abs(p[0] - q[0]), abs(p[1] - q[1]), abs(p[2] - q[2]), abs(p[3] - q[3]))
        if d:
            total += d
            top = max(top, d)
            over += d > limit
            x, y = i % w, i // w
            if d > flat_max and all(pixels[v * w + u] == p
                                    for v in range(max(0, y - 2), min(h, y + 3))
                                    for u in range(max(0, x - 2), min(w, x + 3))):
                flat_max = d
    return flat_max, top, total / (w * h), over


def check_results(want, got, slack):
    if isinstance(want, dict):
        return all(k in got and abs(want[k] - got[k]) <= slack for k in want)
    if isinstance(want, list):
        return len(want) == len(got) and all(check_results(x, y, slack) for x, y in zip(want, got))
    if isinstance(want, bool):
        return want == (got is True)
    return abs(want - got) <= slack


with tempfile.TemporaryDirectory() as tmp:
    scenes = [s for s in chrome_scenes.scenes(tmp) if not wanted or s["name"] in wanted]
    if not scenes:
        sys.exit("no such scene")
    ref = in_chrome(scenes, tmp)
    answers = in_nl(scenes, tmp)
    failed = 0
    for i, (s, c, ans) in enumerate(zip(scenes, ref, answers)):
        if "error" in ans:
            print("%-14s FAIL worker: %s" % (s["name"], ans["error"]))
            failed += 1
            continue
        w, h, a = read_png(base64.b64decode(c["url"].split(",", 1)[1]))
        with open(os.path.join(tmp, "nl%d.png" % i), "rb") as f:
            _, _, b = read_png(f.read())
        if os.environ.get("NL_TAMPER") == "1":
            b = bytearray(b)
            for y in range(4, 12):
                for x in range(4, 12):
                    k = (y * w + x) * 4
                    b[k:k + 4] = bytes((255 - b[k], b[k + 1] ^ 128, b[k + 2], 255))
        flat, top, mean, over = compare(s, a, b, w, h)
        ok = flat <= s["flat"] and mean <= s["mean"] and over <= s["outliers"] * w * h
        note = ""
        if c["results"] and not check_results(c["results"], ans.get("results", []), s["slack"]):
            ok = False
            note = " results differ"
            if os.environ.get("NL_VERBOSE"):
                note += "\n  chrome %s\n  nl     %s" % (c["results"], ans.get("results"))
        failed += not ok
        print("%-14s %s flat %3d max %3d mean %.3f over%d %.2f%%%s"
              % (s["name"], "ok  " if ok else "FAIL", flat, top, mean, s["edge"], 100 * over / (w * h), note))
        look = os.environ.get("NL_LOOK")
        if look:
            def on_white(px):
                out = bytearray()
                for k in range(0, len(px), 4):
                    al = px[k + 3]
                    x, y = (k // 4) % w, (k // 4) // w
                    bg = 255 if (x // 8 + y // 8) % 2 == 0 else 224
                    out += bytes((px[k + j] * al + bg * (255 - al)) // 255 for j in range(3)) + b"\xff"
                return out
            left, right, gap = on_white(a), on_white(b), bytes((255, 0, 255, 255)) * 4
            if os.environ.get("NL_DIFF"):
                right = bytearray()
                for k in range(0, len(a), 4):
                    p, q = premultiply(a[k:k + 4]), premultiply(b[k:k + 4])
                    v = max(0, 255 - 8 * max(abs(x - y) for x, y in zip(p, q)))
                    right += bytes((v, v, v, 255))
            both = b"".join(bytes(left[y * w * 4:(y + 1) * w * 4]) + gap + bytes(right[y * w * 4:(y + 1) * w * 4])
                            for y in range(h))
            write_png(os.path.join(look, "chrome-compare-%s.png" % s["name"]), 2 * w + 4, h, both)
    print("chrome-canvas-check.sh: %s %d scenes, %d failed" % (impl, len(scenes), failed))
    sys.exit(1 if failed else 0)
