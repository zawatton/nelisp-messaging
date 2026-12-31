#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Make test pictures with independent encoders and compare decoded pixels.

  compare.py gen SEED DIR FORMAT   make DIR/*.FORMAT and the expected DIR/*.exp
  compare.py check DIR FORMAT      compare DIR/*.out with DIR/*.exp

A .exp or .out file holds frames: "WIDTH HEIGHT DELAY\\n" and then
4*WIDTH*HEIGHT bytes of R G B A, for each frame.
"""
import io
import os
import random
import shutil
import subprocess
import sys

import numpy as np
from PIL import Image, ImageDraw, ImageSequence

SIZES = [(1, 1), (2, 2), (3, 5), (8, 8), (17, 9), (16, 16), (33, 31), (64, 40), (101, 67)]


def picture(rng, w, h, mode="RGB"):
    """A picture with flat areas, gradients and noise."""
    gen = np.random.default_rng(rng.randrange(1 << 30))
    n = len(mode)
    yy, xx = np.mgrid[0:h, 0:w]
    a = np.stack([(xx * rng.randrange(1, 9) + yy * rng.randrange(1, 9)) % 256 for _ in range(n)], -1)
    a = a.astype(np.uint8)
    im = Image.fromarray(a if n > 1 else a[:, :, 0], mode)
    d = ImageDraw.Draw(im)
    for _ in range(rng.randrange(2, 12)):
        x, y = rng.randrange(w), rng.randrange(h)
        c = tuple(rng.randrange(256) for _ in range(n))
        d.ellipse([x - rng.randrange(w), y - rng.randrange(h), x + rng.randrange(w), y + rng.randrange(h)],
                  fill=c if n > 1 else c[0])
    a = np.array(im).reshape(h, w, n)
    noise = gen.integers(0, 256, a.shape, np.uint8)
    mask = gen.random((h, w)) < rng.choice([0.0, 0.05, 0.5])
    a = np.where(mask[:, :, None], noise, a)
    return Image.fromarray(a if n > 1 else a[:, :, 0], mode)


def write_frames(path, frames):
    with open(path, "wb") as f:
        for im, delay in frames:
            f.write(b"%d %d %d\n" % (im.width, im.height, delay))
            f.write(im.convert("RGBA").tobytes())


def read_frames(path):
    data = open(path, "rb").read()
    at, out = 0, []
    while at < len(data):
        end = data.index(b"\n", at)
        w, h, delay = map(int, data[at:end].split())
        at = end + 1
        out.append((np.frombuffer(data[at:at + 4 * w * h], np.uint8).reshape(h, w, 4).astype(int), delay))
        at += 4 * w * h
    return out


def run(*args, stdin=None):
    return subprocess.run(args, input=stdin, stdout=subprocess.PIPE, stderr=subprocess.DEVNULL, check=True).stdout


def ppm(im):
    b = io.BytesIO()
    im.save(b, "PPM")
    return b.getvalue()


def gen_jpeg(rng, out):
    n = 0

    def save(data):
        nonlocal n
        path = os.path.join(out, "%03d.jpeg" % n)
        n += 1
        open(path, "wb").write(data)
        write_frames(path[:-5] + ".exp", [(Image.open(path), 0)])

    def pil(im, **kw):
        b = io.BytesIO()
        im.save(b, "JPEG", **kw)
        save(b.getvalue())
        return b.getvalue()

    for w, h in SIZES:
        for sub in (0, 1, 2):
            pil(picture(rng, w, h), quality=rng.randrange(1, 101), subsampling=sub,
                progressive=rng.random() < 0.5, optimize=rng.random() < 0.5)
        pil(picture(rng, w, h, "L"), quality=rng.randrange(20, 101), progressive=rng.random() < 0.5)
    samples = ["1x1,1x1,1x1", "2x1,1x1,1x1", "1x2,1x1,1x1", "2x2,1x1,1x1", "4x1,1x1,1x1", "1x4,1x1,1x1",
               "3x1,1x1,1x1", "1x3,1x1,1x1", "4x2,1x1,1x1", "2x4,1x1,1x1", "3x2,1x1,1x1", "4x1,2x1,1x1",
               "2x2,2x1,1x2", "1x1,2x2,1x1", "2x1,2x1,2x1", "2x2,1x1,2x2"]
    for s in samples:
        for extra in ([], ["-progressive"]):
            w, h = rng.choice(SIZES[4:])
            save(run("cjpeg", "-quality", str(rng.randrange(30, 98)), "-sample", s, *extra,
                     stdin=ppm(picture(rng, w, h))))
    for extra in (["-rgb"], ["-rgb", "-progressive"], ["-restart", "1"], ["-restart", "3B"],
                  ["-restart", "2B", "-progressive"], ["-quality", "1", "-baseline"], ["-quality", "100"],
                  ["-quality", "2"], ["-optimize"], ["-grayscale", "-progressive"]):
        for w, h in ((17, 9), (64, 40)):
            save(run("cjpeg", *extra, stdin=ppm(picture(rng, w, h))))
    scans = os.path.join(out, "scans.txt")
    open(scans, "w").write("0 1 2: 0 0 0 2;\n0: 1 9 0 3;\n2: 1 63 0 1;\n1: 1 63 0 1;\n0: 10 63 0 3;\n"
                           "0 1 2: 0 0 2 1;\n0: 1 63 3 2;\n0 1 2: 0 0 1 0;\n2: 1 63 1 0;\n1: 1 63 1 0;\n"
                           "0: 1 63 2 1;\n0: 1 63 1 0;\n")
    for w, h in ((33, 31), (101, 67)):
        save(run("cjpeg", "-scans", scans, stdin=ppm(picture(rng, w, h))))
    for w, h in ((17, 9), (64, 40)):
        data = pil(picture(rng, w, h, "CMYK"), quality=90)
        # The same file declared as YCCK: both decoders must convert it alike.
        at = data.index(b"Adobe") + 11
        save(data[:at] + b"\x02" + data[at + 1:])
        pil(picture(rng, w, h, "CMYK"), quality=70, progressive=True)


def coalesce(path, directory):
    """The frames of an animated picture as ImageMagick composes them."""
    base = os.path.join(directory, "frame")
    run("convert", path, "-coalesce", base + "-%03d.png")
    frames = []
    for i in range(1000):
        name = "%s-%03d.png" % (base, i)
        if not os.path.exists(name):
            break
        frames.append(Image.open(name).convert("RGBA"))
        os.remove(name)
    return frames


def gen_gif(rng, out):
    n = 0

    def save(data=None, path=None):
        nonlocal n
        if path is None:
            path = os.path.join(out, "%03d.gif" % n)
            open(path, "wb").write(data)
        n += 1
        delays = [int(x) * 10 for x in run("identify", "-format", "%T\n", path).split()]
        write_frames(path[:-4] + ".exp", list(zip(coalesce(path, out), delays)))

    def pil(frames, **kw):
        b = io.BytesIO()
        frames[0].save(b, "GIF", save_all=len(frames) > 1, append_images=frames[1:], **kw)
        save(b.getvalue())

    def paletted(w, h, colors):
        return picture(rng, w, h).quantize(colors)

    for w, h in SIZES:
        pil([paletted(w, h, rng.choice([2, 4, 16, 256]))], interlace=rng.random() < 0.5)
        pil([paletted(w, h, 32)], transparency=rng.randrange(32), interlace=True)
    pil([paletted(200, 150, 256)], interlace=False)
    for _ in range(12):
        w, h = rng.choice(SIZES[5:])
        frames = [paletted(w, h, rng.choice([8, 64])) for _ in range(rng.randrange(2, 6))]
        kw = {"duration": [rng.randrange(1, 40) * 10 for _ in frames], "loop": rng.randrange(3),
              "disposal": rng.choice([1, 2, 3]), "interlace": rng.random() < 0.3,
              "optimize": rng.random() < 0.5}
        if rng.random() < 0.6:
            kw["transparency"] = 0
        pil(frames, **kw)
    # Frames smaller than the screen, at offsets, with mixed disposal methods.
    for _ in range(12):
        args = ["convert"]
        for i in range(rng.randrange(2, 6)):
            tile = os.path.join(out, "tile%d.png" % i)
            w, h = (40, 30) if i == 0 else (rng.randrange(1, 30), rng.randrange(1, 25))
            im = picture(rng, w, h, "RGBA")
            a = np.array(im)
            a[:, :, 3] = np.where(a[:, :, 3] < 90, 0, 255)
            Image.fromarray(a, "RGBA").save(tile)
            page = "40x30+0+0" if i == 0 else "40x30+%d+%d" % (rng.randrange(40 - w + 1), rng.randrange(30 - h + 1))
            args += ["-dispose", rng.choice(["None", "Background", "Previous"]), "-delay",
                     str(rng.randrange(1, 30)), "-page", page, tile]
        path = os.path.join(out, "%03d.gif" % n)
        run(*args, "-loop", "0", path)
        save(path=path)
    for x in os.listdir(out):
        if x.startswith("tile"):
            os.remove(os.path.join(out, x))


def pillow_frames(data):
    """The frames of a WebP file as libwebp (through Pillow) decodes them."""
    im = Image.open(io.BytesIO(data))
    frames = []
    for i in range(getattr(im, "n_frames", 1)):
        im.seek(i)
        im.load()
        frames.append((im.convert("RGBA"), int(im.info.get("duration", 0))))
    return frames


def alpha_picture(rng, w, h):
    a = np.array(picture(rng, w, h, "RGBA"))
    kind = rng.randrange(3)
    if kind == 0:
        a[:, :, 3] = np.where(a[:, :, 3] < 128, 0, 255)
    elif kind == 1:
        a[:, :, 3] = np.where(a[:, :, 3] < 60, 0, a[:, :, 3])
    return Image.fromarray(a, "RGBA")


def gen_webp(rng, out):
    n = 0

    def save(data, dwebp=False):
        nonlocal n
        path = os.path.join(out, "%03d.webp" % n)
        n += 1
        open(path, "wb").write(data)
        if dwebp:
            png = path[:-5] + ".ref.png"
            run("dwebp", path, "-o", png)
            write_frames(path[:-5] + ".exp", [(Image.open(png), 0)])
            os.remove(png)
        else:
            write_frames(path[:-5] + ".exp", pillow_frames(data))

    def cwebp(im, *args):
        src = os.path.join(out, "source.png")
        im.save(src)
        save(run("cwebp", "-quiet", *args, src, "-o", "-"), dwebp=True)
        os.remove(src)

    # Lossless: every effort level uses other transforms and codes.
    for i, (w, h) in enumerate(SIZES + [(200, 150), (130, 97)]):
        for effort in (0, rng.randrange(1, 10), 9):
            im = picture(rng, w, h) if (i + effort) % 2 else alpha_picture(rng, w, h)
            cwebp(im, "-lossless", "-z", str(effort), "-exact")
        few = picture(rng, w, h).quantize(rng.choice([2, 3, 4, 13, 16, 100, 256])).convert("RGB")
        cwebp(few, "-lossless", "-m", str(rng.randrange(7)), "-q", str(rng.randrange(101)))
        cwebp(alpha_picture(rng, w, h), "-near_lossless", "60", "-q", "100")
    # Lossy, with and without alpha.
    for w, h in SIZES + [(200, 150), (130, 97)]:
        for _ in range(2):
            args = ["-q", str(rng.randrange(101)), "-m", str(rng.randrange(7)),
                    "-segments", str(rng.randrange(1, 5)), "-sharpness", str(rng.randrange(8)),
                    "-f", str(rng.randrange(101)), "-partition_limit", str(rng.randrange(101))]
            args.append(rng.choice(["-strong", "-nostrong"]))
            if rng.random() < 0.3:
                args.append("-af")
            cwebp(picture(rng, w, h), *args)
        cwebp(alpha_picture(rng, w, h), "-q", str(rng.randrange(101)), "-alpha_q",
              str(rng.choice([0, 40, 100])), "-alpha_filter", rng.choice(["none", "fast", "best"]),
              "-alpha_method", str(rng.randrange(2)))
    # Animations.
    for _ in range(14):
        w, h = rng.choice(SIZES[4:])
        count = rng.randrange(2, 6)
        base = alpha_picture(rng, w, h)
        frames = [base]
        for _ in range(count - 1):
            next_frame = frames[-1].copy()
            tile = alpha_picture(rng, rng.randrange(1, w + 1), rng.randrange(1, h + 1))
            next_frame.paste(tile, (rng.randrange(w), rng.randrange(h)))
            frames.append(next_frame if rng.random() < 0.8 else alpha_picture(rng, w, h))
        b = io.BytesIO()
        frames[0].save(b, "WEBP", save_all=True, append_images=frames[1:],
                       duration=[rng.randrange(1, 500) for _ in frames], loop=rng.randrange(3),
                       lossless=rng.random() < 0.5, quality=rng.randrange(20, 101),
                       allow_mixed=rng.random() < 0.3, minimize_size=rng.random() < 0.3)
        save(b.getvalue())
    # Frames at offsets with every blend and dispose mode, made by webpmux.
    for _ in range(14):
        args = ["webpmux"]
        for i in range(rng.randrange(2, 6)):
            w, h = (40, 30) if i == 0 else (rng.randrange(1, 30), rng.randrange(1, 25))
            tile = os.path.join(out, "tile%d.webp" % i)
            alpha_picture(rng, w, h).save(tile, "WEBP", lossless=rng.random() < 0.6, quality=80)
            x = 0 if i == 0 else 2 * rng.randrange((40 - w) // 2 + 1)
            y = 0 if i == 0 else 2 * rng.randrange((30 - h) // 2 + 1)
            args += ["-frame", tile, "+%d+%d+%d+%d%s" % (rng.randrange(1, 300), x, y, rng.randrange(2),
                                                         rng.choice(["+b", "-b"]))]
        run(*args, "-loop", "0", "-o", os.path.join(out, "anim.tmp"))
        data = open(os.path.join(out, "anim.tmp"), "rb").read()
        save(data)
    for x in os.listdir(out):
        if x.startswith("tile") or x == "anim.tmp":
            os.remove(os.path.join(out, x))


def color(rng):
    return rng.choice(["red", "navy", "gold", "teal", "black", "#3a7", "#c04080", "rgb(40,90,200)",
                       "#%06x" % rng.randrange(1 << 24), "currentColor"])


def paint(rng, grads):
    r = rng.random()
    if r < 0.15:
        return "none"
    if r < 0.4 and grads:
        return "url(#%s)" % rng.choice(grads)
    return color(rng)


def shape(rng, w, h, attrs):
    x, y = rng.randrange(w), rng.randrange(h)
    a, b = rng.randrange(5, w // 2 + 6), rng.randrange(5, h // 2 + 6)
    kind = rng.randrange(8)
    if kind == 0:
        rx = rng.choice(['', ' rx="4"', ' rx="9" ry="5"'])
        return '<rect x="%d" y="%d" width="%d" height="%d"%s %s/>' % (x - a // 2, y - b // 2, a, b, rx, attrs)
    if kind == 1:
        return '<circle cx="%d" cy="%d" r="%d" %s/>' % (x, y, a // 2 + 2, attrs)
    if kind == 2:
        return '<ellipse cx="%d" cy="%d" rx="%d" ry="%d" %s/>' % (x, y, a, b // 2 + 2, attrs)
    if kind == 3:
        return '<line x1="%d" y1="%d" x2="%d" y2="%d" %s/>' % (x, y, x + a, y + b, attrs)
    pts = " ".join("%d,%d" % (rng.randrange(w), rng.randrange(h)) for _ in range(rng.randrange(3, 7)))
    if kind == 4:
        return '<%s points="%s" %s/>' % (rng.choice(["polyline", "polygon"]), pts, attrs)
    d = "M%d %d" % (x, y)
    for _ in range(rng.randrange(2, 7)):
        n = lambda k: " ".join(str(rng.randrange(-w // 3, w // 3)) for _ in range(k))
        c = rng.choice("lhvcsqtazm")
        if c == "a":
            d += " a%d %d %d %d %d %s" % (a, b, rng.randrange(360), rng.randrange(2), rng.randrange(2), n(2))
        elif c == "z":
            d += "z"
        else:
            d += " %s%s" % (c, n({"l": 2, "h": 1, "v": 1, "c": 6, "s": 4, "q": 4, "t": 2, "m": 2}[c]))
    return '<path d="%s" %s/>' % (d, attrs)


def style_attrs(rng, grads):
    out = 'fill="%s"' % paint(rng, grads)
    if rng.random() < 0.6:
        out += ' stroke="%s" stroke-width="%s"' % (paint(rng, grads), rng.choice(["0.5", "1", "2.5", "6"]))
        if rng.random() < 0.4:
            out += ' stroke-linecap="%s"' % rng.choice(["round", "square", "butt"])
        if rng.random() < 0.4:
            out += ' stroke-linejoin="%s"' % rng.choice(["round", "bevel", "miter"])
        if rng.random() < 0.25:
            out += ' stroke-dasharray="%s"' % rng.choice(["4", "6 2", "8,3,2", "5 5 1"])
    if rng.random() < 0.3:
        out += ' fill-opacity="%.2f"' % rng.random()
    if rng.random() < 0.2:
        out += ' stroke-opacity="%.2f"' % rng.random()
    if rng.random() < 0.2:
        out += ' fill-rule="evenodd"'
    if rng.random() < 0.15:
        out += ' opacity="%.2f"' % rng.random()
    return out


def transform(rng, w, h):
    return rng.choice(['translate(%d,%d)' % (rng.randrange(-10, 20), rng.randrange(-10, 20)),
                       'rotate(%d %d %d)' % (rng.randrange(360), w // 2, h // 2),
                       'scale(%.2f,%.2f)' % (rng.uniform(.5, 1.5), rng.uniform(.5, 1.5)),
                       'skewX(%d)' % rng.randrange(-30, 30), 'skewY(%d)' % rng.randrange(-20, 20),
                       'matrix(0.9 0.2 -0.3 1.1 5 -3)', 'translate(10 5) rotate(20) scale(0.8)'])


def gradient(rng, name, w, h):
    stops = "".join('<stop offset="%d%%" stop-color="%s"%s/>'
                    % (o, color(rng), ' stop-opacity="0.5"' if rng.random() < 0.2 else "")
                    for o in sorted(rng.sample(range(101), rng.randrange(2, 5))))
    extra = ""
    if rng.random() < 0.3:
        extra = ' gradientTransform="rotate(%d)"' % rng.randrange(-60, 60)
    if rng.random() < 0.5:
        if rng.random() < 0.5:
            geo = 'x1="0" y1="0" x2="%d%%" y2="%d%%"' % (rng.randrange(20, 101), rng.randrange(101))
        else:
            geo = 'gradientUnits="userSpaceOnUse" x1="%d" y1="0" x2="%d" y2="%d"' % (w // 4, w, h)
        return '<linearGradient id="%s" %s%s>%s</linearGradient>' % (name, geo, extra, stops)
    if rng.random() < 0.5:
        geo = 'cx="%d%%" cy="%d%%" r="%d%%"' % (rng.randrange(30, 70), rng.randrange(30, 70), rng.randrange(30, 90))
    else:
        geo = 'gradientUnits="userSpaceOnUse" cx="%d" cy="%d" r="%d"' % (w // 2, h // 2, w // 2)
    return '<radialGradient id="%s" %s%s>%s</radialGradient>' % (name, geo, extra, stops)


def scene(rng):
    w, h = rng.randrange(60, 140), rng.randrange(50, 110)
    grads = ["g%d" % i for i in range(rng.randrange(0, 3))]
    defs = "".join(gradient(rng, g, w, h) for g in grads)
    # librsvg joins the children of a clip path into one path, where SVG asks
    # for their union, so the two children here never overlap.
    second = rng.choice(['<rect x="0" y="0" width="%d" height="%d"/>' % (w // 8, h),
                         '<polygon points="0,0 %d,0 0,%d"/>' % (w // 6, h // 2), ""])
    defs += '<clipPath id="clip"><circle cx="%d" cy="%d" r="%d"/>%s</clipPath>' % (
        w // 2, h // 2, h // 3 + 3, second)
    defs += '<symbol id="sym" viewBox="0 0 %d %d">%s</symbol>' % (w, h, shape(rng, w, h, 'fill="teal"'))
    body = []
    if rng.random() < 0.3:
        body.append('<style>.a{fill:%s;stroke:#222} rect{stroke-width:2} #one{fill:%s}</style>'
                    % (color(rng), color(rng)))
    for i in range(rng.randrange(3, 9)):
        r = rng.random()
        if r < 0.55:
            extra = ""
            if rng.random() < 0.25:
                extra = ' transform="%s"' % transform(rng, w, h)
            if rng.random() < 0.1:
                extra += ' class="a"'
            body.append(shape(rng, w, h, style_attrs(rng, grads) + extra))
        elif r < 0.75:
            extra = ' transform="%s"' % transform(rng, w, h) if rng.random() < 0.5 else ""
            if rng.random() < 0.4:
                extra += ' opacity="%.2f"' % rng.random()
            if rng.random() < 0.4:
                extra += ' clip-path="url(#clip)"'
            body.append('<g style="color:%s;%s"%s>%s%s</g>' % (
                rng.choice(["purple", "olive"]), "stroke:#000" if rng.random() < 0.3 else "", extra,
                shape(rng, w, h, style_attrs(rng, grads)), shape(rng, w, h, "")))
        elif r < 0.85:
            body.append('<use href="#sym" x="%d" y="%d" width="%d" height="%d"/>' % (
                rng.randrange(w // 2), rng.randrange(h // 2), w // 2, h // 2))
        elif r < 0.93:
            body.append('<svg x="%d" y="%d" width="%d" height="%d" viewBox="0 0 50 50" '
                        'preserveAspectRatio="%s">%s</svg>' % (
                            rng.randrange(w // 2), rng.randrange(h // 2), w // 2, h // 2,
                            rng.choice(["xMidYMid meet", "xMinYMax slice", "none", "xMaxYMin meet"]),
                            shape(rng, 50, 50, style_attrs(rng, grads))))
        else:
            body.append(shape(rng, w, h, 'id="one" clip-path="url(#clip)"'))
    box = ' viewBox="0 0 %d %d"' % (w, h)
    scale = rng.choice([1, 1, 1.5, 2])
    return ('<svg xmlns="http://www.w3.org/2000/svg" width="%d" height="%d"%s><defs>%s</defs>%s</svg>'
            % (w * scale, h * scale, box, defs, "".join(body)))


def gen_svg(rng, out):
    documents = [scene(rng) for _ in range(120)]
    # Text, with one font file for both renderers.
    for i in range(6):
        documents.append(
            '<svg xmlns="http://www.w3.org/2000/svg" width="220" height="80" font-family="DejaVu Sans">'
            '<text x="%d" y="30" font-size="%d">Sales 2024 (%%)</text>'
            '<text x="110" y="70" font-size="14" text-anchor="%s" fill="navy">Axis <tspan fill="red">%d</tspan></text>'
            '</svg>' % (rng.randrange(20), rng.randrange(12, 24), ["start", "middle", "end"][i % 3],
                        rng.randrange(1000)))
    for n, text in enumerate(documents):
        path = os.path.join(out, "%03d.svg" % n)
        open(path, "w").write(text)
        png = run("rsvg-convert", path)
        write_frames(path[:-4] + ".exp", [(Image.open(io.BytesIO(png)), 0)])


def close_enough(a, b):
    """Antialiasing differs between renderers, so compare premultiplied pixels."""
    def premultiply(x):
        return np.concatenate([x[:, :, :3] * x[:, :, 3:] // 255, x[:, :, 3:]], -1)
    d = np.abs(premultiply(a) - premultiply(b)).max(-1)
    return float(d.mean()), float((d > 48).mean())


GENERATORS = {"jpeg": gen_jpeg, "gif": gen_gif, "webp": gen_webp, "svg": gen_svg}
# Largest allowed difference per channel.
TOLERANCE = {"jpeg": 1, "gif": 0, "webp": 0}
# For SVG: largest mean difference and largest share of pixels off by more than 48.
SVG_MEAN, SVG_SHARE = 2.5, 0.012


def check(directory, fmt):
    tamper = os.environ.get("NL_TAMPER")
    total = bad = worst = 0
    worst_mean = worst_share = 0.0
    names = sorted(x for x in os.listdir(directory) if x.endswith(".exp"))
    for name in names:
        total += 1
        stem = os.path.join(directory, name[:-4])
        expected = read_frames(stem + ".exp")
        if tamper and total == 1:
            if fmt == "svg":
                expected[0][0][:] = 255 - expected[0][0]
            else:
                expected[0][0][0, 0] ^= 128
        try:
            got = read_frames(stem + ".out")
        except OSError:
            got = []
        ok = len(got) == len(expected)
        if ok:
            for (a, da), (b, db) in zip(expected, got):
                if a.shape != b.shape or da != db:
                    ok = False
                    break
                if fmt == "svg":
                    mean, share = close_enough(a, b)
                    worst_mean, worst_share = max(worst_mean, mean), max(worst_share, share)
                    if mean > SVG_MEAN or share > SVG_SHARE:
                        ok = False
                        print("  %s: mean %.2f, share %.4f" % (name[:-4], mean, share))
                    continue
                d = np.abs(a - b)
                # The colour of a transparent pixel does not matter.
                d[(a[:, :, 3] == 0) & (b[:, :, 3] == 0)] = 0
                worst = max(worst, int(d.max()))
                if d.max() > TOLERANCE[fmt]:
                    ok = False
        if not ok:
            bad += 1
            if bad <= 5:
                print("  differs: %s (%d/%d frames)" % (name[:-4], len(got), len(expected)))
    if fmt == "svg":
        print("compare svg: %d files, %d wrong, largest mean %.2f, largest share %.4f"
              % (total, bad, worst_mean, worst_share))
        return 1 if bad or not total else 0
    print("compare %s: %d files, %d wrong, largest difference %d" % (fmt, total, bad, worst))
    return 1 if bad or not total else 0


def main():
    if sys.argv[1] == "gen":
        seed, out, fmt = int(sys.argv[2]), sys.argv[3], sys.argv[4]
        GENERATORS[fmt](random.Random("%d %s" % (seed, fmt)), out)
        return 0
    return check(sys.argv[2], sys.argv[3])


if __name__ == "__main__":
    sys.exit(main())
