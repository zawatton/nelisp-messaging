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


GENERATORS = {"jpeg": gen_jpeg, "gif": gen_gif, "webp": gen_webp}
# Largest allowed difference per channel.
TOLERANCE = {"jpeg": 1, "gif": 0, "webp": 0}


def check(directory, fmt):
    tamper = os.environ.get("NL_TAMPER")
    total = bad = worst = 0
    names = sorted(x for x in os.listdir(directory) if x.endswith(".exp"))
    for name in names:
        total += 1
        stem = os.path.join(directory, name[:-4])
        expected = read_frames(stem + ".exp")
        if tamper and total == 1:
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
