#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Write nl-image-data.el: small pictures and their pixels.

The pictures are made by independent encoders and the expected pixels come
from independent decoders (Pillow with libjpeg-turbo and libwebp).  Run from
this directory: python3 make-data.py
"""
import base64
import hashlib
import io
import random

from PIL import Image

import compare


def b64(data):
    return base64.b64encode(data).decode()


def save(im, fmt, **kw):
    out = io.BytesIO()
    im.save(out, fmt, **kw)
    return out.getvalue()


def frames_of(data):
    im = Image.open(io.BytesIO(data))
    frames = []
    for i in range(getattr(im, "n_frames", 1)):
        im.seek(i)
        im.load()
        rgba = bytearray(im.convert("RGBA").tobytes())
        for at in range(0, len(rgba), 4):
            if rgba[at + 3] == 0:
                rgba[at:at + 3] = b"\0\0\0"
        frames.append((int(im.info.get("duration", 0)), bytes(rgba)))
    return im.size, frames


def cases():
    rng = random.Random(7)

    def pic(w, h, mode="RGB"):
        return compare.picture(rng, w, h, mode)

    ppm = compare.ppm(pic(19, 11))
    yield "jpeg-420", save(pic(19, 11), "JPEG", quality=80, subsampling=2)
    yield "jpeg-444", save(pic(9, 7), "JPEG", quality=95, subsampling=0)
    yield "jpeg-grey", save(pic(11, 13, "L"), "JPEG", quality=70)
    yield "jpeg-progressive", save(pic(23, 17), "JPEG", quality=75, progressive=True)
    yield "jpeg-cmyk", save(pic(10, 6, "CMYK"), "JPEG", quality=90)
    yield "jpeg-restart", compare.run("cjpeg", "-restart", "1B", "-sample", "1x2", stdin=ppm)
    yield "jpeg-rgb", compare.run("cjpeg", "-rgb", stdin=ppm)

    def pal(w, h):
        return pic(w, h).quantize(16)

    yield "gif-interlaced", save(pal(13, 17), "GIF", interlace=True, transparency=3)
    for name, disposal in (("gif-keep", 1), ("gif-background", 2), ("gif-previous", 3)):
        yield name, save(pal(12, 10), "GIF", save_all=True, append_images=[pal(12, 10), pal(12, 10)],
                         duration=[40, 70, 100], loop=2, disposal=disposal, transparency=0)

    def alpha(w, h):
        return compare.alpha_picture(rng, w, h)

    yield "webp-lossless", save(alpha(21, 14), "WEBP", lossless=True, exact=True)
    yield "webp-indexed", save(pic(15, 9).quantize(5).convert("RGB"), "WEBP", lossless=True)
    yield "webp-lossy", save(pic(35, 27), "WEBP", quality=60)
    yield "webp-lossy-alpha", save(alpha(18, 20), "WEBP", quality=80)
    yield "webp-animation", save(alpha(16, 12), "WEBP", save_all=True, append_images=[alpha(16, 12), alpha(16, 12)],
                                 duration=[30, 60, 90], loop=4, lossless=True)


SVG = """<svg xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink"
 width="80" height="60" viewBox="0 0 40 30">
<style>.hot{fill:#c00} #tri{fill:rgb(0,128,0)}</style>
<defs><linearGradient id="g" x1="0" x2="1" y1="0" y2="0"><stop offset="0" stop-color="blue"/>
<stop offset="1" stop-color="white"/></linearGradient>
<radialGradient id="r"><stop offset="0" stop-color="black"/><stop offset="1" stop-color="orange"/></radialGradient>
<clipPath id="c"><circle cx="31" cy="21" r="7"/></clipPath><rect id="sq" width="6" height="6"/></defs>
<rect class="hot" x="1" y="1" width="10" height="8"/>
<rect x="13" y="1" width="26" height="8" fill="url(#g)"/>
<path id="tri" d="M2 28 L12 12 L22 28 Z" stroke="navy" stroke-width="2"/>
<g clip-path="url(#c)"><rect x="20" y="10" width="20" height="20" fill="url(#r)"/></g>
<g transform="translate(14 11)" opacity="0.5" fill="purple"><use xlink:href="#sq"/><use href="#sq" x="3" y="3"/></g>
<ellipse cx="7" cy="13" rx="5" ry="2.5" style="fill:gold;fill-opacity:.6"/>
</svg>"""


def svg_samples(data):
    """Pixels of rsvg-convert where the neighbourhood is nearly flat."""
    png = compare.run("rsvg-convert", stdin=data)
    im = Image.open(io.BytesIO(png)).convert("RGBA")
    out = []
    for y in range(2, im.height - 2, 3):
        for x in range(2, im.width - 2, 3):
            around = [im.getpixel((x + i, y + j)) for i in (-1, 0, 1) for j in (-1, 0, 1)]
            if all(max(c) - min(c) <= 12 for c in zip(*around)):
                out.append((x, y) + im.getpixel((x, y)))
    return im.size, out


def main():
    lines = [";;; nl-image-data.el --- Test pictures, written by make-data.py  -*- lexical-binding: t; -*-",
             "", ";; SPDX-License-Identifier: GPL-3.0-or-later", "", ";;; Code:", "",
             ";; (NAME WIDTH HEIGHT BYTES (DELAY . SHA-256-OF-RGBA)...), BYTES in base64.",
             "(defconst nl-image-data-cases", "  '("]
    for name, data in cases():
        size, frames = frames_of(data)
        lines.append("    (%s %d %d" % (name, size[0], size[1]))
        text = b64(data)
        lines.append('     "%s"' % "\\\n".join(text[i:i + 100] for i in range(0, len(text), 100)))
        for delay, rgba in frames:
            lines.append('     (%d . "%s")' % (delay, hashlib.sha256(rgba).hexdigest()))
        lines.append("     )")
    lines += ["    ))", "",
              ";; (WIDTH HEIGHT DOCUMENT (X Y R G B A)...) with pixels of rsvg-convert.",
              "(defconst nl-image-data-svg", "  '("]
    size, samples = svg_samples(SVG.encode())
    lines.append('    %d %d "%s"' % (size[0], size[1], SVG.replace("\\", "\\\\").replace('"', '\\"')))
    lines += ["    " + " ".join("(%d %d %d %d %d %d)" % s for s in samples[i:i + 4])
              for i in range(0, len(samples), 4)]
    lines += ["    ))", "", "(provide 'nl-image-data)", ";;; nl-image-data.el ends here", ""]
    open("nl-image-data.el", "w").write("\n".join(lines))


if __name__ == "__main__":
    main()
