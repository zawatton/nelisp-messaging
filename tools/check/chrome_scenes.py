"""The scenes of chrome-canvas-check.sh, as worker commands.

Limits: flat is the largest difference allowed where Chrome's 5x5 neighbourhood
is one colour, edge the difference above which a pixel counts as an outlier,
outliers the share of such pixels, mean the mean difference per pixel, slack
the tolerance of numeric query results."""
import os
import struct
import zlib


def scene(name, commands, width=200, height=150, background=None, flat=2, edge=48,
          outliers=0.004, mean=0.8, slack=0.01):
    s = dict(name=name, width=width, height=height, commands=commands, flat=flat, edge=edge,
             outliers=outliers, mean=mean, slack=slack)
    if background:
        s["background"] = background
    return s


def linear(coords, *stops):
    return {"type": "linear", "coords": coords, "stops": [list(s) for s in stops]}


def basic():
    return [["fillStyle", "#e76f51"], ["beginPath"], ["arc", 60, 60, 45, 0, 7], ["fill"],
            ["strokeStyle", "#264653"], ["lineWidth", 6], ["lineJoin", "round"],
            ["beginPath"], ["moveTo", 20, 130], ["lineTo", 90, 90], ["bezierCurveTo", 120, 40, 160, 160, 190, 110],
            ["stroke"],
            ["fillStyle", linear([100, 0, 190, 0], (0, "#00f"), (1, "#0f0"))], ["fillRect", 100.5, 10.5, 90, 40],
            ["globalAlpha", 0.5], ["fillStyle", "#80f"], ["fillRect", 40, 40, 100, 40]]


def first(*paths):
    for p in paths:
        if os.path.isfile(p):
            return os.path.realpath(p)
    return None


LATIN = first("/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf",
              "/usr/share/fonts/truetype/liberation/LiberationSans-Regular.ttf",
              "/usr/share/fonts/TTF/DejaVuSans.ttf")
JAPANESE = first("/usr/share/fonts/truetype/fonts-japanese-gothic.ttf",
                 "/usr/share/fonts/opentype/ipaexfont-gothic/ipaexg.ttf",
                 "/usr/share/fonts/truetype/droid/DroidSansFallbackFull.ttf")


def stamp(path, w=16, h=12):
    """A small picture with transparency, written as PNG."""
    rows = b""
    for y in range(h):
        rows += b"\0"
        for x in range(w):
            if (x // 4 + y // 4) % 2:
                rows += bytes((255 * x // w, 255 * y // h, 160, 255))
            elif x < w // 2:
                rows += bytes((30, 30, 30, 255))
            else:
                rows += bytes((250, 200, 0, 128))

    def chunk(kind, body):
        return struct.pack(">I", len(body)) + kind + body + struct.pack(">I", zlib.crc32(kind + body))
    with open(path, "wb") as f:
        f.write(b"\x89PNG\r\n\x1a\n" + chunk(b"IHDR", struct.pack(">IIBBBBB", w, h, 8, 6, 0, 0, 0))
                + chunk(b"IDAT", zlib.compress(rows)) + chunk(b"IEND", b""))
    return path


MODES = """source-over destination-over source-in destination-in source-out destination-out
source-atop destination-atop xor copy lighter multiply screen overlay darken lighten color-dodge
color-burn hard-light soft-light difference exclusion hue saturation color luminosity""".split()


def composite():
    c = []
    for i, mode in enumerate(MODES):
        x, y = 48 * (i % 7), 48 * (i // 7)
        c += [["save"], ["beginPath"], ["rect", x + 1, y + 1, 46, 46], ["clip"],
              ["fillStyle", linear([x, y, x + 48, y], (0, "#2060e0"), (1, "rgba(240,220,40,0.9)"))],
              ["fillRect", x + 2, y + 2, 30, 30],
              ["globalCompositeOperation", mode], ["globalAlpha", 0.8],
              ["fillStyle", "#e05080"], ["beginPath"], ["arc", x + 30, y + 30, 15, 0, 7], ["fill"],
              ["fillStyle", "rgba(40,200,90,0.5)"], ["fillRect", x + 6, y + 26, 20, 14],
              ["restore"]]
    return c


def composite_open(image):
    """Without a clip: a clearing mode reaches the whole canvas."""
    return [["fillStyle", "#369"], ["fillRect", 10, 10, 120, 100],
            ["globalCompositeOperation", "destination-atop"],
            ["drawImage", image, 40, 30, 96, 72],
            ["globalCompositeOperation", "xor"], ["strokeStyle", "#c33"], ["lineWidth", 9],
            ["strokeRect", 30, 20, 140, 90],
            ["globalCompositeOperation", "destination-over"], ["fillStyle", "#fe8"],
            ["fillRect", 0, 100, 200, 50]]


def image_data():
    data = []
    for y in range(8):
        for x in range(10):
            data += [x * 25, y * 30, 128, 255 if x % 3 else 160]
    d = {"width": 10, "height": 8, "data": data}
    return [["fillStyle", "#e76f51"], ["beginPath"], ["arc", 40, 40, 30, 0, 7], ["fill"],
            ["globalAlpha", 0.6], ["fillStyle", "#264653"], ["fillRect", 20, 20, 60, 15],
            ["copyImageData", 10, 10, 60, 60, 90, 20],
            ["copyImageData", -10, -5, 70, 70, 20, 80, 15, 15, 40, 30],
            ["copyImageData", 0, 0, 50, 50, 170, 120],
            ["putImageData", d, 150, 80], ["putImageData", d, 130, 100, 8, 6, -5, -4]]


def path2d():
    heart = {"path": "M30 60 C 5 40 5 15 20 12 Q 28 10 30 24 q 2-14 12-12 s 14 14 4 30 L30 60z"
             " m40-48 h20v20h-20z M100 20 a15 10 30 1 0 25 12 A 8 8 0 0 1 140 45 t 20 5 T170 20"}
    built = {"path": [["moveTo", 0, 0], ["arcTo", 40, 0, 40, 40, 15], ["lineTo", 40, 40],
                      ["closePath"], ["addPath", {"path": "M0 30h10v10h-10z"}, [1, 0, 0, 1, 5, 5]]]}
    return [["fillStyle", "#2a9d8f"], ["fill", heart, "evenodd"], ["lineWidth", 2], ["stroke", heart],
            ["save"], ["translate", 20, 75], ["scale", 1.5, 1.2], ["rotate", 0.1],
            ["fillStyle", "#e9c46a"], ["fill", built], ["stroke", built],
            ["getTransform"], ["restore"],
            ["save"], ["clip", {"path": "M110 70 h80 v70 h-80z"}], ["fillStyle", "#e76f51"],
            ["beginPath"], ["arc", 115, 80, 45, 0, 7], ["fill"], ["restore"],
            ["beginPath"], ["moveTo", 100, 140], ["arcTo", 100, 90, 190, 90, 30], ["arcTo", 190, 90, 190, 140, 20],
            ["setLineDash", [8, 4, 2]], ["getLineDash"], ["lineWidth", 5], ["stroke"],
            ["isPointInPath", 130, 120], ["isPointInPath", 101, 93], ["isPointInStroke", 100, 138],
            ["isPointInStroke", 100, 130], ["isPointInStroke", 130, 130],
            ["isPointInPath", heart, 30, 30], ["isPointInPath", heart, 80, 22, "evenodd"],
            ["isPointInStroke", heart, 70, 20], ["isPointInPath", heart, 5, 5]]


def pattern(image):
    def p(repeat, transform=None):
        v = {"type": "pattern", "image": image, "repeat": repeat}
        if transform:
            v["transform"] = transform
        return v
    conic = {"type": "conic", "coords": [0.5, 150, 110],
             "stops": [[0, "#f00"], [0.33, "#0f0"], [0.66, "#00f"], [1, "#ff0"]]}
    c = []
    for i, repeat in enumerate(("repeat", "repeat-x", "repeat-y", "no-repeat")):
        x = 50 * i
        c += [["save"], ["translate", x + 3, 5], ["fillStyle", p(repeat)], ["fillRect", 0, 0, 44, 44],
              ["restore"]]
    c += [["fillStyle", p("repeat", [2, 0.5, -0.3, 1.5, 7, 3])], ["beginPath"], ["arc", 45, 100, 40, 0, 7],
          ["fill"], ["strokeStyle", p("repeat")], ["lineWidth", 10], ["strokeRect", 8, 62, 74, 76],
          ["fillStyle", conic], ["beginPath"], ["arc", 150, 105, 40, 0, 7], ["fill"]]
    return c


def shadow(image):
    return [["shadowColor", "rgba(0,0,0,0.7)"], ["shadowOffsetX", 8], ["shadowOffsetY", 6],
            ["fillStyle", "#e76f51"], ["fillRect", 10, 10, 40, 30],
            ["shadowBlur", 4], ["fillRect", 70, 10, 40, 30],
            ["shadowBlur", 16], ["fillRect", 130, 10, 40, 30],
            ["shadowColor", "#2060e0"], ["shadowBlur", 8], ["globalAlpha", 0.7],
            ["beginPath"], ["arc", 40, 85, 22, 0, 7], ["fill"], ["globalAlpha", 1],
            ["shadowBlur", 2], ["shadowOffsetX", -5.5], ["shadowOffsetY", 4.5],
            ["drawImage", image, 80, 65, 48, 36],
            ["font", "40px", [LATIN]], ["shadowBlur", 5], ["shadowColor", "#000"], ["fillText", "Ag", 140, 100],
            ["shadowOffsetX", 0], ["shadowOffsetY", 0], ["shadowBlur", 24], ["shadowColor", "#080"],
            ["strokeStyle", "#fff"], ["lineWidth", 6], ["strokeRect", 30, 120, 140, 15]]


FILTERS = ["none", "blur(3px)", "brightness(150%)", "contrast(2)", "drop-shadow(5px 4px 2px #0008)",
           "grayscale(1)", "hue-rotate(120deg)", "invert(80%)", "opacity(0.4)", "saturate(3)",
           "sepia(1)", "grayscale(50%) blur(1px) drop-shadow(-4px 3px 0 red)"]


def filters(image):
    c = []
    for i, f in enumerate(FILTERS):
        x, y = 60 * (i % 4), 55 * (i // 4)
        c += [["filter", f], ["fillStyle", "#d9603a"], ["fillRect", x + 8, y + 8, 28, 28],
              ["drawImage", image, x + 22, y + 22, 32, 24]]
    return c


def blurs():
    return [["filter", "blur(1px)"], ["fillRect", 10, 10, 30, 30], ["filter", "blur(5px)"],
            ["fillRect", 60, 10, 40, 40], ["filter", "blur(12px)"], ["fillRect", 130, 30, 40, 80],
            ["filter", "blur(2px)"], ["fillStyle", "#c22"], ["beginPath"], ["arc", 50, 100, 30, 0, 7], ["fill"]]


def text():
    f = ["font", "24px", [LATIN, JAPANESE]]
    c = [f, ["fontKerning", "normal"], ["fillText", "Hello, AVATAR", 5, 25], ["fontKerning", "none"],
         ["measureText", "AVATAR To. Wa"], ["fontKerning", "normal"], ["measureText", "AVATAR To. Wa"],
         ["fillText", "AVATAR To. Wa", 5, 52], ["letterSpacing", "3px"], ["wordSpacing", "10px"],
         ["measureText", "ab cd 日本"], ["fillText", "ab cd 日本", 5, 80],
         ["letterSpacing", "0px"], ["wordSpacing", "0px"], ["textAlign", "center"],
         ["measureText", "中央 center"], ["fillText", "中央 center", 130, 105], ["textAlign", "end"],
         ["fillText", "end", 195, 25], ["textAlign", "start"]]
    for i, baseline in enumerate(("top", "hanging", "middle", "alphabetic", "ideographic", "bottom")):
        c += [["textBaseline", baseline], ["fillText", "Ag字", 5 + 33 * i, 128], ["measureText", "Ag字"]]
    c += [["strokeStyle", "#c00"], ["beginPath"], ["moveTo", 0, 128.5], ["lineTo", 200, 128.5], ["stroke"]]
    return c


def smoothing(image):
    c = []
    for i, quality in enumerate(("low", "medium", "high")):
        c += [["imageSmoothingQuality", quality], ["drawImage", image, 5 + 65 * i, 5, 58, 45],
              ["drawImage", image, 5 + 65 * i, 60, 9, 7]]
    c += [["imageSmoothingEnabled", False], ["drawImage", image, 4, 4, 8, 6, 5, 90, 58, 45]]
    return c


def combined(image):
    return [["fillStyle", "#8ab"], ["fillRect", 0, 0, 200, 75],
            ["save"], ["beginPath"], ["rect", 5, 5, 190, 140], ["clip"], ["translate", 100, 75],
            ["rotate", 0.3], ["globalAlpha", 0.7], ["shadowColor", "#000a"], ["shadowBlur", 9],
            ["shadowOffsetX", 7], ["shadowOffsetY", 9], ["globalCompositeOperation", "multiply"],
            ["fillStyle", "#fc3"], ["fillRect", -70, -40, 80, 60], ["globalCompositeOperation", "source-over"],
            ["filter", "drop-shadow(-6px 5px 2px #06c) brightness(1.2)"],
            ["drawImage", image, -10, -20, 64, 48], ["restore"],
            # A shape outside the canvas casts its shadow into it.
            ["shadowColor", "#a00"], ["shadowOffsetY", -60], ["shadowBlur", 6], ["fillRect", 20, 155, 50, 30],
            # An empty path still clears in a clearing mode.
            ["shadowColor", "transparent"], ["save"], ["beginPath"], ["rect", 150, 100, 40, 40], ["clip"],
            ["globalCompositeOperation", "source-in"], ["beginPath"], ["fill"], ["restore"]]


def scenes(tmp):
    image = stamp(os.path.join(tmp, "stamp.png"))
    out = [scene("basic", basic(), background="#ffffff"),
           scene("composite", composite(), width=336, height=192),
           scene("composite-open", composite_open(image)),
           scene("image-data", image_data()),
           scene("path2d", path2d()),
           scene("pattern", pattern(image)),
           scene("shadow", shadow(image), background="#ffffff"),
           scene("filter", filters(image), width=240, height=165),
           scene("blur", blurs(), background="#ffffff"),
           scene("smoothing", smoothing(image), flat=8),
           scene("combined", combined(image), background="#ffffff")]
    if LATIN and JAPANESE:
        # Chrome adjusts the gamma of glyph edges, so only flat ink is exact.
        out.append(scene("text", text(), background="#ffffff", slack=1.01, edge=96,
                         outliers=0.01, mean=4.0))
        base = [["font", "40px", [LATIN]]]
        for i, name in enumerate(("top", "hanging", "middle", "bottom")):
            base += [["textBaseline", name], ["fillText", "Hx", 5 + 50 * i, 70]]
        out.append(scene("baseline", base, height=140, background="#ffffff", edge=128,
                         outliers=0.004, mean=2.0))
    return out
