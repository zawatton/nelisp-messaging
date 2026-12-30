#!/usr/bin/env python3
"""Independent PNG check for nl-canvas, with zlib and struct only.

png.py make DIR    write pictures with every filter and several deflate kinds
png.py check DIR   compare the hashes in DIR/hashes.txt (written by Lisp) with
                   our own decoding of the same files
"""
import hashlib
import os
import random
import struct
import sys
import zlib

MAGIC = b"\x89PNG\r\n\x1a\n"
CHANNELS = {0: 1, 2: 3, 3: 1, 4: 2, 6: 4}


def chunk(kind, data):
    return struct.pack(">I", len(data)) + kind + data + struct.pack(">I", zlib.crc32(kind + data))


def paeth(a, b, c):
    p = a + b - c
    pa, pb, pc = abs(p - a), abs(p - b), abs(p - c)
    return a if pa <= pb and pa <= pc else b if pb <= pc else c


def filtered(rows, bpp):
    out, prior = bytearray(), bytes(len(rows[0]))
    for y, row in enumerate(rows):
        kind = y % 5
        out.append(kind)
        for i, v in enumerate(row):
            a = row[i - bpp] if i >= bpp else 0
            b = prior[i]
            c = prior[i - bpp] if i >= bpp else 0
            out.append((v - (0, a, b, (a + b) // 2, paeth(a, b, c))[kind]) & 255)
        prior = row
    return bytes(out)


def decode(data):
    assert data[:8] == MAGIC, "magic"
    pos, idat, chunks = 8, b"", {}
    while pos < len(data):
        length = struct.unpack(">I", data[pos:pos + 4])[0]
        kind, body = data[pos + 4:pos + 8], data[pos + 8:pos + 8 + length]
        assert struct.unpack(">I", data[pos + 8 + length:pos + 12 + length])[0] == zlib.crc32(kind + body), "crc"
        if kind == b"IDAT":
            idat += body
        else:
            chunks[kind] = body
        pos += 12 + length
    w, h, depth, color, _, _, lace = struct.unpack(">IIBBBBB", chunks[b"IHDR"])
    assert depth == 8 and lace == 0, "kind"
    n = CHANNELS[color]
    raw = zlib.decompress(idat)
    stride = w * n
    assert len(raw) == h * (stride + 1), "size"
    prior, out = bytearray(stride), bytearray()
    for y in range(h):
        kind = raw[y * (stride + 1)]
        row = bytearray(raw[y * (stride + 1) + 1:(y + 1) * (stride + 1)])
        for i in range(stride):
            a = row[i - n] if i >= n else 0
            b = prior[i]
            c = prior[i - n] if i >= n else 0
            row[i] = (row[i] + (0, a, b, (a + b) // 2, paeth(a, b, c))[kind]) & 255
        prior = row
        for x in range(w):
            p = row[x * n:(x + 1) * n]
            if color == 6:
                out += p
            elif color == 2:
                out += bytes(p) + b"\xff"
            elif color == 0:
                out += bytes((p[0], p[0], p[0], 255))
            elif color == 4:
                out += bytes((p[0], p[0], p[0], p[1]))
            else:
                i, trns = p[0], chunks.get(b"tRNS", b"")
                out += chunks[b"PLTE"][3 * i:3 * i + 3] + bytes((trns[i] if i < len(trns) else 255,))
    return w, h, bytes(out)


def make(directory):
    rng = random.Random(5)
    for name, color, level, strategy in (("rgba", 6, 9, 0), ("rgb", 2, 6, 0), ("grey", 0, 1, 0),
                                         ("greya", 4, 9, zlib.Z_FIXED), ("pal", 3, 9, 0),
                                         ("stored", 6, 0, 0)):
        w, h, n = 61, 47, CHANNELS[color]
        rows = []
        for y in range(h):
            row = bytearray()
            for x in range(w):
                for k in range(n):
                    v = (x * (k + 3) + y * 5) % 256 if y % 7 else rng.randrange(256)
                    row.append(v % 16 if color == 3 else v)
            rows.append(bytes(row))
        extra = b""
        if color == 3:
            extra = chunk(b"PLTE", bytes(rng.randrange(256) for _ in range(48))) + chunk(b"tRNS", bytes((0, 90)))
        co = zlib.compressobj(level, zlib.DEFLATED, 15, 8, strategy)
        stream = co.compress(filtered(rows, n)) + co.flush()
        with open(os.path.join(directory, "py-%s.png" % name), "wb") as f:
            f.write(MAGIC + chunk(b"IHDR", struct.pack(">IIBBBBB", w, h, 8, color, 0, 0, 0))
                    + extra + chunk(b"IDAT", stream) + chunk(b"IEND", b""))


def check(directory):
    bad = count = 0
    with open(os.path.join(directory, "hashes.txt")) as f:
        for line in f:
            name, expected = line.split()
            with open(os.path.join(directory, name), "rb") as png:
                got = hashlib.sha256(decode(png.read())[2]).hexdigest()
            count += 1
            if got != expected:
                bad += 1
                print("differs:", name)
    print("png: %d pictures, %d differ" % (count, bad))
    return 1 if bad or not count else 0


if __name__ == "__main__":
    if sys.argv[1] == "make":
        make(sys.argv[2])
    else:
        sys.exit(check(sys.argv[2]))
