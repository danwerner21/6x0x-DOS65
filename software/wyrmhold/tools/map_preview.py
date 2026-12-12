#!/usr/bin/env python3
"""Render a Wyrmhold map to a PNG with the game's own tile art and palette.

    py -I tools/map_preview.py OUT.png                   the overworld (world.asm ow_src)
    py -I tools/map_preview.py OUT.png --rows FILE.txt   a draft: one 64-char row per line
    py -I tools/map_preview.py OUT.png --view X Y        only the 20x10 tiles the game
                                                         shows with the hero at X,Y
    py -I tools/map_preview.py OUT.png --scale N         N screen pixels per art pixel
    py -I tools/map_preview.py OUT.png --place NAME      an interior: eastmere, valehaven,
                                                         dung, castle or shrine

Tiles come from art/tiles.txt after the packer's per-cell color reduction,
so the colors are the ones the card shows.  Grass, forest, mountain and
water use their second art where (x xor y) is odd, as the renderer does
(video.asm, tile_variant).  An interior takes its art from its row of
interior_tile_mt in world.asm, as the renderer does.
"""
from __future__ import annotations

import os
import re
import struct
import sys
import zlib

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.normpath(os.path.join(HERE, ".."))
sys.path.insert(0, HERE)
import pack_assets  # noqa: E402

CHARS = {".": "GRASS", "&": "FOREST", "^": "MOUNT", "~": "WATER", "T": "TOWN", "O": "DUNG",
         "C": "CASTLE", ":": "ROAD", "=": "BRIDGE", "h": "HILLS", "%": "MARSH"}
VARIANT = {"GRASS": "GRASS2", "FOREST": "FOREST2", "MOUNT": "MOUNT2", "WATER": "WATER2"}
OWW, OWH, VIEWW, VIEWH, VPCX, VPCY = 64, 64, 20, 10, 10, 5


PLACES = {"eastmere": ("eastmere_src", 0), "valehaven": ("valehaven_src", 1),
          "dung": ("dung_src", 2), "castle": ("castle_src", 3), "shrine": ("shrine_src", 4),
          "barrow": ("barrow_src", 5)}
T_FLOOR, NUM_TILES = 9, 17


def world_text():
    """world.asm plus high.asm, where the interior maps live (step 4)."""
    text = open(os.path.join(ROOT, "world.asm"), encoding="utf8").read()
    high = os.path.join(ROOT, "high.asm")
    return text + (open(high, encoding="utf8").read() if os.path.exists(high) else "")


def world_rows(label="ow_src", count=OWH):
    lines = world_text().splitlines()
    start = next(i for i, line in enumerate(lines) if line.strip() == f"{label}:")
    rows = []
    for line in lines[start + 1:]:
        m = re.search(r'\.BYTE\s+"([^"]*)"\s*,\s*0', line)
        if m:
            rows.append(m.group(1))
            if len(rows) == count:
                break
    return rows


def interior_art(style):
    """-> {authoring char: metatile name} for interior style (interior_tile_mt row)."""
    text = world_text()
    body = text.split("interior_tile_mt:", 1)[1]
    items = re.findall(r"\.BYTE\s+MT_([A-Z0-9_]+)", body)[style * NUM_TILES:(style + 1) * NUM_TILES]
    chars = re.search(r'dec_chars:\s*\.BYTE\s+"([^"]*)"', text).group(1)
    tcodes = dict(re.findall(r"(?m)^(T_[A-Z]+)\s*=\s*(\d+)", open(os.path.join(ROOT, "defines.asm"), encoding="utf8").read()))
    codes = re.findall(r"\.BYTE\s+(T_[A-Z]+)\s*;", text.split("dec_codes:", 1)[1])[:len(chars)]
    art = {ch: items[int(tcodes[c])] for ch, c in zip(chars, codes)}
    art["."] = items[T_FLOOR]
    return art


def png(path, img):
    h, w = len(img), len(img[0])
    raw = b"".join(b"\0" + bytes(v for p in row for v in p) for row in img)

    def chunk(t, d):
        return struct.pack(">I", len(d)) + t + d + struct.pack(">I", zlib.crc32(t + d) & 0xFFFFFFFF)
    with open(path, "wb") as fh:
        fh.write(b"\x89PNG\r\n\x1a\n" + chunk(b"IHDR", struct.pack(">IIBBBBB", w, h, 8, 2, 0, 0, 0))
                 + chunk(b"IDAT", zlib.compress(raw, 9)) + chunk(b"IEND", b""))


def main(argv):
    if len(argv) < 2:
        print(__doc__)
        return 2
    out, args = argv[1], argv[2:]
    rows, view, scale, place = None, None, 1, None
    while args:
        a = args.pop(0)
        if a == "--rows":
            rows = [r.rstrip("\n") for r in open(args.pop(0), encoding="utf8") if r.strip()]
        elif a == "--view":
            view = (int(args.pop(0)), int(args.pop(0)))
        elif a == "--place":
            place = args.pop(0)
        elif a == "--scale":
            scale = int(args.pop(0))
        else:
            print(f"unknown option {a}")
            return 2
    inside = None
    if place:
        label, style = PLACES[place]
        rows = rows or world_rows(label, 20)
        inside = interior_art(style)
    rows = rows or world_rows()
    pal, _ = pack_assets.read_palette()
    rgb = [tuple(pal[i * 3:i * 3 + 3]) for i in range(16)]
    art = {name: px for name, kind, px, _ in pack_assets.read_tiles(rgb)}
    x0, y0, w, h = 0, 0, max(len(r) for r in rows), len(rows)
    if view:
        x0, y0, w, h = view[0] - VPCX, view[1] - VPCY, VIEWW, VIEWH
    img = [[(0, 0, 0)] * (w * 16 * scale) for _ in range(h * 16 * scale)]
    for ty in range(h):
        for tx in range(w):
            x, y = x0 + tx, y0 + ty
            ch = rows[y][x] if 0 <= y < len(rows) and 0 <= x < len(rows[y]) else ("#" if inside else "~")
            if inside:
                name = inside.get(ch, inside["."])
            else:
                name = CHARS.get(ch, "GRASS")
            # video.asm terrain_mt: a checkerboard; water by row only (it flows)
            if not inside and name in VARIANT and ((y if name == "WATER" else x ^ y) & 1):
                name = VARIANT[name]
            px = art[name]
            for py in range(16):
                for pxi in range(16):
                    color = rgb[px[py][pxi]]
                    for dy in range(scale):
                        line = img[(ty * 16 + py) * scale + dy]
                        for dx in range(scale):
                            line[(tx * 16 + pxi) * scale + dx] = color
    png(out, img)
    print(f"wrote {out}: {w}x{h} tiles")
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))
