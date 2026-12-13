#!/usr/bin/env python3
"""Skywatch asset packer.

    python3 tools/pack.py              check the art, write data.inc
    python3 tools/pack.py --png OUT    also render a preview PNG of the
                                       screen (the valley as tiled, with
                                       sample sprites) and the sprite sheet

Inputs (art/):
    palette.txt   16 entries "i RRGGBB"
    sprites.txt   made by tools/shapes.py from craft.txt
    hud.txt       text glyphs: the instruments' font and symbols
    valley.txt    made by tools/scene.py: the valley in three states

The screen is Multicolor 80 + Mixed: tile rows 0-19 are 80 tiles of 4x8
steps, each pixel 2 bits (0 = c2 high nibble, 1 = c1 high, 2 = c2 low,
3 = c1 low), so a tile shows up to four palette colours.  The sky is
blank tiles in a colour that deepens upward (SKY); the lower rows are the
valley, cut into tiles here.  A tile with more than four colours keeps
the four commonest (the rest take the nearest of those) and is reported.

The tile glyphs share the character set with the text font, so they take
the codes the font leaves free.

Output: data.inc (committed, so the build machine does not need Python).
"""
from __future__ import annotations

import math
import os
import re
import struct
import sys
import zlib

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.normpath(os.path.join(HERE, ".."))
ART = os.path.join(ROOT, "art")

COLS, ROWS = 80, 20
SKY = [0] * 5 + [1] * 5 + [2] * 10          # the sky's colour by tile row
# the gun's shell, as the game flies it (defines.asm: SHELL_K, GRAV,
# FUSE_MIN, FUSE_MAX, ANG_MAX, AIM_Y0, AIM_ROWS); the aim table holds, for
# each 4 x 4 step of the sky, the angle and fuse that burst nearest it
SHELL_K, GRAV, FUSE_MIN, FUSE_MAX, ANG_MAX = 8, 13, 6, 72, 58
AIM_Y0, AIM_ROWS, AIM_COLS = 8, 29, 80
SIN = [round(127 * math.sin(2 * math.pi * i / 256)) for i in range(256 + 64)]


def burst(px, py, a, f):
    """Where a shell at angle a with fuse f bursts: launch() then fall() f times"""
    vx, vy = SIN[a & 255] * SHELL_K, -SIN[(a + 64) & 255] * SHELL_K
    x, y = px * 256 + 2 * vx, py * 256 + 2 * vy
    for _ in range(f):
        x, y, vy = x + vx, y + vy, vy + GRAV
    return x >> 8, y >> 8


def aim_table(pivot):
    pts = [((a, f), burst(*pivot, a, f)) for a in range(-ANG_MAX, ANG_MAX + 1) for f in range(FUSE_MIN, FUSE_MAX + 1)]
    ang, fuse, worst = [], [], 0
    for r in range(AIM_ROWS):
        for c in range(AIM_COLS):
            gx, gy = c * 4 + 2, AIM_Y0 + r * 4 + 2
            (a, f), (bx, by) = min(pts, key=lambda p: (p[1][0] - gx) ** 2 + (p[1][1] - gy) ** 2)
            ang.append(a & 255)
            fuse.append(f)
    return ang, fuse


DAWN = [(0x28, 0x38, 0x68), (0x5A, 0x48, 0x78), (0xB0, 0x70, 0x5A)]   # palette 0-2 at dawn (the night's end)


def die(msg):
    sys.exit(f"pack.py: {msg}")


def read_palette():
    pal = [None] * 16
    for line in open(os.path.join(ART, "palette.txt"), encoding="utf8"):
        line = line.split("#")[0].strip()
        if line:
            i, c = line.split()
            pal[int(i, 16)] = tuple(int(c[k:k + 2], 16) for k in (0, 2, 4))
    if None in pal:
        die("palette.txt must set all 16 entries")
    return pal


def read_hud():
    """[(code, name, 8 bytes)]: bit i = column i (left = bit 0)"""
    out, cur = [], None
    for n, line in enumerate(open(os.path.join(ART, "hud.txt"), encoding="utf8"), 1):
        line = line.rstrip("\n")
        if not line.strip() or line.startswith("# "):
            continue
        if line.startswith("glyph "):
            m = re.match(r"glyph ('.'|\d+) (\w+)$", line)
            if not m:
                die(f"hud.txt:{n}: glyph 'X' NAME or glyph N NAME")
            code = m.group(1)
            code = ord(code[1]) if code.startswith("'") else int(code)
            cur = [code, m.group(2), []]
            out.append(cur)
            continue
        if cur is None or len(line) != 7 or set(line) - set("#."):
            die(f"hud.txt:{n}: expected 7 of '#' and '.'")
        cur[2].append(sum(1 << i for i, ch in enumerate(line) if ch == "#"))
    for code, name, rows in out:
        if len(rows) != 8:
            die(f"hud.txt: glyph {code} needs 8 rows")
    return sorted(out)


def read_sprites():
    lines = open(os.path.join(ART, "sprites.txt"), encoding="utf8").read().splitlines()
    sprites, i = [], 0
    while i < len(lines):
        ln = lines[i].strip()
        if ln.startswith("sprite "):
            name = ln.split()[1]
            rows = [r.strip() for r in lines[i + 1:i + 17]]
            if len(rows) != 16 or any(len(r) != 16 for r in rows):
                die(f"sprite {name}: needs 16 rows of 16")
            sprites.append((name, [[0 if c == "." else int(c, 16) for c in r] for r in rows]))
            i += 17
        else:
            i += 1
    if len(sprites) > 64:
        die("more than 64 patterns")
    return sprites


def read_valley():
    v = {"stars": [], "states": {}}
    lines = open(os.path.join(ART, "valley.txt"), encoding="utf8").read().splitlines()
    i = 0
    while i < len(lines):
        f = lines[i].split()
        i += 1
        if not f or f[0].startswith("#"):
            continue
        if f[0] == "rows":
            v["y0"], v["h"] = int(f[1]), int(f[2])
        elif f[0] == "towns":
            v["towns"], v["town_w"] = [int(x) for x in f[1:-1]], int(f[-1])
        elif f[0] == "townrows":
            v["trows"] = (int(f[1]), int(f[2]))
        elif f[0] == "pivot":
            v["pivot"] = (int(f[1]), int(f[2]))
        elif f[0] == "star":
            v["stars"].append((int(f[1]), int(f[2]), int(f[3], 16)))
        elif f[0] == "state":
            v["states"][int(f[1])] = [[-1 if c == "." else int(c, 16) for c in r] for r in lines[i:i + v["h"]]]
            i += v["h"]
    if v["y0"] % 8 or any(x % 4 or v["town_w"] % 4 for x in v["towns"]):
        die("valley.txt: the picture and towns must be tile-aligned")
    return v


def pattern_bytes(px):
    return [px[y][x] | (px[y][x + 1] << 4) for y in range(16) for x in range(0, 16, 2)]


# ---------------------------------------------------------------- tiles
class Tiler:
    """Cuts 4x8 colour tiles into (glyph, c1, c2), sharing glyphs."""

    def __init__(self, pal):
        self.pal = pal
        self.glyphs, self.index = [], {}
        self.over = 0
        self.code((0,) * 32)                 # the blank glyph first

    def code(self, pix):
        if pix not in self.index:
            self.index[pix] = len(self.glyphs)
            self.glyphs.append(pix)
        return self.index[pix]

    def near(self, c, keep):
        r, g, b = self.pal[c]
        return min(keep, key=lambda k: (self.pal[k][0] - r) ** 2 + (self.pal[k][1] - g) ** 2 + (self.pal[k][2] - b) ** 2)

    def tile(self, cols, sky):
        """cols: 32 colours (row by row); sky: the colour for value 0 if
        present.  -> (glyph number, c1, c2, the colours as shown)"""
        count = {}
        for c in cols:
            count[c] = count.get(c, 0) + 1
        order = sorted(count, key=lambda c: (-count[c], c))
        if len(order) > 4:
            self.over += 1
            keep = order[:4]
            cols = [c if c in keep else self.near(c, keep) for c in cols]
            order = keep
        bg = sky if sky in order else order[0]
        rest = [c for c in order if c != bg]
        val = {bg: 0}
        for v, c in zip((3, 2, 1), rest):
            val[c] = v
        colour = {0: bg, 1: 0, 2: 0, 3: 0}
        for c, v in val.items():
            colour[v] = c
        pix = tuple(val[c] for c in cols)
        c1 = (colour[1] << 4) | colour[3]
        c2 = (colour[0] << 4) | colour[2]
        return self.code(pix), c1, c2, cols


def build(pal, v):
    t = Tiler(pal)
    y0, nrows = v["y0"], v["h"] // 8
    r0 = y0 // 8

    def cut(img, c, r):
        cols = []
        for y in range(8):
            for x in range(4):
                p = img[(r - r0) * 8 + y][c * 4 + x]
                cols.append(SKY[r] if p < 0 else p)
        return t.tile(cols, SKY[r])

    base = v["states"][0]
    scene, shown = [], [[None] * 320 for _ in range(160)]
    for r in range(r0, ROWS):
        for c in range(COLS):
            g, c1, c2, cols = cut(base, c, r)
            scene.append((g, c1, c2))
            for i, col in enumerate(cols):
                shown[r * 8 + i // 4][c * 4 + i % 4] = col
    towns = []                                        # [town][state] -> cells
    tc0, tw = [x // 4 for x in v["towns"]], v["town_w"] // 4
    ta, tb = v["trows"]
    for k, c0 in enumerate(tc0):
        per = []
        for s in range(3):
            per.append([cut(v["states"][s], c, r)[:3] for r in range(ta, tb + 1) for c in range(c0, c0 + tw)])
        towns.append(per)
    stars = []
    for x, y, col in v["stars"]:
        pix = [0] * 32
        pix[(y % 8) * 4 + x % 4] = 3
        stars.append(((y // 8) * 80 + x // 4, t.code(tuple(pix)), col, SKY[y // 8] << 4))
    return t, scene, towns, stars, shown


def assign_codes(n, hud):
    """Character codes for n tile glyphs: $80-$FF, then codes the font leaves free"""
    used = {code for code, _, _ in hud} | {0}
    free = list(range(0x80, 0x100)) + [c for c in range(0x01, 0x80) if c not in used and not 0x20 <= c <= 0x5A]
    if n > len(free):
        die(f"{n} tile glyphs, but only {len(free)} free codes")
    return free[:n]


# ---------------------------------------------------------------- output
def hexrows(data, per=16, ind="        "):
    return "\n".join(ind + ".BYTE   " + ",".join(f"${b & 255:02X}" for b in data[i:i + per])
                     for i in range(0, len(data), per))


def glyph_bytes(pix):
    """32 values (row by row, 4 a row) -> 8 bytes, bits 1-0 = leftmost pixel"""
    return [sum(pix[y * 4 + x] << (2 * x) for x in range(4)) for y in range(8)]


def runs(items):
    """[(code, 8 bytes)] sorted -> run lines: first code, count, the bytes"""
    o, i = [], 0
    items = sorted(items)
    while i < len(items):
        j = i
        while j + 1 < len(items) and items[j + 1][0] == items[j][0] + 1 and j - i < 30:
            j += 1
        o.append(f"        .BYTE   ${items[i][0]:02X},{j - i + 1}")
        o.append(hexrows([b for _, g in items[i:j + 1] for b in g], 8))
        i = j + 1
    o.append("        .BYTE   0,0")
    return o


def write_inc(pal, sprites, hud, v, t, scene, towns, stars):
    codes = assign_codes(len(t.glyphs), hud)
    g = lambda n: codes[n]
    r0 = v["y0"] // 8
    o = ["; data.inc - GENERATED by tools/pack.py from art/*.txt.  Do not edit.", ""]
    o.append(f"NTGLYPHS        = {len(t.glyphs)}            ; tile glyphs")
    o.append(f"G_BLANK         = ${g(0):02X}")
    o.append(f"SCENE_ROW0      = {r0}            ; the valley's first tile row")
    o.append(f"SCENE_CELLS     = {len(scene)}")
    o.append(f"NSTARS          = {len(stars)}")
    o.append(f"NTOWNS          = {len(towns)}")
    o.append(f"TOWN_ROW0       = {v['trows'][0]}")
    o.append(f"TOWN_TROWS      = {v['trows'][1] - v['trows'][0] + 1}")
    o.append(f"TOWN_TCOLS      = {v['town_w'] // 4}")
    o.append(f"TOWN_CELLS      = TOWN_TROWS * TOWN_TCOLS")
    o.append(f"TOWN_W          = {v['town_w']}            ; steps")
    o.append(f"PIVOT_X         = {v['pivot'][0]}           ; the barrel's pivot, steps")
    o.append(f"PIVOT_Y         = {v['pivot'][1]}")
    o.append(f"NPATTERNS       = {len(sprites)}")
    for i, (n, _) in enumerate(sprites):
        o.append(f"SP_{n:<12} = {i}")
    for code, name, _ in hud:
        if name != "CH":
            o.append(f"HG_{name:<12} = {code}")
    o.append("")
    o.append("pal_data:")
    o.append(hexrows([c for rgb in pal for c in rgb], 12))
    o.append("; the sky's three colours (palette 0-2) from night (0) to dawn (8): R,G,B x 3 a step")
    o.append("dawn_pal:")
    for d in range(9):
        row = []
        for e in range(3):
            row += [round(pal[e][k] + (DAWN[e][k] - pal[e][k]) * d / 8) for k in range(3)]
        o.append(hexrows(row, 9))
    o.append("; the sky's second colours (value 0 = high nibble) by tile row")
    o.append("sky_c2:")
    o.append(hexrows([s << 4 for s in SKY], 20))
    o.append("; each town: its left tile column, its middle (steps, low and high)")
    o.append("town_col:")
    o.append(hexrows([x // 4 for x in v["towns"]]))
    mids = [x + v["town_w"] // 2 for x in v["towns"]]
    o.append("town_mid:")
    o.append(hexrows([m & 255 for m in mids]))
    o.append("town_midh:")
    o.append(hexrows([m >> 8 for m in mids]))
    o.append("; the valley, tile rows SCENE_ROW0-19: glyph, c1, c2 for each cell")
    for k, name in enumerate(("sc_gl", "sc_c1", "sc_c2")):
        o.append(f"{name}:")
        o.append(hexrows([g(c[0]) if k == 0 else c[k] for c in scene], 20))
    o.append("; each town in each state (intact, damaged, ruined), TOWN_CELLS a block")
    for k, name in enumerate(("tw_gl", "tw_c1", "tw_c2")):
        o.append(f"{name}:")
        o.append(hexrows([g(c[0]) if k == 0 else c[k] for tw in towns for st in tw for c in st], 14))
    o.append("; the stars: cell, glyph, c1, c2")
    o.append("st_lo:")
    o.append(hexrows([s[0] & 255 for s in stars]))
    o.append("st_hi:")
    o.append(hexrows([s[0] >> 8 for s in stars]))
    o.append("st_gl:")
    o.append(hexrows([g(s[1]) for s in stars]))
    o.append("st_c1:")
    o.append(hexrows([s[2] for s in stars]))
    o.append("st_c2:")
    o.append(hexrows([s[3] for s in stars]))
    o.append("; sine of a 256th of a turn, x 127 (cosine: 64 further on)")
    o.append("sin_tab:")
    o.append(hexrows(SIN))
    o.append("; the aim: for the 4 x 4 steps of the sky from AIM_Y0 (AIM_ROWS rows of 80),")
    o.append("; the gun's angle and fuse that burst nearest the middle of each")
    o.append(f"        .ASSERT SHELL_K = {SHELL_K} && GRAV = {GRAV} && FUSE_MIN = {FUSE_MIN} && FUSE_MAX = {FUSE_MAX}, error, \"aim table: the shell as pack.py flies it\"")
    o.append(f"        .ASSERT ANG_MAX = {ANG_MAX} && AIM_Y0 = {AIM_Y0} && AIM_ROWS = {AIM_ROWS}, error, \"aim table: its size\"")
    ang, fuse = aim_table(v["pivot"])
    o.append("aim_ang:")
    o.append(hexrows(ang, 20))
    o.append("aim_fuse:")
    o.append(hexrows(fuse, 20))
    o.append("")
    o.append("; the character set: runs of first code, count, count x 8 bytes; count 0 ends")
    o.append("cg_runs:")
    o += runs([(code, rows) for code, _, rows in hud] + [(g(i), glyph_bytes(p)) for i, p in enumerate(t.glyphs)])
    o.append("")
    o.append("; PSG periods (2 MHz clock) for MIDI notes 36-96; note n = MIDI 35+n")
    per = [round(125000 / (440 * 2 ** ((m - 69) / 12))) for m in range(36, 97)]
    o.append("note_lo:")
    o.append(hexrows([p & 255 for p in per]))
    o.append("note_hi:")
    o.append(hexrows([p >> 8 for p in per]))
    o.append("")
    o.append("pattern_data:")
    for n, px in sprites:
        o.append(f"; {n}")
        o.append(hexrows(pattern_bytes(px), 16))
    o.append("")
    with open(os.path.join(ROOT, "data.inc"), "w", encoding="utf8", newline="\n") as f:
        f.write("\n".join(o))
    return codes


# ---------------------------------------------------------------- preview
def png(path, w, h, rgb):
    raw = b"".join(b"\x00" + bytes(rgb[y * w * 3:(y + 1) * w * 3]) for y in range(h))

    def chunk(t, d):
        c = struct.pack(">I", len(d)) + t + d
        return c + struct.pack(">I", zlib.crc32(t + d) & 0xFFFFFFFF)
    open(path, "wb").write(b"\x89PNG\r\n\x1a\n" + chunk(b"IHDR", struct.pack(">IIBBBBB", w, h, 8, 2, 0, 0, 0))
                           + chunk(b"IDAT", zlib.compress(raw, 9)) + chunk(b"IEND", b""))


def preview(path, pal, sprites, v, towns_cells, t, shown):
    """The screen as tiled: sky, stars, the valley (towns 1 and 2 in their
    other states), sample sprites; then the sprite sheet"""
    W, H = 320, 160 + 8 + 2 * 18
    out = [[(0, 0, 0)] * W for _ in range(H)]
    for y in range(160):
        for x in range(320):
            col = shown[y][x] if shown[y][x] is not None else SKY[y // 8]
            out[y][x] = pal[col]
    for cell, gl, c1, c2 in [(s[0], s[1], s[2], s[3]) for s in v["stars_cells"]]:
        r, c = divmod(cell, 80)
        pix = t.glyphs[gl]
        for i, p in enumerate(pix):
            if p == 3:
                out[r * 8 + i // 4][c * 4 + i % 4] = pal[c1]
    ta = v["trows"][0]
    for k, st in ((1, 1), (2, 2)):                   # towns 1, 2 damaged, ruined
        c0, tw = v["towns"][k] // 4, v["town_w"] // 4
        for n, (gl, c1, c2) in enumerate(towns_cells[k][st]):
            r, c = ta + n // tw, c0 + n % tw
            col = {0: c2 >> 4, 1: c1 >> 4, 2: c2 & 15, 3: c1 & 15}
            for i, p in enumerate(t.glyphs[gl]):
                out[r * 8 + i // 4][c * 4 + i % 4] = pal[col[p]]
    spr = dict(sprites)

    def put(name, x, y, flip=False, dbl=False):
        k = 2 if dbl else 1
        for r in range(16 * k):
            for c in range(16 * k):
                vv = spr[name][r // k][(15 - c // k) if flip else c // k]
                if vv and 0 <= y + r < H and 0 <= x + c < W:
                    out[y + r][x + c] = pal[vv]
    px, py = v["pivot"]
    put("BARREL3", px - 8, py - 8)
    put("SHELL", px + 30 - 8, py - 50 - 8)
    put("MARKER", px + 70 - 8, py - 92 - 8)
    put("BOMBER", 200, 30)
    put("BOMBER", 60, 50, flip=True)
    put("BOMB", 90, 80)
    put("FLAK2", 240, 20)
    put("FLAK4", 120, 34, dbl=True)
    x, yy = 0, 168
    for n, _ in sprites:
        put(n, x, yy)
        x += 18
        if x > W - 16:
            x, yy = 0, yy + 18
    rgb = []
    for row in out:
        for _ in range(3):
            for p in row:
                rgb.extend(p * 3)
    png(path, W * 3, H * 3, rgb)


def main():
    pal = read_palette()
    sprites = read_sprites()
    hud = read_hud()
    v = read_valley()
    t, scene, towns, stars, shown = build(pal, v)
    codes = write_inc(pal, sprites, hud, v, t, scene, towns, stars)
    print(f"data.inc: {len(t.glyphs)} tile glyphs (codes up to ${max(codes):02X}, {sum(c < 0x80 for c in codes)} below $80), "
          f"{len(scene)} valley cells, {len(stars)} stars, {len(sprites)} patterns, {len(hud)} text glyphs; "
          f"{t.over} tiles had more than 4 colours")
    if "--png" in sys.argv:
        out = sys.argv[sys.argv.index("--png") + 1]
        v["stars_cells"] = stars
        preview(out, pal, sprites, v, towns, t, shown)
        print("preview:", out)


if __name__ == "__main__":
    main()
