#!/usr/bin/env python3
"""Waypoint asset packer.

    python3 tools/pack.py              check the art, write data.inc
    python3 tools/pack.py --png OUT    also render a preview PNG (the
                                       terrain, the lander on its pad, and
                                       the sprite sheet)

Inputs (art/):
    palette.txt   16 entries "i RRGGBB", then 6 "T RRGGBB" lines: the star
                  twinkle ramp that entries 1-3 step through
    sprites.txt   made by tools/shapes.py from lander.txt
    moon1.txt ..  one per moon, in order: its name, gravity, wind,
                  meteor showers, rock colours, survey drones, and the
                  ground's points and flat pads (see moon1.txt)

The ground is drawn with tiles (Multicolor 80: 4x8 steps, 2 bits a pixel).
The surface tiles are made here from the heights, one glyph per distinct
picture.  Each tile column of the world is stored as a small record (its
first surface tile row and up to 4 surface glyphs); the rows above it are
space (now and then a star) and the rows below solid rock, so video.asm
can draw any column on its own.

Every moon is packed into a block of the same shape (MOON_SIZE bytes);
the game copies the current moon's block to moon_work, so the labels
below (ground, col_srow, pad_y, gravity ...) point there.  Each moon has
its own 128 glyphs, loaded into the character generator with the moon.

Output: data.inc (committed, so the build machine does not need Python).
"""
from __future__ import annotations

import os
import random
import struct
import sys
import zlib

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.normpath(os.path.join(HERE, ".."))
ART = os.path.join(ROOT, "art")

ROWS = 20                       # tile rows (Mixed mode)
GLYPH_FIRST = 0x80
MAX_SURF = 4                    # surface tiles a column may have
MAX_PADS = 8
MAX_DRONES = 2
NAME_LEN = 7                    # 6 letters and a 0

# tile colors: color byte BG<<4|FG (pixel values 1, 3), color2 BG2<<4|FG2 (0, 2)
C_SURF = (0xA9, 0x08)           # rock: dark texture / rock; space / lit rim
C_PAD = (0xE9, 0x0C)            # pad: lights / rock; space / plate
C_SOLID = (0xA9, 0x00)          # just under the surface
C_DEEP = (0xBA, 0x00)           # deeper down


def die(msg):
    sys.exit(f"pack.py: {msg}")


# ---------------------------------------------------------------- palette
def read_palette():
    pal, ramp = [None] * 16, []
    for line in open(os.path.join(ART, "palette.txt"), encoding="utf8"):
        line = line.split("#")[0].strip()
        if not line:
            continue
        parts = line.split()
        rgb = tuple(int(parts[1][k:k + 2], 16) for k in (0, 2, 4))
        if parts[0] == "T":
            ramp.append(rgb)
        else:
            pal[int(parts[0], 16)] = rgb
    if None in pal:
        die("palette.txt must set all 16 entries")
    if len(ramp) != 6:
        die("palette.txt needs 6 twinkle ramp (T) lines")
    return pal, ramp


# ---------------------------------------------------------------- sprites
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
            px = []
            for y, r in enumerate(rows):
                row = []
                for c in r:
                    v = 0 if c == "." else int(c, 16)
                    if v in (1, 2, 3):
                        die(f"sprite {name} row {y}: colors 1-3 are the twinkling stars")
                    row.append(v)
                px.append(row)
            sprites.append((name, px))
            i += 17
        else:
            i += 1
    if len(sprites) > 64:
        die("more than 64 patterns")
    return sprites


def pattern_bytes(px):
    out = []
    for y in range(16):
        for x in range(0, 16, 2):
            out.append(px[y][x] | (px[y][x + 1] << 4))   # low nibble = left pixel
    return out


def profiles(sprites):
    """Lowest opaque row of each column of LANDER0-4 ($FF: none)."""
    spr = dict(sprites)
    out = []
    for a in range(5):
        px = spr[f"LANDER{a}"]
        for x in range(16):
            low = 0xFF
            for y in range(16):
                if px[y][x]:
                    low = y
            out.append(low)
    return out


# ---------------------------------------------------------------- terrain
def read_moon(path):
    m = dict(name=None, gravity=None, wind=0, showers=0, rock=None, seed=1, drones=[])
    pts, pads = [], []
    for n, line in enumerate(open(path, encoding="utf8"), 1):
        line = line.split("#")[0].split()
        if not line:
            continue
        k, a = line[0], line[1:]
        where = f"{os.path.basename(path)} line {n}"
        if k == "moon" and len(a) == 1:
            if len(a[0]) > 6:
                die(f"{where}: moon name longer than 6")
            m["name"] = a[0]
        elif k in ("gravity", "wind", "showers", "seed") and len(a) == 1:
            m[k] = int(a[0])
        elif k == "rock" and len(a) == 4:
            m["rock"] = [tuple(int(c[i:i + 2], 16) for i in (0, 2, 4)) for c in a]
        elif k == "drone" and len(a) == 3:
            m["drones"].append(tuple(int(v) for v in a))
        elif k == "point" and len(a) == 2:
            pts.append((int(a[0]), int(a[1])))
        elif k == "pad" and len(a) == 4:
            name, x0, x1, y = a[0], int(a[1]), int(a[2]), int(a[3])
            if y % 8 == 0:
                die(f"{where}: pad {name} y {y} is a multiple of 8")
            if y < 40:
                die(f"{where}: pad {name} higher than y 40 (the beacon needs room)")
            if len(name) > 6:
                die(f"{where}: pad name {name} longer than 6")
            if x1 - x0 < 24:
                die(f"{where}: pad {name} narrower than 24")
            pads.append((name, x0, x1, y))
            pts += [(x0, y), (x1, y)]
        else:
            die(f"{where}: not understood")
    for k in ("name", "gravity", "rock"):
        if m[k] is None:
            die(f"{path}: no {k}")
    if not 2 <= len(pads) <= MAX_PADS:
        die(f"{path}: 2 to {MAX_PADS} pads")
    if len(m["drones"]) > MAX_DRONES:
        die(f"{path}: at most {MAX_DRONES} drones")
    if not 0 <= m["wind"] <= 9:
        die(f"{path}: wind 0-9")
    pts.sort()
    width = pts[-1][0] + 1
    if width != 1024:
        die(f"{path}: the ground must run from x 0 to 1023")
    h = []
    for x in range(width):
        for (xa, ya), (xb, yb) in zip(pts, pts[1:]):
            if xa <= x <= xb:
                h.append(ya if xb == xa else round(ya + (yb - ya) * (x - xa) / (xb - xa)))
                break
        else:
            die(f"{path}: no ground at x {x}")
    for name, x0, x1, y in pads:
        for x in range(x0, x1 + 1):
            h[x] = y
    if min(h) < 24 or max(h) > 159:
        die(f"{path}: heights must be 24-159")
    for x0, x1, y in m["drones"]:
        if not (0 <= x0 < x1 <= width - 16):
            die(f"{path}: drone x range {x0}-{x1}")
        low = min(h[x0:x1 + 16])
        if y + 12 >= low:
            die(f"{path}: drone at y {y} would touch the ground (top {low})")
    m["h"], m["pads"] = h, pads
    return m



def texture(x, y, v=0):
    """A few dark specks in the rock (by position within the tile)."""
    return ((x * 5 + y * 3 + v * 7) % 11) == 0


class Glyphs:
    def __init__(self):
        self.list, self.index = [], {}

    def add(self, rows):
        key = tuple(rows)
        if key not in self.index:
            self.index[key] = GLYPH_FIRST + len(self.list)
            self.list.append(list(rows))
        return self.index[key]


def glyph_from(pix):
    """pix[y][x] (0-3) -> 8 bytes, bits 1-0 = leftmost pixel"""
    out = []
    for y in range(8):
        b = 0
        for x in range(4):
            b |= pix[y][x] << (2 * x)
        out.append(b)
    return out


STAR_GLYPHS = [
    [(1, 2, 3)], [(2, 5, 3)], [(0, 6, 3)], [(3, 1, 3)], [(1, 4, 3)], [(2, 0, 3)],
    [(1, 2, 2), (1, 3, 3), (1, 4, 2)], [(2, 4, 2), (2, 5, 3), (2, 6, 2)],
]


def build(h, pads, seed):
    g = Glyphs()
    blank = g.add(glyph_from([[0] * 4 for _ in range(8)]))
    stars = []
    for s in STAR_GLYPHS:
        pix = [[0] * 4 for _ in range(8)]
        for x, y, v in s:
            pix[y][x] = v
        stars.append(g.add(glyph_from(pix)))
    solid = []
    for v in range(4):
        solid.append(g.add(glyph_from([[1 if texture(x, y, v + 1) else 3 for x in range(4)]
                                       for y in range(8)])))
    on_pad = [None] * len(h)
    for i, (name, x0, x1, y) in enumerate(pads):
        for x in range(x0, x1 + 1):
            on_pad[x] = i
    cols = []
    rnd = random.Random(seed)
    for c in range(len(h) // 4):
        hs = h[4 * c:4 * c + 4]
        pad = [on_pad[4 * c + i] for i in range(4)]
        is_pad = any(p is not None for p in pad)
        r0 = (min(hs) - (1 if is_pad else 0)) // 8
        r1 = max(hs) // 8
        if r1 - r0 + 1 > MAX_SURF:
            die(f"tile column {c} (x {4 * c}): too steep ({r1 - r0 + 1} surface tiles)")
        gl = []
        for r in range(r0, r1 + 1):
            pix = [[0] * 4 for _ in range(8)]
            for x in range(4):
                for y in range(8):
                    Y = 8 * r + y
                    if pad[x] is not None:
                        if Y == hs[x] - 1 and (4 * c + x) % 4 == 1:
                            pix[y][x] = 1                  # a pad light
                        elif Y == hs[x]:
                            pix[y][x] = 2                  # the plate
                        elif Y > hs[x]:
                            pix[y][x] = 3
                    elif Y == hs[x]:
                        pix[y][x] = 2                      # lit rim
                    elif Y > hs[x]:                        # (no specks in a pad's
                        pix[y][x] = 1 if texture(x, y) and not is_pad else 3   # tile: 1 = light)
            gl.append(g.add(glyph_from(pix)))
        star = (0xFF, blank, 0, 0)
        if r0 >= 2 and rnd.random() < 0.4:
            big = rnd.random() < 0.15
            k = 6 + rnd.randrange(2) if big else rnd.randrange(6)
            col = 3 if big else rnd.choice((1, 1, 2, 2, 3))
            star = (rnd.randrange(r0 - 1), stars[k], col, 0x01 if big else 0x00)
        cols.append(dict(srow=r0, gl=gl, pad=is_pad, star=star))
    fixed = 1 + len(stars) + len(solid)
    g, worst = merge(g, cols, fixed, 256 - GLYPH_FIRST)
    return g, blank, solid, cols, worst


def merge(g, cols, fixed, budget):
    """Too many surface glyphs: fold the least used into the one that
    looks most like it (pad glyphs only into pad glyphs), until they fit.
    Returns the renumbered glyphs and the most pixels any tile lost."""
    def pix(code):
        rows = g.list[code - GLYPH_FIRST]
        return [(rows[y] >> (2 * x)) & 3 for y in range(8) for x in range(4)]
    use, kind = {}, {}
    for c in cols:
        for code in c["gl"]:
            use[code] = use.get(code, 0) + 1
            kind[code] = c["pad"]
    alias = {}
    worst = 0
    first_free = GLYPH_FIRST + fixed
    live = sorted(k for k in use if k >= first_free)   # (blank, stars, rock: kept)
    while fixed + len(live) > budget:
        live.sort(key=lambda k: use[k])
        victim = live.pop(0)
        pv = pix(victim)
        best, bd = None, 99
        for k in live:
            if kind.get(k) != kind[victim]:
                continue
            d = sum(a != b for a, b in zip(pv, pix(k)))
            if d < bd:
                best, bd = k, d
        if best is None:
            die("too many pad glyphs to merge")
        alias[victim] = best
        use[best] += use[victim]
        worst = max(worst, bd)
    def final(k):
        while k in alias:
            k = alias[k]
        return k
    # renumber: the fixed glyphs, then the surviving surface glyphs in order
    keep = list(range(GLYPH_FIRST, first_free)) + sorted(live)
    new_code = {old: GLYPH_FIRST + i for i, old in enumerate(keep)}
    ng = Glyphs()
    ng.list = [g.list[k - GLYPH_FIRST] for k in keep]
    for c in cols:
        c["gl"] = [new_code[final(k)] for k in c["gl"]]
        sr, sg, s1, s2 = c["star"]
        c["star"] = (sr, new_code[sg], s1, s2)
    return ng, worst


# ---------------------------------------------------------------- output
def hexrows(data, per=16, ind="        "):
    s = []
    for i in range(0, len(data), per):
        s.append(ind + ".BYTE   " + ",".join(f"${b:02X}" for b in data[i:i + per]))
    return "\n".join(s)


# the block every moon is packed into, and where each part sits in it
LAYOUT = [("ground", 1024), ("col_srow", 256), ("col_g0", 256), ("col_g1", 256),
          ("col_g2", 256), ("col_g3", 256), ("col_star", 256), ("col_sgl", 256),
          ("col_sc1", 256), ("col_sc2", 256),
          ("pad_x0lo", MAX_PADS), ("pad_x0hi", MAX_PADS), ("pad_x1lo", MAX_PADS),
          ("pad_x1hi", MAX_PADS), ("pad_y", MAX_PADS), ("pad_names", MAX_PADS * NAME_LEN),
          ("npads", 1), ("gravity", 2), ("wind_max", 1), ("shower_gap", 1),
          ("moon_name", NAME_LEN), ("rock_pal", 12), ("ndrones", 1),
          ("dr_x0lo", MAX_DRONES), ("dr_x0hi", MAX_DRONES), ("dr_x1lo", MAX_DRONES),
          ("dr_x1hi", MAX_DRONES), ("dr_y", MAX_DRONES)]


def moon_block(m):
    pads, dr = m["pads"], m["drones"]
    cols = m["cols"]

    def padded(v, n):
        return list(v) + [0] * (n - len(v))
    name = lambda t: [ord(c) for c in f"{t:<6}"] + [0]
    parts = {
        "ground": m["h"],
        "col_srow": [c["srow"] | (0x80 if c["pad"] else 0) for c in cols],
        "pad_x0lo": padded([p[1] & 255 for p in pads], MAX_PADS),
        "pad_x0hi": padded([p[1] >> 8 for p in pads], MAX_PADS),
        "pad_x1lo": padded([p[2] & 255 for p in pads], MAX_PADS),
        "pad_x1hi": padded([p[2] >> 8 for p in pads], MAX_PADS),
        "pad_y": padded([p[3] for p in pads], MAX_PADS),
        "pad_names": padded([b for p in pads for b in name(p[0])], MAX_PADS * NAME_LEN),
        "npads": [len(pads)],
        "gravity": [m["gravity"] & 255, m["gravity"] >> 8],
        "wind_max": [m["wind"]],
        "shower_gap": [m["showers"]],
        "moon_name": name(m["name"]),
        "rock_pal": [c for rgb in m["rock"] for c in rgb],
        "ndrones": [len(dr)],
        "dr_x0lo": padded([d[0] & 255 for d in dr], MAX_DRONES),
        "dr_x0hi": padded([d[0] >> 8 for d in dr], MAX_DRONES),
        "dr_x1lo": padded([d[1] & 255 for d in dr], MAX_DRONES),
        "dr_x1hi": padded([d[1] >> 8 for d in dr], MAX_DRONES),
        "dr_y": padded([d[2] for d in dr], MAX_DRONES),
    }
    for k in range(MAX_SURF):
        parts[f"col_g{k}"] = [c["gl"][k] if k < len(c["gl"]) else 0 for c in cols]
    for k, lbl in enumerate(("col_star", "col_sgl", "col_sc1", "col_sc2")):
        parts[lbl] = [c["star"][k] for c in cols]
    out = []
    for lbl, size in LAYOUT:
        if len(parts[lbl]) != size:
            die(f"moon {m['name']}: {lbl} is {len(parts[lbl])} bytes, not {size}")
        out += parts[lbl]
    return out


def write_inc(pal, ramp, sprites, moons, prof):
    up = prof[0:16]
    feet = [x for x in range(16) if up[x] != 0xFF]
    o = ["; data.inc - GENERATED by tools/pack.py from art/*.txt.  Do not edit.", ""]
    o.append(f"GLYPH_FIRST     = ${GLYPH_FIRST:02X}")
    o.append(f"G_BLANK         = ${moons[0]['blank']:02X}")
    o.append(f"G_SOLID         = ${moons[0]['solid'][0]:02X}           ; 4 in a row")
    o.append(f"WORLD_COLS      = 256")
    o.append(f"WORLD_W         = 1024")
    o.append(f"MAX_PADS        = {MAX_PADS}")
    o.append(f"MAX_DRONES      = {MAX_DRONES}")
    o.append(f"NAME_LEN        = {NAME_LEN}")
    o.append(f"NMOONS          = {len(moons)}")
    o.append(f"LEG_Y           = {max(up[x] for x in feet)}            ; lowest row of the upright lander")
    o.append(f"FOOT_L          = {feet[0]}             ; its outermost columns")
    o.append(f"FOOT_R          = {feet[-1]}")
    o.append(f"NPATTERNS       = {len(sprites)}")
    for i, (n, _) in enumerate(sprites):
        o.append(f"SP_{n:<12} = {i}")
    o.append("")
    o.append("; the current moon, copied from its block by load_moon")
    off = 0
    for lbl, size in LAYOUT:
        o.append(f"{lbl:<15} = moon_work + {off}")
        off += size
    o.append(f"MOON_SIZE       = {off}")
    o.append("; pad names in moon_work")
    o.append("pad_nlo:        .BYTE   " + ",".join(f"<(pad_names+{NAME_LEN * i})" for i in range(MAX_PADS)))
    o.append("pad_nhi:        .BYTE   " + ",".join(f">(pad_names+{NAME_LEN * i})" for i in range(MAX_PADS)))
    o.append("")
    o.append("pal_data:")
    o.append(hexrows([c for rgb in pal for c in rgb], 12))
    o.append("; twinkle ramp for palette entries 1-3 (6 colours, RGB)")
    o.append("tw_data:")
    o.append(hexrows([c for rgb in ramp for c in rgb], 12))
    o.append("")
    o.append("; tile colors: surface, pad, solid, deep (color, color2)")
    o.append(f"C_SURF1 = ${C_SURF[0]:02X}")
    o.append(f"C_SURF2 = ${C_SURF[1]:02X}")
    o.append(f"C_PAD1  = ${C_PAD[0]:02X}")
    o.append(f"C_PAD2  = ${C_PAD[1]:02X}")
    o.append(f"C_SOLID1 = ${C_SOLID[0]:02X}")
    o.append(f"C_DEEP1 = ${C_DEEP[0]:02X}")
    o.append("")
    o.append("; the moons: block, glyphs, glyph bytes")
    o.append("moon_blo:       .BYTE   " + ",".join(f"<moon{i}_blk" for i in range(len(moons))))
    o.append("moon_bhi:       .BYTE   " + ",".join(f">moon{i}_blk" for i in range(len(moons))))
    o.append("moon_glo:       .BYTE   " + ",".join(f"<moon{i}_gl" for i in range(len(moons))))
    o.append("moon_ghi:       .BYTE   " + ",".join(f">moon{i}_gl" for i in range(len(moons))))
    o.append("moon_gnlo:      .BYTE   " + ",".join(f"<{len(m['g'].list) * 8}" for m in moons))
    o.append("moon_gnhi:      .BYTE   " + ",".join(f">{len(m['g'].list) * 8}" for m in moons))
    for i, m in enumerate(moons):
        o.append("")
        o.append(f"; ---- moon {i}: {m['name']}")
        o.append(f"moon{i}_gl:")
        o.append(hexrows([b for gl in m["g"].list for b in gl], 8))
        o.append(f"moon{i}_blk:")
        o.append(hexrows(moon_block(m)))
    o.append("")
    o.append("; PSG periods (2 MHz clock) for MIDI notes 36-96; note n = MIDI 35+n")
    per = [round(125000 / (440 * 2 ** ((m - 69) / 12))) for m in range(36, 97)]
    o.append("note_lo:")
    o.append(hexrows([p & 255 for p in per]))
    o.append("note_hi:")
    o.append(hexrows([p >> 8 for p in per]))
    o.append("")
    o.append("; lander bottom profiles: lowest opaque row of each column,")
    o.append("; for LANDER0-4 ($FF: empty column)")
    o.append("lander_prof:")
    o.append(hexrows(prof))
    o.append("")
    o.append("pattern_data:")
    for n, px in sprites:
        o.append(f"; {n}")
        o.append(hexrows(pattern_bytes(px), 16))
    o.append("")
    with open(os.path.join(ROOT, "data.inc"), "w", encoding="utf8", newline="\n") as f:
        f.write("\n".join(o))



# ---------------------------------------------------------------- preview
def png(path, w, h, rgb):
    raw = b"".join(b"\x00" + bytes(rgb[y * w * 3:(y + 1) * w * 3]) for y in range(h))

    def chunk(t, d):
        c = struct.pack(">I", len(d)) + t + d
        return c + struct.pack(">I", zlib.crc32(t + d) & 0xFFFFFFFF)
    data = b"\x89PNG\r\n\x1a\n" + chunk(b"IHDR", struct.pack(">IIBBBBB", w, h, 8, 2, 0, 0, 0)) \
        + chunk(b"IDAT", zlib.compress(raw, 9)) + chunk(b"IEND", b"")
    open(path, "wb").write(data)


def preview(path, pal0, sprites, moons):
    W = 1024
    H = len(moons) * 168 + 2 * 18
    img = [[(0, 0, 0)] * W for _ in range(H)]
    spr = dict(sprites)

    def put(name, x, y, flip=False, p=None):
        for r in range(16):
            for c in range(16):
                v = spr[name][r][15 - c if flip else c]
                if v and 0 <= y + r < H and 0 <= x + c < W:
                    img[y + r][x + c] = (p or pal)[v]

    for mi, m in enumerate(moons):
        oy = mi * 168
        pal = list(pal0)
        pal[14] = (255, 176, 0)
        pal[8:12] = m["rock"]
        g, cols, solid = m["g"], m["cols"], m["solid"]

        def tile(c, r, glyph, c1, c2):
            rows = g.list[glyph - GLYPH_FIRST]
            for y in range(8):
                for x in range(4):
                    v = (rows[y] >> (2 * x)) & 3
                    img[oy + 8 * r + y][4 * c + x] = [pal[c2 >> 4], pal[c1 >> 4], pal[c2 & 15], pal[c1 & 15]][v]
        for c, col in enumerate(cols):
            r0 = col["srow"]
            sr, sg, s1, s2 = col["star"]
            if sr != 0xFF:
                tile(c, sr, sg, s1, s2)
            for k, glyph in enumerate(col["gl"]):
                tile(c, r0 + k, glyph, *(C_PAD if col["pad"] else C_SURF))
            for r in range(r0 + len(col["gl"]), ROWS):
                d = r - r0 - len(col["gl"])
                tile(c, r, solid[(r * 3 + c) & 3], C_SOLID[0] if d < 2 else C_DEEP[0], 0)
        pads = m["pads"]
        low = max(r for r in range(16) for x in range(16) if spr["LANDER0"][r][x])
        name, x0, x1, y = pads[0]
        put("LANDER0", (x0 + x1) // 2 - 8, oy + y - 1 - low)
        for name, x0, x1, y in pads[1:]:
            put("BEACON", (x0 + x1) // 2 - 8, oy + y - 34)
        for x0, x1, y in m["drones"]:
            put("DRONE1", x0, oy + y)
            put("DRONE2", x1, oy + y, flip=True)
    pal = list(pal0)
    x, yy = 0, len(moons) * 168
    for n, px in sprites:
        put(n, x, yy)
        x += 18
        if x > W - 16:
            x, yy = 0, yy + 18
    rgb = []
    for row in img:
        for _ in range(2):
            for p in row:
                rgb.extend(p * 2)
    png(path, W * 2, H * 2, rgb)


def main():
    pal, ramp = read_palette()
    sprites = read_sprites()
    prof = profiles(sprites)
    moons, n = [], 1
    while os.path.exists(os.path.join(ART, f"moon{n}.txt")):
        m = read_moon(os.path.join(ART, f"moon{n}.txt"))
        g, blank, solid, cols, worst = build(m["h"], m["pads"], m["seed"])
        m.update(g=g, blank=blank, solid=solid, cols=cols)
        if moons and (blank, solid) != (moons[0]["blank"], moons[0]["solid"]):
            die(f"moon{n}.txt: blank / rock glyphs not where moon1's are")
        moons.append(m)
        print(f"moon {n} {m['name']}: {len(g.list)} glyphs (merging lost at most {worst} pixels of a tile), "
              f"{len(m['pads'])} pads, {len(m['drones'])} drones")
        n += 1
    if not moons:
        die("no art/moon1.txt")
    write_inc(pal, ramp, sprites, moons, prof)
    print(f"data.inc: {len(moons)} moons, {len(sprites)} patterns")
    if "--png" in sys.argv:
        out = sys.argv[sys.argv.index("--png") + 1]
        preview(out, pal, sprites, moons)
        print("preview:", out)


if __name__ == "__main__":
    main()
