#!/usr/bin/env python3
"""Swarmfall asset packer.

    python3 tools/pack.py              check the art, write data.inc
    python3 tools/pack.py --png OUT    also render a preview PNG (a game
                                       scene + the sprite sheet)

Inputs (art/):
    palette.txt   16 entries "i RRGGBB", then "T RRGGBB" lines: the star
                  twinkle ramp that palette entries 1-3 step through
    sprites.txt   "sprite NAME" + 16 rows of 16 chars ('.' or a hex index)

The starfield is made here (fixed seed): star tiles scattered over the 80x20
tile map, which the game scrolls down for the falling stars.

Output: data.inc (committed, so the build machine does not need Python).
tools/shapes.py makes the burst, shard and shield sprites in sprites.txt.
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

COLS, ROWS = 80, 20             # multicolor 80 tile map (Mixed mode: 20 rows)
GLYPH_FIRST = 0x80
NSTARS = 96
STAR_SEED = 1981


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
    if len(sprites) > 128:
        die("more than 128 patterns")
    return sprites


def pattern_bytes(px):
    out = []
    for y in range(16):
        for x in range(0, 16, 2):
            out.append(px[y][x] | (px[y][x + 1] << 4))   # low nibble = left pixel
    return out


# ---------------------------------------------------------------- glyphs
# A multicolor 80 tile is 4x8 pixels, 2 bits each (bits 1-0 = leftmost).
# 0 = BG2 (black), 2 = FG2 (dim halo), 3 = FG (the star's colour).
STAR_GLYPHS = [
    # small stars: one pixel
    [(1, 2, 3)], [(2, 5, 3)], [(0, 6, 3)], [(3, 1, 3)], [(1, 4, 3)], [(2, 0, 3)],
    # bright stars: a pixel with a dim halo above and below
    [(1, 2, 2), (1, 3, 3), (1, 4, 2)], [(2, 4, 2), (2, 5, 3), (2, 6, 2)],
]


def glyph_bytes(pix):
    g = [[0] * 4 for _ in range(8)]
    for x, y, v in pix:
        g[y][x] = v
    out = []
    for y in range(8):
        b = 0
        for x in range(4):
            b |= g[y][x] << (2 * x)
        out.append(b)
    return out


# ---- intro screen lettering (tiles; 1 tile = 4x8 pixels)
# Logo letters: 5x7; each letter pixel is a 4x4 block, half a tile tall, so
# one tile holds two letter rows: glyphs for top half, bottom half, both.
BIG = {
    "S": [".####", "#....", "#....", ".###.", "....#", "....#", "####."],
    "W": ["#...#", "#...#", "#...#", "#.#.#", "#.#.#", "##.##", "#...#"],
    "A": [".###.", "#...#", "#...#", "#####", "#...#", "#...#", "#...#"],
    "R": ["####.", "#...#", "#...#", "####.", "#.#..", "#..#.", "#...#"],
    "M": ["#...#", "##.##", "#.#.#", "#.#.#", "#...#", "#...#", "#...#"],
    "F": ["#####", "#....", "#....", "####.", "#....", "#....", "#...."],
    "L": ["#....", "#....", "#....", "#....", "#....", "#....", "#####"],
}
LOGO = "SWARMFALL"
LOGO_ROWS = 4                   # tile rows (7 letter rows, 2 per tile)

# small text: 3x5 letters in a 4x8 tile (rows 1-5)
SMALL = {
    "A": [".#.", "#.#", "###", "#.#", "#.#"], "B": ["##.", "#.#", "##.", "#.#", "##."],
    "C": [".##", "#..", "#..", "#..", ".##"], "D": ["##.", "#.#", "#.#", "#.#", "##."],
    "E": ["###", "#..", "##.", "#..", "###"], "F": ["###", "#..", "##.", "#..", "#.."],
    "G": [".##", "#..", "#.#", "#.#", ".##"], "H": ["#.#", "#.#", "###", "#.#", "#.#"],
    "I": ["###", ".#.", ".#.", ".#.", "###"], "J": ["..#", "..#", "..#", "#.#", ".#."],
    "K": ["#.#", "#.#", "##.", "#.#", "#.#"], "L": ["#..", "#..", "#..", "#..", "###"],
    "M": ["#.#", "###", "#.#", "#.#", "#.#"], "N": ["##.", "#.#", "#.#", "#.#", "#.#"],
    "O": [".#.", "#.#", "#.#", "#.#", ".#."], "P": ["##.", "#.#", "##.", "#..", "#.."],
    "Q": [".#.", "#.#", "#.#", "##.", ".##"], "R": ["##.", "#.#", "##.", "#.#", "#.#"],
    "S": [".##", "#..", ".#.", "..#", "##."], "T": ["###", ".#.", ".#.", ".#.", ".#."],
    "U": ["#.#", "#.#", "#.#", "#.#", "###"], "V": ["#.#", "#.#", "#.#", "#.#", ".#."],
    "W": ["#.#", "#.#", "#.#", "###", "#.#"], "X": ["#.#", "#.#", ".#.", "#.#", "#.#"],
    "Y": ["#.#", "#.#", ".#.", ".#.", ".#."], "Z": ["###", "..#", ".#.", "#..", "###"],
    "0": ["###", "#.#", "#.#", "#.#", "###"], "1": [".#.", "##.", ".#.", ".#.", "###"],
    "2": ["##.", "..#", ".#.", "#..", "###"], "3": ["##.", "..#", ".#.", "..#", "##."],
    "4": ["#.#", "#.#", "###", "..#", "..#"], "5": ["###", "#..", "##.", "..#", "##."],
    "6": [".##", "#..", "###", "#.#", "###"], "7": ["###", "..#", ".#.", ".#.", ".#."],
    "8": ["###", "#.#", "###", "#.#", "###"], "9": ["###", "#.#", "###", "..#", "##."],
    ".": ["...", "...", "...", "...", ".#."], ",": ["...", "...", "...", ".#.", "#.."],
    ":": ["...", ".#.", "...", ".#.", "..."], "-": ["...", "...", "###", "...", "..."],
    "!": [".#.", ".#.", ".#.", "...", ".#."], "'": [".#.", ".#.", "...", "...", "..."],
    "/": ["..#", "..#", ".#.", "#..", "#.."], "(": [".#.", "#..", "#..", "#..", ".#."],
    ")": [".#.", "..#", "..#", "..#", ".#."], "=": ["...", "###", "...", "###", "..."],
}


# ---- the hive: 8x8 cells (two tiles each).  '#' FG, '+' FG2, ',' BG, '.' BG2
HIVE_W, HIVE_H = 32, 8
HIVE_CHARS = {".": 0, "o": 1, "=": 2, "H": 4, "C": 5}   # 3 = cracked armour
HIVE_ART = {
    "COMB": ["..####..", ".#++++#.", "#++,,++#", "#+,,,,+#", "#+,,,,+#", "#++,,++#", ".#++++#.", "..####.."],
    "ARMOR": [".######.", "########", "##++++##", "#++++++#", "#++++++#", "##++++##", "########", ".######."],
    "ARMORX": [".###.##.", "####.###", "##+.++##", "#++.,++#", "#+.++++#", "##+.++##", "###.####", ".##.###."],
    "HULL": ["########", "#++++++#", "#+,++,+#", "#++++++#", "#++++++#", "#+,++,+#", "#++++++#", "########"],
    "CORE": ["..,++,..", ".,+##+,.", ",+####+,", "+######+", "+######+", ",+####+,", ".,+##+,.", "..,++,.."],
}
# cell code -> (art, color byte (BG<<4|FG), color2 byte (BG2<<4|FG2))
HIVE_CELLS = [(None, 0x00, 0x00), ("COMB", 0x85, 0x06), ("ARMOR", 0x0D, 0x0E),
              ("ARMORX", 0x0D, 0x0E), ("HULL", 0x4F, 0x0C), ("CORE", 0x64, 0x75)]
CORE_PULSE = (0x75, 0x86)       # the core's other color pair
PIX = {".": 0, ",": 1, "+": 2, "#": 3}
HIVE_GLYPH = {}


def half_tile(art, half):
    out = []
    for y in range(8):
        b = 0
        for i in range(4):
            b |= PIX[art[y][half * 4 + i]] << (2 * i)
        out.append(b)
    return out


def read_hive():
    rows = [r.rstrip("\n") for r in open(os.path.join(ART, "hive.txt"), encoding="utf8")
            if not r.startswith("#") and r.strip()]
    if len(rows) != HIVE_H or any(len(r) != HIVE_W for r in rows):
        die(f"hive.txt needs {HIVE_H} rows of {HIVE_W}")
    codes = []
    for y, r in enumerate(rows):
        for x, ch in enumerate(r):
            if ch not in HIVE_CHARS:
                die(f"hive.txt row {y} col {x}: unknown {ch!r}")
            codes.append(HIVE_CHARS[ch])
    if 5 not in codes:
        die("hive.txt needs a core (C)")
    return codes


def build_glyphs():
    """-> glyph byte lists, and the code of the first logo / font glyph"""
    glyphs = [glyph_bytes([])]                        # G_BLANK
    for s in STAR_GLYPHS:
        glyphs.append(glyph_bytes(s))
    logo0 = GLYPH_FIRST + len(glyphs)                 # top, bottom, both
    for top, bot in ((1, 0), (0, 1), (1, 1)):
        pix = [(x, y, 3) for x in range(4) for y in range(8)
               if (top and y < 4) or (bot and y >= 4)]
        glyphs.append(glyph_bytes(pix))
    font = {" ": GLYPH_FIRST}
    for ch, rows in SMALL.items():
        font[ch] = GLYPH_FIRST + len(glyphs)
        glyphs.append(glyph_bytes([(x, y + 1, 3) for y in range(5) for x in range(3)
                                   if rows[y][x] == "#"]))
    for name, art in HIVE_ART.items():
        HIVE_GLYPH[name] = GLYPH_FIRST + len(glyphs)
        glyphs.append(half_tile(art, 0))
        glyphs.append(half_tile(art, 1))
    if GLYPH_FIRST + len(glyphs) > 256:
        die("too many glyphs")
    return glyphs, logo0, font


def logo_map(logo0):
    """LOGO_ROWS x width tile map of the logo (0 = nothing there)"""
    cols = []
    for i, ch in enumerate(LOGO):
        if i:
            cols.append(["."] * 7)                    # gap between letters
        for x in range(5):
            cols.append([BIG[ch][y][x] for y in range(7)])
    w = len(cols)
    out = []
    for r in range(LOGO_ROWS):
        for x in range(w):
            top = 2 * r < 7 and cols[x][2 * r] == "#"
            bot = 2 * r + 1 < 7 and cols[x][2 * r + 1] == "#"
            out.append(0 if not (top or bot) else logo0 + (2 if top and bot else (0 if top else 1)))
    return w, out


def make_stars():
    """(tile index, glyph offset 1.., c1, c2) - spread out, never adjacent."""
    rnd = random.Random(STAR_SEED)
    taken, stars = set(), []
    while len(stars) < NSTARS:
        x, y = rnd.randrange(COLS), rnd.randrange(ROWS)
        if any((x + dx, y + dy) in taken for dx in (-2, -1, 0, 1, 2) for dy in (-1, 0, 1)):
            continue
        taken.add((x, y))
        big = rnd.random() < 0.15
        g = 1 + (6 + rnd.randrange(2) if big else rnd.randrange(6))
        col = 3 if big else rnd.choice((1, 1, 2, 2, 3))
        c1 = col                                      # BG 0, FG = star entry
        c2 = 0x01 if big else 0x00                    # BG2 0, FG2 = dim star
        stars.append((y * COLS + x, g, c1, c2))
    stars.sort()
    return stars


# ---------------------------------------------------------------- output
def hexrows(data, per=16, ind="        "):
    s = []
    for i in range(0, len(data), per):
        s.append(ind + ".BYTE   " + ",".join(f"${b:02X}" for b in data[i:i + per]))
    return "\n".join(s)


def write_inc(pal, ramp, glyphs, stars, sprites, logo_w, logo, font):
    o = ["; data.inc - GENERATED by tools/pack.py from art/*.txt.  Do not edit.", ""]
    o.append(f"GLYPH_FIRST     = ${GLYPH_FIRST:02X}")
    o.append(f"NGLYPHS         = {len(glyphs)}")
    o.append(f"G_BLANK         = ${GLYPH_FIRST:02X}")
    o.append(f"NSTARS          = {len(stars)}")
    o.append(f"LOGO_W          = {logo_w}")
    o.append(f"LOGO_ROWS       = {LOGO_ROWS}")
    o.append(f"LOGO_COL        = {(80 - logo_w) // 2}")
    o.append(f"LOGO_TOP        = {LOGO_TOP}")
    o.append(f"NPATTERNS       = {len(sprites)}")
    for i, (n, _) in enumerate(sprites):
        o.append(f"SP_{n:<12} = {i}")
    o.append("")
    o.append("pal_data:")
    o.append(hexrows([c for rgb in pal for c in rgb], 12))
    o.append("; twinkle ramp for palette entries 1-3 (6 colours, RGB)")
    o.append("tw_data:")
    o.append(hexrows([c for rgb in ramp for c in rgb], 12))
    o.append("")
    o.append("glyph_data:")
    o.append(hexrows([b for g in glyphs for b in g], 8))
    o.append("")
    o.append("; starfield: tile index (lo/hi), glyph, color, color2")
    o.append("star_lo:")
    o.append(hexrows([s[0] & 255 for s in stars]))
    o.append("star_hi:")
    o.append(hexrows([s[0] >> 8 for s in stars]))
    o.append("star_gl:")
    o.append(hexrows([GLYPH_FIRST + s[1] for s in stars]))
    o.append("star_c1:")
    o.append(hexrows([s[2] for s in stars]))
    o.append("star_c2:")
    o.append(hexrows([s[3] for s in stars]))
    o.append("")
    o.append("; intro logo: LOGO_ROWS x LOGO_W glyph codes, 0 = leave alone")
    o.append("logo_map:")
    o.append(hexrows(logo, 16))
    hive = read_hive()
    o.append(f"HIVE_W          = {HIVE_W}")
    o.append(f"HIVE_H          = {HIVE_H}")
    o.append(f"HV_CORE_C1      = ${HIVE_CELLS[5][1]:02X}")
    o.append(f"HV_CORE_C2      = ${HIVE_CELLS[5][2]:02X}")
    o.append(f"HV_CORE_C1B     = ${CORE_PULSE[0]:02X}")
    o.append(f"HV_CORE_C2B     = ${CORE_PULSE[1]:02X}")
    o.append("; hive cells by code: 0 empty 1 comb 2 armour 3 cracked 4 hull 5 core")
    for j, lbl in enumerate(("hv_gl", "hv_gr", "hv_c1", "hv_c2")):
        vals = []
        for art, c1, c2 in HIVE_CELLS:
            g = GLYPH_FIRST if art is None else HIVE_GLYPH[art]
            vals.append((g, g if art is None else g + 1, c1, c2)[j])
        o.append(f"{lbl}:")
        o.append(hexrows(vals))
    core = [i for i, c in enumerate(hive) if c == 5]
    o.append(f"NCORE           = {len(core)}")
    o.append("core_cells:")
    o.append(hexrows(core))
    o.append("; the hive (art/hive.txt): HIVE_H rows x HIVE_W cell codes")
    o.append("hive_init:")
    o.append(hexrows(hive, 32))
    o.append("; PSG periods (2 MHz clock) for MIDI notes 36-96; note n = MIDI 35+n")
    per = [round(125000 / (440 * 2 ** ((m - 69) / 12))) for m in range(36, 97)]
    o.append("note_lo:")
    o.append(hexrows([p & 255 for p in per]))
    o.append("note_hi:")
    o.append(hexrows([p >> 8 for p in per]))
    o.append("; small tile font: ASCII 32-95 -> glyph")
    o.append("font_map:")
    o.append(hexrows([font.get(chr(c), GLYPH_FIRST) for c in range(32, 96)]))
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


def preview(path, pal, stars, sprites):
    S = 3
    W, H = 320, 160 + 8 + 56
    img = [[(0, 0, 0)] * W for _ in range(H)]
    for idx, g, c1, c2 in stars:
        tx, ty = (idx % COLS) * 4, (idx // COLS) * 8
        for x, y, v in STAR_GLYPHS[g - 1]:
            img[ty + y][tx + x] = pal[c1 & 15] if v == 3 else pal[c2 & 15]
    spr = {n: px for n, px in sprites}

    def put(name, x, y, off=0, dbl=False):
        px, k = spr[name], (2 if dbl else 1)
        for r in range(16 * k):
            for c in range(16 * k):
                v = px[r // k][c // k]
                if v and 0 <= y + r < H and 0 <= x + c < W:
                    img[y + r][x + c] = pal[(v + off) & 15]

    # formation as the game lays it out (6 columns, spacing 24)
    for col in range(6):
        x = 160 - 8 + (2 * col - 5) * 12
        put("HORNET1", x, 14)
        put("MITE1", x, 31)
        put("MITE2" if col % 2 else "MITE1", x, 48)
    put("HORNET2", 70, 80)                               # a diver
    put("STING", 74, 100)
    put("BURST3", 230, 60)
    put("SHARD1", 220, 52)
    put("SHARD2", 246, 54)
    put("SHOT", 152, 100)
    put("SHIP1", 152, 142)
    put("SHIELD", 144, 130, dbl=True)
    put("SHIP2", 40, 142)
    x, y = 0, 170
    for n, px in sprites:
        put(n, x, y)
        x += 18
        if x > W - 16:
            x, y = 0, y + 18
    rgb = []
    for row in img:
        for _ in range(S):
            for p in row:
                rgb.extend(p * S)
    png(path, W * S, H * S, rgb)


def intro_preview(path, pal, stars, sprites, glyphs, logo_w, logo, font):
    """The intro screen as title.asm draws it (text and sprites placed the same)."""
    import re
    W, H = 320, 160
    img = [[(0, 0, 0)] * W for _ in range(H)]
    tiles = {}
    for idx, g, c1, c2 in stars:
        tiles[idx] = (GLYPH_FIRST + g, c1, c2)
    lc = LOGO_COL
    shim = [4, 5, 6, 7]
    for r in range(LOGO_ROWS):
        for x in range(logo_w):
            tiles[(LOGO_TOP + r) * 80 + lc + x] = (logo[r * logo_w + x] or GLYPH_FIRST, shim[r], 0)
    src = open(os.path.join(ROOT, "title.asm"), encoding="utf8").read()
    for col, row, lbl, c in re.findall(r"TTEXT\s+(\d+),\s*(\d+),\s*(\w+),\s*\$?([0-9A-Fa-f]+)", src):
        m = re.search(lbl + r":\s*\.BYTE\s+\"([^\"]*)\"", src)
        for i, ch in enumerate(m.group(1)):
            tiles[int(row) * 80 + int(col) + i] = (font.get(ch, GLYPH_FIRST), int(c, 16), 0)
    for idx, (g, c1, c2) in tiles.items():
        gb = glyphs[g - GLYPH_FIRST]
        tx, ty = (idx % 80) * 4, (idx // 80) * 8
        for y in range(8):
            for x in range(4):
                v = (gb[y] >> (2 * x)) & 3
                img[ty + y][tx + x] = [pal[c2 >> 4], pal[c1 >> 4], pal[c2 & 15], pal[c1 & 15]][v]
    spr = {n: px for n, px in sprites}
    for name, x, y in re.findall(r";\s*PREVIEW\s+(\w+)\s+(\d+)\s+(\d+)", src):
        for r in range(16):
            for c in range(16):
                v = spr[name][r][c]
                if v:
                    img[int(y) + r][int(x) + c] = pal[v]
    rgb = []
    for row in img:
        for _ in range(3):
            for p in row:
                rgb.extend(p * 3)
    png(path, W * 3, H * 3, rgb)


def hive_preview(path, pal, stars, sprites):
    """The hive part way down (top at y=24) with its guards and the ship."""
    W, H = 320, 160
    img = [[(0, 0, 0)] * W for _ in range(H)]
    for idx, g, c1, c2 in stars:
        tx, ty = (idx % COLS) * 4, (idx // COLS) * 8
        for x, y, v in STAR_GLYPHS[g - 1]:
            img[ty + y][tx + x] = pal[c1 & 15] if v == 3 else pal[c2 & 15]
    hive = read_hive()
    hx, hy = 32, 24
    for i, code in enumerate(hive):
        art, c1, c2 = HIVE_CELLS[code]
        if art is None:
            continue
        cx, cy = hx + (i % HIVE_W) * 8, hy + (i // HIVE_W) * 8
        for y in range(8):
            for x in range(8):
                v = PIX[HIVE_ART[art][y][x]]
                img[cy + y][cx + x] = [pal[c2 >> 4], pal[c1 >> 4], pal[c2 & 15], pal[c1 & 15]][v]
    spr = {n: px for n, px in sprites}

    def put(name, x, y):
        for r in range(16):
            for c in range(16):
                v = spr[name][r][c]
                if v and 0 <= y + r < H and 0 <= x + c < W:
                    img[y + r][x + c] = pal[v]
    for col in range(6):
        put("HORNET1" if col % 2 else "MITE1", 156 + (2 * col - 5) * 12, hy + 67)
    put("STING", 100, 110)
    put("SHOT", 152, 118)
    put("SHIP1", 152, 142)
    rgb = []
    for row in img:
        for _ in range(3):
            for p in row:
                rgb.extend(p * 3)
    png(path, W * 3, H * 3, rgb)


LOGO_TOP = 1                    # tile row of the logo (title.asm uses the same)
LOGO_COL = None                 # set in main: centred


def main():
    pal, ramp = read_palette()
    sprites = read_sprites()
    glyphs, logo0, font = build_glyphs()
    logo_w, logo = logo_map(logo0)
    global LOGO_COL
    LOGO_COL = (80 - logo_w) // 2
    stars = make_stars()
    write_inc(pal, ramp, glyphs, stars, sprites, logo_w, logo, font)
    print(f"data.inc: {len(glyphs)} glyphs, {len(stars)} stars, {len(sprites)} patterns")
    if "--png" in sys.argv:
        out = sys.argv[sys.argv.index("--png") + 1]
        preview(out, pal, stars, sprites)
        intro_preview(out.replace(".png", "_intro.png"), pal, stars, sprites, glyphs, logo_w, logo, font)
        hive_preview(out.replace(".png", "_hive.png"), pal, stars, sprites)
        print("preview:", out)


if __name__ == "__main__":
    main()
