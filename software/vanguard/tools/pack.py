#!/usr/bin/env python3
"""Vanguard asset packer.

    python3 tools/pack.py              check the art, write data.inc
    python3 tools/pack.py --png OUT    also render a preview PNG (the
                                       screen's fixed parts, sample dots
                                       and sprites, and the sprite sheet)

Inputs (art/):
    palette.txt   16 entries "i RRGGBB"
    sprites.txt   made by tools/shapes.py from ships.txt
    hud.txt       text glyphs: the instruments' font and symbols
    map.txt       tile glyphs for the frontier map (in the scanner's panel)

The screen (Multicolor 80 + Mixed, tiles of 4x8 steps, 2 bits a pixel):
    the scanner   tile columns SC_COL0.., rows SC_ROW0.. (32 x 16 tiles =
                  128 x 128 steps): the whole 1024 x 1024 sector at 1/8
    the forward   tile columns FV_COL0..79, rows 0-19: the view ahead
      view
Both draw moving things as dots: one glyph for each position of a single
lit pixel (value 3, the cell's FG colour) in a tile, 32 in all.  The fixed
parts (panel frames and the crosshair in value 2, FG2; the beam's two
lines in value 1, BG = palette entry E, black until the beam fires) are
one overlay, drawn once.

Output: data.inc (committed, so the build machine does not need Python).
"""
from __future__ import annotations

import math
import re
import os
import struct
import sys
import zlib

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.normpath(os.path.join(HERE, ".."))
ART = os.path.join(ROOT, "art")

GLYPH_FIRST = 0x80
COLS, ROWS = 80, 20
SC_COL0, SC_ROW0, SC_COLS, SC_ROWS = 1, 2, 32, 16
FV_COL0 = 35
CX = FV_COL0 * 4 + (COLS - FV_COL0) * 2     # the forward view's middle (steps)
CY = 80
PE_BEAM = 0xE
C_FRAME = 0x8
OV_C1 = (PE_BEAM << 4) | 0x3                # overlay cells: BG beam, FG star
OV_C2 = C_FRAME                             # FG2 frame / crosshair, BG2 space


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
    codes = set()
    for code, name, rows in out:
        if len(rows) != 8:
            die(f"hud.txt: glyph {code} needs 8 rows")
        if code in codes:
            die(f"hud.txt: glyph {code} twice")
        if not (1 <= code < 128):
            die(f"hud.txt: glyph {code}: 1-127 only (128 up are the tiles')")
        codes.add(code)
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


def pattern_bytes(px):
    return [px[y][x] | (px[y][x + 1] << 4) for y in range(16) for x in range(0, 16, 2)]


def glyph_bytes(pix):
    """pix[y][x] (0-3), 4 x 8 -> 8 bytes, bits 1-0 = leftmost pixel"""
    return [sum(pix[y][x] << (2 * x) for x in range(4)) for y in range(8)]


# ---------------------------------------------------------------- overlay
def overlay():
    """The fixed parts, as a 320 x 160 pixel map of values 0-2."""
    img = [[0] * (COLS * 4) for _ in range(ROWS * 8)]

    def put(x, y, v):
        if 0 <= x < COLS * 4 and 0 <= y < ROWS * 8:
            img[y][x] = max(img[y][x], v)

    def line(x0, y0, x1, y1, v):
        n = max(abs(x1 - x0), abs(y1 - y0))
        for i in range(n + 1):
            put(round(x0 + (x1 - x0) * i / n), round(y0 + (y1 - y0) * i / n), v)
    # the scanner's frame, a step outside its area
    sx0, sy0 = SC_COL0 * 4, SC_ROW0 * 8
    sx1, sy1 = sx0 + SC_COLS * 4 - 1, sy0 + SC_ROWS * 8 - 1
    line(sx0 - 2, sy0 - 2, sx1 + 2, sy0 - 2, 2)
    line(sx0 - 2, sy1 + 2, sx1 + 2, sy1 + 2, 2)
    line(sx0 - 2, sy0 - 2, sx0 - 2, sy1 + 2, 2)
    line(sx1 + 2, sy0 - 2, sx1 + 2, sy1 + 2, 2)
    # the forward view's left edge
    fx = FV_COL0 * 4 - 2
    line(fx, 0, fx, ROWS * 8 - 1, 2)
    # the beam: from the bottom corners toward the crosshair
    line(FV_COL0 * 4 + 1, ROWS * 8 - 1, CX - 5, CY + 4, 1)
    line(COLS * 4 - 2, ROWS * 8 - 1, CX + 5, CY + 4, 1)
    # the crosshair
    for d in range(3, 8):
        put(CX - d, CY, 2)
        put(CX + d, CY, 2)
    for d in range(3, 7):
        put(CX, CY - d, 2)
        put(CX, CY + d, 2)
    return img


def read_map():
    """[(name, 8 rows of 4 values)]; icons give NAME_L, NAME_R"""
    out, cur = [], None
    for n, line in enumerate(open(os.path.join(ART, "map.txt"), encoding="utf8"), 1):
        line = line.rstrip("\n")
        if not line.strip() or line.startswith("# "):
            continue
        if line.startswith(("glyph ", "icon ")):
            kind, name = line.split()
            cur = [kind, name, []]
            out.append(cur)
            continue
        want = 4 if cur and cur[0] == "glyph" else 8
        if cur is None or len(line) != want or set(line) - set(".#+"):
            die(f"map.txt:{n}: expected {want} of '.', '#', '+'")
        cur[2].append([{".": 0, "+": 2, "#": 3}[c] for c in line])
    res = []
    for kind, name, rows in out:
        if len(rows) != 8:
            die(f"map.txt: {name} needs 8 rows")
        if kind == "glyph":
            res.append((name, rows))
        else:
            res.append((name + "_L", [r[:4] for r in rows]))
            res.append((name + "_R", [r[4:] for r in rows]))
    return res


def build():
    glyphs, index = [], {}

    def add(rows):
        key = tuple(rows)
        if key not in index:
            index[key] = GLYPH_FIRST + len(glyphs)
            glyphs.append(list(rows))
        return index[key]
    blank = add(glyph_bytes([[0] * 4 for _ in range(8)]))
    dots = []
    for y in range(8):
        for x in range(4):
            pix = [[0] * 4 for _ in range(8)]
            pix[y][x] = 3
            dots.append(add(glyph_bytes(pix)))
    img = overlay()
    ov = []
    for r in range(ROWS):
        for c in range(COLS):
            pix = [[img[8 * r + y][4 * c + x] for x in range(4)] for y in range(8)]
            if any(any(row) for row in pix):
                ov.append((r * COLS + c, add(glyph_bytes(pix))))
    mg = {name: add(glyph_bytes(rows)) for name, rows in read_map()}
    if GLYPH_FIRST + len(glyphs) > 256:
        die("too many glyphs")
    return glyphs, blank, dots, ov, img, mg


# ---------------------------------------------------------------- output
def hexrows(data, per=16, ind="        "):
    return "\n".join(ind + ".BYTE   " + ",".join(f"${b & 255:02X}" for b in data[i:i + per])
                     for i in range(0, len(data), per))


def write_inc(pal, sprites, glyphs, blank, dots, ov, hud, mg):
    o = ["; data.inc - GENERATED by tools/pack.py from art/*.txt.  Do not edit.", ""]
    o.append(f"GLYPH_FIRST     = ${GLYPH_FIRST:02X}")
    o.append(f"NGLYPHS         = {len(glyphs)}")
    o.append(f"G_BLANK         = ${blank:02X}")
    o.append(f"G_DOT           = ${dots[0]:02X}           ; + 4 y + x")
    o.append(f"SC_COL0         = {SC_COL0}")
    o.append(f"SC_ROW0         = {SC_ROW0}")
    o.append(f"SC_X0           = {SC_COL0 * 4}            ; the scanner's top left, steps")
    o.append(f"SC_Y0           = {SC_ROW0 * 8}")
    o.append(f"FV_COL0         = {FV_COL0}")
    o.append(f"FV_X0           = {FV_COL0 * 4}           ; the forward view: x FV_X0-319, y 0-159")
    o.append(f"CX              = {CX}           ; its middle")
    o.append(f"CY              = {CY}")
    o.append(f"OV_C1           = ${OV_C1:02X}")
    o.append(f"OV_C2           = ${OV_C2:02X}")
    o.append(f"NOVERLAY        = {len(ov)}")
    o.append(f"NPATTERNS       = {len(sprites)}")
    for i, (n, _) in enumerate(sprites):
        o.append(f"SP_{n:<12} = {i}")
    for name, g in mg.items():
        o.append(f"MG_{name:<12} = ${g:02X}")
    for code, name, _ in hud:
        if name != "CH":
            o.append(f"HG_{name:<12} = {code}")
    o.append("")
    o.append("pal_data:")
    o.append(hexrows([c for rgb in pal for c in rgb], 12))
    o.append("glyph_data:")
    o.append(hexrows([b for g in glyphs for b in g], 8))
    o.append("; the fixed overlay: tile cell (row x 80 + column) and its glyph")
    o.append("ov_lo:")
    o.append(hexrows([c & 255 for c, _ in ov]))
    o.append("ov_hi:")
    o.append(hexrows([c >> 8 for c, _ in ov]))
    o.append("ov_gl:")
    o.append(hexrows([g for _, g in ov]))
    o.append("; sine of a 256th of a turn, x 127 (cosine: 64 further on)")
    o.append("sin_tab:")
    sn = [round(127 * math.sin(2 * math.pi * i / 256)) for i in range(256 + 64)]
    o.append(hexrows(sn))
    o.append("; 32768 / f - 128, f = 128-255 (the projection's divide)")
    o.append("rec_tab:")
    o.append(hexrows([min(128, round(32768 / f) - 128) for f in range(128, 256)]))
    o.append("; atan(i / 32) in 256ths of a turn, i = 0-32")
    o.append("atan_tab:")
    o.append(hexrows([round(math.atan(i / 32) * 256 / (2 * math.pi)) for i in range(33)]))
    o.append("")
    o.append("; text glyphs: runs of first code, count, count x 8 bytes; count 0 ends")
    o.append("font_data:")
    i = 0
    while i < len(hud):
        j = i
        while j + 1 < len(hud) and hud[j + 1][0] == hud[j][0] + 1:
            j += 1
        o.append(f"        .BYTE   ${hud[i][0]:02X},{j - i + 1}")
        o.append(hexrows([b for g in hud[i:j + 1] for b in g[2]], 8))
        i = j + 1
    o.append("        .BYTE   0,0")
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


# ---------------------------------------------------------------- preview
def png(path, w, h, rgb):
    raw = b"".join(b"\x00" + bytes(rgb[y * w * 3:(y + 1) * w * 3]) for y in range(h))

    def chunk(t, d):
        c = struct.pack(">I", len(d)) + t + d
        return c + struct.pack(">I", zlib.crc32(t + d) & 0xFFFFFFFF)
    open(path, "wb").write(b"\x89PNG\r\n\x1a\n" + chunk(b"IHDR", struct.pack(">IIBBBBB", w, h, 8, 2, 0, 0, 0))
                           + chunk(b"IDAT", zlib.compress(raw, 9)) + chunk(b"IEND", b""))


def preview(path, pal, sprites, img):
    W, H = 320, 160 + 8 + 3 * 18
    pal = list(pal)
    pal[PE_BEAM] = (120, 255, 255)              # the beam as it fires
    out = [[(0, 0, 0)] * W for _ in range(H)]
    vals = {1: pal[PE_BEAM], 2: pal[C_FRAME], 3: pal[3]}
    for y in range(160):
        for x in range(320):
            if img[y][x]:
                out[y][x] = vals[img[y][x]]
    spr = dict(sprites)

    def put(name, x, y, dbl=False):
        k = 2 if dbl else 1
        for r in range(16 * k):
            for c in range(16 * k):
                v = spr[name][r // k][c // k]
                if v and 0 <= y + r < H and 0 <= x + c < W:
                    out[y + r][x + c] = pal[v]
    import random
    rnd = random.Random(5)
    for _ in range(30):                          # stars and scanner dots
        out[rnd.randrange(0, 160)][rnd.randrange(FV_COL0 * 4, 320)] = pal[rnd.choice((1, 0xC, 3))]
    for _ in range(5):
        out[SC_ROW0 * 8 + rnd.randrange(128)][SC_COL0 * 4 + rnd.randrange(128)] = pal[9]
    put("CRUISER1", SC_COL0 * 4 + 56, SC_ROW0 * 8 + 56)
    put("DART16", CX - 16, CY - 46, dbl=True)
    put("DART12", CX + 40, CY - 8)
    put("DART8", CX - 70, CY + 10)
    put("DART4", CX + 60, CY + 30)
    put("BOLT1", CX + 20, CY + 30)
    put("WEDGE16", CX - 60, CY - 70)
    put("SHADE16", CX + 50, CY - 60)
    put("GHOST12", CX + 70, CY + 40)
    put("ROCK16", CX - 80, CY + 20, dbl=True)
    put("MINE1", CX + 30, CY + 50)
    put("TORP2", CX - 8, CY - 8)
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


def hud_preview(path, pal, hud):
    """The instruments as the game lays them out (video.asm), 640 x 64"""
    gl = {code: rows for code, _, rows in hud}
    W, H = 80, 4
    cells = [[(32, 0x04)] * W for _ in range(H)]
    def put(c, r, text, col):
        for i, ch in enumerate(text):
            cells[r][c + i] = (ord(ch) if isinstance(ch, str) else ch, col)
    def plate(c, r, text):
        put(c, r, [11], 0x0C)
        put(c + 1, r, text, 0xC0)
        put(c + 1 + len(text), r, [12], 0x0C)
    def gauge(c, r, n, frac):
        px = round(frac * n * 7)
        col = 0x0F if px * 2 >= n * 7 else (0x05 if px * 4 >= n * 7 else 0x07)
        put(c, r, [1], col)
        for i in range(n):
            put(c + 1 + i, r, [3 + max(0, min(7, px - 7 * i))], col)
        put(c + 1 + n, r, [2], col)
    plate(0, 0, "SCORE"); put(8, 0, "001200", 0x04)
    plate(16, 0, "SHIELDS"); gauge(26, 0, 14, 0.8)
    plate(44, 0, "HULL"); gauge(51, 0, 14, 0.4)
    plate(7, 1, "ENERGY"); gauge(16, 1, 14, 0.2)
    plate(33, 1, "TORPS"); put(41, 1, [15] * 7, 0x0B); put(48, 1, [15] * 3, 0x01)
    plate(52, 1, "SPEED"); put(60, 1, [16] * 2, 0x0A); put(62, 1, [16] * 2, 0x01)
    plate(65, 1, "HEADING"); put(75, 1, "045", 0x04); put(78, 1, [20], 0x04)
    put(32, 2, "RAIDERS INBOUND", 0x05)
    plate(0, 3, "HIGH"); put(7, 3, "005000", 0x04)
    plate(15, 3, "WAVE"); put(22, 3, "  3", 0x04)
    plate(27, 3, "RAIDERS"); put(37, 3, [14] * 3, 0x09)
    plate(45, 3, "SHIPS"); put(53, 3, [13] * 3, 0x0A)
    put(62, 3, "P PAUSE   ESC QUIT", 0x0C)
    img = []
    for r in range(H):
        for y in range(8):
            line = []
            for c in range(W):
                code, col = cells[r][c]
                bits = gl.get(code, [0] * 8)[y]
                for x in range(8):
                    on = x < 7 and bits >> x & 1
                    line.append(pal[col & 15] if on else pal[col >> 4])
            img += [line, line]
    rgb = []
    for line in img:
        for _ in range(2):
            for p in line:
                rgb.extend(p * 2)
    png(path, W * 8 * 2, H * 16 * 2, rgb)


def map_preview(path, pal, maps):
    """The map panel as map_contents draws it, with a made-up state"""
    g = dict(maps)
    W, H = SC_COLS * 4, SC_ROWS * 8
    img = [[(0, 0, 0)] * W for _ in range(H)]
    def tile(c, r, name, col, c2=0):
        for y in range(8):
            for x in range(4):
                v = g[name][y][x] if name else 0
                rgb = {0: pal[c2 >> 4], 2: pal[c2 & 15], 3: pal[col]}.get(v, (0, 0, 0))
                img[r * 8 + y][c * 4 + x] = rgb
    for cy in range(4):
        for cx in range(4):
            for i in range(8):
                for j in range(4):
                    c, r = 8 * cx + i, 4 * cy + j
                    if cy and j == 0 and cx and i == 0: tile(c, r, "GX", 0, 0x08)
                    elif cy and j == 0: tile(c, r, "GH", 0, 0x08)
                    elif cx and i == 0: tile(c, r, "GV", 0, 0x08)
    raid = {0: 3, 1: 2, 6: 1, 11: 2}
    posts = {6: 7, 8: 3, 11: 8, 14: 6}
    for s in range(16):
        cx, cy = s % 4, s // 4
        c, r = 8 * cx, 4 * cy
        tile(c + 1, r + 1, "CH_" + "ABCD"[cx], 0x5 if s == 9 else 0xC)
        tile(c + 2, r + 1, "CH_" + "1234"[cy], 0x5 if s == 9 else 0xC)
        if raid.get(s):
            tile(c + 1, r + 2, "RAID_L", 9); tile(c + 2, r + 2, "RAID_R", 9)
            tile(c + 3, r + 2, f"CH_{raid[s]}", 9)
        if s in posts:
            h = posts[s]; col = 0xF if h >= 5 else (5 if h >= 3 else 7)
            tile(c + 5, r + 2, "POST_L", col); tile(c + 6, r + 2, "POST_R", col)
            tile(c + 5, r + 3, f"CH_{h}", col)
        if s == 13:
            tile(c + 5, r + 2, "DEPOT_L", 0xB); tile(c + 6, r + 2, "DEPOT_R", 0xB)
            tile(c + 1, r + 3, "YOU_L", 0xA); tile(c + 2, r + 3, "YOU_R", 0xA)
    rgb = []
    for row in img:
        for _ in range(3):
            for p in row:
                rgb.extend(p * 3)
    png(path, W * 3, H * 3, rgb)


def main():
    pal = read_palette()
    sprites = read_sprites()
    hud = read_hud()
    glyphs, blank, dots, ov, img, mg = build()
    write_inc(pal, sprites, glyphs, blank, dots, ov, hud, mg)
    print(f"data.inc: {len(glyphs)} glyphs, {len(ov)} overlay cells, {len(sprites)} patterns, {len(hud)} text glyphs")
    if "--png" in sys.argv:
        out = sys.argv[sys.argv.index("--png") + 1]
        preview(out, pal, sprites, img)
        hud_preview(out.replace(".png", "_hud.png"), pal, hud)
        map_preview(out.replace(".png", "_map.png"), pal, read_map())
        print("preview:", out)


if __name__ == "__main__":
    main()
