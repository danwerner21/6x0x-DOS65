#!/usr/bin/env python3
"""Bit Sweeper asset packer.

    python3 tools/pack.py              check the art, write data.inc
    python3 tools/pack.py --png OUT    also render a preview PNG (maze with the
                                       cast at their start places + sprite sheet)
    ... --png OUT --title              preview the title board instead
    ... --png OUT --board N            preview board N (0 = first)

Inputs (art/):
    palette.txt   16 entries "i RRGGBB"
    boards.txt    the boards in play order: "maze file  trace RRGGBB  highlight RRGGBB"
    maze*.txt     40x19 cells: # wall  . bit  o surge capacitor  (space) open
                  t tunnel (open, slows viruses)  h quarantine bay  - bay door
    sprites.txt   "sprite NAME" + 16 rows of 16 chars ('.' or a hex palette index)
    title.txt     40x19 title board: '#' trace cells (the logo), spaces

Output: data.inc (committed, so the build machine does not need Python).

The maze is a thin-wall lattice: walls are drawn as circuit traces through
the middle of their cells, joined to their wall neighbours, with a via pad
where a trace ends or branches.  Rules checked here: every open cell is
reachable, no dead ends, no 2x2 open or 2x2 wall blocks (outside the bay),
left-right symmetry (warning only).
"""
from __future__ import annotations

import os
import struct
import sys
import zlib

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.normpath(os.path.join(HERE, ".."))
ART = os.path.join(ROOT, "art")

MAZE_W, MAZE_H = 40, 19
CELL = 8                       # pixels (= sprite steps) per cell, square

# cell codes in the game's maze array (must match defines.asm)
C_EMPTY, C_BIT, C_POWER, C_TUNNEL, C_BAY, C_DOOR, C_WALL = 0, 1, 2, 3, 4, 5, 0x10
CHAR_CODE = {" ": C_EMPTY, ".": C_BIT, "o": C_POWER, "t": C_TUNNEL, "h": C_BAY, "-": C_DOOR}

GLYPH_FIRST = 0x80

# start places, in pixels (cell * 8, + 4 = between two cells); see defines.asm
BAY_X = 19 * 8 + 4            # door is cells 19-20
START = {"robot": (BAY_X, 13 * 8), "v0": (BAY_X, 7 * 8),
         "v1": (17 * 8, 9 * 8), "v2": (BAY_X, 9 * 8), "v3": (22 * 8, 9 * 8)}


def die(msg):
    sys.exit(f"pack.py: {msg}")


# ---------------------------------------------------------------- palette
def read_palette():
    pal = [None] * 16
    for line in open(os.path.join(ART, "palette.txt"), encoding="utf8"):
        line = line.split("#")[0].strip()
        if not line:
            continue
        parts = line.split()
        i, rgb = int(parts[0], 16), parts[1]
        pal[i] = tuple(int(rgb[k:k + 2], 16) for k in (0, 2, 4))
    if None in pal:
        die("palette.txt must set all 16 entries")
    return pal


# ---------------------------------------------------------------- boards
BONUS_GAP1, BONUS_GAP2 = 70, 170   # bits eaten before each bonus item comes out


def read_boards():
    out = []
    for line in open(os.path.join(ART, "boards.txt"), encoding="utf8"):
        line = line.split("#")[0].strip()
        if not line:
            continue
        parts = line.split()
        rgb = []
        for h in parts[1:3]:
            rgb += [int(h[k:k + 2], 16) for k in (0, 2, 4)]
        out.append((parts[0], rgb))
    if not 1 <= len(out) <= 8:
        die("boards.txt needs 1-8 boards")
    return out


# ---------------------------------------------------------------- maze
def read_maze(name="maze.txt"):
    rows = [r.rstrip("\n") for r in open(os.path.join(ART, name), encoding="utf8")]
    rows = [r for r in rows if not r.startswith(";")]
    rows = [r.ljust(MAZE_W) for r in rows if r.strip() != "" or False][:MAZE_H]
    if len(rows) != MAZE_H:
        die(f"{name} needs {MAZE_H} rows, has {len(rows)}")
    for y, r in enumerate(rows):
        if len(r) != MAZE_W:
            die(f"{name} row {y} is {len(r)} wide, not {MAZE_W}")
        for x, ch in enumerate(r):
            if ch != "#" and ch not in CHAR_CODE:
                die(f"maze row {y} col {x}: unknown char {ch!r}")
    return rows


def is_wall(rows, x, y):
    if y < 0 or y >= MAZE_H or x < 0 or x >= MAZE_W:
        return False
    return rows[y][x] == "#"


def passable(ch):
    return ch in ". ot"


def check_maze(rows):
    errs, warns = [], []
    # symmetry
    for y, r in enumerate(rows):
        if r != r[::-1]:
            warns.append(f"row {y} is not left-right symmetric")
    # border
    for x in range(MAZE_W):
        if passable(rows[0][x]) or passable(rows[MAZE_H - 1][x]):
            errs.append(f"top/bottom border open at col {x}")
    for y in range(MAZE_H):
        l, r = rows[y][0], rows[y][MAZE_W - 1]
        if passable(l) != passable(r):
            errs.append(f"row {y}: tunnel must be open at both edges")
        if passable(l) and l != "t":
            errs.append(f"row {y}: an edge opening must be a tunnel cell 't'")
    # neighbours with left-right wrap (tunnels)
    def nbrs(x, y):
        for dx, dy in ((0, -1), (-1, 0), (0, 1), (1, 0)):
            nx, ny = (x + dx) % MAZE_W, y + dy
            if 0 <= ny < MAZE_H and passable(rows[ny][nx]):
                yield nx, ny
    cells = [(x, y) for y in range(MAZE_H) for x in range(MAZE_W) if passable(rows[y][x])]
    # dead ends
    for x, y in cells:
        if len(list(nbrs(x, y))) < 2:
            errs.append(f"dead end at {x},{y}")
    # reachability from the robot's start
    sx, sy = START["robot"][0] // CELL, START["robot"][1] // CELL
    if not passable(rows[sy][sx]):
        errs.append("robot start cell is not open")
    seen, todo = {(sx, sy)}, [(sx, sy)]
    while todo:
        c = todo.pop()
        for n in nbrs(*c):
            if n not in seen:
                seen.add(n)
                todo.append(n)
    for c in cells:
        if c not in seen:
            errs.append(f"cell {c} cannot be reached")
            break
    # 2x2 blocks (the bay is exempt)
    for y in range(MAZE_H - 1):
        for x in range(MAZE_W - 1):
            q = [rows[y][x], rows[y][x + 1], rows[y + 1][x], rows[y + 1][x + 1]]
            if any(ch in "h-" for ch in q):
                continue
            if all(passable(ch) for ch in q):
                errs.append(f"2x2 open block at {x},{y}")
            if all(ch == "#" for ch in q):
                errs.append(f"2x2 wall block at {x},{y}")
    # places the game assumes (defines.asm)
    for name, (px, py) in START.items():
        cy = py // CELL
        for cx in {px // CELL, (px + CELL - 1) // CELL}:
            ch = rows[cy][cx]
            if name.startswith("v") and name != "v0":
                if ch != "h":
                    errs.append(f"{name} start {cx},{cy} must be in the bay")
            elif not passable(ch):
                errs.append(f"{name} start {cx},{cy} is not open")
    if rows[8][19] != "-" or rows[8][20] != "-":
        errs.append("bay door must be cells 19-20 of row 8")
    if not (passable(rows[7][19]) and passable(rows[7][20])):
        errs.append("row 7 must be open above the bay door")
    if not (passable(rows[11][19]) and passable(rows[11][20])):
        errs.append("row 11 must be open below the bay (bonus place)")
    powers = [(x, y) for y in range(MAZE_H) for x in range(MAZE_W) if rows[y][x] == "o"]
    if len(powers) != 4:
        errs.append(f"need exactly 4 surge capacitors, found {len(powers)}")
    for w in warns:
        print("warning:", w)
    if errs:
        for e in errs[:20]:
            print("error:", e)
        die(f"{len(errs)} maze error(s)")
    return powers


def maze_codes(rows):
    out = []
    for y in range(MAZE_H):
        for x in range(MAZE_W):
            ch = rows[y][x]
            if ch == "#":
                m = (1 if is_wall(rows, x, y - 1) else 0) | (2 if is_wall(rows, x, y + 1) else 0) \
                    | (4 if is_wall(rows, x - 1, y) else 0) | (8 if is_wall(rows, x + 1, y) else 0)
                out.append(C_WALL | m)
            else:
                out.append(CHAR_CODE[ch])
    return out


# ---------------------------------------------------------------- glyphs
# A cell is 8x8 pixels = two 4x8 multicolor tiles.  Pixel values:
# 0 = BG2, 1 = BG, 2 = FG2, 3 = FG.
def trace_cell(mask):
    """Circuit trace for a wall cell with wall neighbours in mask (N1 S2 W4 E8)."""
    on = [[False] * 8 for _ in range(8)]
    for y in range(2, 6):
        for x in range(2, 6):
            on[y][x] = True
    if mask & 1:
        for y in range(0, 2):
            for x in range(2, 6):
                on[y][x] = True
    if mask & 2:
        for y in range(6, 8):
            for x in range(2, 6):
                on[y][x] = True
    if mask & 4:
        for y in range(2, 6):
            for x in range(0, 2):
                on[y][x] = True
    if mask & 8:
        for y in range(2, 6):
            for x in range(6, 8):
                on[y][x] = True
    px = [[0] * 8 for _ in range(8)]
    for y in range(8):
        for x in range(8):
            if not on[y][x]:
                continue
            edge = False
            for dx, dy in ((0, -1), (-1, 0), (0, 1), (1, 0)):
                nx, ny = x + dx, y + dy
                if 0 <= nx < 8 and 0 <= ny < 8 and not on[ny][nx]:
                    edge = True
            px[y][x] = 2 if edge else 3
    n = bin(mask).count("1")
    if n != 2 or mask in (3, 12):           # ends, branches, crossings get a via pad
        if n != 2:
            for y in range(1, 7):
                for x in range(1, 7):
                    ring = y in (1, 6) or x in (1, 6)
                    corner = y in (1, 6) and x in (1, 6)
                    if corner:
                        continue
                    px[y][x] = 2 if ring else 3
            for y in (3, 4):
                for x in (3, 4):
                    px[y][x] = 1
    return px


def parse_cell(lines):
    m = {".": 0, ",": 1, "+": 2, "#": 3}
    return [[m[c] for c in row] for row in lines]


HAND = {
    "BLANK": ["........"] * 8,
    "BIT": ["........", "........", "........", "...##...", "...##...", "........", "........", "........"],
    "POWER": ["...++...", "..####..", ".##++##.", ".#++++#.", ".#++++#.", ".##++##.", "..####..", "...++..."],
    "DOOR": ["........", "........", "........", "++..++..", "++..++..", "........", "........", "........"],
    "LIFE": ["...,,...", ".######.", "#++##++#", "#++##++#", "########", "#,,,,,,#", ".######.", "........"],
    # bonus item icons for row 19 (same order as the item sprites)
    "ICON0": ["........", "........", "..####..", ",,#+#+,,", ",,#+#+,,", "..####..", "........", "........"],
    "ICON1": ["........", "........", "..###+..", ",,###+,,", ",,###+,,", "..###+..", "........", "........"],
    "ICON2": ["........", "..,..,..", ".######.", ".#+####.", ".######.", ".######.", "..,..,..", "........"],
    "ICON3": ["........", "........", "########", "#,,#,,##", "#,,#,,##", "########", "+.+.+.+.", "........"],
    "ICON4": [".#.##.#.", ".######.", "##++++##", ".#+,,+#.", ".#+,,+#.", "##++++##", ".######.", ".#.##.#."],
}
# icon colors (color byte, color2 byte); BG2 is black (row 19)
ICON_COLORS = [(0xB3, 0x06), (0x3B, 0x0C), (0x3B, 0x0C), (0x5D, 0x0F), (0xEF, 0x03)]

# colors per cell kind: (color byte, color2 byte) = ((BG<<4)|FG, (BG2<<4)|FG2)
KIND_COLORS = {
    "WALL": (0x53, 0x12),
    "BLANK": (0x11, 0x11),
    "BIT": (0x14, 0x11),
    "POWER": (0x1E, 0x1C),
    "DOOR": (0x11, 0x1E),
    "LIFE": (0xBD, 0x0E),
}


def tile_bytes(px, half):
    """One 4x8 tile (left half 0 / right half 1) of an 8x8 cell -> 8 bytes."""
    out = []
    for y in range(8):
        b = 0
        for i in range(4):
            b |= px[y][half * 4 + i] << (2 * i)      # bits 1-0 = leftmost pixel
        out.append(b)
    return out


def build_glyphs():
    glyphs, names, cells = [], {}, {}

    def add(name, px):
        cells[name] = px
        names[name] = GLYPH_FIRST + len(glyphs)
        glyphs.append(tile_bytes(px, 0))
        glyphs.append(tile_bytes(px, 1))

    for k in ("BLANK", "BIT", "POWER", "DOOR", "LIFE", "ICON0", "ICON1", "ICON2", "ICON3", "ICON4"):
        add(k, parse_cell(HAND[k]))
    for m in range(16):
        add(f"WALL{m}", trace_cell(m))
    if GLYPH_FIRST + len(glyphs) > 256:
        die("too many glyphs")
    return glyphs, names, cells


def cell_table(names):
    """code (0-31) -> glyph L, glyph R, color, color2"""
    kind = {C_EMPTY: "BLANK", C_BIT: "BIT", C_POWER: "POWER", C_TUNNEL: "BLANK",
            C_BAY: "BLANK", C_DOOR: "DOOR"}
    tab = []
    for code in range(32):
        if code >= C_WALL:
            g, col = f"WALL{code & 15}", KIND_COLORS["WALL"]
        else:
            k = kind.get(code, "BLANK")
            g, col = k, KIND_COLORS[k]
        tab.append((names[g], names[g] + 1, col[0], col[1]))
    return tab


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
            for r in rows:
                px.append([0 if c == "." else int(c, 16) for c in r])
            sprites.append((name, px))
            i += 17
        else:
            i += 1
    if len(sprites) > 32:
        die("more than 32 patterns (one 4K page)")
    return sprites


def pattern_bytes(px):
    out = []
    for y in range(16):
        for x in range(0, 16, 2):
            out.append(px[y][x] | (px[y][x + 1] << 4))   # low nibble = left pixel
    return out


# ---------------------------------------------------------------- output
def hexrows(data, per=16, ind="        "):
    s = []
    for i in range(0, len(data), per):
        s.append(ind + ".BYTE   " + ",".join(f"${b:02X}" for b in data[i:i + per]))
    return "\n".join(s)


def write_inc(pal, boards, glyphs, names, tab, sprites, title):
    o = ["; data.inc - GENERATED by tools/pack.py from art/*.txt.  Do not edit.", ""]
    o.append(f"GLYPH_FIRST     = ${GLYPH_FIRST:02X}")
    o.append(f"NGLYPHS         = {len(glyphs)}")
    for k in ("BLANK", "BIT", "POWER", "DOOR", "LIFE", "ICON0"):
        o.append(f"G_{k:<13}= ${names[k]:02X}")
    o.append(f"NITEMS          = {len(ICON_COLORS)}")
    o.append(f"NBOARDS         = {len(boards)}")
    o.append(f"NPATTERNS       = {len(sprites)}")
    for i, (n, _) in enumerate(sprites):
        o.append(f"SP_{n:<12} = {i}")
    o.append("")
    o.append("pal_data:")
    o.append(hexrows([c for rgb in pal for c in rgb], 12))
    o.append("")
    o.append("glyph_data:")
    o.append(hexrows([b for g in glyphs for b in g], 8))
    o.append("")
    for j, lbl in enumerate(("cell_gl", "cell_gr", "cell_c1", "cell_c2")):
        o.append(f"{lbl}:")
        o.append(hexrows([t[j] for t in tab]))
    o.append("")
    o.append("icon_c1:")
    o.append(hexrows([c[0] for c in ICON_COLORS]))
    o.append("icon_c2:")
    o.append(hexrows([c[1] for c in ICON_COLORS]))
    o.append("")
    # per board: maze, bit count, bonus thresholds, capacitors (4 each), traces
    dots = [sum(1 for c in b["codes"] if c in (C_BIT, C_POWER)) for b in boards]
    at1 = [d - BONUS_GAP1 for d in dots]
    at2 = [d - BONUS_GAP2 for d in dots]
    o.append("board_lo:")
    o.append("        .LOBYTES " + ",".join(f"maze_init{i}" for i in range(len(boards))))
    o.append("board_hi:")
    o.append("        .HIBYTES " + ",".join(f"maze_init{i}" for i in range(len(boards))))
    for lbl, vals in (("brd_dots", dots), ("brd_at1", at1), ("brd_at2", at2)):
        o.append(f"{lbl}_lo:")
        o.append(hexrows([v & 255 for v in vals]))
        o.append(f"{lbl}_hi:")
        o.append(hexrows([v >> 8 for v in vals]))
    o.append("pow_cx:")
    o.append(hexrows([p[0] for b in boards for p in b["powers"]]))
    o.append("pow_cy:")
    o.append(hexrows([p[1] for b in boards for p in b["powers"]]))
    o.append("; trace and highlight RGB (palette entries 2-3), 6 bytes per board")
    o.append("trace_rgb:")
    o.append(hexrows([c for b in boards for c in b["rgb"]], 6))
    o.append("")
    for i, b in enumerate(boards):
        o.append(f"; board {i}: art/{b['file']}")
        o.append(f"maze_init{i}:")
        o.append(hexrows(b["codes"], MAZE_W // 2))
        o.append("")
    o.append("; title board (art/title.txt): the logo drawn as traces")
    o.append("title_init:")
    o.append(hexrows(title, MAZE_W // 2))
    o.append("")
    o.append("; PSG periods (2 MHz clock) for MIDI notes 36-96; note n = MIDI 35+n")
    per = [round(2000000 / (16 * 440.0 * 2 ** ((m - 69) / 12))) for m in range(36, 97)]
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
    data = b"\x89PNG\r\n\x1a\n" + chunk(b"IHDR", struct.pack(">IIBBBBB", w, h, 8, 2, 0, 0, 0)) \
        + chunk(b"IDAT", zlib.compress(raw, 9)) + chunk(b"IEND", b"")
    open(path, "wb").write(data)


def preview(path, pal, codes, cells, names, sprites, title_mode=False, trace=None):
    S = 3                                    # screen scale per art pixel
    W, H = 320, 160 + 8 + 40                 # maze + row 19 + sprite sheet
    img = [[(0, 0, 0)] * W for _ in range(H)]
    if trace:
        pal = list(pal)
        pal[2], pal[3] = tuple(trace[0:3]), tuple(trace[3:6])
    kind = {C_EMPTY: "BLANK", C_BIT: "BIT", C_POWER: "POWER", C_TUNNEL: "BLANK",
            C_BAY: "BLANK", C_DOOR: "DOOR"}

    def put_cell(cx, cy, k, cols):
        c1, c2 = cols
        role = [pal[c2 >> 4], pal[c1 >> 4], pal[c2 & 15], pal[c1 & 15]]
        px = cells[k]
        for y in range(8):
            for x in range(8):
                img[cy * 8 + y][cx * 8 + x] = role[px[y][x]]

    for cy in range(MAZE_H):
        for cx in range(MAZE_W):
            c = codes[cy * MAZE_W + cx]
            if c >= C_WALL:
                put_cell(cx, cy, f"WALL{c & 15}", KIND_COLORS["WALL"])
            else:
                k = kind[c]
                put_cell(cx, cy, k, KIND_COLORS[k])
    for i in range(3):
        put_cell(1 + i * 2, 19, "LIFE", KIND_COLORS["LIFE"])
    for i in range(5):                       # bonus history, as hud_draw places it
        put_cell(30 + i * 2, 19, f"ICON{i}", ICON_COLORS[i])
    spr = {n: px for n, px in sprites}

    def put_spr(name, x, y, off=0, flip=False):
        px = spr[name]
        for r in range(16):
            for c in range(16):
                v = px[r][15 - c if flip else c]
                if v and 0 <= y + r < H and 0 <= x + c < W:
                    img[y + r][x + c] = pal[(v + off) & 15]

    if title_mode:                           # the cast line-up, as title.asm places it
        put_spr("ROBOT_R1", 5 * 8 - 4, 14 * 8 - 4)
        for i, off in enumerate((5, 6, 7, 8)):
            put_spr("VIRUS1", (12 + 7 * i) * 8 - 4, 14 * 8 - 4, off)
            put_spr("FACE_R", (12 + 7 * i) * 8 - 4, 14 * 8 - 4, flip=True)
    else:
        rx, ry = START["robot"]
        put_spr("ROBOT_R1", rx - 4, ry - 4, flip=True)
        for i, off in enumerate((5, 6, 7, 8)):
            vx, vy = START[f"v{i}"]
            put_spr("VIRUS1", vx - 4, vy - 4, off)
            put_spr("FACE_R" if i != 1 else "FACE_D", vx - 4, vy - 4, flip=(i == 0))
        # a quarantined one, for show, top left corridor
        put_spr("VIRUS2", 5 * 8 - 4, 1 * 8 - 4, 9)
        put_spr("FACE_SCARED", 5 * 8 - 4, 1 * 8 - 4)
        put_spr("GOLDCPU", BAY_X - 4, 11 * 8 - 4)          # the bonus place
    # sheet
    x, y = 0, 170
    for n, px in sprites:
        off = 5 if n.startswith("VIRUS") else 0
        put_spr(n, x, y, off)
        x += 18
        if x > W - 16:
            x, y = 0, y + 18
    rgb = []
    for row in img:
        for _ in range(S):
            for p in row:
                rgb.extend(p * S)
    png(path, W * S, H * S, rgb)


def main():
    pal = read_palette()
    boards = []
    for fname, rgb in read_boards():
        rows = read_maze(fname)
        print(f"{fname}:")
        powers = check_maze(rows)
        boards.append({"file": fname, "rgb": rgb, "powers": powers, "codes": maze_codes(rows)})
    glyphs, names, cells = build_glyphs()
    tab = cell_table(names)
    sprites = read_sprites()
    trows = read_maze("title.txt")
    for y, r in enumerate(trows):
        if set(r) - set("# "):
            die(f"title.txt row {y}: only '#' and space allowed")
    title = maze_codes(trows)
    write_inc(pal, boards, glyphs, names, tab, sprites, title)
    dots = [sum(1 for c in b["codes"] if c in (C_BIT, C_POWER)) for b in boards]
    print(f"data.inc: {len(glyphs)} glyphs, {len(sprites)} patterns, "
          f"{len(boards)} boards, bits {dots}")
    if "--png" in sys.argv:
        out = sys.argv[sys.argv.index("--png") + 1]
        if "--title" in sys.argv:
            preview(out, pal, title, cells, names, sprites, title_mode=True)
        else:
            n = int(sys.argv[sys.argv.index("--board") + 1]) if "--board" in sys.argv else 0
            b = boards[n]
            preview(out, pal, b["codes"], cells, names, sprites, trace=b["rgb"])
        print("preview:", out)


if __name__ == "__main__":
    main()
