#!/usr/bin/env python3
"""Pack Wyrmhold's art into WYRMHOLD.GFX and assets.inc.

Inputs (software/wyrmhold/art):
  palette.txt   16 lines "index NAME RRGGBB" - the Wyrmhold 16 palette
  hud.txt       text-format HUD glyphs, "glyph N NAME" + 8 rows of 7 '#'/'.'
                (other lines starting with '#' are comments)
  tiles.txt     16x16 multicolor map tiles (format in the file)
  sprites.txt   16x16 hardware sprite patterns (format in the file)

Outputs (software/wyrmhold):
  WYRMHOLD.GFX  loaded by gfx.asm at start-up (format below)
  assets.inc    HG_* glyph numbers, MT_* metatile numbers, SP_* sprite
                patterns, MU_* songs and JG_* jingles, GFX_VERSION
  title_song.inc  song TITLE from art/music.txt as .BYTE data (the
                title plays before WYRMHOLD.GFX is loaded; sound.asm
                includes it)

WYRMHOLD.GFX format (read sequentially by gfx_load):
  "WYRMGFX" + version byte
  chunks:
    $01 VRAM   page, offset lo, offset hi, length lo, length hi, data
               (copied to physical page `page` at offset 0-$FFF; never
               crosses the 4K page)
    $02 GLYPH  first glyph, count (1-255), count*8 bytes in character
               generator order (row 0 first, bit 0 = leftmost pixel)
    $00 END
  then $1A padding to a whole 128-byte record.

  The file holds: the palette (VRAM chunk, page $F8), the HUD glyphs and
  any shared glyphs 128-159 (GLYPH chunks), the sprite patterns (VRAM
  chunks, 128 bytes each from $4000 = pages $FC-$FD), and one VRAM chunk per
  glyph set into the asset store (set 0 "world" page $FE, set 1 "inside"
  page $FF), laid out as
    $000  GS_COUNT glyphs (glyphs GS_FIRST-255), 8 bytes each
    $300  the set's metatile table, MT_FIELDS*MT_MAX bytes
  gfx_use_set copies a set into the character generator and mt_data when
  the player changes between the overworld and an interior.
  Music (art/music.txt) goes in VRAM nothing else uses: $FB $800-$FFF
  (multicolor page 2, unused) and each set page after its animation
  block.  The jingles are one block (sound.asm copies it into RAM at
  start-up); each song is its own item, copied into the song buffer
  when the region changes.  An item: speed, then for voices A, B, C a
  volume byte (bit 4 = envelope) and a track offset from the item's
  start (0 = voice off); tracks are (note 1-60 or 0 = rest, length)
  pairs ended by $FF (loop) or $FE (a jingle's end).
  Metatile table: field f of metatile m is at f*MT_MAX + m:
    0-7   glyph of cell k (top row k=0-3, bottom row 4-7)
    8-15  color byte  (BG<<4 | FG)
    16-23 color2 byte (BG2<<4 | FG2); entities leave BG2 0
    24    ground color (most common palette index; 0 for entities), used
          as BG2 under entities
  Every metatile has an entry in both tables (one MT_* numbering); a
  terrain tile's entry is real only in its own set's table.

Multicolor glyph pixels: 2 bits, bits 1-0 = leftmost; 00 BG2, 01 BG,
10 FG2, 11 FG.  Slots are given to a cell's colors in order of first
appearance (entities: '.' ground is always BG2), so recolored copies
share glyphs.

Usage:  python3 tools/pack_assets.py [--preview FILE.png]
        (the preview shows every tile decoded through its own set's table,
        then every sprite pattern on grass)
        (run from software/wyrmhold)
"""
import os
import re
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.normpath(os.path.join(HERE, ".."))
ART = os.path.join(ROOT, "art")
GFX = os.path.join(ROOT, "WYRMHOLD.GFX")
INC = os.path.join(ROOT, "assets.inc")
TITLE_INC = os.path.join(ROOT, "title_song.inc")

GFX_VERSION = 7
MC_FIRST = 128           # shared glyphs 128-159: entities, then terrain a full set spills
GS_FIRST = 160           # per-set glyphs 160-255
GS_COUNT = 256 - GS_FIRST
SETS = ["world", "inside"]
GS_PAGES = [0xFE, 0xFF]  # asset store pages, one per set
GS_MT_OFF = GS_COUNT * 8
GS_ANIM_OFF = 0xA00      # flowing-glyph animation, after the metatile table
ANIM_FRAMES = 8          # frame f = the art moved 2f pixels to the right
ANIM_MAX = 16            # animated glyphs per set
FLOW = set()             # tiles (and their copies) whose picture flows sideways
ANIM_END = GS_ANIM_OFF + 16 + ANIM_FRAMES * ANIM_MAX * 8
MUS_AREAS = [(0xFB, 0x800, 0x800)] + [(p, ANIM_END, 0x1000 - ANIM_END) for p in GS_PAGES]
SONGS_NEEDED = ["TITLE", "OVERWORLD", "TOWN", "DUNGEON", "CASTLE", "SHRINE", "BOSS"]
JINGLES_NEEDED = ["QUEST", "ITEM", "LEVEL", "REST", "WIN", "DEATH"]
MUS_SONG_RAM = 640       # the song buffer's size limit (bytes of RAM)
MUS_JING_RAM = 384       # the jingle block's limit
NOTE_STEPS = {"C": 0, "D": 2, "E": 4, "F": 5, "G": 7, "A": 9, "B": 11}
SP_PAGE0 = 0xFC          # sprite patterns 0-31 page $FC, 32-63 page $FD
SP_MAX = 64
T_ORDER = ["GRASS", "FOREST", "MOUNT", "WATER", "TOWN", "DUNG", "CASTLE", "ROAD", "BRIDGE",
           "FLOOR", "WALL", "DOOR", "TREAS", "UPSTAIR", "SHOP", "HILLS", "MARSH"]
MAGIC = b"WYRMGFX"
PG_REGS = 0xF8           # registers, palette ($0100), sprite table
PAL_OFFSET = 0x100
LEVELS = {0x00, 0x24, 0x49, 0x6D, 0x92, 0xB6, 0xDB, 0xFF}

errors = []
warnings = []


def fail(msg):
    errors.append(msg)


def lines_of(name):
    path = os.path.join(ART, name)
    with open(path, encoding="utf8") as fh:
        for n, raw in enumerate(fh, 1):
            yield n, raw.rstrip("\r\n")


def defines_value(name):
    with open(os.path.join(ROOT, "defines.asm"), encoding="utf8") as fh:
        for line in fh:
            m = re.match(rf"^{name}\s*=\s*(\$?[0-9A-Fa-f]+)", line)
            if m:
                v = m.group(1)
                return int(v[1:], 16) if v.startswith("$") else int(v)
    fail(f"defines.asm: {name} not found")
    return 0


def defines_palette():
    """P_NAME = n constants from defines.asm, to cross-check palette.txt."""
    out = {}
    with open(os.path.join(ROOT, "defines.asm"), encoding="utf8") as fh:
        for line in fh:
            m = re.match(r"^P_([A-Z0-9_]+)\s*=\s*(\d+)", line)
            if m:
                out[m.group(1)] = int(m.group(2))
    return out


def read_palette():
    entries = {}
    for n, raw in lines_of("palette.txt"):
        text = raw.split("#", 1)[0].strip()
        if not text:
            continue
        m = re.match(r"^(\d+)\s+([A-Z][A-Z0-9_]*)\s+([0-9A-Fa-f]{6})$", text)
        if not m:
            fail(f"palette.txt:{n}: expected 'index NAME RRGGBB', got {text!r}")
            continue
        idx, name, rgb = int(m.group(1)), m.group(2), m.group(3)
        chans = [int(rgb[i:i + 2], 16) for i in (0, 2, 4)]
        off = [f"{c:02X}" for c in chans if c not in LEVELS]
        if off:
            fail(f"palette.txt:{n}: {name} channel(s) {off} not on the card's 8-level grid")
        if idx in entries:
            fail(f"palette.txt:{n}: index {idx} given twice")
        entries[idx] = (name, chans)
    if sorted(entries) != list(range(16)):
        fail("palette.txt: need exactly the indices 0-15")
        return [], {}
    names = {entries[i][0]: i for i in range(16)}
    want = defines_palette()
    for name, idx in want.items():
        if names.get(name) != idx:
            fail(f"palette.txt: defines.asm has P_{name} = {idx}, palette.txt has {names.get(name)}")
    for name, idx in names.items():
        if name not in want:
            fail(f"palette.txt: {name} has no P_{name} constant in defines.asm")
    return [c for i in range(16) for c in entries[i][1]], names


def read_hud():
    glyphs = {}
    cur = None
    for n, raw in lines_of("hud.txt"):
        text = raw.strip()
        # a glyph row is exactly 7 of '#'/'.'; any other line starting
        # with '#' is a comment
        is_row = re.fullmatch(r"[#.]{7}", text) is not None
        if not text or (text.startswith("#") and not is_row):
            continue
        m = re.match(r"^glyph\s+(\d+)\s+([A-Z][A-Z0-9_]*)$", text)
        if m:
            num, name = int(m.group(1)), m.group(2)
            if not 1 <= num <= 31:
                fail(f"hud.txt:{n}: HUD glyph {name} must use slot 1-31, not {num}")
            if num in glyphs:
                fail(f"hud.txt:{n}: slot {num} used twice")
            cur = [num, name, []]
            glyphs[num] = cur
            continue
        if cur is None or not is_row:
            fail(f"hud.txt:{n}: expected 7 characters of '#' and '.', got {text!r}")
            continue
        if len(cur[2]) == 8:
            fail(f"hud.txt:{n}: glyph {cur[1]} has more than 8 rows")
            continue
        cur[2].append(sum(1 << i for i, ch in enumerate(text) if ch == "#"))
    names = set()
    for num, name, rows in glyphs.values():
        if len(rows) != 8:
            fail(f"hud.txt: glyph {name} has {len(rows)} rows, needs 8")
        if name in names:
            fail(f"hud.txt: name {name} used twice")
        names.add(name)
    return {num: (name, rows) for num, name, rows in glyphs.values()}


def read_tiles(rgb):
    """Parse tiles.txt -> list of (name, kind, 16 rows of palette indices or None for '.', set)."""
    tiles = {}
    order = []
    sets = {}
    cur = None
    cur_set = None
    for n, raw in lines_of("tiles.txt"):
        text = raw.split("#", 1)[0].strip()
        if not text:
            continue
        m = re.match(r"^set\s+(\S+)$", text)
        if m:
            if m.group(1) not in SETS:
                fail(f"tiles.txt:{n}: unknown set {m.group(1)!r} (sets: {' '.join(SETS)})")
            cur_set = m.group(1)
            continue
        m = re.match(r"^flow\s+([A-Z][A-Z0-9_]*)$", text)
        if m:
            if m.group(1) not in tiles:
                fail(f"tiles.txt:{n}: flow {m.group(1)}: no such tile above")
            FLOW.add(m.group(1))
            continue
        m = re.match(r"^(tile|entity)\s+([A-Z][A-Z0-9_]*)(?:\s+from\s+([A-Z][A-Z0-9_]*)(.*))?$", text)
        if m:
            kind, name, base, rest = m.groups()
            if name in tiles:
                fail(f"tiles.txt:{n}: {name} defined twice")
            if kind == "tile" and cur_set is None:
                fail(f"tiles.txt:{n}: {name} comes before any 'set world|inside' line")
            sets[name] = None if kind == "entity" else cur_set
            cur = None
            if base:
                if base not in tiles:
                    fail(f"tiles.txt:{n}: {name} copies {base}, which is not defined above it")
                    continue
                bkind, brows = tiles[base]
                if bkind != kind:
                    fail(f"tiles.txt:{n}: {name} is a {kind} but {base} is a {bkind}")
                shift, cmap = 0, {}
                for tok in rest.split():
                    if tok == "shift":
                        continue
                    if tok.isdigit():
                        shift = int(tok)
                    elif re.fullmatch(r"[0-9A-Fa-f]=[0-9A-Fa-f]", tok):
                        cmap[int(tok[0], 16)] = int(tok[2], 16)
                    else:
                        fail(f"tiles.txt:{n}: can't read {tok!r}")
                if shift % 4:
                    fail(f"tiles.txt:{n}: {name}: shift must be a multiple of 4 (whole cells)")
                tiles[name] = (kind, ("copy", base, shift % 16, cmap))
                order.append(name)
            else:
                cur = (name, kind, [])
            continue
        if cur is None:
            fail(f"tiles.txt:{n}: art row outside a tile: {text!r}")
            continue
        name, kind, rows = cur
        ok = "0123456789ABCDEFabcdef" + ("." if kind == "entity" else "")
        if len(text) != 16 or any(ch not in ok for ch in text):
            fail(f"tiles.txt:{n}: {name}: need 16 of [{'0-9A-F' + ('.' if kind == 'entity' else '')}], got {text!r}")
            continue
        rows.append([None if ch == "." else int(ch, 16) for ch in text])
        if len(rows) == 16:
            tiles[name] = (kind, rows)
            order.append(name)
            cur = None
    if cur is not None:
        fail(f"tiles.txt: {cur[0]} has {len(cur[2])} rows, needs 16")
    # Reduce every drawn tile to the cell color limits first, then build
    # the copies from the reduced art, so a recolor keeps its base's glyphs.
    done = {}
    for name in order:
        kind, rows = tiles[name]
        if rows[0] == "copy" and rows[1] in FLOW:
            FLOW.add(name)
    for name in order:
        kind, rows = tiles[name]
        if rows[0] == "copy":
            _, base, shift, cmap = rows
            rows = [[cmap.get(c, c) if c is not None else None for c in r] for r in done[base]]
            rows = [r[-shift:] + r[:-shift] if shift else r for r in rows]
        else:
            rows = [list(r) for r in rows]
            for cy in range(2):
                for cx in range(4):
                    px = [rows[y][x] for y in range(cy * 8, cy * 8 + 8) for x in range(cx * 4, cx * 4 + 4)]
                    px = reduce_cell(px, 3 if kind == "entity" else 4, rgb, f"{name} cell {cy * 4 + cx}")
                    for i, c in enumerate(px):
                        rows[cy * 8 + i // 4][cx * 4 + i % 4] = c
        done[name] = rows
    return [(name, tiles[name][0], done[name], sets[name]) for name in order]


def read_sprites():
    """Parse sprites.txt -> list of (name, 16 rows of palette indices, 0 = transparent)."""
    sprites = {}
    order = []
    cur = None
    for n, raw in lines_of("sprites.txt"):
        text = raw.split("#", 1)[0].strip()
        if not text:
            continue
        m = re.match(r"^sprite32\s+([A-Z][A-Z0-9_]*)$", text)
        if m:
            cur = (m.group(1), [], 32)
            continue
        m = re.match(r"^sprite\s+([A-Z][A-Z0-9_]*)(?:\s+from\s+([A-Z][A-Z0-9_]*)(.*))?$", text)
        if m:
            name, base, rest = m.groups()
            if name in sprites:
                fail(f"sprites.txt:{n}: {name} defined twice")
            cur = None
            if base:
                if base not in sprites:
                    fail(f"sprites.txt:{n}: {name} copies {base}, which is not defined above it")
                    continue
                rows = [list(r) for r in sprites[base]]
                toks = rest.split()
                cmap = {}
                i = 0
                while i < len(toks):
                    tok = toks[i]
                    if tok in ("up", "down") and i + 1 < len(toks) and toks[i + 1].isdigit():
                        k = int(toks[i + 1])
                        blank = [[0] * 16 for _ in range(k)]
                        rows = rows[k:] + blank if tok == "up" else blank + rows[:16 - k]
                        i += 2
                        continue
                    if tok == "flip":
                        rows = [r[::-1] for r in rows]
                    elif re.fullmatch(r"[1-9A-Fa-f]=[1-9A-Fa-f]", tok):
                        cmap[int(tok[0], 16)] = int(tok[2], 16)
                    else:
                        fail(f"sprites.txt:{n}: can't read {tok!r} (index 0 is transparent in sprites)")
                    i += 1
                rows = [[cmap.get(c, c) if c else 0 for c in r] for r in rows]
                sprites[name] = rows
                order.append(name)
            else:
                cur = (name, [], 16)
            continue
        if cur is None:
            fail(f"sprites.txt:{n}: art row outside a sprite: {text!r}")
            continue
        name, rows, size = cur
        if len(text) != size or any(ch not in "123456789ABCDEFabcdef." for ch in text):
            fail(f"sprites.txt:{n}: {name}: need {size} of [1-9A-F.] (0 can't be shown), got {text!r}")
            continue
        rows.append([0 if ch == "." else int(ch, 16) for ch in text])
        if len(rows) == size and size == 16:
            sprites[name] = rows
            order.append(name)
            cur = None
        elif len(rows) == size:
            # a 32x32 sprite becomes four patterns: NAME_TL, _TR, _BL, _BR
            for q, part in enumerate(("TL", "TR", "BL", "BR")):
                oy, ox = (q // 2) * 16, (q % 2) * 16
                sprites[f"{name}_{part}"] = [r[ox:ox + 16] for r in rows[oy:oy + 16]]
                order.append(f"{name}_{part}")
            cur = None
    if cur is not None:
        fail(f"sprites.txt: {cur[0]} has {len(cur[1])} rows, needs {cur[2]}")
    if len(order) > SP_MAX:
        fail(f"sprites.txt: {len(order)} sprites, only {SP_MAX} patterns fit below the asset store")
    return [(name, sprites[name]) for name in order]


def read_music():
    """art/music.txt -> [(kind, name, speed, {voice: (vol, [(note, len)])})]."""
    items = []
    cur = None
    for num, raw in lines_of("music.txt"):
        line = raw.split(";", 1)[0].strip()
        if not line:
            continue
        words = line.split()
        where = f"music.txt line {num}"
        if words[0] in ("song", "jingle"):
            opts = dict(w.split("=", 1) for w in words[2:] if "=" in w)
            if len(words) < 2 or not re.fullmatch(r"[A-Z][A-Z0-9_]*", words[1]) or "speed" not in opts:
                fail(f"{where}: expected `{words[0]} NAME speed=F [bar=U]`")
                cur = None
                continue
            cur = {"kind": words[0], "name": words[1], "speed": int(opts["speed"]),
                   "bar": int(opts.get("bar", 0)), "voices": {}, "line": num}
            if not 1 <= cur["speed"] <= 32:
                fail(f"{where}: speed must be 1-32 frames")
            items.append(cur)
            continue
        if cur is None:
            fail(f"{where}: notes before any song or jingle")
            continue
        voice = words[0]
        if voice not in ("A", "B", "C"):
            fail(f"{where}: a line starts with its voice, A, B or C")
            continue
        rest = words[1:]
        if voice not in cur["voices"]:
            if not rest or not (rest[0] == "env" or rest[0].isdigit()):
                fail(f"{where}: the first line of voice {voice} gives its volume (0-15 or env)")
                continue
            vol = 0x10 if rest[0] == "env" else int(rest[0])
            if vol > 15 and vol != 0x10:
                fail(f"{where}: volume {vol} is over 15")
            cur["voices"][voice] = (vol, [], [[]])
            rest = rest[1:]
        _, events, bars = cur["voices"][voice]
        for tok in rest:
            if tok == "|":
                if bars[-1]:
                    bars.append([])
                continue
            m = re.fullmatch(r"(?:(r)|([A-G])([sb#]?)([2-6])):(\d+)", tok)
            if not m:
                fail(f"{where}: can't read `{tok}` (NAME:length, e.g. Fs4:4 or r:2)")
                continue
            length = int(m.group(5))
            if m.group(1):
                note = 0
            else:
                note = ((int(m.group(4)) - 2) * 12 + NOTE_STEPS[m.group(2)] +
                        {"": 0, "s": 1, "#": 1, "b": -1}[m.group(3)] + 1)
                if not 1 <= note <= 60:
                    fail(f"{where}: `{tok}` is outside C2-B6")
            if not 1 <= length * cur["speed"] <= 256:
                fail(f"{where}: `{tok}` lasts {length * cur['speed']} frames (1-256)")
            events.append((note, length))
            bars[-1].append(length)
    out = []
    for it in items:
        where = f"music.txt {it['kind']} {it['name']}"
        if not it["voices"]:
            fail(f"{where}: no voices")
        totals = {v: sum(n for _, n in ev) for v, (_, ev, _) in it["voices"].items()}
        if it["kind"] == "song" and len(set(totals.values())) > 1:
            fail(f"{where}: voices differ in length {totals} (they must loop together)")
        if it["bar"]:
            for v, (_, _, bars) in sorted(it["voices"].items()):
                for i, b in enumerate(x for x in bars if x):
                    if sum(b) != it["bar"]:
                        fail(f"{where}: voice {v} bar {i + 1} is {sum(b)} units, not {it['bar']}")
        out.append((it["kind"], it["name"], it["speed"],
                    {v: (vol, ev) for v, (vol, ev, _) in it["voices"].items()}))
    names = [n for _, n, _, _ in out]
    for n in set(names):
        if names.count(n) > 1:
            fail(f"music.txt: {n} is defined twice")
    for kind, need in (("song", SONGS_NEEDED), ("jingle", JINGLES_NEEDED)):
        have = {n for k, n, _, _ in out if k == kind}
        for n in need:
            if n not in have:
                fail(f"music.txt: the game needs {kind} {n}")
    return out


def music_item(kind, speed, voices):
    """One song or jingle as bytes (see the file format above)."""
    head = bytearray([speed])
    body = bytearray()
    for v in "ABC":
        if v not in voices:
            head += bytes([0, 0, 0])
            continue
        vol, events = voices[v]
        off = 10 + len(body)
        head += bytes([vol, off & 0xFF, off >> 8])
        for note, length in events:
            body += bytes([note, length])
        body.append(0xFF if kind == "song" else 0xFE)
    return bytes(head + body)


def place_music(blobs):
    """First fit, largest first, into MUS_AREAS -> {name: (page, offset)}."""
    free = [list(a) for a in MUS_AREAS]
    where = {}
    for name, blob in sorted(blobs.items(), key=lambda kv: -len(kv[1])):
        for area in free:
            if len(blob) <= area[2]:
                where[name] = (area[0], area[1])
                area[1] += len(blob)
                area[2] -= len(blob)
                break
        else:
            fail(f"music.txt: no room left in video memory for {name} ({len(blob)} bytes)")
    return where, sum(a[2] for a in free)


def sprite_pattern(rows):
    """16 rows -> 128 bytes: 8 per row, low nibble = left pixel."""
    return bytes(r[x] | (r[x + 1] << 4) for r in rows for x in range(0, 16, 2))


def reduce_cell(px, limit, rgb, where):
    """Merge the rarest colors of a cell into their nearest neighbour until it fits."""
    from collections import Counter
    while True:
        cnt = Counter(c for c in px if c is not None)
        if len(cnt) <= limit:
            return px
        rare = min(cnt, key=lambda c: (cnt[c], c))
        keep = [c for c in cnt if c != rare]
        near = min(keep, key=lambda c: sum((a - b) ** 2 for a, b in zip(rgb[c], rgb[rare])))
        warnings.append(f"{where}: {len(cnt)} colors, color {rare:X} drawn as {near:X}")
        px = [near if c == rare else c for c in px]


def encode_cell(px, entity):
    """-> (8-byte glyph tuple, color byte, color2 byte) for one 4x8 cell."""
    slots = []          # palette index per code 00,01,10,11
    if entity:
        slots.append(None)
    for c in px:
        if c not in slots:
            slots.append(c)
    code = {c: i for i, c in enumerate(slots)}
    g = []
    for y in range(8):
        b = 0
        for i in range(4):
            b |= code[px[y * 4 + i]] << (2 * i)
        g.append(b)
    col = slots + [0] * (4 - len(slots))
    col = [0 if c is None else c for c in col]   # BG2, BG, FG2, FG
    return tuple(g), (col[1] << 4) | col[3], (col[0] << 4) | col[2]


def encode_with(px, slots):
    """Encode a cell with a fixed code -> color mapping."""
    g = []
    for y in range(8):
        b = 0
        for i in range(4):
            b |= slots.index(px[y * 4 + i]) << (2 * i)
        g.append(b)
    return tuple(g)


def cell_px(rows, cx, cy):
    return [rows[y][x] for y in range(cy * 8, cy * 8 + 8) for x in range(cx * 4, cx * 4 + 4)]


def flow_cells(name, rows):
    """A flowing tile -> per cell (frames, color byte, color2 byte).  Every cell
    shows the whole tile's colors (at most 4), so the art can move across
    cell edges by rewriting glyphs alone."""
    slots = []
    for r in rows:
        for c in r:
            if c not in slots:
                slots.append(c)
    if len(slots) > 4:
        fail(f"{name}: a flowing tile may use at most 4 colors in all, it has {len(slots)}")
        return None
    col = slots + [0] * (4 - len(slots))
    c1, c2 = (col[1] << 4) | col[3], (col[0] << 4) | col[2]
    out = []
    for cy in range(2):
        for cx in range(4):
            frames = []
            for f in range(ANIM_FRAMES):
                s2 = 2 * f
                moved = [r[-s2:] + r[:-s2] if s2 else r for r in rows]
                frames.append(encode_with(cell_px(moved, cx, cy), slots))
            out.append((tuple(frames), c1, c2))
    return out


def pack_tiles(tiles, rgb, mt_max):
    """-> (shared glyphs, [glyphs per set], {name: index}, [mt table bytes per set],
    [[(glyph, frames)] per set]).

    Entity glyphs are numbered from MC_FIRST and are the same in both
    tables; each set numbers its own terrain glyphs from GS_FIRST.  Cells of
    flowing tiles are shared only with cells that move the same way in every
    frame, and get their frames in the set's animation list."""
    from collections import Counter
    shared_ids, shared = {}, []
    set_ids = [{} for _ in SETS]
    set_glyphs = [[] for _ in SETS]
    anims = [[] for _ in SETS]
    tables = [[[0] * mt_max for _ in range(25)] for _ in SETS]
    names = {}
    for m, (name, kind, rows, tset) in enumerate(tiles):
        names[name] = m
        if m >= mt_max:
            continue
        entity = kind == "entity"
        ground = 0 if entity else Counter(c for r in rows for c in r).most_common(1)[0][0]
        targets = range(len(SETS)) if entity else [SETS.index(tset)]
        flow = flow_cells(name, rows) if name in FLOW else None
        for cy in range(2):
            for cx in range(4):
                k = cy * 4 + cx
                if flow:
                    frames, c1, c2 = flow[k]
                    g, key = frames[0], ("flow", frames)
                else:
                    px = reduce_cell(cell_px(rows, cx, cy), 3 if entity else 4, rgb, f"{name} cell {k}")
                    g, c1, c2 = encode_cell(px, entity)
                    key = g
                if entity:
                    if g not in shared_ids:
                        shared_ids[g] = MC_FIRST + len(shared)
                        shared.append(g)
                    gid = shared_ids[g]
                for si in targets:
                    if not entity:
                        if key not in set_ids[si] and len(set_glyphs[si]) >= GS_COUNT:
                            # the set is full: spill into the shared glyphs
                            # (always loaded, so any set may use them)
                            if flow:
                                fail(f"tiles.txt: {name}: set {SETS[si]} is full; a flowing tile cannot spill")
                            if g not in shared_ids:
                                shared_ids[g] = MC_FIRST + len(shared)
                                shared.append(g)
                            set_ids[si][key] = shared_ids[g]
                        if key not in set_ids[si]:
                            set_ids[si][key] = GS_FIRST + len(set_glyphs[si])
                            set_glyphs[si].append(g)
                            if flow:
                                anims[si].append((set_ids[si][key], frames))
                        gid = set_ids[si][key]
                    t = tables[si]
                    t[k][m] = gid & 0xFF
                    t[8 + k][m] = c1
                    t[16 + k][m] = c2
                    t[24][m] = ground
    mts = [bytes(b for f in t for b in f) for t in tables]
    for name, a in zip(SETS, anims):
        if len(a) > ANIM_MAX:
            fail(f"set {name}: {len(a)} flowing glyphs, at most {ANIM_MAX}")
    return shared, set_glyphs, names, mts, anims


def write_preview(path, tiles, shared, set_glyphs, mts, mt_max, rgb, sprites):
    """Decode the packed tables back into a PNG sheet (8 tiles per row, x3
    scale, square pixels as on screen); each terrain through its own set's
    table, entities through set 0; then the sprite patterns on grass."""
    import struct
    import zlib
    n = min(len(tiles), mt_max)
    cols, sc, pad = 8, 3, 4
    rowsn = (n + cols - 1) // cols
    srows = (len(sprites) + cols - 1) // cols
    w, h = cols * (16 + pad) * sc, (rowsn + srows) * (16 + pad) * sc
    img = [[(40, 40, 40)] * w for _ in range(h)]
    for m in range(n):
        entity = tiles[m][1] == "entity"
        si = 0 if entity else SETS.index(tiles[m][3])
        mt = mts[si]
        ground = 9 if entity else mt[24 * mt_max + m]
        ox, oy = (m % cols) * (16 + pad), (m // cols) * (16 + pad)
        for k in range(8):
            gid = mt[k * mt_max + m]
            g = shared[gid - MC_FIRST] if gid < GS_FIRST else set_glyphs[si][gid - GS_FIRST]
            c1, c2 = mt[(8 + k) * mt_max + m], mt[(16 + k) * mt_max + m]
            bg2 = ground if entity else c2 >> 4
            pal = [bg2, c1 >> 4, c2 & 15, c1 & 15]
            for y in range(8):
                for i in range(4):
                    color = rgb[pal[(g[y] >> (2 * i)) & 3]]
                    X = (ox + (k % 4) * 4 + i) * sc
                    Y = (oy + (k // 4) * 8 + y) * sc
                    for dy in range(sc):
                        for dx in range(sc):
                            img[Y + dy][X + dx] = color
    for j, (_, rows) in enumerate(sprites):
        ox, oy = (j % cols) * (16 + pad), (rowsn + j // cols) * (16 + pad)
        for y in range(16):
            for x in range(16):
                color = rgb[rows[y][x] or 9]
                for dy in range(sc):
                    for dx in range(sc):
                        img[(oy + y) * sc + dy][(ox + x) * sc + dx] = color
    raw = b"".join(b"\0" + bytes(v for p in row for v in p) for row in img)
    def chunk(t, d):
        return struct.pack(">I", len(d)) + t + d + struct.pack(">I", zlib.crc32(t + d) & 0xFFFFFFFF)
    png = b"\x89PNG\r\n\x1a\n" + chunk(b"IHDR", struct.pack(">IIBBBBB", w, h, 8, 2, 0, 0, 0)) + \
        chunk(b"IDAT", zlib.compress(raw, 9)) + chunk(b"IEND", b"")
    with open(path, "wb") as fh:
        fh.write(png)


def glyph_runs(glyphs):
    """Group consecutive glyph numbers into (first, [rows...]) runs."""
    runs = []
    for num in sorted(glyphs):
        if runs and runs[-1][0] + len(runs[-1][1]) == num:
            runs[-1][1].append(glyphs[num][1])
        else:
            runs.append((num, [glyphs[num][1]]))
    return runs


def main():
    pal, _ = read_palette()
    rgb = [tuple(pal[i * 3:i * 3 + 3]) for i in range(16)] if pal else [(0, 0, 0)] * 16
    hud = read_hud()
    mt_max = defines_value("MT_MAX")
    tiles = read_tiles(rgb)
    sprites = read_sprites()
    music = read_music()
    if [t[0] for t in tiles[:len(T_ORDER)]] != T_ORDER:
        fail("tiles.txt: the first tiles must be the terrains in T_* order: " + " ".join(T_ORDER))
    if len(tiles) > mt_max:
        fail(f"tiles.txt: {len(tiles)} tiles, MT_MAX in defines.asm is {mt_max}")
    shared, set_glyphs, mt_names, mts, anims = pack_tiles(tiles, rgb, mt_max)
    if len(shared) > GS_FIRST - MC_FIRST:
        fail(f"tiles.txt: {len(shared)} shared glyphs (entities and spilled terrain), only {GS_FIRST - MC_FIRST} fit")
    for name, glyphs in zip(SETS, set_glyphs):
        if len(glyphs) > GS_COUNT:
            fail(f"tiles.txt: set {name} uses {len(glyphs)} glyphs, only {GS_COUNT} fit")
    if GS_MT_OFF + len(mts[0]) > GS_ANIM_OFF:
        fail(f"a glyph set ({GS_MT_OFF + len(mts[0])} bytes) runs into the animation block at ${GS_ANIM_OFF:03X}")
    if GS_ANIM_OFF + 16 + ANIM_FRAMES * ANIM_MAX * 8 > 0x1000:
        fail("the animation block does not fit the 4K asset page")
    if "GAUGE0" in {v[0] for v in hud.values()}:
        g0 = next(k for k, v in hud.items() if v[0] == "GAUGE0")
        for i in range(8):
            if hud.get(g0 + i, ("",))[0] != f"GAUGE{i}":
                fail(f"hud.txt: GAUGE0-GAUGE7 must be consecutive slots (GAUGE{i} missing at {g0 + i})")
    else:
        fail("hud.txt: GAUGE0-GAUGE7 missing")
    jingles = bytearray()
    jg_off = {}
    blobs = {}
    title = b""
    for kind, name, speed, voices in music:
        blob = music_item(kind, speed, voices)
        if name == "TITLE":
            title = blob        # in the program, not in video memory
        elif kind == "jingle":
            jg_off[name] = len(jingles)
            jingles += blob
        else:
            blobs[name] = blob
            if len(blob) > MUS_SONG_RAM:
                fail(f"music.txt: song {name} is {len(blob)} bytes, the buffer holds {MUS_SONG_RAM}")
    if len(jingles) > MUS_JING_RAM:
        fail(f"music.txt: the jingles take {len(jingles)} bytes, at most {MUS_JING_RAM}")
    blobs["(jingles)"] = bytes(jingles)
    mus_at, mus_free = place_music(blobs)
    songs = [n for k, n, _, _ in music if k == "song" and n != "TITLE"]
    if errors:
        for e in errors:
            print("ERROR:", e, file=sys.stderr)
        sys.exit(1)

    data = bytearray(MAGIC + bytes([GFX_VERSION]))
    data += bytes([0x01, PG_REGS, PAL_OFFSET & 0xFF, PAL_OFFSET >> 8, len(pal) & 0xFF, len(pal) >> 8])
    data += bytes(pal)
    for first, rows in glyph_runs(hud):
        data += bytes([0x02, first, len(rows)])
        for r in rows:
            data += bytes(r)
    if shared:
        data += bytes([0x02, MC_FIRST, len(shared)])
        for g in shared:
            data += bytes(g)
    for first in range(0, len(sprites), 32):
        body = b"".join(sprite_pattern(rows) for _, rows in sprites[first:first + 32])
        data += bytes([0x01, SP_PAGE0 + first // 32, 0, 0, len(body) & 0xFF, len(body) >> 8]) + body
    for page, glyphs, mt, anim in zip(GS_PAGES, set_glyphs, mts, anims):
        # glyphs, metatile table, then the animation block: count, glyph
        # numbers (16 bytes), and ANIM_FRAMES frames of count*8 bytes
        body = (b"".join(bytes(g) for g in glyphs).ljust(GS_MT_OFF, b"\0") + mt).ljust(GS_ANIM_OFF, b"\0")
        body += bytes([len(anim)] + [g for g, _ in anim]).ljust(16, b"\0")
        for f in range(ANIM_FRAMES):
            body += b"".join(bytes(frames[f]) for _, frames in anim)
        data += bytes([0x01, page, 0, 0, len(body) & 0xFF, len(body) >> 8]) + body
    for name, blob in blobs.items():
        page, off = mus_at[name]
        data += bytes([0x01, page, off & 0xFF, off >> 8, len(blob) & 0xFF, len(blob) >> 8]) + blob
    data.append(0x00)
    payload = len(data)
    data += b"\x1A" * (-len(data) % 128)
    with open(GFX, "wb") as fh:
        fh.write(data)

    inc = [";" + "_" * 78,
           ";  assets.inc - GENERATED by tools/pack_assets.py from art/*.txt.",
           ";  Do not edit by hand.  Run `make assets` after changing the art.",
           ";" + "_" * 78,
           f"GFX_VERSION     = {GFX_VERSION}",
           "",
           "; glyph sets: GS_COUNT glyphs from GS_FIRST, then the metatile table",
           "; at GS_MT_OFF, in asset store page GS_PAGE0 + set",
           f"GS_FIRST        = {GS_FIRST}",
           f"GS_COUNT        = {GS_COUNT}",
           f"GS_PAGE0        = ${GS_PAGES[0]:02X}",
           f"GS_MT_OFF       = ${GS_MT_OFF:03X}",
           f"GS_ANIM_OFF     = ${GS_ANIM_OFF:03X}   ; count, 16 glyph numbers, then the frames",
           f"ANIM_FRAMES     = {ANIM_FRAMES}",
           "GS_WORLD        = 0",
           "GS_INSIDE       = 1",
           "",
           "; HUD glyphs (text format, slots 1-31)"]
    for num in sorted(hud):
        inc.append(f"HG_{hud[num][0]:<12} = {num}")
    inc += ["", "; metatiles (art/tiles.txt): index into mt_data fields",
            f"MT_COUNT        = {len(tiles)}"]
    for name, kind, _, tset in tiles:
        inc.append(f"MT_{name:<12} = {mt_names[name]:<3} ; {tset or 'entity'}")
    inc += ["", "; sprite patterns (art/sprites.txt), from $4000",
            f"SP_COUNT        = {len(sprites)}"]
    for i, (name, _) in enumerate(sprites):
        inc.append(f"SP_{name:<12} = {i}")
    page, off = mus_at["(jingles)"]
    inc += ["", "; music (art/music.txt): the jingle block, copied to RAM at start-up",
            f"MUS_JING_PG     = ${page:02X}",
            f"MUS_JING_OFF    = ${off:03X}",
            f"MUS_JING_LEN    = {len(jingles)}"]
    for name, o in jg_off.items():
        inc.append(f"JG_{name:<12} = {o:<4} ; offset in the block")
    inc += ["; songs: MU_* = number; MUS_n_PG/OFF/LEN = where it is",
            f"MUS_SONGS       = {len(songs)}",
            f"MUS_SONG_MAX    = {max(len(blobs[n]) for n in songs)}   ; the song buffer"]
    for i, name in enumerate(songs):
        page, off = mus_at[name]
        inc += [f"MU_{name:<12} = {i}",
                f"MUS_{i}_PG       = ${page:02X}",
                f"MUS_{i}_OFF      = ${off:03X}",
                f"MUS_{i}_LEN      = {len(blobs[name])}"]
    with open(INC, "w", newline="\n") as fh:
        fh.write("\n".join(inc) + "\n")
    lines = [";" + "_" * 78,
             ";  title_song.inc - GENERATED by tools/pack_assets.py from art/music.txt",
             ";  (song TITLE).  Do not edit by hand.  Included by sound.asm.",
             ";" + "_" * 78,
             "song_title:"]
    for i in range(0, len(title), 16):
        lines.append("        .BYTE   " + ", ".join(f"${b:02X}" for b in title[i:i + 16]))
    with open(TITLE_INC, "w", newline="\n") as fh:
        fh.write("\n".join(lines) + "\n")
    for w in warnings:
        print("note:", w)
    print(f"wrote WYRMHOLD.GFX ({payload} bytes in {len(data) // 128} records): "
          f"palette 48, {len(hud)} HUD glyphs, {len(sprites)}/{SP_MAX} sprites, "
          f"{len(tiles)} tiles; glyphs: shared "
          f"{len(shared)}/{GS_FIRST - MC_FIRST}, " +
          ", ".join(f"{n} {len(g)}/{GS_COUNT}" for n, g in zip(SETS, set_glyphs)) +
          "; flowing glyphs: " + ", ".join(f"{n} {len(a)}" for n, a in zip(SETS, anims)) +
          f"; music: {len(songs)} songs (largest {max(len(blobs[n]) for n in songs)} bytes), "
          f"jingles {len(jingles)} bytes, {mus_free} bytes of VRAM left, title {len(title)} bytes; "
          "wrote assets.inc and title_song.inc")
    if len(sys.argv) == 3 and sys.argv[1] == "--preview":
        write_preview(sys.argv[2], tiles, shared, set_glyphs, mts, mt_max, rgb, sprites)
        print("wrote", sys.argv[2])


if __name__ == "__main__":
    main()
