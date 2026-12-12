#!/usr/bin/env python3
"""Static source validation for the canonical Wyrmhold build."""

from __future__ import annotations

import ast
import re
import sys
from pathlib import Path


ROOT = Path(__file__).resolve().parent.parent
ERRORS: list[str] = []
WARNINGS: list[str] = []
PASSES: list[str] = []


def error(message: str) -> None:
    ERRORS.append(message)


def warn(message: str) -> None:
    WARNINGS.append(message)


def passed(message: str) -> None:
    PASSES.append(message)


def source(name: str) -> str:
    text = (ROOT / name).read_text(encoding="ascii")
    # step 4: interior maps and message-log text moved from the other
    # files into high.asm, so it is read as part of each of them
    if name.endswith(".asm") and name != "high.asm" and (ROOT / "high.asm").exists():
        text += "\n" + (ROOT / "high.asm").read_text(encoding="ascii")
    return text


class SafeEval(ast.NodeVisitor):
    OPS = {
        ast.Add: lambda a, b: a + b,
        ast.Sub: lambda a, b: a - b,
        ast.Mult: lambda a, b: a * b,
        ast.Div: lambda a, b: a // b,
        ast.FloorDiv: lambda a, b: a // b,
        ast.LShift: lambda a, b: a << b,
        ast.RShift: lambda a, b: a >> b,
        ast.BitOr: lambda a, b: a | b,
        ast.BitAnd: lambda a, b: a & b,
    }

    def __init__(self, names: dict[str, int]):
        self.names = names

    def visit_Expression(self, node: ast.Expression) -> int:
        return self.visit(node.body)

    def visit_Constant(self, node: ast.Constant) -> int:
        if not isinstance(node.value, int):
            raise ValueError
        return node.value

    def visit_Name(self, node: ast.Name) -> int:
        return self.names[node.id]

    def visit_BinOp(self, node: ast.BinOp) -> int:
        op = self.OPS.get(type(node.op))
        if op is None:
            raise ValueError
        return op(self.visit(node.left), self.visit(node.right))

    def visit_UnaryOp(self, node: ast.UnaryOp) -> int:
        if isinstance(node.op, ast.USub):
            return -self.visit(node.operand)
        if isinstance(node.op, ast.UAdd):
            return self.visit(node.operand)
        raise ValueError

    def generic_visit(self, node: ast.AST) -> int:
        raise ValueError(f"unsupported expression node: {type(node).__name__}")


def normalize_expr(expr: str) -> str:
    expr = re.sub(r"\$([0-9A-Fa-f]+)", r"0x\1", expr)
    expr = re.sub(r"%([01]+)", r"0b\1", expr)
    return expr.replace("/", "//")


def evaluate(expr: str, names: dict[str, int]) -> int:
    tree = ast.parse(normalize_expr(expr.strip()), mode="eval")
    return SafeEval(names).visit(tree)


def parse_constants() -> dict[str, int]:
    pending: dict[str, str] = {}
    for line in source("defines.asm").splitlines():
        code = line.split(";", 1)[0].strip()
        match = re.match(r"^([A-Z][A-Z0-9_]*)\s*=\s*(.+)$", code)
        if match and ".DEFINE" not in code:
            pending[match.group(1)] = match.group(2).strip()

    names: dict[str, int] = {}
    while pending:
        progress = False
        for name, expr in list(pending.items()):
            try:
                names[name] = evaluate(expr, names)
            except (KeyError, ValueError, SyntaxError):
                continue
            del pending[name]
            progress = True
        if not progress:
            break
    return names


CONSTANTS = parse_constants()


def byte_items(line: str) -> list[str]:
    return directive_items(line, ".BYTE")


def word_items(line: str) -> list[str]:
    return directive_items(line, ".WORD")


def directive_items(line: str, directive: str) -> list[str]:
    code = line.split(";", 1)[0]
    match = re.search(rf"{re.escape(directive)}\s+(.+)$", code, re.IGNORECASE)
    if not match:
        return []
    items = []
    current = []
    depth = 0
    quoted = False
    for char in match.group(1):
        if char == '"':
            quoted = not quoted
        elif not quoted and char == "(":
            depth += 1
        elif not quoted and char == ")":
            depth -= 1
        if char == "," and not quoted and depth == 0:
            items.append("".join(current).strip())
            current = []
        else:
            current.append(char)
    items.append("".join(current).strip())
    return items


def label_block(text: str, label: str) -> list[str]:
    match = re.search(
        rf"(?m)^{re.escape(label)}:\s*$([\s\S]*?)(?=^\S[^;\r\n]*:\s*$|\Z)",
        text,
    )
    if not match:
        error(f"missing label {label}")
        return []
    return match.group(1).splitlines()


def map_rows(text: str, label: str, count: int) -> list[str]:
    lines = text.splitlines()
    start = next((i for i, line in enumerate(lines) if line.strip() == f"{label}:"), None)
    if start is None:
        error(f"missing map {label}")
        return []
    rows = []
    for line in lines[start + 1 :]:
        match = re.search(r'\.BYTE\s+"([^"]*)"\s*,\s*0', line)
        if match:
            rows.append(match.group(1))
            if len(rows) == count:
                break
    return rows


def validate_maps() -> None:
    text = source("world.asm")
    specs = [
        ("ow_src", CONSTANTS["OWW"], CONSTANTS["OWH"], True),
        ("eastmere_src", CONSTANTS["TOWNW"], CONSTANTS["TOWNH"], True),
        ("valehaven_src", CONSTANTS["TOWNW"], CONSTANTS["TOWNH"], True),
        ("dung_src", CONSTANTS["DUNGW"], CONSTANTS["DUNGH"], True),
        ("castle_src", CONSTANTS["CASTLEW"], CONSTANTS["CASTLEH"], True),
        ("shrine_src", CONSTANTS["SHRINEW"], CONSTANTS["SHRINEH"], True),
        ("barrow_src", CONSTANTS["BARROWW"], CONSTANTS["BARROWH"], True),
    ]
    allowed = set(".&^~TOC:=#+$<Sh% ")
    for label, width, height, strict_width in specs:
        rows = map_rows(text, label, height)
        if len(rows) != height:
            error(f"{label}: expected {height} rows, found {len(rows)}")
            continue
        bad_chars = sorted(set("".join(rows)) - allowed)
        if bad_chars:
            error(f"{label}: unsupported map characters {bad_chars}")
        bad_widths = [(index, len(row)) for index, row in enumerate(rows) if len(row) != width]
        if bad_widths and strict_width:
            error(f"{label}: rows with non-{width} widths: {bad_widths}")
        elif bad_widths:
            warn(f"{label}: {len(bad_widths)} rows rely on decoder padding/truncation")
        else:
            passed(f"{label}: {width}x{height}")

    rows = map_rows(text, "ow_src", CONSTANTS["OWH"])
    discoveries = [
        ("cache", "CACHE_X", "CACHE_Y", "&"),
        ("cairn", "CAIRN_X", "CAIRN_Y", "h"),
        ("waystone", "WAYSTONE_X", "WAYSTONE_Y", ":"),
        ("reed ford west", "SHORTCUT_A_X", "SHORTCUT_A_Y", "%"),
        ("reed ford east", "SHORTCUT_B_X", "SHORTCUT_B_Y", "%"),
    ]
    for name, x_name, y_name, expected in discoveries:
        x, y = CONSTANTS[x_name], CONSTANTS[y_name]
        decoded = rows[y][: CONSTANTS["OWW"]].ljust(CONSTANTS["OWW"], ".")
        if decoded[x] != expected:
            error(f"{name}: expected {expected!r} at ({x},{y}), found {decoded[x]!r}")
    passed("discovery coordinates match authored terrain")

    landmarks = [
        ("Eastmere", "EASTMERE_X", "EASTMERE_Y", "T"),
        ("Valehaven", "VALEHAVEN_X", "VALEHAVEN_Y", "T"),
        ("Wyrmhold Castle", "CASTLE_SITE_X", "CASTLE_SITE_Y", "C"),
        ("dragon cave", "DRAGON_SITE_X", "DRAGON_SITE_Y", "O"),
        ("Sunken Shrine", "KEY_SITE_X", "KEY_SITE_Y", "O"),
    ]
    for name, x_name, y_name, expected in landmarks:
        x, y = CONSTANTS[x_name], CONSTANTS[y_name]
        decoded = rows[y][: CONSTANTS["OWW"]].ljust(CONSTANTS["OWW"], ".")
        if decoded[x] != expected:
            error(f"{name}: expected {expected!r} at ({x},{y}), found {decoded[x]!r}")
    passed("major landmark coordinates match authored tiles")

    validate_overworld_layout(rows)
    validate_interior_layouts(text)


def validate_interior_layouts(world: str) -> None:
    """The interiors (Next Plan step 2): each is entered on open floor next
    to its exit, everything walkable is reachable from there, and the
    places the code knows (shop, throne, monster spawns) are where the map
    puts them."""
    from collections import deque
    player = source("player.asm") + source("shrine.asm") + source("barrow.asm")
    entity = source("entity.asm")
    walk = set(".:=h&%$S")              # floor-like; '+' '<' are exits
    h, w = CONSTANTS["TOWNH"], CONSTANTS["TOWNW"]

    def entry_of(routine: str) -> tuple[int, int]:
        m = re.search(rf"(?m)^{routine}:\s*$[\s\S]*?\bLDA\s+#(\w+(?:-\d+)?)\s+STA\s+px\s+LDA\s+#(\w+(?:-\d+)?)\s+STA\s+py", player)
        return (evaluate(m.group(1), CONSTANTS), evaluate(m.group(2), CONSTANTS)) if m else (-1, -1)

    places = [
        ("eastmere_src", entry_of("enter_town"), "+"),
        ("valehaven_src", entry_of("enter_town"), "+"),
        ("castle_src", entry_of("enter_castle"), "+"),
        ("dung_src", entry_of("enter_dungeon"), "<"),
        ("shrine_src", entry_of("enter_shrine"), "<"),
        ("barrow_src", entry_of("enter_barrow"), "<"),
    ]
    maps = {}
    for label, (ex, ey), exit_ch in places:
        rows = map_rows(world, label, h)
        maps[label] = rows
        if len(rows) != h or (ex, ey) == (-1, -1) or not (0 <= ex < w and 0 <= ey < h):
            error(f"{label}: entry position not found")
            continue
        problems = []
        if rows[ey][ex] not in walk:
            problems.append(f"entry ({ex},{ey}) is {rows[ey][ex]!r}")
        if not any(rows[ey + dy][ex + dx] == exit_ch for dx, dy in ((1, 0), (-1, 0), (0, 1), (0, -1))):
            problems.append(f"no {exit_ch!r} beside the entry ({ex},{ey})")
        seen, q = {(ex, ey)}, deque([(ex, ey)])
        while q:
            x, y = q.popleft()
            for dx, dy in ((1, 0), (-1, 0), (0, 1), (0, -1)):
                nx, ny = x + dx, y + dy
                if 0 <= nx < w and 0 <= ny < h and (nx, ny) not in seen and rows[ny][nx] in walk:
                    seen.add((nx, ny))
                    q.append((nx, ny))
        lost = [(x, y) for y in range(h) for x in range(w) if rows[y][x] in walk and (x, y) not in seen]
        if lost:
            problems.append(f"{len(lost)} walkable tiles cannot be reached, e.g. {lost[:4]}")
        edge = [(x, y) for y in range(h) for x in range(w)
                if (x in (0, w - 1) or y in (0, h - 1)) and rows[y][x] != "#"]
        if edge:
            problems.append(f"the edge is open at {edge[:4]}")
        if problems:
            error(f"{label}: " + "; ".join(problems))
        else:
            passed(f"{label}: entered beside its exit; all {len(seen)} open tiles reachable; walled edge")
        maps[label + "#seen"] = seen

    for label in ("eastmere_src", "valehaven_src"):
        rows = maps.get(label, [])
        shops = [(x, y) for y, r in enumerate(rows) for x, ch in enumerate(r) if ch == "S"]
        if len(shops) == 1 and shops[0] in maps.get(label + "#seen", ()):
            passed(f"{label}: one shop counter, reachable")
        else:
            error(f"{label}: expected one reachable shop counter, found {shops}")
    for label in ("eastmere_src", "valehaven_src", "castle_src", "shrine_src"):
        if any("$" in r for r in maps.get(label, [])):
            error(f"{label}: chests here would refill on every visit; keep them to the lair")
    def table(label: str) -> list[str]:
        return [i for line in label_block(player, label) for i in byte_items(line)]
    lair = sorted((x, y) for y, r in enumerate(maps.get("dung_src", [])) for x, ch in enumerate(r) if ch == "$")
    listed = sorted(zip(map(int, table("lair_chest_x")), map(int, table("lair_chest_y"))))
    bits = table("lair_chest_bit")
    if (lair == listed and len(bits) == len(lair) == CONSTANTS["LAIR_CHESTS"]
            and len({CONSTANTS[b] for b in bits}) == len(bits)
            and not {CONSTANTS[b] for b in bits} & {CONSTANTS["DISC_CACHE"], CONSTANTS["DISC_CAIRN"], CONSTANTS["DISC_WAYSTONE"]}
            and "lair_chest_bit,X" in player and re.search(r"(?m)^enter_dungeon:[\s\S]*?\bJSR\s+settile\b[\s\S]*?\bJSR\s+spawn_dungeon_monsters\b", player)):
        passed(f"lair chests: {len(lair)} remembered in discovery_flags (saved) and emptied on re-entry")
    else:
        error(f"lair chests: dung_src has {lair}, lair_chest_x/y list {listed}, bits {bits}")

    rows, seen = maps.get("castle_src", []), maps.get("castle_src#seen", set())
    rx, ry = CONSTANTS["CASTLE_RULER_X"], CONSTANTS["CASTLE_RULER_Y"]
    thrones = [(x, y) for y, r in enumerate(rows) for x, ch in enumerate(r) if ch == "~"]
    near = [(rx + dx, ry + dy) for dx, dy in ((1, 0), (-1, 0), (0, 1), (0, -1)) if (rx + dx, ry + dy) in seen]
    if thrones == [(rx, ry)] and near:
        passed(f"castle: the throne ('~') is at CASTLE_RULER_X/Y and can be approached from {near}")
    else:
        error(f"castle: '~' draws the throne; expected only ({rx},{ry}) with an open side, found {thrones}")

    spots = [("shrine_src", "Wyrm Warden", CONSTANTS["WARDEN_X"], CONSTANTS["WARDEN_Y"]),
             ("dung_src", "dragon", CONSTANTS["DRAGON_X"], CONSTANTS["DRAGON_Y"])]
    m = re.search(r"(?m)^spawn_dungeon_monsters:\s*$([\s\S]*?)^@done:", entity)
    guards = re.findall(r"LDA\s+#(\d+)\s+STA\s+tgtx\s+LDA\s+#(\d+)\s+STA\s+tgty", m.group(1) if m else "")
    spots += [("dung_src", "lair guard", int(x), int(y)) for x, y in guards]
    barrow = source("barrow.asm")
    bx = [int(i) for line in label_block(barrow, "barrow_guard_x") for i in byte_items(line)]
    by = [int(i) for line in label_block(barrow, "barrow_guard_y") for i in byte_items(line)]
    if len(bx) != CONSTANTS["BARROW_GUARDS"] if "BARROW_GUARDS" in CONSTANTS else len(bx) != len(by):
        error("barrow: barrow_guard_x/y do not match BARROW_GUARDS")
    spots += [("barrow_src", "barrow guard", x, y) for x, y in zip(bx, by)]
    spots += [("barrow_src", "Barrow King", CONSTANTS["BARROW_KING_X"], CONSTANTS["BARROW_KING_Y"])]
    taken = [(x, y) for x, y in zip(bx, by)] + [(CONSTANTS["BARROW_KING_X"], CONSTANTS["BARROW_KING_Y"])]
    if len(set(taken)) != len(taken) or len(taken) > CONSTANTS["MAXMON"]:
        error(f"barrow: spawns overlap or exceed MAXMON: {taken}")
    bad = [f"{who} ({x},{y}) on {maps.get(label, [''] * h)[y][x]!r}" for label, who, x, y in spots
           if (x, y) not in maps.get(label + "#seen", set())]
    if len(guards) != 3:
        error(f"dungeon: expected 3 authored guard spawns, parsed {len(guards)}")
    elif bad:
        error(f"interior monsters spawn off the open floor: {bad}")
    else:
        passed(f"interiors: the warden, the dragon and {len(guards)} guards spawn on reachable floor")


def validate_barrow() -> None:
    """Next Plan step 5a: the Barrow of the First King."""
    barrow, player, combat, entity = source("barrow.asm"), source("player.asm"), source("combat.asm"), source("entity.asm")
    sprites, castle, ending = source("sprites.asm"), source("castle.asm"), source("ending.asm")
    wyrm, video = source("wyrmhold.asm"), source("video.asm")
    c = CONSTANTS
    flags = [c["DISC_CACHE"], c["DISC_CAIRN"], c["DISC_WAYSTONE"], c["DISC_LAIR_CHEST0"], c["DISC_LAIR_CHEST1"], c["DISC_BARROW"]]
    checks = [
        ('.INCLUDE "barrow.asm"' in wyrm, "barrow.asm is included"),
        (re.search(r"(?m)^overworld_use:\s*$[\s\S]{0,120}?CMP\s+#CAIRN_X[\s\S]{0,60}?CMP\s+#CAIRN_Y[\s\S]{0,40}?JMP\s+enter_barrow", player),
         "T on the cairn goes down into the barrow"),
        ("PRINTMSG_MSG m_cairn_stair" in player, "the cairn's discovery tells of the stair"),
        (re.search(r"(?m)^enter_barrow:\s*$[\s\S]{0,40}?JSR\s+save_overworld_monsters[\s\S]*?JSR\s+decode_barrow[\s\S]*?LDA\s+#LOC_BARROW", barrow),
         "enter_barrow keeps the overworld's monsters and decodes the barrow"),
        (len(set(flags)) == len(flags) and all(f & (f - 1) == 0 for f in flags) and max(flags) < 256,
         "discovery_flags bits are distinct single bits (saved)"),
        (re.search(r"CMP\s+#M_BARROW_KING\s+BNE\s+@\w+\s+JSR\s+award_barrow", combat), "the Barrow King's death awards the crown"),
        (re.search(r"CMP\s+#M_BARROW_KING\s+BNE\s+@\w+\s+JSR\s+king_act", entity), "the Barrow King has his own wake-up (king_act)"),
        (re.search(r"CPY\s+#M_BARROW_KING[\s\S]{0,200}?ORA\s+#SPR_DOUBLE[\s\S]{0,500}?JSR\s+spr_at\s+STZ\s+spr_dy\s+STZ\s+spr_dx", sprites),
         "the Barrow King is drawn double size, and the offset is cleared after"),
        (re.search(r"AND\s+#DISC_BARROW\s+BNE\s+@crowned[\s\S]{0,120}?@crowned:\s+DIALOG\s+DLG_KING,\s*c_finale1,\s*c_finale_crown", castle),
         "Aldren's last words name the crown"),
        (re.search(r"AND\s+#DISC_BARROW\s+BNE\s+@crowned[\s\S]*?PRINTMSG\s+win2_crown[\s\S]*?PRINTMSG\s+win3_crown", ending),
         "the victory screen has the crowned ending"),
        ("LOC_BARROW = 5" in video, "the barrow's art row is style 5"),
    ]
    for ok, msg in checks:
        (passed if ok else error)(("barrow: " if ok else "barrow missing: ") + msg)
    for lab, col in (("win2_crown", 9 + 18), ("win3_crown", 16)):
        m = re.search(rf'(?m)^{lab}:\s*\n\s*\.BYTE\s+"([^"]*)"', wyrm)
        if m and col + len(m.group(1)) <= 80:
            passed(f"barrow: {lab} fits its row ({col}+{len(m.group(1))})")
        else:
            error(f"barrow: {lab} missing or wider than the screen")


def validate_survival() -> None:
    """Balance step 3a: natural healing, health per level, and the level cap
    that keeps check_levelup's 8-bit threshold (and max health) in range."""
    combat, player, wyrm = source("combat.asm"), source("player.asm"), source("wyrmhold.asm")
    c = CONSTANTS
    checks = [
        (re.search(r"(?m)^process_status:\s*$[\s\S]*?BEQ\s+@regen[\s\S]*?^@regen:[\s\S]*?"
                   r"LDA\s+pfood[\s\S]*?LDX\s+guard_active[\s\S]*?CMP\s+#REGEN_TURNS"
                   r"[\s\S]*?INC\s+phealth", combat),
         "survival: wounds mend every REGEN_TURNS turns when fed and unpoisoned; guarding counts double"),
        ("#START_HP" in player and "#LEVEL_HP" in combat, "survival: START_HP and LEVEL_HP set health"),
        (re.search(r"(?m)^check_levelup:\s*$[\s\S]{0,500}?CMP\s+#LEVEL_MAX\s+BCS\s+@done", combat),
         "survival: check_levelup stops at LEVEL_MAX"),
        (re.search(r"(?m)^did_move:[\s\S]{0,60}?^regen_ctr:", wyrm), "survival: regen_ctr lies outside the save block"),
    ]
    for ok, msg in checks:
        (passed if ok else error)(msg if ok else "missing: " + msg)
    top = c["START_HP"] + c["LEVEL_HP"] * (c["LEVEL_MAX"] - 1) + 5      # + the cairn
    if c["LEVEL_MAX"] * 20 <= 255 and top <= 255:
        passed(f"survival: level {c['LEVEL_MAX']} needs {c['LEVEL_MAX'] * 20} XP (8-bit); max health tops out at {top}")
    else:
        error(f"survival: LEVEL_MAX {c['LEVEL_MAX']} overflows the 8-bit threshold or max health ({top})")


def validate_overworld_layout(rows: list[str]) -> None:
    """The overworld as a place to play (improvements.md Next Plan step 2):
    everything walkable can be reached, the roads join the places that
    matter, the reed ford is a real shortcut, the edge is solid, and the
    title view frames the castle."""
    from collections import deque

    width, height = CONSTANTS["OWW"], CONSTANTS["OWH"]
    grid = [row[:width].ljust(width, ".") for row in rows]
    walk = set(".&:=h%TOC")

    def at(x: int, y: int) -> str:
        return grid[y][x] if 0 <= x < width and 0 <= y < height else "~"

    def bfs(src, ok):
        dist = {src: 0}
        queue = deque([src])
        while queue:
            x, y = queue.popleft()
            for nx, ny in ((x + 1, y), (x - 1, y), (x, y + 1), (x, y - 1)):
                if (nx, ny) in dist or at(nx, ny) not in ok:
                    continue
                dist[(nx, ny)] = dist[(x, y)] + 1
                if at(nx, ny) not in "TOC":     # stepping on an entrance enters it
                    queue.append((nx, ny))
        return dist

    player = source("player.asm")
    title = source("title.asm")
    m = re.search(r"(?m)^PLAYER_START_X\s*=\s*(\d+)[\s\S]*?^PLAYER_START_Y\s*=\s*(\d+)", player)
    if not m:
        error("overworld: PLAYER_START_X/Y not found in player.asm")
        return
    start = (int(m.group(1)), int(m.group(2)))
    if at(*start) == ":":
        passed(f"overworld: the hero starts on a road at {start}")
    else:
        error(f"overworld: the start {start} is {at(*start)!r}, not a road")

    edge = [(x, y) for x in range(width) for y in (0, height - 1)] + \
           [(x, y) for y in range(height) for x in (0, width - 1)]
    bad_edge = sorted({(x, y) for x, y in edge if at(x, y) not in "~^"})
    if bad_edge:
        error(f"overworld: the map edge must be water or mountain: {bad_edge[:8]}")
    else:
        passed("overworld: the edge is water and mountain")

    dist = bfs(start, walk)
    sealed = [(x, y) for y in range(height) for x in range(width)
              if at(x, y) in walk and (x, y) not in dist]
    if sealed:
        error(f"overworld: {len(sealed)} walkable tiles can't be reached from the start "
              f"(monsters spawn there), e.g. {sealed[:6]}")
    else:
        passed("overworld: every walkable tile can be reached from the start")

    places = {
        "Wyrmhold Castle": ("CASTLE_SITE_X", "CASTLE_SITE_Y"),
        "Eastmere": ("EASTMERE_X", "EASTMERE_Y"),
        "Valehaven": ("VALEHAVEN_X", "VALEHAVEN_Y"),
        "the waystone": ("WAYSTONE_X", "WAYSTONE_Y"),
        "the reed ford (road side)": ("SHORTCUT_B_X", "SHORTCUT_B_Y"),
    }
    roads = bfs(start, set(":="))
    road_tiles = set(roads)

    def near_road(x: int, y: int, reach: int) -> bool:
        return any((x + dx, y + dy) in road_tiles
                   for dx in range(-reach, reach + 1) for dy in range(-reach, reach + 1)
                   if abs(dx) + abs(dy) <= reach)

    for name, (xn, yn) in places.items():
        x, y = CONSTANTS[xn], CONSTANTS[yn]
        reach = 0 if name == "the waystone" else (2 if "ford" in name else 1)
        if (x, y) in road_tiles or near_road(x, y, reach):
            passed(f"overworld: the road from the start reaches {name}")
        else:
            error(f"overworld: no road from the start reaches {name} at ({x},{y})")
    for name, (xn, yn) in {"the dragon's lair": ("DRAGON_SITE_X", "DRAGON_SITE_Y"),
                           "the Sunken Shrine": ("KEY_SITE_X", "KEY_SITE_Y")}.items():
        if (CONSTANTS[xn], CONSTANTS[yn]) in dist:
            passed(f"overworld: {name} can be reached on foot")
        else:
            error(f"overworld: {name} can't be reached on foot")

    a = (CONSTANTS["SHORTCUT_A_X"], CONSTANTS["SHORTCUT_A_Y"])
    b = (CONSTANTS["SHORTCUT_B_X"], CONSTANTS["SHORTCUT_B_Y"])
    across = abs(a[0] - b[0]) + abs(a[1] - b[1])
    around = bfs(a, walk).get(b)
    if across <= 4 and around is not None and around >= 20:
        passed(f"overworld: the reed ford spans {across} tiles and saves a {around}-step walk")
    else:
        error(f"overworld: the reed ford must be short (spans {across}) and save a long walk (around: {around})")

    m = re.search(r"(?m)^TTL_PX\s*=\s*(\d+)[\s\S]*?^TTL_PY\s*=\s*(\d+)", title)
    if m and (int(m.group(1)), int(m.group(2)) - 1) == (CONSTANTS["CASTLE_SITE_X"], CONSTANTS["CASTLE_SITE_Y"]):
        passed("overworld: the title view has the castle just below the logo")
    else:
        error("overworld: TTL_PX/TTL_PY must sit one tile south of the castle")


def validate_overworld_shortcut() -> None:
    player = source("player.asm")
    main = source("wyrmhold.asm")
    sound = source("sound.asm")

    if re.search(r"(?m)^shortcut_cross:\s*$", player):
        passed("reed-ford shortcut routine present")
    else:
        error("missing reed-ford shortcut routine")

    for name in ("SHORTCUT_HP_COST", "SHORTCUT_FOOD_COST"):
        if name in CONSTANTS:
            passed(f"reed-ford constant present: {name}")
        else:
            error(f"missing reed-ford constant: {name}")

    if re.search(r"\bJSR\s+use_action\b[\s\S]*?\bJSR\s+mon_act\b", main):
        passed("contextual shortcut can consume a monster turn")
    else:
        error("contextual use actions cannot consume a monster turn")

    if "m_shortcut_cross" in source("combat.asm"):
        passed("reed-ford feedback message present")
    else:
        error("missing reed-ford feedback message")

    if re.search(r"(?m)^sfx_ford:\s*$", sound):
        passed("reed-ford sound routine present")
    else:
        error("reed-ford sound routine missing")

    if re.search(
        r"(?m)^shortcut_cross:\s*$[\s\S]*?"
        r"\bSTA\s+did_move\b[\s\S]{0,80}?"
        r"\bJSR\s+sfx_ford\b[\s\S]{0,80}?"
        r"\bPRINTMSG_MSG\s+m_shortcut_cross\b",
        player,
    ):
        passed("reed-ford success plays ford feedback")
    else:
        error("reed-ford success does not play ford feedback")

    if re.search(
        r"(?m)^overworld_use:\s*$[\s\S]*?"
        r"\bCMP\s+#WAYSTONE_Y\b[\s\S]{0,80}?"
        r"\bBNE\s+@shortcut_a\b[\s\S]{0,80}?"
        r"\bJSR\s+sfx_talk\b[\s\S]{0,80}?"
        r"\bPRINTMSG_MSG\s+m_discover_waystone\b",
        player,
    ):
        passed("waystone reread plays talk feedback")
    else:
        error("waystone reread lacks talk feedback")


def validate_tile_tables() -> None:
    text = source("world.asm")
    expected = CONSTANTS["NUM_TILES"]
    for label in ("tile_variant", "tile_prop"):
        count = sum(len(byte_items(line)) for line in label_block(text, label))
        if count != expected:
            error(f"{label}: expected {expected} entries, found {count}")
        else:
            passed(f"{label}: {count} entries")

    chars = re.search(r'dec_chars:\s*\r?\n\s*\.BYTE\s+"([^"]*)"', text)
    codes = sum(len(byte_items(line)) for line in label_block(text, "dec_codes"))
    if chars and len(chars.group(1)) != codes:
        error(f"decoder tables differ: {len(chars.group(1))} chars, {codes} codes")
    else:
        passed(f"decoder tables: {codes} entries")


def validate_gameplay_tables() -> None:
    entity = source("entity.asm")
    for label in ("mtype_spr", "mtype_hp", "mtype_atk", "mtype_xp", "mtype_gold"):
        count = sum(len(byte_items(line)) for line in label_block(entity, label))
        expected = CONSTANTS["NUM_MTYPE"]
        if count != expected:
            error(f"{label}: expected {expected} entries, found {count}")
        else:
            passed(f"{label}: {count} entries")

    count = sum(len(byte_items(line)) for line in label_block(entity, "region_encounters"))
    expected = CONSTANTS["NUM_REGIONS"] * CONSTANTS["REGION_ENC_SIZE"] * 2
    if count != expected:
        error(f"region_encounters: expected {expected} entries, found {count}")
    else:
        passed(f"region_encounters: {count} entries")

    player = source("player.asm")
    expected = CONSTANTS["REWARD_TABLE_SIZE"]
    for label in ("reward_type", "reward_amount"):
        count = sum(len(byte_items(line)) for line in label_block(player, label))
        if count != expected:
            error(f"{label}: expected {expected} entries, found {count}")
        else:
            passed(f"{label}: {count} entries")

    reward_types = [
        evaluate(item, CONSTANTS)
        for line in label_block(player, "reward_type")
        for item in byte_items(line)
    ]
    required = {
        CONSTANTS["REWARD_GOLD"],
        CONSTANTS["REWARD_FOOD"],
        CONSTANTS["REWARD_HEAL"],
        CONSTANTS["REWARD_XP"],
        CONSTANTS["REWARD_CURE"],
        CONSTANTS["REWARD_EQUIP"],
        CONSTANTS["REWARD_POTION"],
    }
    missing = sorted(required - set(reward_types))
    if missing:
        error(f"reward_type: missing reward kinds {missing}")
    else:
        passed("reward_type: all reward kinds represented")

    main = source("wyrmhold.asm")
    ui = source("ui.asm")
    combat = source("combat.asm")
    sound = source("sound.asm")
    if re.search(r"(?m)^ppotions:\s*\r?\n\s*\.BYTE\s+0", main):
        passed("potion inventory byte present")
    else:
        error("missing potion inventory byte")
    potion_key_calls = len(re.findall(r"\bCMP\s+#'[pP]'\s*[\s\S]{0,80}?\bJMP\s+@potion\b", main))
    if potion_key_calls == 2:
        passed("potion key is wired")
    else:
        error(f"potion key is not wired for both cases, found {potion_key_calls}")
    if "JSR     drink_potion" in main and re.search(r"(?m)^drink_potion:\s*$", player):
        passed("drink potion routine is called")
    else:
        error("drink potion routine is not called")
    if (
        re.search(
            r"; Potions[\s\S]{0,160}?"
            r"\bLDA\s+#HG_POTION\b[\s\S]{0,80}?"
            r"\bLDA\s+ppotions\b[\s\S]{0,40}?"
            r"\bJSR\s+hud_byte\b",
            ui,
        )
        and re.search(r"(?m)^draw_panel:[\s\S]{0,200}?\bJSR\s+hud_blank_row\b", ui)
        and re.search(r"P: ?potion", ui)
    ):
        passed("potion count appears cleanly in HUD and help")
    else:
        error("potion count/help text missing from HUD or help")
    for label in ("m_treasure_potion", "m_no_potion", "m_potion_unused", "m_potion_drink"):
        if re.search(rf"(?m)^{label}:\s*$", combat):
            passed(f"potion message present: {label}")
        else:
            error(f"missing potion message: {label}")
    for label in (
        "m_treasure_gold",
        "m_treasure_food",
        "m_treasure_heal",
        "m_treasure_xp",
        "m_treasure_cure",
        "m_treasure_potion",
        "m_treasure_weapon",
        "m_treasure_armor",
    ):
        if re.search(
            rf"\bJSR\s+(?:sfx_treasure|jg_item)\b[\s\S]{{0,80}}?\bPRINTMSG_MSG\s+{label}\b",
            player,
        ):
            passed(f"treasure reward cue present: {label}")
        else:
            error(f"missing treasure reward cue: {label}")
    if re.search(
        r"(?m)^drink_potion:\s*$[\s\S]*?"
        r"\bJSR\s+sfx_blocked\b[\s\S]{0,80}?"
        r"\bPRINTMSG_MSG\s+m_no_potion\b[\s\S]*?"
        r"\bJSR\s+sfx_blocked\b[\s\S]{0,80}?"
        r"\bPRINTMSG_MSG\s+m_potion_unused\b",
        player,
    ):
        passed("potion refusal paths play blocked feedback")
    else:
        error("potion refusal paths do not both play blocked feedback")

    if re.search(r"(?m)^sfx_guard:\s*$", sound):
        passed("guard sound routine present")
    else:
        error("guard sound routine missing")

    if re.search(
        r"(?m)^@guard:\s*$[\s\S]*?"
        r"\bSTA\s+guard_active\b[\s\S]{0,80}?"
        r"\bSTA\s+did_move\b[\s\S]{0,80}?"
        r"\bJSR\s+sfx_guard\b[\s\S]{0,80}?"
        r"\bPRINTMSG_MSG\s+m_guard\b",
        main,
    ):
        passed("guard action plays guard feedback")
    else:
        error("guard action does not play guard feedback")

    if re.search(r"(?m)^sfx_guard_hit:\s*$", sound):
        passed("guarded hit sound routine present")
    else:
        error("guarded hit sound routine missing")

    if re.search(
        r"(?m)^monster_attacks_player:\s*$[\s\S]*?"
        r"@normal_sfx:\s*[\s\S]{0,120}?"
        r"\bLDA\s+guard_active\b[\s\S]{0,120}?"
        r"\bJSR\s+sfx_guard_hit\b[\s\S]{0,120}?"
        r"@hurt_sfx:\s*[\s\S]{0,80}?"
        r"\bJSR\s+sfx_hurt\b",
        combat,
    ):
        passed("guarded melee hit plays guarded feedback")
    else:
        error("guarded melee hit does not play guarded feedback")

    if re.search(r"(?m)^sfx_steal:\s*$", sound):
        passed("thief steal sound routine present")
    else:
        error("thief steal sound routine missing")

    if re.search(
        r"(?m)^thief_steals_player:\s*$[\s\S]*?"
        r"\bJSR\s+mb_flush\b[\s\S]{0,80}?"
        r"\bJSR\s+sfx_steal\b[\s\S]{0,80}?"
        r"\bRTS\b",
        combat,
    ):
        passed("thief steal plays steal feedback")
    else:
        error("thief steal does not play steal feedback")

    if re.search(r"(?m)^sfx_regen:\s*$", sound):
        passed("troll regeneration sound routine present")
    else:
        error("troll regeneration sound routine missing")

    if re.search(
        r"(?m)^troll_act:\s*$[\s\S]*?"
        r"\bINC\s+mon_hp,X\b[\s\S]{0,80}?"
        r"\bJSR\s+sfx_regen\b[\s\S]{0,80}?"
        r"\bPRINTMSG_MSG\s+m_troll_regens\b",
        entity,
    ):
        passed("troll regeneration plays regen feedback")
    else:
        error("troll regeneration does not play regen feedback")

    if re.search(r"(?m)^sfx_wake:\s*$", sound):
        passed("skeleton wake sound routine present")
    else:
        error("skeleton wake sound routine missing")

    if re.search(
        r"(?m)^skeleton_act:\s*$[\s\S]*?"
        r"\bSTA\s+mon_state,X\b[\s\S]{0,80}?"
        r"\bJSR\s+sfx_wake\b[\s\S]{0,80}?"
        r"\bPRINTMSG_MSG\s+m_skeleton_wakes\b",
        entity,
    ):
        passed("skeleton wake plays wake feedback")
    else:
        error("skeleton wake does not play wake feedback")


def validate_rng_entropy() -> None:
    rng = source("rng.asm")
    main = source("wyrmhold.asm")

    for label in ("rng_timing_tick", "rng_mix_timing"):
        if re.search(rf"(?m)^{label}:\s*$", rng):
            passed(f"RNG entropy routine present: {label}")
        else:
            error(f"missing RNG entropy routine: {label}")

    timing_calls = len(re.findall(r"\bJSR\s+rng_timing_tick\b", main))
    if timing_calls < 2:
        error(f"title screen needs at least two rng_timing_tick calls, found {timing_calls}")
    else:
        passed(f"title screen timing entropy calls: {timing_calls}")

    mix_calls = len(re.findall(r"\bJSR\s+rng_mix_timing\b", main))
    if mix_calls != 1:
        error(f"title screen needs exactly one rng_mix_timing call, found {mix_calls}")
    else:
        passed("title screen mixes timing entropy before new game")

    if re.search(r"\bORA\s+seedhi\b", rng):
        passed("RNG entropy mix guards against all-zero state")
    else:
        error("RNG entropy mix lacks an all-zero state guard")


def validate_title_screen() -> None:
    main = source("wyrmhold.asm")
    title = source("title.asm")

    match = re.search(
        r'(?m)^ttl_version:\s*\r?\n\s*\.BYTE\s+"([^"]+)",0',
        main,
    )
    if not match:
        error("title screen: missing ttl_version string")
    else:
        label = match.group(1)
        if len(label) > 24:
            error(f"title screen: version label too wide: {label!r}")
        elif "dev" not in label.lower() and not re.search(r"\d", label):
            error(f"title screen: version label lacks revision detail: {label!r}")
        else:
            passed(f"title screen version label fits: {label}")

    if "PRINTMSG ttl_version" in title:
        passed("title screen prints version label")
    else:
        error("title screen: ttl_version is not drawn")

    if re.search(r'(?m)^ttl_keys2:\s*\r?\n\s*\.BYTE\s+"[^"]*P: potion[^"]*",0', main):
        passed("title screen lists potion command")
    else:
        error("title screen does not list potion command")


def validate_quit_prompt() -> None:
    main = source("wyrmhold.asm")

    if re.search(
        r"@quit:[\s\S]*?JSR\s+confirm_quit[\s\S]*?BEQ\s+@doquit"
        r"[\s\S]*?PRINTMSG_MSG\s+q_stay[\s\S]*?JMP\s+@loop",
        main,
    ):
        passed("quit prompt cancel path gives feedback")
    else:
        error("quit prompt cancel path does not print q_stay before returning")

    if re.search(r'(?m)^q_stay:\s*\r?\n\s*\.BYTE\s+"[^"]+",0', main):
        passed("quit prompt cancel message is present")
    else:
        error("quit prompt cancel message q_stay is missing")


def validate_unknown_command_feedback() -> None:
    main = source("wyrmhold.asm")

    if re.search(
        r"CMP\s+#'Q'[\s\S]*?BNE\s+:\+[\s\S]*?JMP\s+@quit[\s\S]*?:"
        r"[\s\S]*?JSR\s+sfx_blocked[\s\S]*?PRINTMSG_MSG\s+bad_key"
        r"[\s\S]*?JMP\s+@loop",
        main,
    ):
        passed("unknown overworld command plays blocked feedback")
    else:
        error("unknown overworld command lacks blocked feedback")

    if re.search(r'(?m)^bad_key:\s*\r?\n\s*\.BYTE\s+"[^"]*\?[^"]*",0', main):
        passed("unknown overworld command message points to help")
    else:
        error("unknown overworld command message does not point to help")


def validate_end_screens() -> None:
    main = source("wyrmhold.asm") + source("ending.asm")

    victory_strings = re.findall(
        r'(?m)^win(?:[0-9]|_credit[0-9]+):\s*\r?\n\s*\.BYTE\s+"([^"]+)",0',
        main,
    )
    if len(victory_strings) < 6:
        error(
            "victory screen: expected at least 6 ending lines, "
            f"found {len(victory_strings)}"
        )
    else:
        passed(f"victory screen ending lines present: {len(victory_strings)}")

    too_wide = [text for text in victory_strings if len(text) > 60]
    if too_wide:
        error(f"victory screen strings exceed safe width: {too_wide}")
    elif victory_strings:
        passed("victory screen strings fit safely")

    for label in ("win3", "win4", "win_credit1", "win_credit2"):
        if f"PRINTMSG {label}" in main:
            passed(f"victory screen prints {label}")
        else:
            error(f"victory screen does not print {label}")

    defeat_strings = re.findall(
        r'(?m)^over[0-9]+:\s*\r?\n\s*\.BYTE\s+"([^"]+)",0',
        main,
    )
    if len(defeat_strings) < 3:
        error(f"defeat screen: expected at least 3 ending lines, found {len(defeat_strings)}")
    else:
        passed(f"defeat screen ending lines present: {len(defeat_strings)}")

    too_wide = [text for text in defeat_strings if len(text) > 60]
    if too_wide:
        error(f"defeat screen strings exceed safe width: {too_wide}")
    elif defeat_strings:
        passed("defeat screen strings fit safely")

    for label in ("over2", "over3"):
        if f"PRINTMSG {label}" in main:
            passed(f"defeat screen prints {label}")
        else:
            error(f"defeat screen does not print {label}")

    for label in ("go_hp", "go_food"):
        if re.search(rf"(?m)^{label}:\s*\r?\n\s*\.BYTE\s+\"[^\"]+\",0", main):
            passed(f"defeat cause line present: {label}")
        else:
            error(f"defeat cause line missing: {label}")


def validate_help_panel() -> None:
    main = source("wyrmhold.asm")
    ui = source("ui.asm")
    defines = source("defines.asm")

    if re.search(r"(?m)^help_menu:\s*$", ui):
        passed("in-game help panel routine present")
    else:
        error("missing in-game help panel routine")

    if re.search(r"\bCMP\s+#'\?'", main) and re.search(r"\bJSR\s+help_menu\b", main):
        passed("question-mark key opens in-game help")
    else:
        error("question-mark key is not wired to in-game help")

    if re.search(
        r"(?m)^@help:\s*$[\s\S]{0,80}?"
        r"\bJSR\s+sfx_talk\b[\s\S]{0,80}?"
        r"\bJSR\s+help_menu\b",
        main,
    ):
        passed("in-game help opens with soft feedback")
    else:
        error("in-game help does not play opening feedback")

    if re.search(r"help_draw:[\s\S]*?\bJSR\s+name_objective\b", ui):
        passed("in-game help displays current objective")
    else:
        error("in-game help does not display current objective")

    if "PRINTMSG ttl_version" in ui:
        passed("in-game help displays version label")
    else:
        error("in-game help does not display version label")

    if "Press any key to return to map" in ui:
        passed("in-game help return prompt names the map")
    else:
        error("in-game help return prompt does not name the map")

    if "PRINTMSG help_status" in ui and "Yellow status warns of danger." in ui:
        passed("in-game help explains warning status color")
    else:
        error("in-game help does not explain warning status color")

    if "PRINTMSG help_shop" in ui and "Shops show gear traits; sell supplies." in ui:
        passed("in-game help explains shop traits and supplies")
    else:
        error("in-game help does not explain shop traits and supplies")

    if re.search(
        r"(?m)^yorn:\s*$[\s\S]*?"
        r"\bJSR\s+sfx_blocked\b[\s\S]{0,80}?"
        r"\bPRINTMSG_MSG\s+yorn_badkey\b[\s\S]{0,80}?"
        r"\bJMP\s+@wait\b",
        ui,
    ) and "Press Y or N." in ui:
        passed("y/n prompts give invalid-key feedback")
    else:
        error("y/n prompts do not give invalid-key feedback")

    if re.search(
        r"\bHUDSTR\s+status_poison\b[\s\S]{0,80}?"
        r"\bLDA\s+poison_turns\b[\s\S]{0,80}?"
        r"\bJSR\s+hud_byte\b",
        ui,
    ):
        passed("HUD shows remaining poison count")
    else:
        error("HUD does not show remaining poison count")

    if "FOOD_LOW_THRESHOLD" in CONSTANTS and re.search(
        r"\bCMP\s+#FOOD_LOW_THRESHOLD\+1\b[\s\S]{0,120}?"
        r"\bHUDSTR\s+status_food_low\b",
        ui,
    ):
        passed("HUD shows low-provisions warning")
    else:
        error("HUD does not show low-provisions warning")

    if "HP_LOW_THRESHOLD" in CONSTANTS and re.search(
        r"\bCMP\s+#HP_LOW_THRESHOLD\+1\b[\s\S]{0,120}?"
        r"\bHUDSTR\s+status_hp_low\b",
        ui,
    ):
        passed("HUD shows low-health warning")
    else:
        error("HUD does not show low-health warning")

    warn_color_uses = len(re.findall(r"\bLDA\s+#C_STATUSWARN\b", ui))
    if not re.search(r"(?m)^C_STATUSWARN\s*=", defines):
        error("missing C_STATUSWARN HUD warning color")
    elif warn_color_uses < 3:
        error(f"HUD warning statuses need C_STATUSWARN, found {warn_color_uses} uses")
    else:
        passed("HUD warning statuses use warning color")

    strings = re.findall(
        r'(?m)^help_[a-z0-9_]+:\s*\r?\n\s*\.BYTE\s+"([^"]*)",0',
        ui,
    )
    too_wide = [text for text in strings if len(text) > 38]
    if too_wide:
        error(f"in-game help strings exceed panel width: {too_wide}")
    else:
        passed(f"in-game help strings fit panel: {len(strings)} lines")


def validate_shop_display() -> None:
    town = source("town.asm")
    checks = [
        ("shop_print_weapon_status", "dynamic weapon trait display"),
        ("shop_print_armor_status", "dynamic armor trait display"),
    ]
    for label, description in checks:
        if re.search(rf"(?m)^{label}:\s*$", town):
            passed(f"shop: {description} present")
        else:
            error(f"shop: missing {description}")

    if "JSR     shop_print_weapon_status" in town and "JSR     shop_print_armor_status" in town:
        passed("shop: equipment trait lines are drawn")
    else:
        error("shop: equipment trait lines are not drawn")

    if re.search(r"(?m)^shop_draw:\s*$[\s\S]*?\bJSR\s+draw_panel\b[\s\S]*?\bRTS\b", town):
        passed("shop: HUD refreshes during shop redraw")
    else:
        error("shop: HUD does not refresh during shop redraw")

    if (
        "SETSTAT t_badkey" in town
        and "Choose 1-5, or X to leave." in town
        and re.search(r"\bJSR\s+sfx_blocked\b[\s\S]{0,80}?\bSETSTAT\s+t_badkey\b", town)
        and re.search(r"\bSETSTAT\s+t_badkey\b[\s\S]{0,80}?\bJMP\s+@redraw\b", town)
    ):
        passed("shop: invalid keys give feedback")
    else:
        error("shop: invalid keys do not give feedback")

    potion_prices = sum(len(byte_items(line)) for line in label_block(town, "shop_potion_price"))
    if potion_prices != 2:
        error(f"shop_potion_price: expected 2 town prices, found {potion_prices}")
    else:
        passed("shop: potion prices present for both towns")

    shop_lines = sum(len(word_items(line)) for line in label_block(town, "shop_text_table"))
    if shop_lines != 12:
        error(f"shop_text_table: expected 12 town text pointers, found {shop_lines}")
    else:
        passed("shop: text table includes six lines for both towns")

    if "SHOPTXT_POTION" in town and "5) Healing potion" in town:
        passed("shop: potion purchase menu line present")
    else:
        error("shop: potion purchase menu line missing")

    purchase_sounds = len(re.findall(r"\bJSR\s+(?:sfx_treasure|jg_rest)\b", town))
    if purchase_sounds < 5:
        error(f"shop: expected purchase sounds for 5 buy paths, found {purchase_sounds}")
    else:
        passed("shop: purchase sound feedback present")

    refusal_sounds = len(re.findall(r"\bJSR\s+sfx_blocked\b", town))
    if refusal_sounds < 4:
        error(f"shop: expected refusal sounds for max/poor paths, found {refusal_sounds}")
    else:
        passed("shop: refusal sound feedback present")

    if re.search(
        r"(?m)^@leave:\s*$[\s\S]{0,120}?"
        r"\bJSR\s+sfx_door\b[\s\S]{0,80}?"
        r"\bJSR\s+page2_hide\b[\s\S]{0,80}?"
        r"\bPRINTMSG_MSG\s+t_bye\b",
        town,
    ):
        passed("shop: exit sound feedback present")
    else:
        error("shop: exit sound feedback missing")

    if re.search(r"\bCMP\s+#POTION_MAX\b[\s\S]{0,180}?\bINC\s+ppotions\b", town):
        passed("shop: potion purchase honors pouch cap")
    else:
        error("shop: potion purchase does not honor pouch cap")

    for label in ("t_boughtp", "t_potion_max"):
        if re.search(rf"(?m)^{label}:\s*$", town):
            passed(f"shop: potion status message present: {label}")
        else:
            error(f"shop: missing potion status message: {label}")

    for label in ("weapon_traits", "armor_traits"):
        count = sum(len(word_items(line)) for line in label_block(town, label))
        if count != 4:
            error(f"{label}: expected 4 trait pointers, found {count}")
        else:
            passed(f"{label}: {count} trait pointers")

    strings = re.findall(
        r'(?m)^(?:wt|at)[0-9]+:\s*\r?\n\s*\.BYTE\s+"([^"]*)",0',
        town,
    )
    too_wide = [text for text in strings if len(text) > 24]
    if too_wide:
        error(f"shop equipment trait strings are too wide: {too_wide}")
    else:
        passed(f"shop equipment trait strings fit: {len(strings)} lines")


def validate_town_dialog() -> None:
    town = source("town.asm")
    player = source("player.asm")
    castle = source("castle.asm")
    sound = source("sound.asm")

    if re.search(r"(?m)^town_talk:\s*$", town):
        passed("town dialog: non-shop interaction routine present")
    else:
        error("town dialog: missing non-shop interaction routine")

    if "JMP     town_talk" in town:
        passed("town dialog: non-shop T use is wired")
    else:
        error("town dialog: non-shop T use is not wired")

    if re.search(r"(?m)^sfx_talk:\s*$", sound):
        passed("town talk sound routine present")
    else:
        error("town talk sound routine missing")

    if re.search(
        r"(?m)^town_talk:\s*$[\s\S]*?"
        r"\bLDA\s+town_rumors,X\b[\s\S]{0,120}?"
        r"\bLDY\s+town_rumors\+1,X\b[\s\S]{0,80}?"
        r"\bJSR\s+sfx_talk\b[\s\S]{0,80}?"
        r"\bJMP\s+dialog\b",
        town,
    ):
        passed("town dialog plays talk feedback")
    else:
        error("town dialog does not play talk feedback")

    if re.search(
        r"(?m)^@nothing:\s*$[\s\S]{0,80}?"
        r"\bJSR\s+sfx_blocked\b[\s\S]{0,80}?"
        r"\bPRINTMSG_MSG\s+t_nothing\b",
        player,
    ):
        passed("overworld empty use action plays blocked feedback")
    else:
        error("overworld empty use action lacks blocked feedback")

    if re.search(
        r"\bCMP\s+#LOC_TOWN\b[\s\S]{0,80}?"
        r"\bBEQ\s+@intown\b[\s\S]{0,80}?"
        r"\bJSR\s+sfx_blocked\b[\s\S]{0,80}?"
        r"\bPRINTMSG_MSG\s+t_nothing\b",
        town,
    ):
        passed("non-interactive use action plays blocked feedback")
    else:
        error("non-interactive use action lacks blocked feedback")

    if re.search(
        r"(?m)^castle_use:\s*$[\s\S]{0,120}?"
        r"\bBCS\s+@ruler\b[\s\S]{0,80}?"
        r"\bJSR\s+sfx_blocked\b[\s\S]{0,80}?"
        r"\bPRINTMSG_MSG\s+c_approach\b",
        castle,
    ):
        passed("castle empty use action plays blocked feedback")
    else:
        error("castle empty use action lacks blocked feedback")

    if (
        re.search(
            r"(?m)^@reminder:\s*$[\s\S]{0,80}?"
            r"\bJSR\s+sfx_talk\b\s*\n\s*JMP\s+castle_remind\b",
            castle,
        )
        and re.search(
            r"; QUEST_DUNG_OPEN while the dragon still lives[\s\S]{0,80}?"
            r"\bJSR\s+sfx_talk\b\s*\n\s*JMP\s+castle_open\b",
            castle,
        )
        and re.search(r"(?m)^castle_remind:[\s\S]{0,200}?\bDIALOG\s+DLG_KING,\s*c_reminder1\b[\s\S]{0,60}?"
                      r"\bDIALOG\s+DLG_KING,\s*c_crowned1,\s*c_crowned_key\b", castle)
        and re.search(r"(?m)^castle_open:[\s\S]{0,200}?\bDIALOG\s+DLG_KING,\s*c_open,\s*0\b[\s\S]{0,60}?"
                      r"\bDIALOG\s+DLG_KING,\s*c_open,\s*c_open_crown\b", castle)
    ):
        passed("castle informational dialog plays talk feedback")
    else:
        error("castle informational dialog lacks talk feedback")

    for table in ("town_rumors", "town_rumors2"):
        count = sum(len(word_items(line)) for line in label_block(town, table))
        expected = 12
        if count != expected:
            error(f"{table}: expected {expected} pointers, found {count}")
        else:
            passed(f"{table}: {count} quest-state pointers")
    if re.search(r"LDA\s+talk_alt\b[^\n]*\n\s*EOR\s+#1\s*\n\s*STA\s+talk_alt\s*\n\s*BNE\s+@first\s*\n\s*LDA\s+town_rumors2,X", town):
        passed("town_rumors: the two voices of a stage take turns")
    else:
        error("town_rumors: town_talk does not alternate the two rumor tables")

    strings = re.findall(
        r'(?m)^[ev]r[0-9]+:\s*\r?\n\s*\.BYTE\s+"([^"]*)",0',
        town,
    )
    too_wide = [text for text in strings if len(text) > 79]
    if too_wide:
        error(f"town rumor strings exceed message width: {too_wide}")
    else:
        passed(f"town rumor strings fit: {len(strings)} lines")


def validate_interaction_text() -> None:
    files = ("castle.asm", "shrine.asm", "town.asm")
    strings: list[tuple[str, str]] = []
    for filename in files:
        text = source(filename)
        for match in re.finditer(r'(?m)^\s*\.BYTE\s+"([^"]*)",0', text):
            strings.append((filename, match.group(1)))

    too_wide = [f"{filename}: {text}" for filename, text in strings if len(text) > 79]
    if too_wide:
        error(f"interaction strings exceed message width: {too_wide}")
    else:
        passed(f"interaction strings fit message width: {len(strings)} lines")

    forbidden = ("'+'", "'<'", "'S'")
    glyph_hints = [
        f"{filename}: {text}"
        for filename, text in strings
        if any(token in text for token in forbidden)
    ]
    if glyph_hints:
        error(f"interaction strings contain quoted map glyph hints: {glyph_hints}")
    else:
        passed("interaction strings avoid quoted map glyph hints")


def asset_sets() -> dict[str, str]:
    """MT_NAME -> glyph set ("world", "inside" or "entity") from assets.inc."""
    return dict(re.findall(r"(?m)^(MT_[A-Z0-9_]+)\s*=\s*\d+\s*;\s*(\w+)", source("assets.inc")))


def validate_interior_art() -> None:
    """Glyph sets and the per-place interior art tables (Phase 2 step 2)."""
    world = source("world.asm")
    video = source("video.asm") + source("scroll.asm")
    entity = source("entity.asm")
    sets = asset_sets()
    if not sets:
        error("assets.inc: metatiles carry no glyph-set comments - rerun tools/pack_assets.py")
        return

    if (re.search(r"(?m)^terrain_mt:\s*$[\s\S]*?\binterior_tile_mt\b", video)
            and "JSR     terrain_mt" in video):
        passed("interior art: renderer picks the place's row of interior_tile_mt")
    else:
        error("interior art: terrain_mt does not use interior_tile_mt")

    if re.search(r"(?m)^render_view:\s*$[\s\S]{0,520}?\bCMP\s+cur_set\b[\s\S]{0,120}?"
                 r"\bJSR\s+blank_rows\b[\s\S]{0,40}?\bJSR\s+gfx_use_set\b", video):
        passed("glyph sets: render_view blanks the map and swaps sets on a change")
    else:
        error("glyph sets: render_view does not swap glyph sets")

    m = re.search(r"(?m)^INT_STYLES\s*=\s*(\d+)", world)
    styles = int(m.group(1)) if m else 0
    n = CONSTANTS["NUM_TILES"]
    items = [item for line in label_block(world, "interior_tile_mt") for item in byte_items(line)]
    if styles != 6 or len(items) != styles * n:
        error(f"interior_tile_mt: expected 6 styles x {n} entries, found {len(items)} (INT_STYLES {styles})")
        return
    passed(f"interior_tile_mt: {styles} styles x {n} entries")
    wrong = sorted({i for i in items if sets.get(i) != "inside"})
    if wrong:
        error(f"interior_tile_mt: entries outside the inside glyph set: {wrong}")
    else:
        passed("interior_tile_mt: every entry is in the inside glyph set")
    rows = [items[k * n:(k + 1) * n] for k in range(styles)]
    for code in ("T_FLOOR", "T_WALL"):
        looks = {row[CONSTANTS[code]] for row in rows}
        if len(looks) == styles:
            passed(f"interior art: each place has its own {code[2:].lower()}")
        else:
            error(f"interior art: {code} art repeats between places: {[r[CONSTANTS[code]] for r in rows]}")
    focus = ("T_WATER", "T_FLOOR", "T_WALL", "T_DOOR", "T_SHOP", "T_ROAD")
    changed = [c for c in focus if rows[0][CONSTANTS[c]] != rows[1][CONSTANTS[c]]]
    if len(changed) < 4:
        error(f"town art: too few differences between Eastmere and Valehaven: {changed}")
    else:
        passed(f"town art: Eastmere and Valehaven differ in {', '.join(c[2:].lower() for c in changed)}")

    # the overworld only shows world-set terrain
    dec = re.search(r'dec_chars:\s*\r?\n\s*\.BYTE\s+"([^"]*)"', world).group(1)
    codes = [i for line in label_block(world, "dec_codes") for i in byte_items(line)]
    ow = "".join(map_rows(world, "ow_src", CONSTANTS["OWH"]))
    used = {"T_GRASS", "T_WATER"} | {codes[dec.index(ch)] for ch in set(ow) if ch in dec}
    bad = sorted(t for t in used if sets.get("MT_" + t[2:]) != "world")
    variants = [i for line in label_block(world, "tile_variant") for i in byte_items(line) if i != "0"]
    bad += sorted(v for v in variants if sets.get(v) != "world")
    if bad:
        error(f"overworld art: tiles shown outdoors but not in the world glyph set: {bad}")
    else:
        passed(f"overworld art: all {len(used)} overworld terrains and {len(variants)} variants in the world set")

    validate_sprites()


def validate_sprite_step2(pats: dict[str, int]) -> None:
    """Phase 3 step 2: dragon composite, effects, chest glints, townsfolk."""
    sprites = source("sprites.asm")
    combat = source("combat.asm")
    player = source("player.asm")
    entity = source("entity.asm")
    world = source("world.asm")

    quarters = [f"SP_DRAGON{f}_{q}" for f in ("", "2") for q in ("TL", "TR", "BL", "BR")]
    if all(q in pats for q in quarters) and \
            [pats[q] - pats[quarters[0]] for q in quarters] == list(range(8)):
        passed("sprites: the 32x32 dragon has two frames of four quarters, in order")
    else:
        error("sprites: DRAGON / DRAGON2 quarters missing or out of order")
    boss = re.search(r"\.BYTE\s+(SP_\w+)\s*;\s*6 boss", entity)
    if boss and boss.group(1) == "SP_DRAGON_TL":
        passed("sprites: the dragon monster uses the composite")
    else:
        error("sprites: mtype_spr boss entry is not SP_DRAGON_TL")

    hooks = [
        (combat, r"(?m)^player_attacks_monster:[\s\S]{0,60}?\bJSR\s+fx_slash\b", "slash when the hero attacks"),
        (combat, r"\bSTA\s+mon_hp,X\s*\n\s*JSR\s+fx_hit_mon\b", "monster flashes when hit"),
        (combat, r"(?m)^monster_attacks_player:[\s\S]*?\bSTA\s+phealth\s*\n\s*JSR\s+fx_hit_hero\b", "hero flashes when hit"),
        (combat, r"(?m)^dragon_fire_player:[\s\S]*?\bSTA\s+phealth\s*\n\s*JSR\s+fx_hit_hero\b", "hero flashes in dragon fire"),
        (sprites, r"(?m)^sprites_update:[\s\S]*?\bJSR\s+chest_place\b", "chest glints placed"),
        (entity, r"\bJMP\s+folk_act\b", "townsfolk walk on town turns"),
        (player, r"\bJSR\s+folk_init\b", "townsfolk placed on entering a town"),
        (player, r"(?m)^@noenemy:[\s\S]{0,80}?\bJSR\s+folk_at\b", "townsfolk step aside for the hero"),
    ]
    for text, pattern, what in hooks:
        if re.search(pattern, text):
            passed(f"sprites: {what}")
        else:
            error(f"sprites: missing - {what}")
    m = re.search(r"(?m)^FRAME_UNITS\s*=\s*(\d+)", sprites)
    if m and 20 <= int(m.group(1)) <= 30:
        passed(f"sprites: frame_wait uses the MCTEST calibration ({m.group(1)} units/frame)")
    else:
        error("sprites: FRAME_UNITS missing or far from the MCTEST value (25)")

    def table(label: str) -> list[str]:
        return [i for line in label_block(sprites, label) for i in byte_items(line)]

    fmax = int(re.search(r"(?m)^FOLK_MAX\s*=\s*(\d+)", sprites).group(1))
    xs, ys = table("folk_start_x"), table("folk_start_y")
    pats_ = table("folk_start_pat")
    if not (len(xs) == len(ys) == len(pats_) == 2 * fmax):
        error(f"townsfolk: start tables need {2 * fmax} entries each")
        return
    bad = []
    entry = (CONSTANTS["TOWN_ENTRY_X"], CONSTANTS["TOWNH"] - 3)
    for t, label in enumerate(("eastmere_src", "valehaven_src")):
        rows = map_rows(world, label, CONSTANTS["TOWNH"])
        spots = [(int(xs[t * fmax + i]), int(ys[t * fmax + i])) for i in range(fmax)]
        for x, y in spots:
            if rows[y][x] not in ".:" or (x, y) == entry:
                bad.append(f"{label} ({x},{y}) '{rows[y][x]}'")
        if len(set(spots)) != fmax:
            bad.append(f"{label}: two people start on the same tile")
    if bad:
        error(f"townsfolk: bad start tiles {bad}")
    else:
        passed("townsfolk: every start tile is open street or road, clear of the entry tile")
    if all(p in pats for p in pats_):
        passed("townsfolk: start patterns are sprite names")
    else:
        error("townsfolk: unknown start patterns")


def validate_sprites() -> None:
    """Phase 3: hero, monsters, the king and the fire lane are hardware sprites."""
    entity = source("entity.asm")
    sprites = source("sprites.asm")
    video = source("video.asm") + source("scroll.asm")
    inc = source("assets.inc")
    pats = {k: int(v) for k, v in re.findall(r"(?m)^(SP_[A-Z0-9_]+)\s*=\s*(\d+)", inc)}
    count = pats.pop("SP_COUNT", 0)
    if 0 < count <= 64 and len(pats) == count:
        passed(f"sprites: {count} patterns, within the 64 below the asset store")
    else:
        error(f"sprites: SP_COUNT {count}, {len(pats)} SP_ names (need 1-64, matching)")

    monsters = [i for line in label_block(entity, "mtype_spr") for i in byte_items(line)]
    bad = [m for m in monsters if m not in pats]
    no2 = [m for m in monsters if m in pats and pats[m] + 1 not in pats.values()]
    if bad or no2:
        error(f"sprites: monster patterns missing {bad} or without a frame 2 {no2}")
    else:
        passed("sprites: every monster type has two frames")
    order = ["SP_HERO_D1", "SP_HERO_D2", "SP_HERO_U1", "SP_HERO_U2", "SP_HERO_S1", "SP_HERO_S2"]
    if all(o in pats for o in order) and [pats[o] - pats[order[0]] for o in order] == list(range(6)):
        passed("sprites: hero has three facings x two walk frames, in order")
    else:
        error("sprites: hero patterns HERO_D1..HERO_S2 missing or out of order")

    if re.search(r"(?m)^render_view:[\s\S]*?\b(?:JSR|JMP)\s+sprites_update\b", video):
        passed("sprites: render_view places the sprites after the terrain")
    else:
        error("sprites: render_view does not call sprites_update")
    if re.search(r"(?m)^sprites_update:[\s\S]*?VREG_SPRHOLD[\s\S]*?\$02[\s\S]*?VREG_SPRHOLD", sprites):
        passed("sprites: table updates happen under the hold register")
    else:
        error("sprites: sprites_update does not use the hold register")
    if "MT_HERO" in video + entity or "plot_view_cell" in video + entity:
        error("sprites: tile-based entity drawing is still referenced")
    else:
        passed("sprites: no tile-based entity drawing left")
    validate_sprite_step2(pats)
    main = source("wyrmhold.asm")
    if re.search(r"\bJSR\s+gfx_load\b[\s\S]{0,200}?\bJSR\s+spr_init\b", main) and \
            re.search(r"(?m)^console_restore:[\s\S]{0,80}?\bJSR\s+spr_off\b", main):
        passed("sprites: switched on after loading, off when returning to DOS")
    else:
        error("sprites: spr_init after gfx_load / spr_off in console_restore missing")


def validate_water_animation() -> None:
    video = source("video.asm")
    entity = source("entity.asm")

    if re.search(r"(?m)^\s*\.BYTE\s+MT_WATER2\s*;\s*3\s+water", source("world.asm")):
        passed("calm water: water keeps alternate texture art")
    else:
        error("calm water: water variant art is not configured")

    if not re.search(r"\bCPX\s+#T_WATER\b[\s\S]*?\bEOR\s+turn_phase\b", video):
        passed("calm water: water variant does not animate every turn")
    else:
        error("calm water: water variant still uses turn phase")

    # flowing water: every tile of a row the same art, or the drifting waves
    # are cut at each tile edge (a checkerboard put WATER2 beside every WATER)
    if re.search(r"(?m)^@outside:[\s\S]{0,160}?\bLDA\s+tgty\s*\n\s*CPX\s+#T_WATER\b[^\n]*\n\s*BEQ\s+@rowonly\b[^\n]*\n"
                 r"\s*EOR\s+tgtx\b[^\n]*\n@rowonly:\s*\n\s*AND\s+#\$01\b", video):
        passed("flowing water: the water variant goes by row, so waves cross tile edges")
    else:
        error("flowing water: terrain_mt must pick water's variant by row only")
    preview = (ROOT / "tools" / "map_preview.py").read_text(encoding="ascii")
    if 'y if name == "WATER" else x ^ y' in preview:
        passed("flowing water: map_preview.py draws the same water rows")
    else:
        error("flowing water: map_preview.py does not match terrain_mt's water rows")


def validate_assets() -> None:
    """WYRMHOLD.GFX / assets.inc match the art, and the HUD fits its rows."""
    import subprocess
    import tempfile

    gfx = ROOT / "WYRMHOLD.GFX"
    inc = ROOT / "assets.inc"
    if not gfx.exists() or not inc.exists():
        error("WYRMHOLD.GFX or assets.inc missing - run tools/pack_assets.py")
        return
    data = gfx.read_bytes()
    inc_text = inc.read_text(encoding="ascii")
    m = re.search(r"(?m)^GFX_VERSION\s*=\s*(\d+)", inc_text)
    if data[:7] == b"WYRMGFX" and m and data[7] == int(m.group(1)):
        passed(f"WYRMHOLD.GFX header matches GFX_VERSION {data[7]}")
    else:
        error("WYRMHOLD.GFX header / GFX_VERSION mismatch - rerun tools/pack_assets.py")
    if len(data) % 128 == 0:
        passed(f"WYRMHOLD.GFX is whole records ({len(data) // 128})")
    else:
        error("WYRMHOLD.GFX is not a whole number of 128-byte records")

    # Repack into a scratch copy of the tree's outputs and compare, so a
    # changed art file without a rebuild is caught.
    packer = ROOT / "tools" / "pack_assets.py"
    with tempfile.TemporaryDirectory() as tmp:
        code = (packer.read_text(encoding="utf8")
                .replace('GFX = os.path.join(ROOT, "WYRMHOLD.GFX")', f'GFX = {str(Path(tmp) / "g")!r}')
                .replace('INC = os.path.join(ROOT, "assets.inc")', f'INC = {str(Path(tmp) / "i")!r}')
                .replace('TITLE_INC = os.path.join(ROOT, "title_song.inc")', f'TITLE_INC = {str(Path(tmp) / "t")!r}'))
        script = Path(tmp) / "pack.py"
        script.write_text(code.replace("HERE = os.path.dirname(os.path.abspath(__file__))",
                                       f"HERE = {str(packer.parent)!r}"), encoding="utf8")
        run = subprocess.run([sys.executable, "-I", str(script)], capture_output=True, text=True)
        if run.returncode != 0:
            error("pack_assets.py rejects the art: " + run.stderr.strip().replace("\n", "; "))
        elif ((Path(tmp) / "g").read_bytes() == data and (Path(tmp) / "i").read_text() == inc_text
              and (Path(tmp) / "t").read_text() == (ROOT / "title_song.inc").read_text()):
            passed("WYRMHOLD.GFX, assets.inc and title_song.inc are up to date with art/")
        else:
            error("WYRMHOLD.GFX / assets.inc / title_song.inc are stale - run tools/pack_assets.py")

    hg = set(re.findall(r"(?m)^((?:HG|MT|SP)_[A-Z0-9_]+)\s*=", inc_text))
    used = set()
    for f in ROOT.glob("*.asm"):
        used |= set(re.findall(r"\b((?:HG|MT|SP)_[A-Z0-9_]+)\b", f.read_text(encoding="ascii")))
    missing = sorted(used - hg - {"MT_MAX", "MT_FIELDS", "MT_BYTES"})
    if missing:
        error(f"HUD glyph / metatile names used but not in assets.inc: {missing}")
    else:
        passed(f"HUD glyph and metatile names resolve ({len(used)} used)")

    # HUD field layout: each field must end before the next one starts.
    ui = source("ui.asm")
    cols = {k: int(v) for k, v in re.findall(r"(?m)^(HC_[A-Z]+)\s*=\s*(\d+)", ui)}

    def longest(labels: list[str]) -> int:
        return max(len(re.search(rf'(?m)^{l}:\s*\r?\n\s*\.BYTE\s+"([^"]*)"', source_all).group(1))
                   for l in labels)

    source_all = "\n".join(f.read_text(encoding="ascii") for f in ROOT.glob("*.asm"))
    widths = {
        "HC_HEART": 1, "HC_HPLBL": 2, "HC_GAUGE": 8, "HC_HP": 7, "HC_STAR": 1, "HC_LVLBL": 2,
        "HC_LV": 2, "HC_XPLBL": 2, "HC_XP": 5, "HC_COIN": 1, "HC_GOLD": 5, "HC_BREAD": 1,
        "HC_FOOD": 5, "HC_POTION": 1, "HC_POTIONS": 1, "HC_SWORD": 1,
        "HC_WEAPON": longest(["wn0", "wn1", "wn2", "wn3"]), "HC_SHIELD": 1,
        "HC_ARMOR": longest(["an0", "an1", "an2", "an3"]),
        "HC_PLACE": max(longest(["ln0", "ln1", "ln2", "ln3", "ln4"]), longest(["rn0", "rn1", "rn2"]),
                        longest(["tn0", "tn1"])),
        "HC_QUESTLBL": 6, "HC_QUEST": longest([f"obj{i}" for i in range(6)]), "HC_KEY": 1,
        "HC_STATUS": max(2 + len("Poison: ") + 2,
                         longest(["status_healthy", "status_food_low", "status_hp_low", "status_road",
                                  "status_forest", "status_hills", "status_marsh"])),
    }
    row1 = ["HC_HEART", "HC_HPLBL", "HC_GAUGE", "HC_HP", "HC_STAR", "HC_LVLBL", "HC_LV", "HC_XPLBL",
            "HC_XP", "HC_COIN", "HC_GOLD", "HC_BREAD", "HC_FOOD", "HC_POTION", "HC_POTIONS",
            "HC_SWORD", "HC_WEAPON", "HC_SHIELD", "HC_ARMOR"]
    row2 = ["HC_PLACE", "HC_QUESTLBL", "HC_QUEST", "HC_KEY", "HC_STATUS"]
    bad = []
    for row in (row1, row2):
        for a, b in zip(row, row[1:] + [None]):
            end = cols[a] + widths[a]
            limit = cols[b] if b else 80
            if end > limit:
                bad.append(f"{a} ends at {end}, {b or 'screen edge'} at {limit}")
    if bad:
        error("HUD fields overlap: " + "; ".join(bad))
    else:
        passed(f"HUD fields fit rows {CONSTANTS.get('HUDY0')}-{CONSTANTS.get('HUDY0', 0) + 1}")


def validate_scroll() -> None:
    """Phase 4 step 1: hardware-scroll glides, sprite tweens, in-place overworld."""
    scroll = source("scroll.asm")
    sprites = source("sprites.asm")
    video = source("video.asm")
    world = source("world.asm")
    main = source("wyrmhold.asm")
    checks = [
        (main, r'\.INCLUDE\s+"scroll\.asm"', "scroll.asm is assembled"),
        (video, r"(?m)^map_mode_on:[\s\S]{0,200}?LDA\s+#\$03\s*(;.*)?\n\s*STA\s+VRAM_TEXT\+VREG_SCMASK",
         "map mode hides the left column and top row (scroll mask)"),
        (video, r"(?m)^blank_rows:[\s\S]{0,160}?\bSTZ\s+cam_ok\b", "blanking the map forces a full draw"),
        (world, r"(?m)^settile:[\s\S]{0,200}?\bSTA\s+map_dirty\b", "a changed tile redraws the view"),
        (sprites, r"(?m)^sprites_update:[\s\S]*?VREG_SCXL[\s\S]*?VREG_SCXH[\s\S]*?VREG_SCY[\s\S]*?\$02\s*;\s*release",
         "scroll registers are written under the sprite hold (X low byte first)"),
        (sprites, r"(?m)^spr_off:[\s\S]{0,400}?VREG_SCMASK", "scroll and mask reset on the way back to DOS"),
        (scroll, r"(?m)^render_view:[\s\S]*?\bJSR\s+glide\b[\s\S]*?\bJSR\s+draw_ring\b", "render_view glides or draws whole"),
        (scroll, r"(?m)^glide:[\s\S]*?\bJSR\s+sprites_update\b\s*\n\s*JSR\s+frame_wait\b",
         "each glide frame places sprites then waits a frame"),
        (sprites, r"(?m)^sprites_update:[\s\S]*?\bJSR\s+tw_mon\b", "monsters tween"),
        (sprites, r"(?m)^folk_place:[\s\S]*?\bJSR\s+tw_ent\b", "townsfolk tween"),
    ]
    for text, pattern, what in checks:
        if re.search(pattern, text):
            passed(f"scroll: {what}")
        else:
            error(f"scroll: missing - {what}")
    names = ["cam_ok", "cam_loc", "map_dirty", "scr_c", "scr_r2", "cam_dx", "cam_dy", "tw_r", "tw_x", "tw_y",
             "opx", "opy", "omon_t", "omon_x", "omon_y", "ofolk_x", "ofolk_y", "chest_n", "chest_x", "chest_y"]
    missing = [n for n in names if len(re.findall(rf"(?m)^{n}:", main)) != 1]
    if missing:
        error(f"scroll: state not declared exactly once in wyrmhold.asm: {missing}")
    else:
        passed(f"scroll: {len(names)} state variables declared")
    # the overworld decodes in place: owmap must alias ow_src and only new_game decodes it
    if re.search(r"(?m)^owmap:\s*\n(?:\s*;.*\n)*ow_src:", world) and not re.search(r"(?m)^owmap:", main):
        passed("overworld: owmap is ow_src, decoded in place")
    else:
        error("overworld: owmap must be a second label on ow_src (and not a buffer in wyrmhold.asm)")
    callers = [f for f in ("wyrmhold.asm", "player.asm", "town.asm", "castle.asm", "shrine.asm",
                           "entity.asm", "combat.asm", "world.asm", "ui.asm")
               if re.search(r"\bJSR\s+decode_world\b", source(f))]
    if (callers == ["wyrmhold.asm"] and len(re.findall(r"\bJSR\s+decode_world\b", main)) == 1
            and re.search(r"\bJSR\s+decode_world\b[\s\S]{0,300}?\bJSR\s+title_screen\b", main)):
        passed("overworld: decoded once, at start-up before the title (a second in-place decode would corrupt it)")
    else:
        error(f"overworld: decode_world must be called once, at start-up before the title (callers: {callers})")
    if "$" in "".join(map_rows(world, "ow_src", CONSTANTS["OWH"])):
        error("overworld: has a chest ($); settile would change owmap, which is never re-decoded")
    else:
        passed("overworld: no chests, so owmap never changes in play")


def validate_idle_and_views() -> None:
    """Phase 4 step 1b: ambient idle motion; front/back/side views for monsters and people."""
    inc = source("assets.inc")
    pats = {k: int(v) for k, v in re.findall(r"(?m)^(SP_[A-Z0-9_]+)\s*=\s*(\d+)", inc)}
    entity = source("entity.asm")
    sprites = source("sprites.asm")
    main = source("wyrmhold.asm")
    kinds = [i for line in label_block(entity, "mtype_spr") for i in byte_items(line)]
    kinds = [k for k in kinds if k != "SP_DRAGON_TL"]
    kinds += sorted({i for line in label_block(sprites, "folk_start_pat") for i in byte_items(line)})
    bad = [k for k in kinds if pats.get(k + "_U") != pats.get(k, -9) + 1 or pats.get(k + "_S") != pats.get(k, -9) + 2]
    if bad:
        error(f"views: need NAME, NAME_U, NAME_S in order for {bad}")
    else:
        passed(f"views: {len(kinds)} monster/people kinds have front, back and side views in order")
    checks = [
        (main, r"(?m)^@input:\s*\n\s*JSR\s+getkey\s*\n\s*BNE\s+@key\s*\n(?:.*\n){0,2}?\s*JSR\s+idle_tick\b", "the game loop stirs the world while waiting for a key"),
        (sprites, r"(?m)^idle_tick:[\s\S]*?\bJSR\s+frame_wait\b[\s\S]*?\bJSR\s+folk_act\b[\s\S]*?\bJMP\s+render_view\b",
         "townsfolk wander on a timer (gliding)"),
        (sprites, r"(?m)^idle_tick:[\s\S]*?\bEOR\s+#\$01\s*\n\s*STA\s+anim_ph\b", "idle bob phase"),
        (sprites, r"(?m)^sprites_update:[\s\S]*?\bJSR\s+mon_face\b", "monsters look at the hero"),
        (sprites, r"(?m)^folk_act:[\s\S]*?\bfolk_dirface\b", "people face the way they walk"),
    ]
    for text, pattern, what in checks:
        if re.search(pattern, text):
            passed(f"idle: {what}")
        else:
            error(f"idle: missing - {what}")
    if re.search(r"\bturn_phase\b", sprites):
        error("idle: sprites.asm still animates by turn_phase (use anim_ph)")
    else:
        passed("idle: sprite frames follow the idle phase, not the turn count")


def validate_motion_step2() -> None:
    """Phase 4 step 2: flowing water, fades, time of day, shake."""
    gfx = source("gfx.asm")
    scroll = source("scroll.asm")
    sprites = source("sprites.asm")
    combat = source("combat.asm")
    main = source("wyrmhold.asm")
    tiles = source("art/tiles.txt")
    inc = source("assets.inc")
    checks = [
        (tiles, r"(?m)^flow\s+WATER\s*$", "the water tile flows"),
        (inc, r"(?m)^GS_ANIM_OFF\s*=", "the packer writes the animation block"),
        (sprites, r"(?m)^idle_tick:[\s\S]*?\bJSR\s+anim_tick\b", "the idle loop animates the water"),
        (main, r"\bJSR\s+gfx_load\s*\n\s*JSR\s+pal_save\b", "the loaded palette is kept before anything changes it"),
        (scroll, r"(?m)^render_view:[\s\S]{0,200}?\bCMP\s+cam_loc\b[\s\S]{0,90}?\bJSR\s+fade_out\b", "a change of place fades out first"),
        (scroll, r"(?m)^view_snap:[\s\S]*?\bJMP\s+fade_in\b[\s\S]*?\bJSR\s+pal_tint\b", "then fades in; otherwise follows the time of day"),
        (combat, r"\bJSR\s+fx_shake\s*;\s*a critical", "critical hits shake the map"),
        (combat, r"\bCMP\s+#M_TROLL\s*\n\s*BNE\s+@noshake\s*\n\s*JSR\s+fx_shake\b", "troll blows shake the map"),
        (combat, r"(?m)^dragon_fire_player:[\s\S]*?\bJSR\s+fx_shake\b", "dragon fire shakes the map"),
        (source("ending.asm"), r"(?m)^victory:[\s\S]{0,400}?\bSTZ\s+turn_phase\b", "the victory screen is in full daylight"),
        (source("ending.asm"), r"(?m)^defeat:[\s\S]*?\bJSR\s+pal_apply\b", "the defeat screen drains to red"),
    ]
    for text, pattern, what in checks:
        if re.search(pattern, text):
            passed(f"motion: {what}")
        else:
            error(f"motion: missing - {what}")
    # the UI entries must never be scaled: pal_apply covers entries 1-13 only
    if re.search(r"(?m)^pal_apply:[\s\S]{0,60}?LDX\s+#3\b[\s\S]*?CPX\s+#14\*3\b", gfx):
        passed("palette: fades and night leave entries 0, 14 and 15 (UI) alone")
    else:
        error("palette: pal_apply must scale entries 1-13 only")
    rows = re.search(r"(?m)^tod_tint:\s*\n((?:\s*\.BYTE.*\n){8})", gfx)
    if rows and all(0 < int(v) <= 8 for line in rows.group(1).splitlines()
                    for v in byte_items(line)):
        passed("palette: 8 time-of-day rows, scales 1-8 (never black)")
    else:
        error("palette: tod_tint needs 8 rows of 3 scales in 1-8")


def validate_sound_driver() -> None:
    """Phase 5 step 1: frame-ticked driver, effects as data, 2 MHz notes, joystick."""
    sound = source("sound.asm")
    sprites = source("sprites.asm")
    ui = source("ui.asm")
    main = source("wyrmhold.asm")
    m = re.search(r"(?m)^PSG_CLOCK\s*=\s*(\d+)", sound)
    clock = int(m.group(1)) if m else 0
    names = ["C", "Cs", "D", "Ds", "E", "F", "Fs", "G", "Gs", "A", "As", "B"]
    want = [round(clock / (16 * 440 * 2 ** (((o + 1) * 12 + i - 69) / 12)))
            for o in range(2, 7) for i in range(12)] if clock else []
    lo = [int(v.lstrip("<")) for line in label_block(sound, "note_lo") for v in byte_items(line)]
    hi = [int(v.lstrip(">")) for line in label_block(sound, "note_hi") for v in byte_items(line)]
    if clock and lo == want and hi == want:
        passed(f"sound: 60 note periods C2-B6 match PSG_CLOCK {clock} Hz (A4 = {want[33]})")
    else:
        error("sound: note_lo/note_hi don't match PSG_CLOCK (regenerate them)")
    consts = dict(re.findall(r"(?m)^([A-G]s?[2-6])\s*=\s*(\d+)", sound))
    if all(consts.get(f"{n}{o}") == str((o - 2) * 12 + i + 1) for o in range(2, 7) for i, n in enumerate(names)):
        passed("sound: note names C2-B6 number 1-60")
    else:
        error("sound: note name constants don't match the table")
    ids = re.findall(r"(?m)^SFX_([A-Z_]+)\s*=\s*(\d+)", sound)
    tab = [i for line in label_block(sound, "sfx_tab") for i in word_items(line)]
    bad = [n for n, v in ids if int(v) >= len(tab) or tab[int(v)] != "sx_" + n.lower()]
    if ids and not bad:
        passed(f"sound: {len(ids)} effects, each SFX_ id points at its script")
    else:
        error(f"sound: sfx_tab out of step with SFX_ ids: {bad}")
    missing = [n for n, _ in ids if not re.search(rf"(?m)^sfx_{n.lower()}:\s*\n(?:.*\n){{0,2}}?\s*LDA\s+#SFX_{n}\b", sound)]
    if missing:
        error(f"sound: sfx_ entry points missing for {missing}")
    else:
        passed("sound: every effect has its sfx_ entry point")
    checks = [
        (sprites, r"(?m)^frame_wait:\s*\n\s*JSR\s+snd_tick\b", "the driver ticks once per frame (frame_wait)"),
        (ui, r"(?m)^getkey_block:[\s\S]{0,160}?\bJSR\s+frame_wait\b", "waiting for a key keeps the sound going"),
        (main, r"(?m)^title_screen:[\s\S]*?@spin:\s*\n\s*JSR\s+ttl_frame\b", "the title music runs on frames (ttl_frame)"),
        (source("title.asm"), r"(?m)^ttl_frame:\s*\n\s*JSR\s+frame_wait\b", "ttl_frame waits a frame (the sound driver ticks)"),
        (main, r"\bBNE\s+@key\s*\n\s*JSR\s+joy_key\s*(;.*)?\n\s*BNE\s+@key\b", "joystick 1 drives the game loop"),
        (sound, r"(?m)^snd_stop:[\s\S]{0,400}?%00111111", "silence keeps mixer bits 6-7 at 0 (joystick inputs)"),
    ]
    for text, pattern, what in checks:
        if re.search(pattern, text):
            passed(f"sound: {what}")
        else:
            error(f"sound: missing - {what}")
    if re.search(r"\b(busywait|tone_on|music_tick)\b", "".join(source(f) for f in (
            "sound.asm", "wyrmhold.asm", "player.asm", "combat.asm", "town.asm", "entity.asm", "ui.asm"))):
        error("sound: busy-wait sound code is still referenced")
    else:
        passed("sound: no busy-wait sounds left (nothing blocks for a sound)")


def validate_music() -> None:
    """Phase 5 step 2: region songs and jingles from art/music.txt."""
    sound = source("sound.asm")
    main = source("wyrmhold.asm")
    inc = source("assets.inc")
    scroll = source("scroll.asm")
    songs = re.findall(r"(?m)^MU_([A-Z0-9_]+)\s*=", inc)
    jingles = re.findall(r"(?m)^JG_([A-Z0-9_]+)\s*=", inc)
    want_s = ["OVERWORLD", "TOWN", "DUNGEON", "CASTLE", "SHRINE", "BOSS"]
    want_j = ["QUEST", "ITEM", "LEVEL", "REST", "WIN", "DEATH"]
    if all(n in songs for n in want_s) and all(n in jingles for n in want_j):
        passed(f"music: {len(songs)} region songs and {len(jingles)} jingles packed")
    else:
        error("music: assets.inc lacks a region song or jingle (art/music.txt)")
    missing = [n for n in want_j if not re.search(rf"(?m)^jg_{n.lower()}:", sound)]
    if missing:
        error(f"music: no jg_ entry for {missing}")
    else:
        passed("music: every jingle has its jg_ entry point")
    m = re.search(r"(?m)^loc_song:\s*\n\s*\.BYTE\s+(.+)", sound)
    if m and [x.strip() for x in m.group(1).split(";")[0].split(",")] == \
            ["MU_OVERWORLD", "MU_TOWN", "MU_DUNGEON", "MU_CASTLE", "MU_SHRINE", "MU_DUNGEON"]:
        passed("music: each place has its song (loc_song in LOC_* order)")
    else:
        error("music: loc_song is not MU_OVERWORLD, MU_TOWN, MU_DUNGEON, MU_CASTLE, MU_SHRINE, MU_DUNGEON")
    used = "".join(source(f) for f in ("player.asm", "combat.asm", "castle.asm", "shrine.asm", "town.asm", "wyrmhold.asm", "ending.asm"))
    checks = [
        (scroll, r"(?m)^render_view:[\s\S]{0,500}?\bJSR\s+mus_region\b", "render_view picks the region's song"),
        (main, r"\bJSR\s+gfx_load\b[\s\S]{0,200}?\bJSR\s+mus_init\b", "the jingles are copied in after gfx_load"),
        (sound, r'(?m)^\s*\.INCLUDE\s+"title_song\.inc"', "the title song comes from art/music.txt (title_song.inc)"),
        (source("title_song.inc"), r"(?m)^song_title:\s*\n\s*\.BYTE\b", "title_song.inc holds song_title"),
        (sound, r"\bCMP\s+#\$FE\b[\s\S]{0,40}?\bJMP\s+mu_end\b", "a jingle's end ($FE) brings the song back"),
        (sound, r"(?m)^snd_stop:\s*\n\s*STZ\s+mu_jing\b", "silence forgets the jingle"),
        (used, r"\bJSR\s+jg_win\b", "victory plays the victory jingle"),
        (used, r"\bJSR\s+jg_death\b", "defeat plays the death jingle"),
        (used, r"\bJSR\s+jg_level\b", "a level up plays its jingle"),
        (used, r"\bJSR\s+jg_quest\b", "the king's commission plays the quest jingle"),
        (used, r"\bJSR\s+jg_rest\b", "healing at a shop plays the rest jingle"),
    ]
    for text, pattern, what in checks:
        if re.search(pattern, text):
            passed(f"music: {what}")
        else:
            error(f"music: missing - {what}")
    if re.search(r"\bsfx_(levelup|win|lose)\b", used + sound):
        error("music: the old level-up / win / lose effects are still used")
    else:
        passed("music: level-up, victory and defeat are jingles, not effects")


def validate_title_scene() -> None:
    """Phase 6 step 1: the title is drawn with the game's art."""
    main = source("wyrmhold.asm")
    title = source("title.asm")
    inc = source("assets.inc")
    logo = [f"LOGO_{c}" for c in "WYRMHOLD"]
    nums = [re.search(rf"(?m)^SP_{n}\s*=\s*(\d+)", inc) for n in logo]
    if all(nums) and [int(m.group(1)) for m in nums] == list(range(int(nums[0].group(1)), int(nums[0].group(1)) + 8)):
        passed("title: logo letters W Y R M H O L D are consecutive sprite patterns")
    else:
        error("title: art/sprites.txt needs LOGO_W .. LOGO_D in that order")
    checks = [
        (main, r"\bJSR\s+gfx_load\b[\s\S]{0,500}?\bJSR\s+title_screen\b", "the art loads before the title"),
        (main, r"\bJSR\s+spr_init\b[\s\S]{0,400}?\bJSR\s+title_screen\b", "sprites are on for the title"),
        (main, r"(?m)^title_screen:\s*\n\s*JSR\s+ttl_scene\b", "the title draws its scene first"),
        (main, r"(?m)^title_screen:[\s\S]{0,400}?\bJSR\s+pal_look\b", "the title fades in"),
        (main, r"\bJSR\s+rng_mix_timing\b[\s\S]{0,200}?\bSTA\s+mus_cur\b[\s\S]{0,80}?\bJSR\s+spr_init\b"
               r"[\s\S]{0,40}?\bJSR\s+cls_vram\b[\s\S]{0,40}?\bJMP\s+pal_full\b",
         "leaving the title: song forgotten, logo and dragon gone, screen blank, colors back"),
        (title, r"(?m)^ttl_scene:\s*\n\s*LDA\s+#0\s*(;.*)?\n\s*JSR\s+pal_look\b", "the scene is drawn with the map colors black"),
        (title, r"(?m)^SPF_TTL\s*=\s*\$09\b", "logo and dragon are double size"),
        (title, r"\bJSR\s+anim_tick\b", "the water flows on the title"),
    ]
    for text, pattern, what in checks:
        if re.search(pattern, text):
            passed(f"title: {what}")
        else:
            error(f"title: missing - {what}")
    if re.search(r"\b(chargen_init|draw_title_scene|putcell|fillrow_vram)\b", "".join(
            source(f) for f in ("wyrmhold.asm", "video.asm", "title.asm"))):
        error("title: the old text-mode title code is still referenced")
    else:
        passed("title: the old text-mode title (tiles.asm glyphs, block letters) is gone")


def validate_dialog() -> None:
    """Phase 6 step 2: speakers talk in a window with their portrait."""
    castle = source("castle.asm")
    town = source("town.asm")
    ui = source("ui.asm")
    inc = source("assets.inc")
    for who in ("KING", "FOLK"):
        q = [re.search(rf"(?m)^SP_PORT_{who}_{p}\s*=\s*(\d+)", inc) for p in ("TL", "TR", "BL", "BR")]
        if all(q) and [int(m.group(1)) for m in q] == list(range(int(q[0].group(1)), int(q[0].group(1)) + 4)):
            passed(f"dialog: portrait {who} has its four quarters")
        else:
            error(f"dialog: art/sprites.txt needs sprite32 PORT_{who}")
    lines = re.findall(r"\bDIALOG\s+DLG_KING,\s*(\w+),\s*(\w+)", castle)
    if len(lines) == 8:
        passed("dialog: all eight of King Aldren's speeches (two finales, two crowned) are dialog windows")
    else:
        error(f"dialog: expected 8 DIALOG DLG_KING in castle.asm, found {len(lines)}")
    if re.search(r"\bPRINTMSG_MSG\s+c_(commission|reminder|unlock|open|finale)", castle):
        error("dialog: a king's speech is still a plain message")
    else:
        passed("dialog: no king's speech left as a plain message")
    # every dialog line fits the box: words from column 4, at most 75 characters
    strings = dict(re.findall(r'(?m)^(\w+):\s*\n\s*\.BYTE\s+"([^"]*)",0', castle + town))
    names = [n for pair in lines for n in pair if n != "0"]
    rumors = [n for t in ("town_rumors", "town_rumors2") for line in label_block(town, t) for n in word_items(line)]
    long = []
    for n in names + rumors:
        text = strings.get(n, "")
        k = text.find(": ")
        words = text[k + 2:] if 0 <= k < 24 else text
        if not text or len(words) > 75:
            long.append(n)
    if long:
        error(f"dialog: lines missing or too long for the box (75): {long}")
    else:
        passed(f"dialog: {len(names) + len(rumors)} dialog lines fit the box")
    checks = [
        (town, r"(?m)^town_talk:[\s\S]*?\bLDA\s+#<DLG_FOLK\b[\s\S]*?\bJMP\s+dialog\b", "townsfolk talk in a window"),
        (ui, r"(?m)^dialog:[\s\S]*?\bJSR\s+drainkeys\b\s*(;.*)?\n\s*JSR\s+getkey_block\b", "the window waits for a fresh key"),
        (ui, r"(?m)^dialog:[\s\S]*?\bJSR\s+sprites_update\b[\s\S]{0,60}?\bJSR\s+draw_panel\b[\s\S]{0,40}?\bJMP\s+msg_redraw\b",
         "closing brings back the sprites, the HUD and the log"),
        (ui, r"(?m)^dlg_spr:\s*(;.*)?\n\s*\.BYTE\s+0\*8,\s*1\*8,\s*3\*8,\s*4\*8\b", "the portrait never takes the hero's sprite (2)"),
    ]
    for text, pattern, what in checks:
        if re.search(pattern, text):
            passed(f"dialog: {what}")
        else:
            error(f"dialog: missing - {what}")


def sprite32_pixels(name: str) -> set[int]:
    """The palette indices one sprite32 picture in art/sprites.txt uses."""
    lines = (ROOT / "art" / "sprites.txt").read_text(encoding="ascii").splitlines()
    for i, line in enumerate(lines):
        if re.match(rf"sprite32\s+{name}\s*$", line):
            return {int(c, 16) for row in lines[i + 1:i + 33] for c in row.strip() if c != "."}
    return set()


def validate_speakers() -> None:
    """Next Plan step 5b: more speakers from the two portraits (sprite color offsets)."""
    ui = (ROOT / "ui.asm").read_text(encoding="ascii")
    main = (ROOT / "wyrmhold.asm").read_text(encoding="ascii")
    town = (ROOT / "town.asm").read_text(encoding="ascii")
    macro = (ROOT / "macro.asm").read_text(encoding="ascii")
    high = (ROOT / "high.asm").read_text(encoding="ascii")
    every = {n: (ROOT / n).read_text(encoding="ascii") for n in
             ("ui.asm", "town.asm", "shrine.asm", "barrow.asm", "castle.asm")}
    # each speaker: a portrait, and an offset that never turns a pixel into 0
    speakers = re.findall(r"(?m)^(DLG_\w+)\s*=\s*SP_PORT_(KING|FOLK)_TL\b(?:\s*\+\s*\$([0-9A-Fa-f])000)?", ui)
    if len(speakers) < 5:
        error(f"speakers: expected at least 5 DLG_* speakers in ui.asm, found {len(speakers)}")
    for name, port, off in speakers:
        off = int(off or "0", 16)
        pixels = sprite32_pixels(f"PORT_{port}")
        bad = sorted(c for c in pixels if (c + off) & 15 == 0)
        if not pixels:
            error(f"speakers: {name}: no sprite32 PORT_{port} in art/sprites.txt")
        elif bad:
            error(f"speakers: {name}: offset {off} turns color(s) {bad} into 0 (transparent?)")
        else:
            passed(f"speakers: {name} (PORT_{port} +{off}) keeps every pixel off color 0")
    # the window draws in the speaker's colors
    checks = [
        (ui, r"(?m)^dlg_portrait:[\s\S]*?\bLDA\s+dlg_tint\b\s*(;.*)?\n\s*ORA\s+#SPF_TTL\b\s*\n\s*STA\s+ttl_fl\b[\s\S]*?\bJSR\s+ttl_putf\b",
         "the portrait is drawn with the speaker's color offset"),
        (macro, r"\.MACRO\s+DIALOG[\s\S]*?LDA\s+#<\(who\)[\s\S]*?STA\s+dlg_who[\s\S]*?LDA\s+#>\(who\)[\s\S]*?STA\s+dlg_tint",
         "DIALOG sets both the portrait and its colors"),
        (town, r"(?m)^town_talk:[\s\S]*?\bLDA\s+town_tint,Y\b\s*(;.*)?\n\s*STA\s+dlg_tint\b", "each town's folk have their own colors"),
        (town, r"(?m)^town_tint:.*\n\s*\.BYTE\s+>DLG_FOLK,\s*>DLG_VALE\b", "Eastmere and Valehaven folk tints"),
        (main, r"\bJSR\s+full_redraw\b\s*(;.*)?\n\s*JSR\s+dlg_pending\b[\s\S]*?@use_redraw:\s*\n\s*JSR\s+full_redraw\b\s*(;.*)?\n\s*JSR\s+dlg_pending\b",
         "both turn ends show a pending speech after the redraw"),
        (main, r"(?m)^dlg_tint:.*\n\s*\.BYTE\s+0\b[\s\S]*?^dlg_pend:.*\n\s*\.BYTE\s+0\b", "dlg_tint and dlg_pend exist"),
        (ui, r"(?m)^dlg_pending:\s*\n\s*LDX\s+dlg_pend\b\s*\n\s*BEQ\s+@none\b\s*\n\s*STZ\s+dlg_pend\b", "a pending speech plays once"),
    ]
    for text, pattern, what in checks:
        if re.search(pattern, text):
            passed(f"speakers: {what}")
        else:
            error(f"speakers: missing - {what}")
    if main.find("dlg_pend:") > main.find("did_move:") > 0:
        passed("speakers: dlg_tint/dlg_pend sit after did_move (not saved)")
    else:
        error("speakers: dlg_pend must sit after did_move, outside the save block")
    # the speech table: one row per SPK_*, every line present, fits the box, below $A000
    count = re.search(r"(?m)^SPK_COUNT\s*=\s*(\d+)", ui)
    ids = re.findall(r"(?m)^(SPK_\w+)\s*=\s*(\d+)", ui)
    ids = [(n, int(v)) for n, v in ids if n != "SPK_COUNT"]
    rows = {}
    for tab in ("spk_who", "spk_tint", "spk_l1", "spk_l2"):
        m = re.search(rf"(?m)^{tab}:.*\n\s*\.(?:BYTE|WORD)\s+([^;\n]+)", ui)
        rows[tab] = [x.strip() for x in m.group(1).split(",")] if m else []
    n = int(count.group(1)) if count else -1
    if sorted(v for _, v in ids) == list(range(1, n + 1)) and all(len(r) == n for r in rows.values()):
        passed(f"speakers: {n} speeches, one table row each")
    else:
        error(f"speakers: SPK_* ids {ids} / tables {rows} do not match SPK_COUNT {n}")
    for who, tint in zip(rows["spk_who"], rows["spk_tint"]):
        if who[1:] != tint[1:] or not who.startswith("<") or not tint.startswith(">"):
            error(f"speakers: spk_who {who} and spk_tint {tint} name different speakers")
    strings = {}
    for text in every.values():
        strings.update(re.findall(r'(?m)^(\w+):\s*\n\s*\.BYTE\s+"([^"]*)",0', text))
    long = []
    for lab in rows["spk_l1"] + rows["spk_l2"]:
        if lab == "0":
            continue
        text = strings.get(lab)
        k = (text or "").find(": ")
        words = text[k + 2:] if text and 0 <= k < 24 else text
        if text is None or re.search(rf"(?m)^{lab}:", high) or len(words) > 75:
            long.append(lab)
    if long:
        error(f"speakers: speech lines missing, too long (75) or in high.asm: {long}")
    else:
        passed("speakers: every speech line is below $A000 and fits the box")
    for name, value in ids:
        users = [f for f, t in every.items() if re.search(rf"\bLDA\s+#{name}\b[^\n]*\n\s*STA\s+dlg_pend\b", t)]
        if users:
            passed(f"speakers: {name} is raised ({', '.join(users)})")
        else:
            error(f"speakers: nothing raises {name}")


def validate_sound_option() -> None:
    """Alongside items: M cycles music+effects / effects only / off."""
    snd = (ROOT / "sound.asm").read_text(encoding="ascii")
    main = source("wyrmhold.asm")
    ui = (ROOT / "ui.asm").read_text(encoding="ascii")
    checks = [
        (snd, r"(?m)^mu_out:[\s\S]*?\bJSR\s+mu_loud\b[^\n]*\n\s*TXA\s*\n\s*CLC\s*\n\s*ADC\s+#8\s*\n\s*JSR\s+psgwr\b",
         "music volumes pass through mu_loud"),
        (snd, r"(?m)^mu_loud:\s*\n\s*LDY\s+#0\s*\n\s*LDA\s+snd_mode\s*\n\s*BEQ\s+@on\s*\n\s*CMP\s+#SND_FX\s*\n\s*BNE\s+@r\s*\n\s*LDA\s+mu_jing\s*\n\s*BEQ\s+@r\s*\n@on:\s*\n\s*LDY\s+mu_snd,X",
         "mu_loud: the song in SND_ALL, jingles in SND_FX too"),
        (snd, r"\bAND\s+#\$0F\s*\n\s*TAY\s*\n\s*LDA\s+snd_mode\b[^\n]*\n\s*CMP\s+#SND_OFF\s*\n\s*BCC\s+@loud\s*\n\s*LDY\s+#0\s*\n@loud:\s*\n\s*PLA\s*\n\s*JSR\s+psgwr",
         "effect volumes are silenced in SND_OFF"),
        (snd, r"(?m)^SND_ALL\s*=\s*0\s*\n\s*SND_FX\s*=\s*1\s*\n\s*SND_OFF\s*=\s*2\b", "three sound modes"),
        (snd, r"(?m)^snd_toggle:[\s\S]*?\bJSR\s+mu_out\b[\s\S]*?CMP\s+#SND_OFF[\s\S]*?\bJSR\s+psgwr\b[\s\S]*?RTS",
         "switching re-sends the sounding notes and quiets an effect"),
        (main, r"CMP\s+#'m'\s*\n\s*BNE\s+:\+\s*\n\s*JMP\s+@sound\b[\s\S]*?CMP\s+#'M'\s*\n\s*BNE\s+:\+\s*\n\s*JMP\s+@sound\b",
         "M and m change the sound"),
        (main, r"@sound:\s*\n\s*JSR\s+snd_toggle\b[\s\S]*?m_snd_all[\s\S]*?m_snd_fx[\s\S]*?m_snd_off\s*\n\s*JMP\s+@loop",
         "each mode is named in the log; no turn passes"),
        (ui, r'(?m)^help_move:\s*\n\s*\.BYTE\s+"[^"]*M:sound', "the field guide lists M:sound"),
    ]
    for text, pattern, what in checks:
        if re.search(pattern, text):
            passed(f"sound option: {what}")
        else:
            error(f"sound option: missing - {what}")
    # every volume write in the driver is gated or a zero
    for m in re.finditer(r"ADC\s+#8\s*\n((?:\s*\S[^\n]*\n){1,4}?)\s*JSR\s+psgwr", snd):
        body = m.group(1)
        if not re.search(r"LDY\s+#0\b|JSR\s+mu_loud|PHA", body):
            error(f"sound option: an ungated PSG volume write: {body.strip()!r}")
    if main.find("snd_mode") >= 0 and not re.search(r"(?m)^snd_mode:", main[main.find("px:"):main.find("did_move:")]):
        passed("sound option: snd_mode is not part of the save block")
    else:
        error("sound option: snd_mode must stay out of the save block")


def validate_gentle() -> None:
    """Gentle quest (title E): softer blows, faster mending, more gold."""
    defines = (ROOT / "defines.asm").read_text(encoding="ascii")
    combat = (ROOT / "combat.asm").read_text(encoding="ascii")
    save = (ROOT / "save.asm").read_text(encoding="ascii")
    title = (ROOT / "title.asm").read_text(encoding="ascii")
    main = (ROOT / "wyrmhold.asm").read_text(encoding="ascii")
    bits = {n: int(v, 16) for n, v in re.findall(r"(?m)^(DISC_\w+)\s*=\s*\$([0-9A-Fa-f]+)", defines)}
    gentle = bits.get("DISC_GENTLE")
    others = [v for n, v in bits.items() if n != "DISC_GENTLE"]
    if gentle == 0x80 and all(v & 0x80 == 0 for v in others):
        passed("gentle: DISC_GENTLE is bit 7 of discovery_flags, used by nothing else")
    else:
        error(f"gentle: DISC_GENTLE must be $80 and unshared, flags {bits}")
    checks = [
        (combat, r"(?m)^easy_half:\s*\n\s*BIT\s+discovery_flags\s*\n\s*BPL\s+@r\s*\n\s*LSR\s+A\s*\n\s*ADC\s+#0\b",
         "easy_half halves a blow, rounding up"),
        (combat, r"(?m)^monster_attacks_player:[\s\S]*?@apply:\s*\n\s*JSR\s+easy_half\b[^\n]*\n\s*STA\s+tmp0",
         "monsters' blows pass through easy_half"),
        (combat, r"(?m)^dragon_fire_player:[\s\S]*?ADC\s+#5\b[^\n]*\n\s*JSR\s+easy_half\b[^\n]*\n\s*STA\s+tmp0",
         "dragon fire passes through easy_half"),
        (combat, r"(?m)^@regen:[\s\S]*?BIT\s+discovery_flags\b[^\n]*\n\s*BPL\s+:\+\s*\n\s*INC\s+A\s*\n:\s*\n\s*CMP\s+#REGEN_TURNS",
         "wounds mend twice as fast"),
        (combat, r"JSR\s+rng_mod\b[^\n]*\n\s*BIT\s+discovery_flags\b[^\n]*\n\s*BPL\s+@gonce\s*\n\s*JSR\s+gold_add\s*\n@gonce:\s*\n\s*JSR\s+gold_add",
         "monsters drop twice the gold"),
        (combat, r"(?m)^gold_add:\s*\n\s*PHA\s*\n\s*CLC\s*\n\s*ADC\s+pgold\s*\n\s*STA\s+pgold\s*\n\s*BCC\s+@r\s*\n\s*INC\s+pgold\+1\s*\n@r:\s*\n\s*PLA",
         "gold_add carries into the high byte and keeps A"),
        (save, r"@new:\s*\n\s*LDA\s+keych\b[^\n]*\n\s*ORA\s+#\$20\b[^\n]*\n\s*CMP\s+#'e'\s*\n\s*BNE\s+@normal\s*\n\s*JSR\s+new_game\s*\n"
               r"\s*LDA\s+discovery_flags\s*\n\s*ORA\s+#DISC_GENTLE\s*\n\s*STA\s+discovery_flags\s*\n\s*PRINTMSG_MSG\s+m_gentle",
         "E on the title starts a gentle quest (after new_game clears the flags)"),
    ]
    for text, pattern, what in checks:
        if re.search(pattern, text):
            passed(f"gentle: {what}")
        else:
            error(f"gentle: missing - {what}")
    # the title's prompt lines stay clear of the version at column 64
    for lab, pat in (("ttl_prompt", r"LDX\s+#(\d+)[^\n]*\n\s*LDY\s+#21\s*\n\s*JSR\s+locate\s*\n\s*LDA\s+#C_PANEL"),
                     ("ttl_cont", r"LDX\s+#(\d+)[^\n]*\n\s*LDY\s+#21\s*\n\s*JSR\s+locate\s*\n\s*PRINTMSG\s+ttl_cont")):
        s = re.search(rf'(?m)^{lab}:\s*\n\s*\.BYTE\s+"([^"]*)",0', main)
        x = re.search(pat, title)
        if s and x and "E:" in s.group(1) and int(x.group(1)) + len(s.group(1)) <= 63:
            passed(f"gentle: {lab} offers E and ends by column {int(x.group(1)) + len(s.group(1))}")
        else:
            error(f"gentle: {lab} must offer E and end before the version (column 64)")
    k = re.search(r'(?m)^ttl_keys2:\s*\n\s*\.BYTE\s+"([^"]*)",0', main)
    x = re.search(r"LDX\s+#(\d+)[^\n]*\n\s*LDY\s+#23\s*\n\s*JSR\s+locate\s*\n\s*PRINTMSG\s+ttl_keys2", title)
    if k and x and int(x.group(1)) + len(k.group(1)) <= 79:
        passed("gentle: the title's key line fits (never column 79 of the bottom row)")
    else:
        error("gentle: ttl_keys2 runs into column 79 of the bottom row")


def validate_quest_notes() -> None:
    """Field guide quest notes: "Found: ..." and the gentle-quest mark."""
    ui = (ROOT / "ui.asm").read_text(encoding="ascii")
    s = dict(re.findall(r'(?m)^(\w+):\s*\n\s*\.BYTE\s+"([^"]*)",0', ui))
    names = re.search(r"(?m)^hn_lo:\s*\n\s*\.BYTE\s+([^\n;]+)", ui)
    names = [n.strip().lstrip("<") for n in names.group(1).split(",")] if names else []
    if names and all(n in s for n in names):
        longest = len(s["help_found"]) + sum(len(s[n]) for n in names) + len(s["help_comma"]) * (len(names) - 1)
        x0, x1 = (int(re.search(rf"(?m)^{k}\s*=\s*(\d+)", ui).group(1)) for k in ("HELP_X0", "HELP_X1"))
        room = (x1 - 2) - (x0 + 3)      # the text column to two inside the right edge
        if longest <= room:
            passed(f"quest notes: the fullest Found line ({longest}) fits the field guide ({room})")
        else:
            error(f"quest notes: the fullest Found line is {longest} letters, the guide has {room}")
    else:
        error("quest notes: hn_lo names missing")
    checks = [
        (r"PRINTMSG\s+help_objective[\s\S]{0,160}?JSR\s+prmsg\s*\n\s*JSR\s+help_found_line\b", "the guide shows the notes under the objective"),
        (r"(?m)^help_found_line:[\s\S]*?LDY\s+#HELP_Y0\+15\b", "the notes take row +15 (the shop tip moved to +12)"),
        (r"PRINTMSG\s+help_status\s*\n\s*LDX\s+#HELP_TX\s*\n\s*LDY\s+#HELP_Y0\+12\s*\n\s*JSR\s+locate\s*\n\s*PRINTMSG\s+help_shop", "the shop tip sits in the terrain section"),
        (r"(?m)^@key:\s*\n\s*LDA\s+queststate\b[^\n]*\n\s*CMP\s+#QUEST_HAVE_KEY\b", "the key is noted while carried"),
        (r"PRINTMSG\s+ttl_version\s*\n\s*BIT\s+discovery_flags\b[\s\S]{0,240}?PRINTMSG\s+help_gentle", "a gentle quest is marked in the guide"),
    ]
    for pattern, what in checks:
        if re.search(pattern, ui):
            passed(f"quest notes: {what}")
        else:
            error(f"quest notes: missing - {what}")


def validate_makefile() -> None:
    """SRCS lists every source file: the build's dependencies and `make pretty`."""
    mk = (ROOT / "Makefile").read_text(encoding="ascii")
    m = re.search(r"(?m)^SRCS\s*=\s*(.+?)\s*$", mk)
    listed = set(m.group(1).split()) if m else set()
    present = {p.name for p in ROOT.glob("*.asm")}
    included = set(re.findall(r'(?m)^\s*\.INCLUDE\s+"(\w+\.asm)"', source("wyrmhold.asm"))) | {"wyrmhold.asm"}
    if listed and listed == present and included <= listed:
        passed(f"Makefile: SRCS names all {len(listed)} source files")
    else:
        error(f"Makefile: SRCS {sorted(listed ^ present)} differ from the .asm files here"
              f"{'; not listed: ' + str(sorted(included - listed)) if included - listed else ''}")
    if re.search(r"(?m)^wyrmhold\.out:\s*\$\(SRCS\)", mk) and re.search(r"(?m)^\tfor f in \$\(SRCS\);", mk):
        passed("Makefile: the build and `make pretty` both use SRCS")
    else:
        error("Makefile: wyrmhold.out and pretty must both use $(SRCS)")


def validate_screens() -> None:
    """Phase 6 step 3: framed page 2, illustrated endings."""
    video = source("video.asm")
    town = source("town.asm")
    ui = source("ui.asm")
    main = source("wyrmhold.asm")
    end = source("ending.asm")
    inc = source("assets.inc")
    need = ["FR_TL", "FR_H", "FR_TR", "FR_V", "FR_BL", "FR_BR", "FR_ML", "FR_MR", "FILL"]
    missing = [n for n in need if not re.search(rf"(?m)^HG_{n}\s*=", inc)]
    if missing:
        error(f"screens: hud.txt lacks frame glyphs {missing}")
    else:
        passed("screens: the page 2 frame glyphs are packed")
    # the frame table: shop and help boxes, rules inside them
    m = re.search(r"(?m)^p2_frames:\s*\n((?:\s*\.BYTE.*\n){2})", video)
    if m and len(re.findall(r"\.BYTE", m.group(1))) == 2:
        passed("screens: p2_frames has the shop and field guide boxes")
    else:
        error("screens: p2_frames must hold two 8-byte boxes (shop, help)")
    vals = {k: int(v) for k, v in re.findall(r"(?m)^((?:SHOP|HELP)_[XY][01])\s*=\s*(\d+)", town + ui)}
    ok = all(k in vals for k in ("SHOP_X0", "SHOP_X1", "SHOP_Y0", "SHOP_Y1", "HELP_X0", "HELP_X1", "HELP_Y0", "HELP_Y1"))
    if ok and vals["SHOP_X1"] < 80 and vals["HELP_X1"] < 80 and vals["SHOP_Y1"] < 24 and vals["HELP_Y1"] < 24 \
            and vals["SHOP_Y0"] > 0 and vals["HELP_Y0"] > 0:
        passed("screens: both boxes sit inside page 2 with stipple around them")
    else:
        error("screens: shop/help box geometry out of range")
    checks = [
        (town, r"(?m)^shop_draw:\s*\n\s*LDX\s+#P2F_SHOP\s*\n\s*JSR\s+p2_box\b", "the shop draws its framed page"),
        (ui, r"(?m)^help_draw:[\s\S]{0,120}?\bLDX\s+#P2F_HELP\s*\n\s*JSR\s+p2_box\b", "the field guide draws its framed page"),
        (town, r"(?m)^shop_icon:\s*\n\s*\.BYTE\s+HG_HEART,\s*HG_BREAD,\s*HG_SWORD,\s*HG_SHIELD,\s*HG_POTION\b", "each ware has its icon"),
        (main, r"(?m)^game_over_common:[\s\S]*?\bSTA\s+numarg\s*\n\s*STY\s+numarg\+1\s*\n\s*JMP\s+defeat\b", "defeat keeps the cause in numarg"),
        (main, r'(?m)^\s*\.INCLUDE\s+"ending\.asm"', "the endings are assembled"),
        (end, r"(?m)^victory:\s*\n\s*JSR\s+jg_win\b[\s\S]{0,160}?\bSTA\s+mus_lock\b", "victory: fanfare first, the place's song kept away"),
        (end, r"(?m)^victory:[\s\S]*?\bJSR\s+render_view\b[\s\S]*?\bJSR\s+ttl_logo\b", "victory: the castle view, then the logo"),
        (end, r"(?m)^end_frame:\s*\n\s*JSR\s+frame_wait\b", "victory frames tick the sound"),
        (end, r"(?m)^end_frame:[\s\S]*?\bJMP\s+music_start\b", "the title theme follows the fanfare"),
        (end, r"(?m)^defeat:[\s\S]*?\bLDA\s+#SPF_FALLEN\b[\s\S]{0,60}?\bLDX\s+#SPN_HERO\b", "defeat: the hero lies fallen"),
        (end, r"(?m)^defeat:[\s\S]*?\bJMP\s+end_settle\b", "defeat waits out the fight's keys first"),
        (end, r"(?m)^end_settle:[\s\S]*?@eat:[\s\S]*?\bJSR\s+getkey\b[\s\S]*?\bJSR\s+drainkeys\s*\n\s*JMP\s+getkey_block\b",
         "the settle eats keys, drains, then waits for a fresh one"),
        (end, r"(?m)^END_SETTLE\s*=\s*(1[2-9]\d|[2-9]\d\d)\b", "endings ignore keys for at least 2 seconds"),
        (source("sound.asm"), r"(?m)^mus_region:\s*\n\s*LDA\s+mus_lock\b", "mus_region honours mus_lock"),
    ]
    for text, pattern, what in checks:
        if re.search(pattern, text):
            passed(f"screens: {what}")
        else:
            error(f"screens: missing - {what}")
    if re.search(r"(?m)^victory:", main):
        error("screens: the old text-mode victory is still in wyrmhold.asm")
    else:
        passed("screens: the old text-mode endings are gone")


def validate_save() -> None:
    """Next Plan step 1: one saved journey, outdoors only."""
    main = source("wyrmhold.asm")
    save = source("save.asm")
    title = source("title.asm")
    ui = source("ui.asm")
    checks = [
        (main, r'(?m)^\s*\.INCLUDE\s+"save\.asm"', "save.asm is assembled"),
        (main, r"\bJSR\s+decode_world\b[^\n]*\n\s*JSR\s+world_sum\b[^\n]*\n\s*JSR\s+save_read\b[^\n]*\n\s*JSR\s+title_screen\b[^\n]*\n\s*JSR\s+start_game\b",
         "start-up: decode, sum the world, read the save, title, then continue or begin"),
        (main, r"(?m)^px:[\s\S]*?^attack_flags:\s*\n\s*\.BYTE\s+0\s*\n^did_move:", "the state block px .. attack_flags ends at did_move"),
        (main, r"CMP\s+#'v'\s*\n\s*BNE\s+:\+\s*\n\s*JMP\s+@save\b[\s\S]{0,80}CMP\s+#'V'\s*\n\s*BNE\s+:\+\s*\n\s*JMP\s+@save\b", "V saves, either case"),
        (main, r"@save:\s*\n\s*JSR\s+save_game\b[^\n]*\n\s*JMP\s+@loop\b", "saving takes no turn"),
        (save, r"(?m)^SAVE_LEN\s*=\s*did_move\s*-\s*px\b", "SAVE_LEN covers the state block"),
        (save, r"(?m)^save_game:\s*\n\s*LDA\s+loc\s*\n\s*CMP\s+#LOC_WORLD\b", "saving is outdoors only"),
        (save, r"(?m)^save_read:[\s\S]*?CMP\s+ow_sum\b[\s\S]*?CMP\s+ow_sum\+1\b[\s\S]*?JSR\s+sv_check\b", "a save from another map or a damaged one is refused"),
        (save, r"(?m)^save_write:[\s\S]*?PEM_DELETE[\s\S]*?PEM_MAKE[\s\S]*?PEM_WRITESEQ[\s\S]*?PEM_CLOSE", "save_write deletes, makes, writes, closes"),
        (save, r"(?m)^PEM_DELETE\s*=\s*19\b[\s\S]*?^PEM_WRITESEQ\s*=\s*21\b[\s\S]*?^PEM_MAKE\s*=\s*22\b", "PEM numbers match pem215.asm"),
        (save, r"(?m)^start_game:[\s\S]*?JSR\s+save_apply\b[\s\S]*?JSR\s+spawn_overworld_monsters\b[\s\S]*?JMP\s+new_game\b", "continue applies the save and spawns monsters"),
        (title, r"LDA\s+sv_ok\s*\n\s*BEQ\s+@new[\s\S]*?PRINTMSG\s+ttl_cont\b", "the title offers Continue when a save exists"),
        (ui, r'(?m)^help_actions:\s*\n\s*\.BYTE\s+"[^"]*V: ?save[^"]*",0', "the field guide lists V: save"),
        (main, r'(?m)^ttl_keys2:\s*\n\s*\.BYTE\s+"[^"]*V: save[^"]*",0', "the title lists V: save"),
    ]
    for text, pattern, what in checks:
        if re.search(pattern, text):
            passed(f"save: {what}")
        else:
            error(f"save: missing - {what}")
    m = re.search(r'(?m)^ttl_cont:\s*\n\s*\.BYTE\s+"([^"]*)",0', main)
    x = re.search(r"LDX\s+#(\d+)[^\n]*\n\s*LDY\s+#21\s*\n\s*JSR\s+locate\s*\n\s*PRINTMSG\s+ttl_cont", title)
    if m and x and int(x.group(1)) + len(m.group(1)) <= 64:
        passed("save: the Continue prompt ends before the version label")
    else:
        error("save: ttl_cont overlaps the version label at column 64")


def validate_link_map() -> None:
    path = ROOT / "wyrmhold.map"
    if not path.exists():
        warn("wyrmhold.map absent; linked end-address check skipped")
        return
    text = path.read_text(encoding="ascii")
    match = re.search(r"(?m)^TEA\s+[0-9A-F]+\s+([0-9A-F]+)\s+[0-9A-F]+", text)
    if not match:
        error("wyrmhold.map: cannot find TEA segment end address")
        return
    top = int(match.group(1), 16)
    low = re.search(r"\btea_end\s+([0-9A-F]{6})", text)
    hend = re.search(r"\bhigh_end\s+([0-9A-F]{6})", text)
    if not low or not hend:
        # a map from before step 4: TEA's end is the program's end
        if top >= 0x9000:
            error(f"linked TEA end ${top:04X} exceeds target below $9000")
        else:
            passed(f"linked TEA end ${top:04X} is below $9000 (map predates high.asm)")
        return
    end, hi = int(low.group(1), 16), int(hend.group(1), 16)
    if end >= 0x9000:
        error(f"program end (tea_end) ${end:04X} exceeds target below $9000")
    else:
        passed(f"program end (tea_end) ${end:04X} is below $9000")
    if hi <= 0xB800 and top + 1 == hi:
        passed(f"high.asm data $A000-${hi - 1:04X}, below DOS/65 at $B800")
    else:
        error(f"high.asm ends at ${hi:04X} (TEA to ${top:04X}); it must stay below $B800")


def validate_high_segment() -> None:
    """Next Plan step 4: high.asm is assembled at $A000-$B7FF, plain RAM
    only while task 0 is active, so it may hold only data the game reads
    then: the interior map sources (map_decode, on entering a place) and
    text used solely through PRINTMSG_MSG (msg_print copies it into msgbuf)."""
    files = {p.name: p.read_text(encoding="utf-8") for p in ROOT.glob("*.asm")}
    alltext = "\n".join(files.values())
    high = files.get("high.asm", "")
    wyrm = files.get("wyrmhold.asm", "")
    maps = {"eastmere_src", "valehaven_src", "dung_src", "castle_src", "shrine_src"}
    if re.search(r'(?m)^tea_end:\s*$[\s\S]*?\.assert\s+tea_end\s*<=\s*\$A000,\s*error[\s\S]*?'
                 r'\.RES\s+\$A000\s*-\s*tea_end[\s\S]*?\.INCLUDE\s+"high\.asm"\s*\n\s*high_end:[\s\S]*?'
                 r'\.assert\s+high_end\s*<=\s*\$B800,\s*error[\s\S]*?\.END\s*$', wyrm):
        passed("high.asm: included last, padded to $A000, guarded below $B800")
    else:
        error("high.asm: wyrmhold.asm must end with the $A000 pad, the include and both guards")
    if "SEGMENT \"HIGH\"" in alltext or re.search(r"(?m)^\s*HIGH:", (ROOT / "dos65.cfg").read_text(encoding="ascii")):
        error("high.asm: no HIGH segment (ca65's .ORG counter is shared by all segments)")
    bad = [f"{code}" for code in re.findall(r"(?m)^[ 	]+([A-Za-z.]\w*)", high) if code.upper() != ".BYTE"]
    labels = re.findall(r"(?m)^(\w+):", high)
    for lab in labels:
        refs = [l.strip() for l in alltext.splitlines()
                if re.search(rf"\b{lab}\b", l) and not re.match(rf"\s*{lab}:", l)
                and not l.strip().startswith(";")]
        if lab in maps:
            ok = refs and all(re.match(rf"SETW16\s+srcp,\s*{lab}\b", r) for r in refs)
        else:
            ok = refs and all(re.match(rf"PRINTMSG_MSG\s+{lab}\b", r) for r in refs)
        if not ok:
            bad.append(f"{lab} is used as {refs[:2]}")
    if (re.search(r"(?m)^msg_print:\s*$[\s\S]{0,400}?\bLDA\s+\(strp\),Y\s+BEQ\s+@padb\s+STA\s+msgbuf1,Y", source("ui.asm"))
            and not bad and maps <= set(labels)):
        passed(f"high.asm: {len(labels)} labels, all interior maps (decoded) or message-log text (copied to msgbuf)")
    else:
        error(f"high.asm: data read while drawing must stay below $A000: {bad[:6]}")


def main() -> int:
    validate_maps()
    validate_overworld_shortcut()
    validate_tile_tables()
    validate_gameplay_tables()
    validate_survival()
    validate_barrow()
    validate_rng_entropy()
    validate_title_screen()
    validate_quit_prompt()
    validate_unknown_command_feedback()
    validate_end_screens()
    validate_help_panel()
    validate_shop_display()
    validate_town_dialog()
    validate_interaction_text()
    validate_interior_art()
    validate_water_animation()
    validate_scroll()
    validate_idle_and_views()
    validate_motion_step2()
    validate_sound_driver()
    validate_music()
    validate_title_scene()
    validate_dialog()
    validate_speakers()
    validate_sound_option()
    validate_makefile()
    validate_gentle()
    validate_quest_notes()
    validate_screens()
    validate_save()
    validate_high_segment()
    validate_assets()
    validate_link_map()

    for message in PASSES:
        print(f"PASS: {message}")
    for message in WARNINGS:
        print(f"WARN: {message}")
    for message in ERRORS:
        print(f"ERROR: {message}")
    print(f"\n{len(PASSES)} passed, {len(WARNINGS)} warnings, {len(ERRORS)} errors")
    return 1 if ERRORS else 0


if __name__ == "__main__":
    sys.exit(main())
