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
    return (ROOT / name).read_text(encoding="ascii")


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

    route_points = [(x, 8) for x in range(26, 32)] + [(35, y) for y in range(10, 15)]
    missing_route = [
        (x, y, rows[y][x])
        for x, y in route_points
        if rows[y][x] != ":"
    ]
    if missing_route:
        error(f"opening road route is broken: {missing_route}")
    else:
        passed("opening road links start area to castle spur")

    shrine_route_points = (
        [(x, 54) for x in range(27, 31)]
        + [(x, 55) for x in range(26, 30)]
        + [(x, 56) for x in range(23, 27)]
        + [(x, 57) for x in range(21, 25)]
        + [(x, 58) for x in range(21, 24)]
    )
    missing_route = [
        (x, y, rows[y][x])
        for x, y in shrine_route_points
        if rows[y][x] != ":"
    ]
    if missing_route:
        error(f"southern shrine approach route is broken: {missing_route}")
    else:
        passed("southern route points toward Sunken Shrine")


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
    for label in ("tile_color", "tile_variant", "tile_prop"):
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
    for label in ("mtype_glyph", "mtype_color", "mtype_hp", "mtype_atk", "mtype_xp", "mtype_gold"):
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
        re.search(r'(?m)^lbl_potion:\s*\r?\n\s*\.BYTE\s+"Potions: ",0', ui)
        and re.search(
            r"; Potions[\s\S]{0,160}?"
            r"\bPRINTMSG\s+lbl_potion\b[\s\S]{0,80}?"
            r"\bLDA\s+ppotions\b[\s\S]{0,80}?"
            r"\bJSR\s+print_byte\b[\s\S]{0,80}?"
            r"\bJSR\s+pad_clear\b",
            ui,
        )
        and "P: potion" in ui
    ):
        passed("potion count appears cleanly in panel and help")
    else:
        error("potion count/help text missing or not cleared")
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
            rf"\bJSR\s+sfx_treasure\b[\s\S]{{0,80}}?\bPRINTMSG_MSG\s+{label}\b",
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
    main = source("wyrmhold.asm")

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
        r"\bPRINTMSG\s+status_poison\b[\s\S]{0,80}?"
        r"\bLDA\s+poison_turns\b[\s\S]{0,80}?"
        r"\bJSR\s+print_byte\b",
        ui,
    ):
        passed("side panel shows remaining poison count")
    else:
        error("side panel does not show remaining poison count")

    if "FOOD_LOW_THRESHOLD" in CONSTANTS and re.search(
        r"\bCMP\s+#FOOD_LOW_THRESHOLD\+1\b[\s\S]{0,120}?"
        r"\bPRINTMSG\s+status_food_low\b",
        ui,
    ):
        passed("side panel shows low-provisions warning")
    else:
        error("side panel does not show low-provisions warning")

    if "HP_LOW_THRESHOLD" in CONSTANTS and re.search(
        r"\bCMP\s+#HP_LOW_THRESHOLD\+1\b[\s\S]{0,120}?"
        r"\bPRINTMSG\s+status_hp_low\b",
        ui,
    ):
        passed("side panel shows low-health warning")
    else:
        error("side panel does not show low-health warning")

    warn_color_uses = len(re.findall(r"\bLDA\s+#C_STATUSWARN\b", ui))
    if not re.search(r"(?m)^C_STATUSWARN\s*=", defines):
        error("missing C_STATUSWARN panel warning color")
    elif warn_color_uses < 3:
        error(f"side panel warning statuses need C_STATUSWARN, found {warn_color_uses} uses")
    else:
        passed("side panel warning statuses use warning color")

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
        passed("shop: side panel refreshes during shop redraw")
    else:
        error("shop: side panel does not refresh during shop redraw")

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

    purchase_sounds = len(re.findall(r"\bJSR\s+sfx_treasure\b", town))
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
        r"\bJSR\s+full_redraw\b[\s\S]{0,80}?"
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
        r"\bJSR\s+msg_print\b",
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
            r"\bJSR\s+sfx_talk\b[\s\S]{0,80}?"
            r"\bPRINTMSG_MSG\s+c_reminder1\b",
            castle,
        )
        and re.search(
            r"; QUEST_DUNG_OPEN while the dragon still lives[\s\S]{0,80}?"
            r"\bJSR\s+sfx_talk\b[\s\S]{0,80}?"
            r"\bPRINTMSG_MSG\s+c_open\b",
            castle,
        )
    ):
        passed("castle informational dialog plays talk feedback")
    else:
        error("castle informational dialog lacks talk feedback")

    count = sum(len(word_items(line)) for line in label_block(town, "town_rumors"))
    expected = 12
    if count != expected:
        error(f"town_rumors: expected {expected} pointers, found {count}")
    else:
        passed(f"town_rumors: {count} quest-state pointers")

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


def validate_town_palettes() -> None:
    world = source("world.asm")
    video = source("video.asm")
    defines = source("defines.asm")

    if re.search(r"(?m)^render_tile_color:\s*$", video):
        passed("town palettes: renderer color selector present")
    else:
        error("town palettes: missing renderer color selector")

    if "JSR     render_tile_color" in video and "CMP     #LOC_TOWN" in video:
        passed("town palettes: renderer uses location-aware colors")
    else:
        error("town palettes: renderer is not using location-aware colors")

    for prefix in ("C_EAST_", "C_VALE_"):
        count = len(re.findall(rf"(?m)^{prefix}[A-Z0-9_]+\s*=", defines))
        if count < 5:
            error(f"town palettes: expected at least 5 {prefix} constants, found {count}")
        else:
            passed(f"town palettes: {count} {prefix} constants")

    tables: dict[str, list[str]] = {}
    for label in ("eastmere_tile_color", "valehaven_tile_color"):
        items = [item for line in label_block(world, label) for item in byte_items(line)]
        tables[label] = items
        if len(items) != CONSTANTS["NUM_TILES"]:
            error(f"{label}: expected {CONSTANTS['NUM_TILES']} entries, found {len(items)}")
        else:
            passed(f"{label}: {len(items)} entries")

    if all(len(items) == CONSTANTS["NUM_TILES"] for items in tables.values()):
        focus = ("T_WATER", "T_FLOOR", "T_WALL", "T_DOOR", "T_SHOP")
        changed = [
            name
            for name in focus
            if tables["eastmere_tile_color"][CONSTANTS[name]]
            != tables["valehaven_tile_color"][CONSTANTS[name]]
        ]
        if len(changed) < 3:
            error(f"town palettes: too few visible town tile differences: {changed}")
        else:
            passed(f"town palettes: distinct visible town tiles {', '.join(changed)}")


def validate_water_animation() -> None:
    video = source("video.asm")
    entity = source("entity.asm")

    if re.search(r"(?m)^\s*\.BYTE\s+MGV_WATER\s*;\s*3\s+water", source("world.asm")):
        passed("calm water: water keeps alternate texture art")
    else:
        error("calm water: water variant art is not configured")

    if not re.search(r"\bCPX\s+#T_WATER\b[\s\S]*?\bEOR\s+turn_phase\b", video):
        passed("calm water: water variant does not animate every turn")
    else:
        error("calm water: water variant still uses turn phase")


def glyph_records() -> list[tuple[int, str, int]]:
    records: list[tuple[int, str, int]] = []
    for filename in ("tiles.asm", "metatiles.asm"):
        for line_no, line in enumerate(source(filename).splitlines(), 1):
            items = byte_items(line)
            if not items:
                continue
            try:
                code = evaluate(items[0], CONSTANTS)
            except (KeyError, ValueError, SyntaxError):
                continue
            if filename == "metatiles.asm":
                if len(items) != 9:
                    error(f"{filename}:{line_no}: metatile glyph must have code plus 8 rows")
                    continue
            elif len(items) == 1 and re.match(r"^G_[A-Z0-9_]+$", items[0]):
                # Title glyph code; its eight rows follow on separate lines.
                pass
            else:
                continue
            records.append((code, filename, line_no))
    return records


def validate_glyphs() -> None:
    records = glyph_records()
    owners: dict[int, list[str]] = {}
    for code, filename, line_no in records:
        owners.setdefault(code, []).append(f"{filename}:{line_no}")
        if not 1 <= code <= 255:
            error(f"{filename}:{line_no}: glyph code {code} outside 1..255")
    duplicates = {code: refs for code, refs in owners.items() if len(refs) > 1}
    if duplicates:
        for code, refs in duplicates.items():
            error(f"glyph ${code:02X} allocated more than once: {', '.join(refs)}")
    else:
        passed(f"glyph allocation: {len(owners)} unique custom glyphs")

    free_high = [code for code in range(0xF8, 0x100) if code not in owners]
    passed(f"free high glyphs: {', '.join(f'${code:02X}' for code in free_high)}")

    text = source("metatiles.asm")
    groups: dict[str, set[int]] = {}
    for line_no, line in enumerate(text.splitlines(), 1):
        items = byte_items(line)
        if len(items) != 9:
            continue
        match = re.match(r"([A-Z][A-Z0-9_]*)\+([0-3])$", items[0])
        if not match:
            error(f"metatiles.asm:{line_no}: expected BASE+quadrant glyph expression")
            continue
        groups.setdefault(match.group(1), set()).add(int(match.group(2)))
    incomplete = {name: sorted(quads) for name, quads in groups.items() if quads != {0, 1, 2, 3}}
    if incomplete:
        for name, quads in incomplete.items():
            error(f"{name}: incomplete metatile quadrants {quads}")
    else:
        passed(f"metatile groups: {len(groups)} complete 2x2 records")

    signatures: dict[tuple[str, ...], list[str]] = {}
    for line_no, line in enumerate(text.splitlines(), 1):
        items = byte_items(line)
        if len(items) == 9:
            signatures.setdefault(tuple(items[1:]), []).append(f"line {line_no}")
    duplicate_art = [refs for refs in signatures.values() if len(refs) > 1]
    if duplicate_art:
        warn(f"metatiles.asm: {len(duplicate_art)} duplicated glyph bitmap patterns")
    else:
        passed("metatile glyph bitmap patterns are unique")

    # Artwork labels should match the metatile bases they introduce.
    if re.search(r"(?m)^; town:[^\n]*\r?\n\s*\.BYTE\s+MG_CASTLE\+0", text):
        error("metatiles.asm: town artwork uses MG_CASTLE labels")
    if re.search(r"(?m)^; castle:[^\n]*\r?\n\s*\.BYTE\s+MG_TOWN\+0", text):
        error("metatiles.asm: castle artwork uses MG_TOWN labels")

    tile_lines = source("tiles.asm").splitlines()
    title_count = 0
    for index, line in enumerate(tile_lines):
        items = byte_items(line)
        if len(items) != 1 or not re.match(r"^G_[A-Z0-9_]+$", items[0]):
            continue
        title_count += 1
        rows = [byte_items(row) for row in tile_lines[index + 1 : index + 9]]
        if len(rows) != 8 or any(len(row) != 1 for row in rows):
            error(f"tiles.asm:{index + 1}: {items[0]} must be followed by eight scanlines")
    passed(f"title glyph records: {title_count}")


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
    end = int(match.group(1), 16)
    if end >= 0x9000:
        error(f"linked TEA end ${end:04X} exceeds target below $9000")
    else:
        passed(f"linked TEA end ${end:04X} is below $9000")


def main() -> int:
    validate_maps()
    validate_overworld_shortcut()
    validate_tile_tables()
    validate_gameplay_tables()
    validate_rng_entropy()
    validate_title_screen()
    validate_quit_prompt()
    validate_unknown_command_feedback()
    validate_end_screens()
    validate_help_panel()
    validate_shop_display()
    validate_town_dialog()
    validate_interaction_text()
    validate_town_palettes()
    validate_water_animation()
    validate_glyphs()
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
