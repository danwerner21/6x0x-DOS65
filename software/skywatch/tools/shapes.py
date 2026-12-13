#!/usr/bin/env python3
"""Skywatch sprite maker: art/craft.txt -> art/sprites.txt.

The barrel, the bomber and the bomb are drawn by hand in art/craft.txt.
This turns the barrel clockwise in 11.25 degree steps from straight up
to level right (the game flips those for the left), and draws the shell,
the aim marker and the flak bursts.  Deterministic; tools/pack.py reads
the result.

Order (the game's SP_* numbers come from it):
    BARREL0-8     straight up, then each 11.25 degrees clockwise to level
    SHELL         a shell in flight
    MARKER        where the shell will burst (the aim)
    BOMBER        a bomber, flying right
    BOMB          a falling bomb
    FLAK1-5       a flak burst, in time: flash, fire, smoke
    DRONE         a drone, flying right
    DRONEDIVE     the drone diving at 45 degrees, down and right
    WARHEAD0      a warhead falling straight down
    WARHEAD1      falling down and a little right
    LOGOS LOGOK LOGOY LOGOW LOGOA LOGOT LOGOC LOGOH   the title's letters
"""
import math
import os
import random

HERE = os.path.dirname(os.path.abspath(__file__))
ART = os.path.join(HERE, "..", "art")
R = random.Random(41)
BARRELS = 9


def read_shapes():
    shapes, lines, i = {}, open(os.path.join(ART, "craft.txt"), encoding="utf8").read().splitlines(), 0
    while i < len(lines):
        ln = lines[i].strip()
        if ln.startswith("shape "):
            name = ln.split()[1]
            rows = [r.strip() for r in lines[i + 1:i + 17]]
            if len(rows) != 16 or any(len(r) != 16 for r in rows):
                raise SystemExit(f"shapes.py: {name} needs 16 rows of 16")
            shapes[name] = [list(r) for r in rows]
            i += 17
        else:
            i += 1
    return shapes


def grid():
    return [["."] * 16 for _ in range(16)]


def rotate(g, deg):
    """Clockwise on screen (y down), about the centre (8, 8), 3x3 supersampled."""
    if deg == 0:
        return [r[:] for r in g]
    t = math.radians(deg)
    c, s = math.cos(t), math.sin(t)
    out = grid()
    for y in range(16):
        for x in range(16):
            votes = {}
            for sy in (-1 / 3, 0, 1 / 3):
                for sx in (-1 / 3, 0, 1 / 3):
                    dx, dy = x + sx - 7.5, y + sy - 8.0
                    ux = dx * c + dy * s
                    uy = -dx * s + dy * c
                    px, py = round(ux + 7.5), round(uy + 8.0)
                    v = g[py][px] if 0 <= px < 16 and 0 <= py < 16 else "."
                    votes[v] = votes.get(v, 0) + 1
            best = max(votes.items(), key=lambda kv: (kv[1], kv[0] != "."))
            opaque = sum(n for v, n in votes.items() if v != ".")
            if best[0] == "." and opaque >= 4:
                best = max(((v, n) for v, n in votes.items() if v != "."), key=lambda kv: kv[1])
            out[y][x] = best[0]
    return out


def shell():
    g = grid()
    g[7][7] = g[7][8] = "4"
    g[8][7] = g[8][8] = "5"
    return g


def marker():
    """A small open diamond with a gap at each point"""
    g = grid()
    for x, y in ((7, 4), (8, 4), (5, 6), (10, 6), (4, 7), (11, 7), (4, 8), (11, 8),
                 (5, 9), (10, 9), (7, 11), (8, 11), (6, 5), (9, 5), (6, 10), (9, 10)):
        g[y][x] = "A"
    return g


def flak(stage):
    """A flak burst: a white-yellow flash, a ring of fire, a ragged grey puff
    that thins out"""
    g = grid()
    for y in range(16):
        for x in range(16):
            d = math.hypot(x - 7.5, y - 7.5)
            n = R.random()
            if stage == 0:
                if d < 1.6: g[y][x] = "4"
                elif d < 3.2: g[y][x] = "5"
            elif stage == 1:
                if d < 2.4: g[y][x] = "4"
                elif d < 4.0: g[y][x] = "5"
                elif d < 5.4 and n < 0.8: g[y][x] = "6"
            elif stage == 2:
                if d < 2.6 and n < 0.6: g[y][x] = "6"
                elif d < 5.0 and n < 0.8: g[y][x] = "C"
                elif d < 6.6 and n < 0.6: g[y][x] = "6" if n < 0.25 else "C"
            elif stage == 3:
                if d < 6.6 and n < 0.55: g[y][x] = "C" if n < 0.4 else "3"
                elif d < 7.6 and n < 0.2: g[y][x] = "3"
            else:
                if d < 7.6 and n < 0.25: g[y][x] = "3"
    return g


# the title's letters, SKYWATCH: a 7x7 squared-off font drawn twice as
# big, white to yellow to orange down the letter (a flare's glow), with a
# gunmetal shadow down and right
LOGO = "SKYWATCH"
FONT = {
    "S": [".######", "##.....", "##.....", ".#####.", ".....##", ".....##", "######."],
    "K": ["##...##", "##..##.", "##.##..", "####...", "##.##..", "##..##.", "##...##"],
    "Y": ["##...##", "##...##", ".##.##.", "..###..", "...##..", "...##..", "...##.."],
    "W": ["##...##", "##...##", "##...##", "##.#.##", "#######", "###.###", "##...##"],
    "A": [".#####.", "##...##", "##...##", "#######", "##...##", "##...##", "##...##"],
    "T": ["#######", "#######", "...##..", "...##..", "...##..", "...##..", "...##.."],
    "C": [".######", "##.....", "##.....", "##.....", "##.....", "##.....", ".######"],
    "H": ["##...##", "##...##", "##...##", "#######", "##...##", "##...##", "##...##"],
}


def letter(ch):
    g = grid()
    on = lambda x, y: 0 <= x < 14 and 0 <= y < 14 and FONT[ch][y // 2][x // 2] == "#"
    for y in range(16):
        for x in range(16):
            if on(x, y):
                g[y][x] = "4" if y < 4 else ("5" if y < 9 else "6")
            elif on(x - 1, y - 1):
                g[y][x] = "D"
    return g


def main():
    shapes = read_shapes()
    out = ["# Skywatch sprites - GENERATED by tools/shapes.py from art/craft.txt.",
           "# Do not edit: change art/craft.txt and run tools/shapes.py."]
    sprites = [(f"BARREL{a}", rotate(shapes["BARREL"], a * 90 / (BARRELS - 1))) for a in range(BARRELS)]
    sprites.append(("SHELL", shell()))
    sprites.append(("MARKER", marker()))
    sprites.append(("BOMBER", shapes["BOMBER"]))
    sprites.append(("BOMB", shapes["BOMB"]))
    sprites += [(f"FLAK{i + 1}", flak(i)) for i in range(5)]
    sprites.append(("DRONE", shapes["DRONE"]))
    sprites.append(("DRONEDIVE", rotate(shapes["DRONE"], 45)))
    sprites.append(("WARHEAD0", shapes["WARHEAD"]))
    sprites.append(("WARHEAD1", rotate(shapes["WARHEAD"], -22.5)))
    sprites += [(f"LOGO{ch}", letter(ch)) for ch in dict.fromkeys(LOGO)]
    for name, g in sprites:
        out.append("")
        out.append(f"sprite {name}")
        out += ["".join(r) for r in g]
    open(os.path.join(ART, "sprites.txt"), "w", encoding="utf8", newline="\n").write("\n".join(out) + "\n")
    print(f"sprites.txt: {len(sprites)} sprites")


if __name__ == "__main__":
    main()
