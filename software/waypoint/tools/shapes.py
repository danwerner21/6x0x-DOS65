#!/usr/bin/env python3
"""Waypoint sprite maker: art/lander.txt -> art/sprites.txt.

The lander and its flames are drawn upright by hand in art/lander.txt.
This rotates them clockwise to 22.5, 45, 67.5 and 90 degrees (the game
mirrors those for a tilt to the left), and adds the explosion bursts and
the debris.  Deterministic; tools/pack.py reads the result.

Order (the game's SP_* numbers come from it):
    LANDER0-4                 upright, then each 22.5 degrees clockwise
    FLAME<a><S|M|L><1|2>      a = 0-4 as the lander; small/medium/large;
                              two flickers
    BEACON, BURST1-5, DEBRIS1-3, ARROW, UPMARK,
                              METEOR, DRONE1, DRONE2, LOGOW .. LOGOT
                              (the title's letters, in the order of WAYPOINT)
"""
import math
import os
import random

HERE = os.path.dirname(os.path.abspath(__file__))
ART = os.path.join(HERE, "..", "art")
R = random.Random(11)
ANGLES = 5                      # 0, 22.5, 45, 67.5, 90 degrees
FLAMES = ["FLAME_S1", "FLAME_S2", "FLAME_M1", "FLAME_M2", "FLAME_L1", "FLAME_L2"]


def read_shapes():
    shapes, lines, i = {}, open(os.path.join(ART, "lander.txt"), encoding="utf8").read().splitlines(), 0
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


def rotate(g, deg):
    """Clockwise on screen (y down), about the centre, 3x3 supersampled."""
    if deg == 0:
        return [r[:] for r in g]
    t = math.radians(deg)
    c, s = math.cos(t), math.sin(t)
    out = [["."] * 16 for _ in range(16)]
    for y in range(16):
        for x in range(16):
            votes = {}
            for sy in (-1 / 3, 0, 1 / 3):
                for sx in (-1 / 3, 0, 1 / 3):
                    dx, dy = x + sx - 7.5, y + sy - 7.5
                    ux = dx * c + dy * s          # back to the upright picture
                    uy = -dx * s + dy * c
                    px, py = round(ux + 7.5), round(uy + 7.5)
                    v = g[py][px] if 0 <= px < 16 and 0 <= py < 16 else "."
                    votes[v] = votes.get(v, 0) + 1
            best = max(votes.items(), key=lambda kv: (kv[1], kv[0] != "."))
            opaque = sum(n for v, n in votes.items() if v != ".")
            if best[0] == "." and opaque >= 4:    # keep thin lines whole
                best = max(((v, n) for v, n in votes.items() if v != "."), key=lambda kv: kv[1])
            out[y][x] = best[0]
    return out


def grid():
    return [["."] * 16 for _ in range(16)]


def burst(stage):
    g = grid()
    cx = cy = 7.5
    for y in range(16):
        for x in range(16):
            d = math.hypot(x - cx, y - cy)
            a = math.atan2(y - cy, x - cx)
            spike = abs(math.cos(3 * a)) > 0.9            # 6 jagged spikes
            if stage == 0:
                if d < 1.8: g[y][x] = "4"
                elif d < 3.0: g[y][x] = "5"
            elif stage == 1:
                if d < 2.2: g[y][x] = "4"
                elif d < 3.8: g[y][x] = "5"
                elif d < 4.8: g[y][x] = "6"
                elif spike and d < 6.4: g[y][x] = "5"
            elif stage == 2:
                if d < 1.4: g[y][x] = "5"
                elif 3.4 < d < 6.2 and R.random() < 0.7: g[y][x] = "6" if d < 4.8 else "7"
                elif spike and d < 7.6: g[y][x] = "5"
            elif stage == 3:
                if 4.4 < d < 7.6 and R.random() < 0.35: g[y][x] = "7" if R.random() < 0.6 else "6"
                elif spike and 6.0 < d < 7.9: g[y][x] = "6"
            else:
                if 5.4 < d < 7.9 and R.random() < 0.14: g[y][x] = "7"
    return g


def debris(k):
    """Bits of the lander: a bent plate, a strut, a scrap of the bay."""
    g = grid()
    pts = [[(6, 7, "C"), (7, 7, "C"), (8, 7, "D"), (7, 8, "C"), (8, 8, "D")],
           [(5, 9, "C"), (6, 8, "C"), (7, 7, "C"), (8, 6, "C"), (9, 5, "C")],
           [(6, 6, "D"), (7, 6, "D"), (8, 6, "C"), (6, 7, "C"), (7, 7, "4"), (8, 8, "D")]][k]
    for x, y, c in pts:
        g[y][x] = c
    return g


# the title's logo: one double-size sprite a letter, from a 7x7 font drawn
# twice as big, yellow over orange, with a red shadow down and right
LOGO = "WAYPOINT"
FONT = {
    "W": ["##...##", "##...##", "##.#.##", "##.#.##", "#######", "###.###", "##...##"],
    "A": ["..###..", ".##.##.", "##...##", "##...##", "#######", "##...##", "##...##"],
    "Y": ["##...##", "##...##", ".##.##.", "..###..", "..###..", "..###..", "..###.."],
    "P": ["######.", "##...##", "##...##", "######.", "##.....", "##.....", "##....."],
    "O": [".#####.", "##...##", "##...##", "##...##", "##...##", "##...##", ".#####."],
    "I": [".#####.", "..###..", "..###..", "..###..", "..###..", "..###..", ".#####."],
    "N": ["##...##", "###..##", "####.##", "##.####", "##..###", "##...##", "##...##"],
    "T": ["#######", "..###..", "..###..", "..###..", "..###..", "..###..", "..###.."],
}


def letter(ch):
    g = [["."] * 16 for _ in range(16)]
    on = lambda x, y: 0 <= x < 14 and 0 <= y < 14 and FONT[ch][y // 2][x // 2] == "#"
    for y in range(16):
        for x in range(16):
            if on(x, y):
                g[y][x] = "5" if y < 7 else "6"
            elif on(x - 1, y - 1):
                g[y][x] = "7"
    return g


def main():
    shapes = read_shapes()
    out = ["# Waypoint sprites - GENERATED by tools/shapes.py from art/lander.txt.",
           "# Do not edit: change art/lander.txt and run tools/shapes.py."]
    sprites = []
    for a in range(ANGLES):
        sprites.append((f"LANDER{a}", rotate(shapes["LANDER"], a * 22.5)))
    for a in range(ANGLES):
        for f in FLAMES:
            sprites.append((f"FLAME{a}{f[6]}{f[7]}", rotate(shapes[f], a * 22.5)))
    sprites.append(("BEACON", shapes["BEACON"]))
    sprites += [(f"BURST{i + 1}", burst(i)) for i in range(5)]
    sprites += [(f"DEBRIS{i + 1}", debris(i)) for i in range(3)]
    sprites.append(("ARROW", shapes["ARROW"]))
    sprites.append(("UPMARK", shapes["UPMARK"]))
    for n in ("METEOR", "DRONE1", "DRONE2"):
        sprites.append((n, shapes[n]))
    for ch in LOGO:
        sprites.append((f"LOGO{ch}", letter(ch)))
    for name, g in sprites:
        out.append("")
        out.append(f"sprite {name}")
        out += ["".join(r) for r in g]
    open(os.path.join(ART, "sprites.txt"), "w", encoding="utf8", newline="\n").write("\n".join(out) + "\n")
    print(f"sprites.txt: {len(sprites)} sprites")


if __name__ == "__main__":
    main()
